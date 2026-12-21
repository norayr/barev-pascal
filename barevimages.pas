unit BarevImages;

{$mode objfpc}{$H+}

interface

uses SysUtils, DOM;

type
  TQueueStanza = function(const XML: string): Boolean of object;
  TImageList = array of string;
  TImageState = (imIdle, imSending, imSent, imFailed);

  { All references, IQ identifiers and transfers belong to one chat stream. }
  TBarevImages = class
  private type
    TPhase = (idle, offer, consent, opening, blocks, closing);
    TTransfer = record
      Phase: TPhase;
      ID, SID, Mime, Data: string;
      Size, Done, Block, Seq: Integer;
      Deadline: QWord;
    end;
  private
    Queue: TQueueStanza;
    Tx, Rx: TTransfer;
    Cache: array[0..7] of record CID, Data: string; end;
    Pending: array[0..3] of record CID, ID: string; Deadline: QWord; end;
    Slot, Budget, Requests: Integer;
    Serial, Refill: QWord;
    FState: TImageState;
    FSupportsReplies: Boolean;
    function NewID: string;
    function IQ(const Kind, ID, Child: string): Boolean;
    procedure Reject(const ID, Reason: string);
    function Lookup(const CID: string): string;
    procedure Remember(const CID, Data: string);
    procedure Reset(var T: TTransfer);
    procedure NextBlock;
    procedure Acknowledge(Item: TDOMElement);
    procedure HandleSet(Item, Child: TDOMElement; const ID: string; out Received: TImageList);
    function GetOffer: Integer;
    function GetProgress: Integer;
  public
    constructor Create(Writer: TQueueStanza);
    destructor Destroy; override;
    function Send(const Data: string): Boolean;
    procedure Accept(Yes: Boolean);
    procedure Tick;
    function HandleIQ(Item: TDOMElement; out Received: TImageList): Boolean;
    function HandleMessage(Item: TDOMElement; out Received: TImageList): Boolean;
    property OfferedSize: Integer read GetOffer;
    property State: TImageState read FState;
    property Progress: Integer read GetProgress;
    property SupportsReplies: Boolean read FSupportsReplies write FSupportsReplies;
  end;

function ChildOf(Node: TDOMNode; const NS, Name: DOMString): TDOMElement;
function Attr(Node: TDOMElement; const Name: DOMString): string;
function TextOf(Node: TDOMNode): string;
function Selected(Node: TDOMElement; IsOffer: Boolean; const Method: string = 'http://jabber.org/protocol/ibb'): Boolean;
function Selection(IsOffer: Boolean; const Method: string = 'http://jabber.org/protocol/ibb'): string;

implementation

uses Base64, BarevPictures, BarevXML, BarevReply;

const
  BoB = 'urn:xmpp:bob';
  IBB = 'http://jabber.org/protocol/ibb';
  SI = 'http://jabber.org/protocol/si';
  FileNS = 'http://jabber.org/protocol/si/profile/file-transfer';
  Feature = 'http://jabber.org/protocol/feature-neg';
  Form = 'jabber:x:data';
  XHTML = 'http://www.w3.org/1999/xhtml';
  HTMLIM = 'http://jabber.org/protocol/xhtml-im';
  Disco = 'http://jabber.org/protocol/disco#info';
  BlockSize = 4096;
  Lifetime = 120000;
  MemoryLimit = 64*1024*1024;

var
  Allocated: LongInt;

function Reserve(Size: Integer): Boolean;
var
  Previous: LongInt;
begin
  repeat
    Previous := Allocated;
    if Size > MemoryLimit-Previous then Exit(False);
  until InterlockedCompareExchange(Allocated, Previous+Size, Previous) = Previous;
  Result := True;
end;

function ChildOf(Node: TDOMNode; const NS, Name: DOMString): TDOMElement;
begin
  Result := nil;
  if Node = nil then Exit;
  Node := Node.FirstChild;
  while Node <> nil do
  begin
    if (Node.NodeType = ELEMENT_NODE) and (Node.NamespaceURI = NS) and
      (Node.LocalName = Name) then
    begin
      if Result <> nil then Exit(nil);
      Result := TDOMElement(Node);
    end;
    Node := Node.NextSibling;
  end;
end;

function Attr(Node: TDOMElement; const Name: DOMString): string;
begin
  if Node = nil then Exit('');
  Result := UTF8Encode(Node.GetAttribute(Name));
end;

function TextOf(Node: TDOMNode): string;
var
  N: TDOMNode;
begin
  if Node = nil then Exit('');
  N := Node.FirstChild;
  while N <> nil do
  begin
    if N.NodeType <> TEXT_NODE then Exit('');
    N := N.NextSibling;
  end;
  Result := UTF8Encode(Node.TextContent);
end;

function Number(const S: string): Integer;
var
  C: Char;
begin
  if (Length(S) = 0) or (Length(S) > 10) then Exit(-1);
  for C in S do if not (C in ['0'..'9']) then Exit(-1);
  Result := StrToIntDef(S,-1);
end;

function ValidCID(const CID: string): Boolean;
var
  I: Integer;
begin
  Result := (Length(CID) = 58) and (Copy(CID,1,5) = 'sha1+') and
    (Copy(CID,46,13) = '@bob.xmpp.org');
  if Result then
    for I := 6 to 45 do if not (CID[I] in ['0'..'9','a'..'f']) then Exit(False);
end;

function ReadBoB(Node: TDOMElement; const CID: string): string;
var
  Mime: string;
begin
  if not ValidCID(CID) or (Attr(Node,'cid') <> CID) then Exit('');
  Result := DecodeBytes(TextOf(Node), MaxBoBBytes);
  Mime := PictureType(Result);
  if (Mime = '') or (Mime <> Attr(Node,'type')) or
    (PictureHash(Result) <> Copy(CID,6,40)) then Result := '';
end;

function Selection(IsOffer: Boolean; const Method: string): string;
var
  Kind, Field: string;
begin
  Field := '<value>'+Method+'</value>';
  Kind := 'submit';
  if IsOffer then
  begin
    Kind := 'form';
    Field := ' type="list-single"><option>'+Field+'</option>';
  end else Field := '>'+Field;
  Result := '<feature xmlns="'+Feature+'"><x xmlns="'+Form+'" type="'+Kind+
    '"><field var="stream-method"'+Field+'</field></x></feature>';
end;

function Selected(Node: TDOMElement; IsOffer: Boolean; const Method: string): Boolean;
var
  X, Field: TDOMElement;
  N: TDOMNode;
begin
  Result := False;
  X := ChildOf(ChildOf(Node, Feature, 'feature'), Form, 'x');
  Field := ChildOf(X, Form, 'field');
  if Attr(Field,'var') <> 'stream-method' then Exit;
  if not IsOffer then Exit((Attr(X,'type') = 'submit') and
    (TextOf(ChildOf(Field, Form, 'value')) = Method));
  if Attr(X,'type') <> 'form' then Exit;
  N := Field.FirstChild;
  while N <> nil do
  begin
    if (N.NodeType = ELEMENT_NODE) and (N.NamespaceURI = Form) and
      (N.LocalName = 'option') and (TextOf(ChildOf(N,Form,'value')) = Method) then Exit(True);
    N := N.NextSibling;
  end;
end;

constructor TBarevImages.Create(Writer: TQueueStanza);
begin
  inherited Create;
  Queue := Writer;
  Tick;
end;

destructor TBarevImages.Destroy;
var
  I: Integer;
begin
  Reset(Tx);
  Reset(Rx);
  for I := 0 to High(Cache) do InterlockedExchangeAdd(Allocated,-Length(Cache[I].Data));
  inherited;
end;

procedure TBarevImages.Reset(var T: TTransfer);
begin
  InterlockedExchangeAdd(Allocated,-Length(T.Data));
  T := Default(TTransfer);
end;

function TBarevImages.NewID: string;
begin
  Inc(Serial);
  Result := 'bi'+UIntToStr(Serial);
end;

function TBarevImages.IQ(const Kind, ID, Child: string): Boolean;
begin
  Result := Queue('<iq type="'+Kind+'" id="'+XMLEscape(ID)+'">'+Child+'</iq>');
end;

procedure TBarevImages.Reject(const ID, Reason: string);
begin
  IQ('error',ID,'<error type="cancel"><'+Reason+
    ' xmlns="urn:ietf:params:xml:ns:xmpp-stanzas"/></error>');
end;

function TBarevImages.Lookup(const CID: string): string;
var
  I: Integer;
begin
  for I := 0 to High(Cache) do
    if Cache[I].CID = CID then Exit(Cache[I].Data);
  Result := '';
end;

procedure TBarevImages.Remember(const CID, Data: string);
begin
  if (Lookup(CID) <> '') or not Reserve(Length(Data)) then Exit;
  InterlockedExchangeAdd(Allocated,-Length(Cache[Slot].Data));
  Cache[Slot].CID := CID;
  Cache[Slot].Data := Data;
  Slot := (Slot+1) mod Length(Cache);
end;

function TBarevImages.Send(const Data: string): Boolean;
var
  Mime, CID, Name: string;
begin
  Result := False;
  if Tx.Phase <> idle then Exit;
  Mime := PictureType(Data);
  if Mime = '' then Exit;
  if Length(Data) <= SendBoBBytes then
  begin
    CID := 'sha1+'+PictureHash(Data)+'@bob.xmpp.org';
    Remember(CID,Data);
    if Lookup(CID) = '' then Exit;
    Result := Queue('<message type="chat"><body>[Image]</body><html xmlns="'+HTMLIM+
      '"><body xmlns="'+XHTML+'"><img src="cid:'+CID+'" alt="Image"/></body></html></message>');
    if Result then FState := imSent;
    Exit;
  end;
  if not Reserve(Length(Data)) then Exit;
  Tx.Data := Data;
  Tx.Size := Length(Data);
  Tx.Phase := offer;
  Tx.ID := NewID;
  Tx.SID := 's'+NewID;
  Tx.Deadline := GetTickCount64 + Lifetime;
  if Mime = 'image/png' then Name := 'image.png' else Name := 'image.jpg';
  Result := IQ('set',Tx.ID,'<si xmlns="'+SI+'" id="'+Tx.SID+'" profile="'+FileNS+
    '" mime-type="'+Mime+'"><file xmlns="'+FileNS+'" name="'+Name+'" size="'+
    IntToStr(Tx.Size)+'"/>'+Selection(True)+'</si>');
  if Result then FState := imSending else Reset(Tx);
end;

function TBarevImages.HandleMessage(Item: TDOMElement; out Received: TImageList): Boolean;
var
  HTML, InlineData: TDOMElement;
  Found: Integer;

  procedure Visit(Node: TDOMNode; Depth: Integer);
  var
    CID, Data: string;
    I: Integer;
  begin
    if (Node = nil) or (Node.NodeType <> ELEMENT_NODE) or (Depth > 16)
      or (Node.NamespaceURI <> XHTML) or (Found >= 4) or (Budget = 0) then Exit;
    if Node.LocalName = 'img' then
    begin
      CID := Attr(TDOMElement(Node),'src');
      if Copy(CID,1,4) <> 'cid:' then Exit;
      Delete(CID,1,4);
      if not ValidCID(CID) then Exit;
      Inc(Found);
      Dec(Budget);
      Data := Lookup(CID);
      if Data = '' then Data := ReadBoB(InlineData,CID);
      if Data <> '' then
      begin
        Remember(CID,Data);
        SetLength(Received,Length(Received)+1);
        Received[High(Received)] := Data;
      end else
        for I := 0 to High(Pending) do
          if Pending[I].ID = '' then
          begin
            Pending[I].CID := CID;
            Pending[I].ID := NewID;
            Pending[I].Deadline := GetTickCount64 + Lifetime;
            if not IQ('get',Pending[I].ID,'<data xmlns="'+BoB+'" cid="'+CID+'"/>') then
              Pending[I].ID := '';
            Break;
          end;
      Exit;
    end;
    Node := Node.FirstChild;
    while Node <> nil do
    begin
      Visit(Node, Depth+1);
      Node := Node.NextSibling;
    end;
  end;

begin
  Received := nil;
  Found := 0;
  HTML := ChildOf(Item,HTMLIM,'html');
  if HTML = nil then HTML := ChildOf(Item,XHTML,'html');
  InlineData := ChildOf(Item,BoB,'data');
  Visit(ChildOf(HTML,XHTML,'body'),0);
  Result := Found > 0;
end;

procedure TBarevImages.NextBlock;
var
  Child: string;
begin
  Tx.ID := NewID;
  if Tx.Done = Tx.Size then
  begin
    Tx.Phase := closing;
    Child := '<close xmlns="'+IBB+'" sid="'+Tx.SID+'"/>';
  end else
  begin
    Tx.Phase := blocks;
    Tx.Block := Tx.Size - Tx.Done;
    if Tx.Block > BlockSize then Tx.Block := BlockSize;
    Child := '<data xmlns="'+IBB+'" sid="'+Tx.SID+'" seq="'+IntToStr(Tx.Seq)+'">'+
      EncodeStringBase64(Copy(Tx.Data,Tx.Done+1,Tx.Block))+'</data>';
  end;
  if not IQ('set',Tx.ID,Child) then
  begin
    FState := imFailed;
    Reset(Tx);
  end;
end;

procedure TBarevImages.Acknowledge(Item: TDOMElement);
begin
  Tx.Deadline := GetTickCount64 + Lifetime;
  if Attr(Item,'type') = 'result' then
    case Tx.Phase of
      offer:
        if Selected(ChildOf(Item,SI,'si'),False) then
        begin
          Tx.Phase := opening;
          Tx.ID := NewID;
          if IQ('set',Tx.ID,'<open xmlns="'+IBB+'" sid="'+Tx.SID+
            '" block-size="4096" stanza="iq"/>') then Exit;
        end;
      opening, blocks:
        begin
          if Tx.Phase = blocks then
          begin
            Inc(Tx.Done,Tx.Block);
            Inc(Tx.Seq);
          end;
          NextBlock;
          Exit;
        end;
      closing:
        begin
          FState := imSent;
          Reset(Tx);
          Exit;
        end;
    end;
  FState := imFailed;
  Reset(Tx);
end;

procedure TBarevImages.Accept(Yes: Boolean);
begin
  if Rx.Phase <> consent then Exit;
  if not Yes then Reject(Rx.ID,'forbidden')
  else if not Reserve(Rx.Size) then Reject(Rx.ID,'resource-constraint')
  else
  begin
    SetLength(Rx.Data,Rx.Size);
    Rx.Deadline := GetTickCount64 + Lifetime;
    Rx.Phase := opening;
    if IQ('result',Rx.ID,'<si xmlns="'+SI+'">'+Selection(False)+'</si>') then Exit;
  end;
  Reset(Rx);
end;

procedure TBarevImages.HandleSet(Item, Child: TDOMElement; const ID: string; out Received: TImageList);
var
  FileNode: TDOMElement;
  SID, Data, Mime, Name: string;
  Size: Integer;
begin
  if Child.NamespaceURI = SI then
  begin
    FileNode := ChildOf(Child, FileNS, 'file');
    Size := Number(Attr(FileNode,'size'));
    Name := Attr(FileNode,'name');
    SID := Attr(Child,'id');
    Mime := Attr(Child,'mime-type');
    if (Attr(Child,'profile') <> FileNS) or (SID = '') or (Length(SID) > 128)
      or (Size < 1) or (Size > MaxImageBytes) or (Name = '') or (Length(Name) > 255)
      or ((Mime <> 'image/png') and (Mime <> 'image/jpeg')) then
      Reject(ID,'not-acceptable')
    else if (Rx.Phase <> idle) or (Budget = 0) then Reject(ID,'resource-constraint')
    else
    begin
      Dec(Budget);
      Rx.Phase := consent;
      Rx.ID := ID;
      Rx.SID := SID;
      Rx.Mime := Mime;
      Rx.Size := Size;
      Rx.Deadline := GetTickCount64 + Lifetime;
      if Size <= MaxBoBBytes then Accept(True);
    end;
    Exit;
  end;
  SID := Attr(Child,'sid');
  if (Child.LocalName = 'close') and (Tx.Phase <> idle) and (SID = Tx.SID) and
    (SID <> Rx.SID) then
  begin
    Reset(Tx);
    FState := imFailed;
    IQ('result',ID,'');
    Exit;
  end;
  if (Rx.Phase = idle) or (SID <> Rx.SID) then
  begin
    Reject(ID,'item-not-found');
    Exit;
  end;
  if (Child.LocalName = 'open') and (Rx.Phase = opening) then
  begin
    Size := Number(Attr(Child,'block-size'));
    if (Size < 1) or (Size > 16384) or
      (Child.HasAttribute('stanza') and (Attr(Child,'stanza') <> 'iq')) then
    begin
      Reject(ID,'bad-request');
      Reset(Rx);
      Exit;
    end;
    Rx.Block := Size;
    Rx.Phase := blocks;
  end else if (Child.LocalName = 'data') and (Rx.Phase = blocks) then
  begin
    Data := DecodeBytes(TextOf(Child), Rx.Block);
    if (Number(Attr(Child,'seq')) <> Rx.Seq) or (Data = '') or
      (Length(Data) > Rx.Size-Rx.Done) then
    begin
      Reject(ID,'bad-request');
      Reset(Rx);
      Exit;
    end;
    Move(Data[1],Rx.Data[Rx.Done+1],Length(Data));
    Inc(Rx.Done,Length(Data));
    Rx.Seq := (Rx.Seq+1) mod 65536;
  end else if Child.LocalName = 'close' then
  begin
    if (Rx.Phase = blocks) and (Rx.Done = Rx.Size) and (PictureType(Rx.Data) = Rx.Mime) then
    begin
      SetLength(Received,1);
      Received[0] := Rx.Data;
      IQ('result',ID,'');
    end else Reject(ID,'not-acceptable');
    Reset(Rx);
    Exit;
  end else
  begin
    Reject(ID,'unexpected-request');
    Exit;
  end;
  Rx.Deadline := GetTickCount64 + Lifetime;
  IQ('result',ID,'');
end;

function TBarevImages.HandleIQ(Item: TDOMElement; out Received: TImageList): Boolean;
var
  Kind, ID, CID, Data: string;
  Child: TDOMElement;
  I: Integer;
begin
  Received := nil;
  Kind := Attr(Item,'type');
  ID := Attr(Item,'id');
  if (ID = '') or (Length(ID) > 128) then Exit(False);
  Result := True;
  Child := ChildOf(Item, BoB, 'data');
  if (Kind = 'get') and (Child <> nil) then
  begin
    CID := Attr(Child,'cid');
    Data := Lookup(CID);
    if Data = '' then Reject(ID,'item-not-found')
    else if Requests = 0 then Reject(ID,'resource-constraint')
    else
    begin
      Dec(Requests);
      IQ('result',ID,'<data xmlns="'+BoB+'" cid="'+CID+'" type="'+PictureType(Data)+
        '" max-age="600">'+EncodeStringBase64(Data)+'</data>');
    end;
    Exit;
  end;
  if (Kind = 'get') and (ChildOf(Item,Disco,'query') <> nil) then
  begin
    Data := '';
    if FSupportsReplies then
      Data := '<feature var="'+ReplyNS+'"/><feature var="'+FallbackNS+'"/>';
    IQ('result',ID,'<query xmlns="'+Disco+'"><feature var="'+BoB+'"/><feature var="'+
      IBB+'"/><feature var="'+SI+'"/><feature var="'+FileNS+'"/><feature var="'+HTMLIM+'"/>'+Data+'</query>');
    Exit;
  end;
  if (Kind = 'result') or (Kind = 'error') then
  begin
    for I := 0 to High(Pending) do
      if Pending[I].ID = ID then
      begin
        Pending[I].ID := '';
        if Kind = 'error' then Exit;
        Data := ReadBoB(Child,Pending[I].CID);
        if Data <> '' then
        begin
          Remember(Pending[I].CID,Data);
          SetLength(Received,1);
          Received[0] := Data;
        end;
        Exit;
      end;
    if Tx.ID = ID then
    begin
      Acknowledge(Item);
      Exit;
    end;
  end;
  if Kind = 'set' then
  begin
    Child := ChildOf(Item, SI, 'si');
    if (Child <> nil) and not Selected(Child,True) then Exit(False);
    if Child = nil then Child := ChildOf(Item,IBB,'open');
    if Child = nil then Child := ChildOf(Item,IBB,'data');
    if Child = nil then Child := ChildOf(Item,IBB,'close');
    if Child <> nil then
    begin
      HandleSet(Item,Child,ID,Received);
      Exit;
    end;
  end;
  Result := False;
end;

function TBarevImages.GetOffer: Integer;
begin
  if Rx.Phase = consent then Result := Rx.Size else Result := 0;
end;

function TBarevImages.GetProgress: Integer;
begin
  if Tx.Phase <> idle then Result := Tx.Done*100 div Tx.Size
  else if Rx.Phase = blocks then Result := Rx.Done*100 div Rx.Size
  else Result := -1;
end;

procedure TBarevImages.Tick;
var
  Now: QWord;
  I: Integer;
begin
  Now := GetTickCount64;
  if Now >= Refill then
  begin
    Refill := Now + 10000;
    Budget := 8;
    Requests := 8;
  end;
  for I := 0 to High(Pending) do
    if Now >= Pending[I].Deadline then Pending[I].ID := '';
  if (Rx.Phase <> idle) and (Now >= Rx.Deadline) then
  begin
    if Rx.Phase = consent then Reject(Rx.ID,'forbidden');
    Reset(Rx);
  end;
  if (Tx.Phase <> idle) and (Now >= Tx.Deadline) then
  begin
    FState := imFailed;
    Reset(Tx);
  end;
end;

end.
