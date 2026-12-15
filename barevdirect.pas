unit BarevDirect;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, DOM, Sockets, BarevImages;

type
  TDirectPhase = (dfIdle, dfOffer, dfHost, dfHello, dfHeader, dfLength,
    dfAddress, dfPayload, dfDone, dfError);
  TDirectDial = function(const Host: string; Port: Word): TSocket of object;
  { One incoming XEP-0065 transfer per verified messaging stream. }
  TDirectReceiver = class
  private
    Queue: TQueueStanza;
    Dial: TDirectDial;
    Phase: TDirectPhase;
    Local, Peer, SID, OfferID, QueryID, HostJID, WirePeer, WireLocal: string;
    Output, Input, Path, FName, FError: string;
    FD, Need: Integer;
    Dest: TFileStream;
    FSize, Done: Int64;
    Deadline: QWord;
    function IQ(const Kind, ID, Child: string): Boolean;
    procedure Reject(const ID, Why: string);
    procedure Fail(const Why: string);
    procedure CloseIO;
    procedure ReadStep;
    procedure StartHost(Node: TDOMElement; const ID: string);
  public
    constructor Create(const Own, Contact: string; Writer: TQueueStanza; Connect: TDirectDial);
    destructor Destroy; override;
    function Handle(Item: TDOMElement): Boolean;
    procedure Accept(const Directory: string);
    procedure Cancel;
    procedure Tick;
    function TakeResult(out FileName, FilePath, Error: string): Boolean;
    property State: TDirectPhase read Phase;
    property Name: string read FName;
    property Size: Int64 read FSize;
    property BytesDone: Int64 read Done;
  end;

implementation

uses BaseUnix, BarevAddress, BarevPictures, BarevSocket, BarevXML;

const
  SI = 'http://jabber.org/protocol/si';
  FT = 'http://jabber.org/protocol/si/profile/file-transfer';
  BS = 'http://jabber.org/protocol/bytestreams';
  MaxSize = 1024 * 1024 * 1024;
  Timeout = 120000;

function Decimal(const S: string): Int64;
var C: Char;
begin
  if (Length(S) = 0) or (Length(S) > 10) then Exit(-1);
  for C in S do if not (C in ['0'..'9']) then Exit(-1);
  Result := StrToInt64Def(S,-1);
end;

function SafeName(const S: string): Boolean;
var C: Char;
begin
  Result := False;
  if (Length(S) = 0) or (Length(S) > 255) or (Trim(S) = '') or
    (S = '.') or (S = '..') then Exit;
  for C in S do if C in [#0..#31,#127,'/','\'] then Exit;
  Result := True;
end;

constructor TDirectReceiver.Create(const Own, Contact: string; Writer: TQueueStanza; Connect: TDirectDial);
begin
  inherited Create;
  Local := Own;
  Peer := Contact;
  Queue := Writer;
  Dial := Connect;
  FD := -1;
end;

procedure TDirectReceiver.CloseIO;
begin
  if FD >= 0 then CloseSocket(FD);
  FD := -1;
  FreeAndNil(Dest);
end;

destructor TDirectReceiver.Destroy;
begin
  CloseIO;
  if Path <> '' then DeleteFile(Path);
  inherited;
end;

function TDirectReceiver.IQ(const Kind, ID, Child: string): Boolean;
begin
  Result := Queue('<iq type="'+Kind+'" from="'+XMLEscape(Local)+'" to="'+
    XMLEscape(Peer)+'" id="'+XMLEscape(ID)+'">'+Child+'</iq>');
end;

procedure TDirectReceiver.Reject(const ID, Why: string);
begin
  IQ('error',ID,'<error type="cancel"><'+Why+' xmlns="urn:ietf:params:xml:ns:xmpp-stanzas"/></error>');
end;

procedure TDirectReceiver.Fail(const Why: string);
begin
  if QueryID <> '' then Reject(QueryID,'item-not-found');
  QueryID := '';
  CloseIO;
  if Path <> '' then DeleteFile(Path);
  Path := '';
  Phase := dfError;
  FError := Why;
end;

function TDirectReceiver.Handle(Item: TDOMElement): Boolean;
var
  Node, Info: TDOMElement;
  ID, S, LabelText: string;
  Count: Int64;
begin
  Result := False;
  ID := Attr(Item,'id');
  if (ID = '') or (Length(ID) > 128) then Exit;
  if (Attr(Item,'type') = 'error') and (Phase in [dfHost..dfPayload]) and
    ((ID = SID) or (ID = OfferID) or (ID = QueryID)) then
  begin
    QueryID := '';
    Fail('Cancelled by sender');
    Exit(True);
  end;
  if Attr(Item,'type') <> 'set' then Exit;
  Node := ChildOf(Item,BS,'query');
  if Node <> nil then
  begin
    if (Phase = dfHost) and (Attr(Node,'sid') = SID) then StartHost(Node,ID)
    else Reject(ID,'item-not-found');
    Exit(True);
  end;
  Node := ChildOf(Item,SI,'si');
  if (Attr(Node,'profile') <> FT) or not Selected(Node,True,BS) then Exit;
  Result := True;
  if Phase <> dfIdle then
  begin
    Reject(ID,'resource-constraint');
    Exit;
  end;
  Info := ChildOf(Node,FT,'file');
  S := Attr(Node,'id');
  LabelText := Attr(Info,'name');
  Count := Decimal(Attr(Info,'size'));
  if (S = '') or (Length(S) > 128) or not SafeName(LabelText) or
    (Count < 0) or (Count > MaxSize) then
  begin
    Reject(ID,'not-acceptable');
    Exit;
  end;
  SID := S;
  OfferID := ID;
  WirePeer := Attr(Item,'from');
  WireLocal := Attr(Item,'to');
  if WirePeer = '' then WirePeer := Peer;
  if WireLocal = '' then WireLocal := Local;
  FName := LabelText;
  FSize := Count;
  Done := 0;
  Phase := dfOffer;
  Deadline := GetTickCount64 + Timeout;
end;

procedure TDirectReceiver.Accept(const Directory: string);
var G: TGUID;
begin
  if Phase <> dfOffer then Exit;
  if not ForceDirectories(Directory) or (CreateGUID(G) <> 0) then
  begin
    Reject(OfferID,'resource-constraint');
    Fail('Cannot create download');
    Exit;
  end;
  Path := IncludeTrailingPathDelimiter(Directory)+GUIDToString(G)+'.part';
  try
    Dest := TFileStream.Create(Path,fmCreate, &600);
    if not IQ('result',OfferID,'<si xmlns="'+SI+'">'+Selection(False,BS)+'</si>') then
      raise EWriteError.Create('Cannot accept file');
    Phase := dfHost;
    Deadline := GetTickCount64 + Timeout;
  except
    on E: Exception do
    begin
      Reject(OfferID,'resource-constraint');
      Fail(E.Message);
    end;
  end;
end;

procedure TDirectReceiver.Cancel;
begin
  if Phase = dfOffer then
  begin
    Reject(OfferID,'forbidden');
    Phase := dfIdle;
  end else if Phase in [dfHost..dfPayload] then Fail('Cancelled');
end;

procedure TDirectReceiver.StartHost(Node: TDOMElement; const ID: string);
var N: TDOMNode; Host, JID: string; Port: Int64;
begin
  QueryID := ID;
  if (Attr(Node,'mode') = '') or (Attr(Node,'mode') = 'tcp') then
  begin
    N := Node.FirstChild;
    while N <> nil do
    begin
      if (N.NodeType = ELEMENT_NODE) and (N.NamespaceURI = BS) and (N.LocalName = 'streamhost') then
      begin
        Host := BarevHost(Attr(TDOMElement(N),'host'));
        JID := Attr(TDOMElement(N),'jid');
        Port := Decimal(Attr(TDOMElement(N),'port'));
        if (Host <> '') and (BarevJID(JID) = Peer) and (Host = Copy(Peer,Pos('@',Peer)+1,MaxInt)) and
          (Port >= 50000) and (Port <= 50049) then
        begin
          FD := Dial(Host,Port);
          if FD >= 0 then
          begin
            HostJID := JID;
            Phase := dfHello;
            Output := #5#1#0;
            Need := 2;
            Input := '';
            Deadline := GetTickCount64 + 30000;
            Exit;
          end;
        end;
      end;
      N := N.NextSibling;
    end;
  end;
  Fail('No usable streamhost');
end;

procedure TDirectReceiver.ReadStep;
var
  Buf: array[0..32767] of Byte;
  N, Count, Err: Integer;
  Part: string;
begin
  if Output <> '' then
  begin
    N := SocketWriteBytes(FD,@Output[1],Length(Output));
    if N > 0 then Delete(Output,1,N);
  end else
  begin
    if Phase = dfPayload then
    begin
      if Done = FSize then
      begin
        CloseIO;
        Part := ChangeFileExt(Path,'.file');
        if not RenameFile(Path,Part) then Fail('Cannot finish file')
        else begin Path := Part; Phase := dfDone; end;
        Exit;
      end;
      Count := SizeOf(Buf);
      if FSize-Done < Count then Count := FSize-Done;
    end else Count := Need-Length(Input);
    N := SocketReadBytes(FD,@Buf[0],Count);
    if N > 0 then
    begin
      Deadline := GetTickCount64 + Timeout;
      if Phase = dfPayload then
      begin
        Dest.WriteBuffer(Buf[0],N);
        Inc(Done,N);
        Exit;
      end;
      SetString(Part,PAnsiChar(@Buf[0]),N);
      Input := Input + Part;
      if Length(Input) < Need then Exit;
      case Phase of
        dfHello:
          begin
            if Input <> #5#0 then begin Fail('SOCKS5 method refused'); Exit; end;
            Output := #5#1#0#3#40 + PictureHash(SID+WirePeer+WireLocal) + #0#0;
            Phase := dfHeader;
            Need := 4;
          end;
        dfHeader:
          begin
            if Copy(Input,1,3) <> #5#0#0 then begin Fail('SOCKS5 request refused'); Exit; end;
            Phase := dfAddress;
            case Byte(Input[4]) of
              1: Need := 6;
              4: Need := 18;
              3: begin Phase := dfLength; Need := 1; end;
              else begin Fail('Invalid SOCKS5 address'); Exit; end;
            end;
          end;
        dfLength:
          begin
            if Input[1] = #0 then begin Fail('Empty SOCKS5 address'); Exit; end;
            Need := Byte(Input[1])+2;
            Phase := dfAddress;
          end;
        dfAddress:
          begin
            if not IQ('result',QueryID,'<query xmlns="'+BS+'" sid="'+XMLEscape(SID)+
              '"><streamhost-used jid="'+XMLEscape(HostJID)+'"/></query>') then
            begin Fail('Cannot confirm streamhost'); Exit; end;
            QueryID := '';
            Phase := dfPayload;
          end;
      end;
      Input := '';
    end;
  end;
  if N < 0 then
  begin
    Err := LastSocketError;
    if (Err = ESysEAGAIN) or (Err = ESysEINTR) or
      ((Err = ESysENOTCONN) and (Phase = dfHello)) then Exit;
    Fail('File connection failed');
  end else if N = 0 then Fail('File connection ended early');
end;

procedure TDirectReceiver.Tick;
var I: Integer; Previous: Int64;
begin
  if not (Phase in [dfOffer..dfPayload]) then Exit;
  if GetTickCount64 >= Deadline then
  begin
    if Phase = dfOffer then Cancel else Fail('File transfer timed out');
    Exit;
  end;
  try
    for I := 1 to 8 do
    begin
      if not (Phase in [dfHello..dfPayload]) then Break;
      Previous := Done;
      ReadStep;
      if Previous = Done then Break;
    end;
  except
    on E: Exception do Fail(E.Message);
  end;
end;

function TDirectReceiver.TakeResult(out FileName,FilePath,Error: string): Boolean;
begin
  Result := Phase in [dfDone,dfError];
  if not Result then Exit;
  FileName := FName;
  FilePath := Path;
  Error := FError;
  Path := '';
  FError := '';
  Phase := dfIdle;
end;

end.
