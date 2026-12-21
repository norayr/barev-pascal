unit BarevStream;

{$mode objfpc}{$H+}

interface

uses SysUtils, Sockets, BarevTLS, BarevImages, BarevDirect, BarevReply, BarevReactions;

type
  TStreamEvent = (seWait, seReady, seMessage, sePresence, seIQ, seClosed);
  TBarevPacket = record
    XML, Body, PingID: string;
    Kind, ID, Show, Status, ChatState, Photo, AvatarMime, Avatar: string;
    WireID, ReplyBody: string;
    Reply: TReplyReference;
    ReactionTarget, DiscoNode: string;
    Reactions: TReactions;
    ReactionRejected, DiscoRequest: Boolean;
    HasPhoto, HasVCard, Handled: Boolean;
    Pictures: TImageList;
  end;
  TBarevStream = class
  private type
    TPhase = (phOpen, phFeatures, phStartTLS, phProceed, phHandshake,
      phSecureOpen, phMechanisms, phExternal, phSuccess, phFinalOpen,
      phFinalFeatures, phAnnounce, phReady, phClosed);
  private
    FSocket: TSocket;
    FServer, FPinned: Boolean;
    FPhase: TPhase;
    FLocal, FPeer, FHeader, FInput, FOutput, FError: string;
    FSeed, FPin: TBarevKey;
    FTLS: TBarevTLS;
    FImages: TBarevImages;
    FDirect: TDirectReceiver;
    FDeadline: QWord;
    FScan, FStart, FDepth: Integer;
    FQuote: Char;
    function TakeFrame(out XML: string): Boolean;
    function Receive(const XML: string; out Packet: TBarevPacket): TStreamEvent;
    function Advance(out Packet: TBarevPacket): TStreamEvent;
    function GetAuthenticated: Boolean;
    function GetReady: Boolean;
    procedure Restart(Next: TPhase);
  public
    { The caller matches the socket endpoints against the contact list first. }
    constructor Create(Socket: TSocket; Server: Boolean; const Local, Peer: string);
    constructor CreatePinned(Socket: TSocket; Server: Boolean; const Local, Peer: string;
      const Seed, PeerPin: TBarevKey);
    destructor Destroy; override;
    function Poll(out Packet: TBarevPacket): TStreamEvent;
    function Queue(const Stanza: string): Boolean;
    function OutputEmpty: Boolean;
    property Ready: Boolean read GetReady;
    property Images: TBarevImages read FImages;
    procedure EnableDirect(Connect: TDirectDial);
    property Direct: TDirectReceiver read FDirect;
    property Authenticated: Boolean read GetAuthenticated;
    property LastError: string read FError;
  end;

implementation

uses BaseUnix, DOM, XMLRead, BarevAddress, BarevXML, BarevSocket;

const
  Streams = 'http://etherx.jabber.org/streams';
  ClientNS = 'jabber:client';
  TLSNS = 'urn:ietf:params:xml:ns:xmpp-tls';
  SASLNS = 'urn:ietf:params:xml:ns:xmpp-sasl';
  TLSFeatures = '<stream:features><starttls xmlns="' + TLSNS +
    '"><required/></starttls></stream:features>';
  ExternalFeatures = '<stream:features><mechanisms xmlns="' + SASLNS +
    '"><mechanism>EXTERNAL</mechanism></mechanisms></stream:features>';
  MaxPacket = 1024 * 1024;
  MaxOpening = 8192;

type
  EStreamProtocol = class(Exception);

procedure Expect(Valid: Boolean);
begin
  if not Valid then raise EStreamProtocol.Create('Unexpected Barev stream element');
end;

function Element(Node: TDOMNode; const NS, Name: DOMString): Boolean;
begin
  Result := Assigned(Node) and (Node.NodeType = ELEMENT_NODE) and
    (Node.LocalName = Name) and (Node.NamespaceURI = NS);
end;

function SingleChild(Node: TDOMNode): TDOMNode;
var
  Child: TDOMNode;
begin
  Result := nil;
  Child := Node.FirstChild;
  while Assigned(Child) do
  begin
    if Child.NodeType = ELEMENT_NODE then
    begin
      Expect(Result = nil);
      Result := Child;
    end else Expect((Child.NodeType = TEXT_NODE) and (Trim(Child.NodeValue) = ''));
    Child := Child.NextSibling;
  end;
  Expect(Result <> nil);
end;

procedure CheckElement(Node: TDOMNode; const NS, Name: DOMString;
  const Text: DOMString = ''; Container: Boolean = False);
var
  I: Integer;
  Attr: TDOMNode;
begin
  Expect(Element(Node, NS, Name));
  for I := 0 to Integer(Node.Attributes.Length) - 1 do
  begin
    Attr := Node.Attributes.Item[I];
    if Attr.NamespaceURI = 'http://www.w3.org/2000/xmlns/' then Continue;
    Expect((Name = 'auth') and (Attr.NodeName = 'mechanism') and (Attr.NodeValue = 'EXTERNAL'));
  end;
  if Name = 'auth' then Expect(TDOMElement(Node).GetAttribute('mechanism') = 'EXTERNAL');
  if Container then Exit;
  if Text = '' then Expect(Node.FirstChild = nil)
  else Expect(Assigned(Node.FirstChild) and (Node.FirstChild.NodeType = TEXT_NODE) and
    (Node.FirstChild.NextSibling = nil) and (Node.FirstChild.NodeValue = Text));
end;

constructor TBarevStream.Create(Socket: TSocket; Server: Boolean; const Local, Peer: string);
var
  Flags: Integer;
begin
  inherited Create;
  FLocal := BarevJID(Local);
  FPeer := BarevJID(Peer);
  Expect((FLocal <> '') and (FPeer <> '') and (FLocal <> FPeer));
  FSocket := Socket;
  Flags := fpFcntl(Socket, F_GETFL, 0);
  Expect((Flags >= 0) and (fpFcntl(Socket, F_SETFL, Flags or O_NONBLOCK) >= 0));
  FServer := Server;
  FImages := TBarevImages.Create(@Queue);
  FDeadline := GetTickCount64 + 30000;
  FScan := 1;
  Restart(phOpen);
end;

constructor TBarevStream.CreatePinned(Socket: TSocket; Server: Boolean; const Local, Peer: string;
  const Seed, PeerPin: TBarevKey);
begin
  Create(Socket, Server, Local, Peer);
  FPinned := True;
  FSeed := Seed;
  FPin := PeerPin;
end;

destructor TBarevStream.Destroy;
begin
  FDirect.Free;
  FImages.Free;
  FTLS.Free;
  ClearSeed(FSeed);
  inherited;
end;

procedure TBarevStream.EnableDirect(Connect: TDirectDial);
begin
  if Authenticated and (FDirect = nil) then
    FDirect := TDirectReceiver.Create(FLocal,FPeer,@Queue,Connect);
end;

procedure TBarevStream.Restart(Next: TPhase);
begin
  FPhase := Next;
  FHeader := '';
  if not FServer then FOutput := BuildStreamHeader(FLocal, FPeer);
end;

function TBarevStream.GetReady: Boolean;
begin
  Result := FPhase = phReady;
end;

function TBarevStream.GetAuthenticated: Boolean;
begin
  Result := Ready and Assigned(FTLS) and FTLS.Authenticated;
end;

function TBarevStream.OutputEmpty: Boolean;
begin
  Result := FOutput = '';
end;

function TBarevStream.Queue(const Stanza: string): Boolean;
begin
  Result := Ready and (Stanza <> '') and (Length(Stanza) <= MaxPacket - Length(FOutput));
  if Result then FOutput := FOutput + Stanza;
end;

{ Frame a restricted XMPP stream incrementally. The XML parser validates
  each complete element in the context of its actual stream header. }
function TBarevStream.TakeFrame(out XML: string): Boolean;
var
  C: Char;
  Done: Boolean;
begin
  Result := False;
  while FScan <= Length(FInput) do
  begin
    C := FInput[FScan];
    Done := False;
    if FQuote <> #0 then
    begin
      if C = FQuote then FQuote := #0;
    end else if FStart = 0 then
    begin
      if C = '<' then FStart := FScan
      else Expect((FDepth > 0) or (C in [' ', #10, #13, #9]));
    end else if C in ['"', ''''] then FQuote := C
    else if C = '>' then
    begin
      Expect(FScan > FStart + 1);
      case FInput[FStart + 1] of
        '!': Expect(False);
        '?': Expect((FHeader = '') and (FStart = 1) and (Copy(FInput, 1, 5) = '<?xml'));
        '/':
          begin
            Expect(FDepth > 0);
            Dec(FDepth);
            Done := FDepth = 0;
          end;
      else
        if FHeader = '' then
        begin
          Expect(FInput[FScan - 1] <> '/');
          Done := True;
        end else if FInput[FScan - 1] = '/' then Done := FDepth = 0
        else
        begin
          Inc(FDepth);
          Expect(FDepth <= 32);
        end;
      end;
      FStart := 0;
    end;
    if Done then
    begin
      XML := Copy(FInput, 1, FScan);
      Delete(FInput, 1, FScan);
      FScan := 1;
      Exit(True);
    end;
    Inc(FScan);
  end;
end;

procedure ReadMessageLinks(Item: TDOMElement; const Local, Peer: string;
  var Packet: TBarevPacket);
var
  Node, Range: TDOMElement;
  Child: TDOMNode;
  ID, Author: string;
begin
  Packet.ReplyBody := Packet.Body;
  if (Packet.Body = '') or Packet.Handled or
    not ((Packet.Kind = '') or (Packet.Kind = 'chat') or (Packet.Kind = 'normal')) then Exit;
  Node := ChildOf(Item, StanzaIDNS, 'origin-id');
  ID := Attr(Node, 'id');
  if not ValidMessageID(ID) then ID := Packet.ID;
  if ValidMessageID(ID) then Packet.WireID := ID;

  Node := ChildOf(Item, ReplyNS, 'reply');
  ID := Attr(Node, 'id');
  if not ValidMessageID(ID) then Exit;
  Author := Attr(Node, 'to');
  if Author <> '' then
  begin
    Author := BarevJID(Author);
    if (Author <> Local) and (Author <> Peer) then Exit;
  end;
  Packet.Reply.ID := ID;
  Packet.Reply.Author := Author;
  Child := Item.FirstChild;
  while Child <> nil do
  begin
    if Element(Child, FallbackNS, 'fallback') and
      (Attr(TDOMElement(Child), 'for') = ReplyNS) then
    begin
      Range := ChildOf(Child, FallbackNS, 'body');
      Packet.ReplyBody := WithoutReplyFallback(Packet.Body, Attr(Range, 'start'), Attr(Range, 'end'));
      Exit;
    end;
    Child := Child.NextSibling;
  end;
end;

procedure ReadReactions(Item: TDOMElement; var Packet: TBarevPacket);
var
  Child, Node, Part: TDOMNode;
  Target, Emoji: string;
  Count: Integer;
begin
  if Packet.Kind = 'error' then
  begin
    Node := ChildOf(Item, ClientNS, 'error');
    Packet.ReactionRejected :=
      ChildOf(Node, 'urn:ietf:params:xml:ns:xmpp-stanzas', 'not-acceptable') <> nil;
    Exit;
  end;
  if not ((Packet.Kind = '') or (Packet.Kind = 'chat') or (Packet.Kind = 'normal')) then Exit;
  Child := Item.FirstChild;
  Node := nil;
  while Child <> nil do
  begin
    { Barev exchanges live updates over its direct stream. }
    if Element(Child, 'urn:xmpp:delay', 'delay') then Exit;
    if Element(Child, ReactionsNS, 'reactions') then
    begin
      if Node <> nil then Exit;
      Node := Child;
    end;
    Child := Child.NextSibling;
  end;
  if Node = nil then Exit;
  Target := Attr(TDOMElement(Node), 'id');
  if not ValidMessageID(Target) then Exit;
  Child := Node.FirstChild;
  Count := 0;
  while Child <> nil do
  begin
    if Child.NodeType = ELEMENT_NODE then
    begin
      if not Element(Child, ReactionsNS, 'reaction') then Exit;
      Part := Child.FirstChild;
      while Part <> nil do
      begin
        if not (Part.NodeType in [TEXT_NODE, CDATA_SECTION_NODE]) then Exit;
        Part := Part.NextSibling;
      end;
      Inc(Count);
      if Count > MaxReactions then Exit;
      Emoji := UTF8Encode(Child.TextContent);
      if ValidReaction(Emoji) and (ReactionIndex(Packet.Reactions, Emoji) < 0) then
      begin
        SetLength(Packet.Reactions, Length(Packet.Reactions) + 1);
        Packet.Reactions[High(Packet.Reactions)] := Emoji;
      end;
    end else if Trim(Child.NodeValue) <> '' then Exit;
    Child := Child.NextSibling;
  end;
  if (Count = 0) or (Length(Packet.Reactions) > 0) then Packet.ReactionTarget := Target;
end;

function TBarevStream.Receive(const XML: string; out Packet: TBarevPacket): TStreamEvent;
var
  Parser: TDOMParser;
  Source: TXMLInputSource;
  Doc: TXMLDocument;
  Root, Item, Photo, Card: TDOMElement;
  Node: TDOMNode;
  Header: string;
begin
  Result := seWait;
  Parser := TDOMParser.Create;
  Doc := nil;
  Source := nil;
  try
    Parser.Options.Namespaces := True;
    Parser.Options.DisallowDoctype := True;
    Parser.Options.PreserveWhitespace := True;
    Parser.Options.ExpandEntities := True;
    Header := FHeader;
    Source := TXMLInputSource.Create(Header + XML + '</stream:stream>');
    Parser.Parse(Source, Doc);
    Root := Doc.DocumentElement;
    Expect(Element(Root, Streams, 'stream') and (Root.GetAttribute('xmlns') = ClientNS));
    if Header = '' then
    begin
      Expect(BarevJID(UTF8Encode(Root.GetAttribute('from'))) = FPeer);
      if Root.HasAttribute('to') then Expect(BarevJID(UTF8Encode(Root.GetAttribute('to'))) = FLocal);
      if Root.HasAttribute('version') then Expect(Root.GetAttribute('version') = '1.0');
      FHeader := XML;
      if FServer then FOutput := BuildStreamHeader(FLocal, FPeer);
      case FPhase of
        phOpen:
          if not FPinned then FPhase := phAnnounce
          else if FServer then
          begin
            FOutput := FOutput + TLSFeatures;
            FPhase := phStartTLS;
          end else FPhase := phFeatures;
        phSecureOpen:
          if FServer then
          begin
            FOutput := FOutput + ExternalFeatures;
            FPhase := phExternal;
          end else FPhase := phMechanisms;
        phFinalOpen:
          if FServer then
          begin
            FOutput := FOutput + '<stream:features/>';
            FPhase := phAnnounce;
          end else FPhase := phFinalFeatures;
      else
        Expect(False);
      end;
      Exit;
    end;
    Item := TDOMElement(SingleChild(Root));
    case FPhase of
      phFeatures:
        begin
          CheckElement(Item, Streams, 'features', '', True);
          Node := SingleChild(Item);
          CheckElement(Node, TLSNS, 'starttls', '', True);
          CheckElement(SingleChild(Node), TLSNS, 'required');
          FOutput := '<starttls xmlns="' + TLSNS + '"/>';
          FPhase := phProceed;
        end;
      phStartTLS:
        begin
          CheckElement(Item, TLSNS, 'starttls');
          FOutput := '<proceed xmlns="' + TLSNS + '"/>';
          FPhase := phHandshake;
        end;
      phProceed:
        begin
          CheckElement(Item, TLSNS, 'proceed');
          FPhase := phHandshake;
        end;
      phMechanisms:
        begin
          CheckElement(Item, Streams, 'features', '', True);
          Node := SingleChild(Item);
          CheckElement(Node, SASLNS, 'mechanisms', '', True);
          CheckElement(SingleChild(Node), SASLNS, 'mechanism', 'EXTERNAL');
          FOutput := '<auth xmlns="' + SASLNS + '" mechanism="EXTERNAL">=</auth>';
          FPhase := phSuccess;
        end;
      phExternal:
        begin
          CheckElement(Item, SASLNS, 'auth', '=');
          FOutput := '<success xmlns="' + SASLNS + '"/>';
          Restart(phFinalOpen);
        end;
      phSuccess:
        begin
          CheckElement(Item, SASLNS, 'success');
          Restart(phFinalOpen);
        end;
      phFinalFeatures:
        begin
          CheckElement(Item, Streams, 'features');
          FPhase := phAnnounce;
        end;
      phReady:
        begin
          if Item.HasAttribute('from') then Expect(BarevJID(UTF8Encode(Item.GetAttribute('from'))) = FPeer);
          if Item.HasAttribute('to') then Expect(BarevJID(UTF8Encode(Item.GetAttribute('to'))) = FLocal);
          Packet.XML := XML;
          Packet.Kind := Attr(Item,'type');
          Packet.ID := Attr(Item,'id');
          if Element(Item, ClientNS, 'message') then Result := seMessage
          else if Element(Item, ClientNS, 'presence') then Result := sePresence
          else if Element(Item, ClientNS, 'iq') then Result := seIQ
          else Expect(False);
          case Result of
            sePresence:
              begin
                Packet.Show := TextOf(ChildOf(Item,ClientNS,'show'));
                Packet.Status := TextOf(ChildOf(Item,ClientNS,'status'));
                Photo := ChildOf(ChildOf(Item,'vcard-temp:x:update','x'),'vcard-temp:x:update','photo');
                Packet.HasPhoto := Assigned(Photo);
                if Assigned(Photo) then Packet.Photo := LowerCase(Trim(UTF8Encode(Photo.TextContent)));
              end;
            seIQ:
              begin
                Photo := ChildOf(Item, DiscoInfoNS, 'query');
                Packet.DiscoRequest := (Packet.Kind = 'get') and (Photo <> nil);
                if Packet.DiscoRequest then Packet.DiscoNode := Attr(Photo, 'node');
                Card := ChildOf(Item,'vcard-temp','vCard');
                Packet.HasVCard := Card <> nil;
                Photo := ChildOf(Card,'vcard-temp','PHOTO');
                Packet.Avatar := TextOf(ChildOf(Photo,'vcard-temp','BINVAL'));
                Packet.AvatarMime := TextOf(ChildOf(Photo,'vcard-temp','TYPE'));
                if FDirect <> nil then Packet.Handled := FDirect.Handle(Item);
                if Authenticated and not Packet.Handled then
                  Packet.Handled := FImages.HandleIQ(Item, Packet.Pictures);
              end;
            seMessage:
              if Authenticated and ((Packet.Kind = '') or (Packet.Kind = 'chat') or (Packet.Kind = 'normal')) then
                Packet.Handled := FImages.HandleMessage(Item,Packet.Pictures);
          end;
          Node := Item.FirstChild;
          while Assigned(Node) do
          begin
            if (Result = seMessage) and Element(Node, ClientNS, 'body') then
              Packet.Body := UTF8Encode(Node.TextContent);
            if (Result = seMessage) and (Node.NodeType = ELEMENT_NODE) and
              (Node.NamespaceURI = 'http://jabber.org/protocol/chatstates') then
            begin
              Expect(Packet.ChatState = '');
              Packet.ChatState := UTF8Encode(Node.LocalName);
            end;
            if (Result = seIQ) and (Item.GetAttribute('type') = 'get') and
              (Element(Node, 'urn:xmpp:ping', 'ping') or Element(Node, 'urn:yggb:ping', 'ping')) then
              Packet.PingID := UTF8Encode(Item.GetAttribute('id'));
            Node := Node.NextSibling;
          end;
          if Packet.Handled and (Packet.Body = '[Image]') then Packet.Body := '';
           if Result = seMessage then
           begin
             ReadMessageLinks(Item, FLocal, FPeer, Packet);
             if Authenticated then ReadReactions(Item, Packet);
           end;
        end;
    else
      Expect(False);
    end;
  finally
    Doc.Free;
    Source.Free;
    Parser.Free;
  end;
end;

function TBarevStream.Advance(out Packet: TBarevPacket): TStreamEvent;
var
  Buffer: array[0..8191] of Char;
  Count, N, I, Error: Integer;
  XML, Chunk: string;
begin
  Result := seWait;
  if not Ready and (GetTickCount64 >= FDeadline) then
    raise EStreamProtocol.Create('Barev stream negotiation timed out');
  for I := 1 to 1024 do
  begin
    if FOutput <> '' then
    begin
      if Assigned(FTLS) then
        N := FTLS.Write(FOutput[1], Length(FOutput))
      else
      begin
        N := SocketWriteBytes(FSocket, @FOutput[1], Length(FOutput));
        if N < 0 then
        begin
          Error := LastSocketError;
          if (Error = ESysEAGAIN) or (Error = ESysEWOULDBLOCK) or (Error = ESysEINTR) then
            N := TLSWouldBlock;
        end;
      end;
      if N > 0 then
      begin
        Delete(FOutput, 1, N);
        Continue;
      end;
      if N <> TLSWouldBlock then raise EStreamProtocol.Create('Barev write failed');
      { After negotiation both peers may have a full send buffer simultaneously. }
      if not Ready then Exit;
    end;
    if FPhase = phHandshake then
    begin
      if not Assigned(FTLS) then
      begin
        Expect(FInput = '');
        FTLS := TBarevTLS.Create(FSocket, FServer, FSeed, FPin);
        ClearSeed(FSeed);
      end;
      case FTLS.Handshake of
        0: Exit;
        1: Restart(phSecureOpen);
      else
        raise EStreamProtocol.Create(FTLS.LastError);
      end;
      Continue;
    end;
    if FPhase = phAnnounce then
    begin
      FPhase := phReady;
      Exit(seReady);
    end;
    if TakeFrame(XML) then
    begin
      if not Ready then Expect(Length(XML) <= MaxOpening);
      Result := Receive(XML, Packet);
      if Result <> seWait then Exit;
      Continue;
    end;
    { Never consume the first TLS record as part of a plaintext XML read. }
    Count := SizeOf(Buffer);
    if not Ready then
    begin
      Expect(Length(FInput) < MaxOpening);
      if not Assigned(FTLS) then Count := 1;
    end;
    if Assigned(FTLS) then
    begin
      N := FTLS.Read(Buffer, Count);
      if N = TLSWouldBlock then Exit;
    end else
    begin
      N := SocketReadBytes(FSocket, @Buffer[0], Count);
      if N < 0 then
      begin
        Error := LastSocketError;
        if (Error = ESysEAGAIN) or (Error = ESysEWOULDBLOCK) or (Error = ESysEINTR) then Exit;
      end;
    end;
    if N <= 0 then raise EStreamProtocol.Create('Barev stream closed');
    Expect(Length(FInput) + N <= MaxPacket);
    SetString(Chunk, PChar(@Buffer[0]), N);
    FInput := FInput + Chunk;
  end;
end;

function TBarevStream.Poll(out Packet: TBarevPacket): TStreamEvent;
begin
  Packet := Default(TBarevPacket);
  if FPhase = phClosed then Exit(seClosed);
  try
    if Ready then FImages.Tick;
    if FDirect <> nil then FDirect.Tick;
    Result := Advance(Packet);
  except
    on E: Exception do
    begin
      FError := E.Message;
      FPhase := phClosed;
      ClearSeed(FSeed);
      Exit(seClosed);
    end;
  end;
end;

end.
