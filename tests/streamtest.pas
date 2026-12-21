program StreamTest;

{$mode objfpc}{$H+}

uses
  cthreads, SysUtils, Sockets, BarevTLS, BarevStream, BarevXML, BarevImages, BarevDirect,
  BarevNet, BarevReply, BarevReactions;

const
  Alice = 'alice@200::1';
  Bob = 'bob@200::2';
  Greeting = 'Բարեւ <hello> & bye';

procedure Check(OK: Boolean; const Detail: string);
begin
  if not OK then raise Exception.Create(Detail);
end;

procedure PairTest(Pinned, WrongPin: Boolean);
var
  Pair: array[0..1] of LongInt;
  Seed, Peer, Pin: TBarevKey;
  A, B: TBarevStream;
  Packet: TBarevPacket;
  Event: TStreamEvent;
  Deadline: QWord;
  SeenPresence, SeenPing: Boolean;
begin
  Check(fpSocketPair(AF_UNIX, SOCK_STREAM, 0, @Pair[0]) = 0, 'socket pair');
  A := nil;
  B := nil;
  try
    GenerateSeed(Seed);
    GenerateSeed(Peer);
    Pin := PublicKey(Peer);
    if WrongPin then Pin[0] := Pin[0] xor 1;
    if Pinned then
    begin
      A := TBarevStream.CreatePinned(Pair[0], False, Alice, Bob, Seed, Pin);
      B := TBarevStream.CreatePinned(Pair[1], True, Bob, Alice, Peer, PublicKey(Seed));
    end else
    begin
      A := TBarevStream.Create(Pair[0], False, Alice, Bob);
      B := TBarevStream.Create(Pair[1], True, Bob, Alice);
    end;
    Check(not A.Queue('<message/>'), 'accepted early data');
    Deadline := GetTickCount64 + 5000;
    SeenPresence := False;
    SeenPing := False;
    repeat
      Check(GetTickCount64 < Deadline, 'stream timeout');
      Event := A.Poll(Packet);
      if WrongPin and (Event = seClosed) then
      begin
        Check(not A.Authenticated and not A.Queue('<message/>'), 'wrong pin allowed data');
        Exit;
      end;
      Check(Event <> seClosed, 'client: ' + A.LastError);
      if Event = seReady then
      begin
        Check(A.Authenticated = Pinned, 'client authentication');
        Check(A.Queue(BuildPresence(Bob)) and A.Queue(BuildPing(Alice, Bob, 'ping-1')) and
          A.Queue(BuildMessage(Alice, Bob, Greeting)), 'send');
      end;
      Event := B.Poll(Packet);
      Check(Event <> seClosed, 'server: ' + B.LastError);
      if Event = sePresence then SeenPresence := True;
      if Event = seIQ then SeenPing := Packet.PingID = 'ping-1';
    until Event = seMessage;
    Check(not WrongPin and SeenPresence and SeenPing and (B.Authenticated = Pinned), 'server authentication');
    Check(Packet.Body = Greeting, 'incorrect UTF-8 message: ' + Packet.Body);
  finally
    A.Free;
    B.Free;
    ClearSeed(Seed);
    ClearSeed(Peer);
    CloseSocket(Pair[0]);
    CloseSocket(Pair[1]);
  end;
end;

procedure Reject(const Wire: string);
var
  Pair: array[0..1] of LongInt;
  Seed: TBarevKey;
  Stream: TBarevStream;
  Packet: TBarevPacket;
begin
  Check(fpSocketPair(AF_UNIX, SOCK_STREAM, 0, @Pair[0]) = 0, 'socket pair');
  GenerateSeed(Seed);
  Stream := TBarevStream.CreatePinned(Pair[0], True, Alice, Bob, Seed, PublicKey(Seed));
  try
    Check(fpSend(Pair[1], @Wire[1], Length(Wire), 0) = Length(Wire), 'fixture send');
    Check(Stream.Poll(Packet) = seClosed, 'accepted invalid input: ' + Wire);
    Check(not Stream.Queue('<presence/>'), 'accepted output after failure');
  finally
    Stream.Free;
    ClearSeed(Seed);
    CloseSocket(Pair[0]);
    CloseSocket(Pair[1]);
  end;
end;

procedure InvalidMedia;
const
  CID = 'sha1+0000000000000000000000000000000000000000@bob.xmpp.org';
  Encoded = 'iVBORw0KGgoAAAANSUhEUgAAAAIAAAABCAIAAAB7QOjdAAAAD0lEQVR4nGNITEpOSU0DAAgfAlYJqTdaAAAAAElFTkSuQmCC';
  IBB = 'http://jabber.org/protocol/ibb';
  SI = 'http://jabber.org/protocol/si';
  FT = 'http://jabber.org/protocol/si/profile/file-transfer';
var
  Pair: array[0..1] of LongInt;
  A,B: TBarevStream;
  Seed, Peer: TBarevKey;
  P: TBarevPacket;
  EndAt: QWord;
  Ref: TReplyReference;

  procedure WaitPacket(S: TBarevStream; E: TStreamEvent);
  var Event: TStreamEvent;
  begin
    repeat
      Event := S.Poll(P);
      Check((Event <> seClosed) and (GetTickCount64 < EndAt),'media response: '+S.LastError);
    until Event = E;
  end;

  procedure Deliver(const XML: string; E: TStreamEvent);
  begin
    Check(A.Queue(XML),'send test packet');
    A.Poll(P);
    WaitPacket(B,E);
    Check(Length(P.Pictures) = 0,'unexpected image');
  end;

  procedure Reply(const Kind: string);
  begin
    B.Poll(P);
    WaitPacket(A,seIQ);
    Check(P.Kind = Kind,'unexpected IQ response: '+P.Kind);
  end;

begin
  GenerateSeed(Seed);
  GenerateSeed(Peer);
  Check(fpSocketPair(AF_UNIX,SOCK_STREAM,0,@Pair[0]) = 0,'media socket pair');
  A := TBarevStream.CreatePinned(Pair[0],False,Alice,Bob,Seed,PublicKey(Peer));
  B := TBarevStream.CreatePinned(Pair[1],True,Bob,Alice,Peer,PublicKey(Seed));
  try
    EndAt := GetTickCount64 + 5000;
    repeat
      Check(GetTickCount64 < EndAt,'media handshake');
      A.Poll(P);
      B.Poll(P);
    until A.Authenticated and B.Authenticated;
    Deliver('<message to="'+Bob+'" from="'+Alice+'" type="chat">'+
      '<composing xmlns="http://jabber.org/protocol/chatstates"/></message>',seMessage);
    Check((P.ChatState = 'composing') and (P.Body = '') and not P.Handled,
      'composing chat state');
    Deliver('<message to="'+Bob+'" from="'+Alice+'" type="chat">'+
      '<active xmlns="http://jabber.org/protocol/chatstates"/></message>',seMessage);
    Check((P.ChatState = 'active') and (P.Body = '') and not P.Handled,
      'active chat state');
    B.Images.SupportsReplies := True;
    Deliver('<iq type="get" id="disco1"><query xmlns="http://jabber.org/protocol/disco#info"/></iq>',seIQ);
    Reply('result');
    Check((Pos(ReplyNS,P.XML) > 0) and (Pos(FallbackNS,P.XML) > 0),'reply discovery');
    Ref.ID := 'previous<&"id';
    Ref.Author := Bob;
    Ref.Preview := 'Բարեւ 😀 &'#10'line';
    Deliver(BuildChatMessage(Alice,Bob,Greeting,'text-1',Ref),seMessage);
    Check((P.WireID = 'text-1') and (P.Reply.ID = Ref.ID) and (P.Reply.Author = Bob) and
      (P.ReplyBody = Greeting) and (P.Body = ReplyFallback(Ref.Preview) + Greeting),
      'structured reply and legacy body');
    Deliver('<message id="stanza"><body>plain</body><origin-id xmlns="'+StanzaIDNS+
      '" id="origin"/><reply xmlns="'+ReplyNS+'" to="other@200::3" id="one"/>'+
      '<fallback xmlns="'+FallbackNS+'" for="'+ReplyNS+'"><body start="0" end="2"/></fallback></message>',seMessage);
    Check((P.WireID = 'origin') and (P.Reply.ID = '') and (P.ReplyBody = 'plain'),
      'origin ID precedence and another conversation ignored');
    Deliver('<message><body>plain</body><reply xmlns="'+ReplyNS+'" id="one"/>'+
      '<fallback xmlns="'+FallbackNS+'" for="another-feature"><body start="0" end="2"/></fallback></message>',seMessage);
    Check((P.Reply.ID = 'one') and (P.Reply.Author = '') and (P.ReplyBody = 'plain'),
      'reply without author and unrelated fallback ignored');
    Deliver(BuildReactions(Alice,Bob,'reaction-1','origin', DecodeReactions('👍'#10'❤️')),seMessage);
    Check((P.Body = '') and (P.ReactionTarget = 'origin') and
      (EncodeReactions(P.Reactions) = '👍'#10'❤️'), 'bodyless reaction set');
    Deliver('<message><reactions xmlns="'+ReactionsNS+'" id="origin"><reaction>❤</reaction>'+
      '<reaction>❤️</reaction><reaction>no</reaction></reactions></message>',seMessage);
    Check((P.ReactionTarget = 'origin') and (EncodeReactions(P.Reactions) = '❤'),
      'ignoring duplicate presentations and non-emoji text');
    Deliver(BuildReactions(Alice,Bob,'reaction-2','origin',nil),seMessage);
    Check((P.ReactionTarget = 'origin') and (Length(P.Reactions) = 0), 'clearing reactions');
    Deliver('<message><reactions xmlns="'+ReactionsNS+'" id="origin"/>'+
      '<reactions xmlns="'+ReactionsNS+'" id="other"/></message>',seMessage);
    Check(P.ReactionTarget = '', 'multiple reaction wrappers ignored');
    Deliver('<message type="error" id="reaction-2"><error type="modify">'+
      '<not-acceptable xmlns="urn:ietf:params:xml:ns:xmpp-stanzas"/></error></message>',seMessage);
    Check(P.ReactionRejected and (P.ID = 'reaction-2'), 'reaction rejection');
    Deliver('<iq type="get" id="disco-1"><query xmlns="'+DiscoInfoNS+'"/></iq>',seIQ);
    Check(P.DiscoRequest and (P.DiscoNode = '') and
      (Pos('<feature var="'+ReactionsNS+'"/>', BuildReactionDisco(Bob,Alice,P.ID,P.DiscoNode)) <> 0),
      'reaction service discovery');
    Deliver('<message><html xmlns="http://jabber.org/protocol/xhtml-im"><body xmlns="http://www.w3.org/1999/xhtml">'+
      '<img src="cid:'+CID+'"/></body></html></message>',seMessage);
    { The first request on a new stream is bi1. Place the forged result ahead
      of the real peer's item-not-found reply. }
    Deliver('<iq type="result" id="bi1"><data xmlns="urn:xmpp:bob" cid="'+CID+
      '" type="image/png">'+Encoded+'</data></iq>',seIQ);
    Check(P.Handled,'unmatched BoB result');
    A.Poll(P);
    A.Poll(P);
    WaitPacket(B,seIQ);
    Check(P.Kind = 'error','missing item-not-found');
    Deliver('<iq type="set" id="offer"><si xmlns="'+SI+'" profile="'+FT+'" mime-type="image/png" id="s">'+
      '<file xmlns="'+FT+'" name="photo.png" size="280000"/><feature xmlns="http://jabber.org/protocol/feature-neg">'+
      '<x xmlns="jabber:x:data" type="form"><field var="stream-method"><option><value>'+IBB+
      '</value></option></field></x></feature></si></iq>',seIQ);
    Check(B.Images.OfferedSize = 280000,'missing consent');
    B.Images.Accept(True);
    Reply('result');
    Deliver('<iq type="set" id="open"><open xmlns="'+IBB+'" block-size="4096" stanza="iq" sid="s"/></iq>',seIQ);
    Reply('result');
    Deliver('<iq type="set" id="chunk"><data xmlns="'+IBB+'" sid="s" seq="5">'+Encoded+'</data></iq>',seIQ);
    Reply('error');
    Deliver('<iq type="set" id="close"><close xmlns="'+IBB+'" sid="s"/></iq>',seIQ);
    Reply('error');
    Deliver('<presence><show>dnd</show><x xmlns="vcard-temp:x:update"><photo/></x></presence>',sePresence);
    Check((P.Show = 'dnd') and P.HasPhoto and (P.Photo = ''),'presence and avatar removal');
  finally
    A.Free;
    B.Free;
    CloseSocket(Pair[0]);
    CloseSocket(Pair[1]);
    ClearSeed(Seed);
    ClearSeed(Peer);
  end;
end;

type
  TLoopbackDial = class
    function Connect(const Host: string; Port: Word): TSocket;
  end;

function TLoopbackDial.Connect(const Host: string; Port: Word): TSocket;
var Net: TBarevSocketManager;
begin
  Check((Host = '200::1') and (Port >= 50000) and (Port <= 50049),'unexpected streamhost');
  Net := TBarevSocketManager.Create(0);
  try Result := Net.ConnectTo('::1',Port); finally Net.Free; end;
end;

procedure PluginTest;
var
  Count: Integer;
  Seed, Pin: TBarevKey;
  Stream: TBarevStream;
  Packet: TBarevPacket;
  Deadline: QWord;
  Dial: TLoopbackDial;
  Name, Path, Problem: string;
  Ref: TReplyReference;
begin
  Count := 0;
  Dial := TLoopbackDial.Create;
  Check(ParseKey(ParamStr(1), Seed) and ParseKey(ParamStr(2), Pin), 'test keys');
  Stream := TBarevStream.CreatePinned(StrToInt(ParamStr(3)), ParamStr(4) = 'server',
    Bob, Alice, Seed, Pin);
  try
    Deadline := GetTickCount64 + 15000;
    repeat
      Check(GetTickCount64 < Deadline, 'plugin deadline');
      case Stream.Poll(Packet) of
        seClosed: raise Exception.Create(Stream.LastError);
        seReady:
          begin
            Check(Stream.Authenticated, 'missing pinned authentication');
            if ParamCount = 5 then Stream.EnableDirect(@Dial.Connect);
            Check(Stream.Queue(BuildPresence(Alice)), 'presence');
            Check(Stream.Queue(BuildChatMessage(Bob, Alice, 'hello from Pascal',
              'hello-id', Default(TReplyReference))), 'message');
            if ParamCount = 4 then
            begin
              Ref.ID := 'hello-id';
              Ref.Author := Bob;
              Ref.Preview := 'hello from Pascal';
              Check(Stream.Queue(BuildChatMessage(Bob,Alice,'reply from Pascal','reply-id',Ref)),
                'reply for a client without reply support');
            end;
          end;
        seMessage:
          begin
            if Packet.Body <> '' then
            begin
              Check(Packet.Body = 'hello from plugin', 'wrong plugin message: ' + Packet.Body);
              Check((Count = 2) and (Stream.Images.State = imSent), 'incomplete image exchange');
              Exit;
            end;
          end;
        seWait: Sleep(1);
      end;
      if Length(Packet.Pictures) > 0 then
      begin
        Inc(Count);
        Check((Length(Packet.Pictures[0]) > 65536) = (Count = 2), 'image size');
        Check(Stream.Images.Send(Packet.Pictures[0]), 'send image');
      end;
      if Stream.Direct <> nil then
      begin
        if Stream.Direct.State = dfOffer then
        begin
          Check((Stream.Direct.Size = 131077) and (Stream.Direct.Name = 'outgoing.bin'),'wrong file offer');
          Stream.Direct.Accept(ParamStr(5));
        end;
        if Stream.Direct.TakeResult(Name,Path,Problem) then
        begin
          Check(Problem = '', 'direct receive: '+Problem);
          Check(RenameFile(Path,ParamStr(5)+'/received.bin'),'save result');
          Check(Stream.Queue(BuildMessage(Bob,Alice,'direct file received')),'file confirmation');
        end;
      end;
    until False;
  finally
    Stream.Free;
    Dial.Free;
    ClearSeed(Seed);
  end;
end;

begin
  if ParamCount >= 4 then PluginTest
  else
  begin
    PairTest(False, False);
    PairTest(True, False);
    PairTest(True, True);
    InvalidMedia;
    Reject(BuildStreamHeader('Bob@200::2', Alice));
    Reject(BuildStreamHeader(Bob, 'other@200::1'));
    Reject(BuildStreamHeader(Bob, Alice) + '<message><body>early</body></message>');
    Reject(BuildStreamHeader(Bob, Alice) + '<starttls xmlns="wrong"/>');
    Reject('<!DOCTYPE stream:stream>' + BuildStreamHeader(Bob, Alice));
  end;
  WriteLn('Barev stream checks passed');
end.
