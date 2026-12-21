program SessionTest;

{$mode objfpc}{$H+}

uses CThreads, UnicodeDUCET, FPWideString, SysUtils, BarevTLS, BarevAddress,
  BarevTypes, BarevStore, BarevSession, BarevPictures, BarevReactions, Base64;

const
  Greeting = 'Բարեւ, Անի & Արամ!';
  Answer = 'Բարեւ & <hello>!'#10'How are you?';
  FollowUp = 'Very well!';

var
  A, B: TBarevStore;
  Alice, Bob: TBarevSession;
  Host, DirA, DirB: string;
  Deadline: QWord;
  Got, Sent: Boolean;
  History: THistory;
  Photo, SavedAvatar, Original, Author, FirstWireID, ReplyWireID: string;
  FirstID, ReplyID, AliceFirstID: Int64;
  NetworkEnabled: LongInt = 1;

function NetworkAllowed: Boolean;
begin
  Result := InterlockedCompareExchange(NetworkEnabled, 0, 0) <> 0;
end;

procedure WithinDeadline;
begin
  if GetTickCount64 > Deadline then raise Exception.Create('Session timeout');
end;

function ReadReactions(Store: TBarevStore; const Peer, Target, SetText: string): Boolean;
var Msg: TChatMessage;
begin
  for Msg in Store.History(Peer) do
    if Msg.WireID = Target then Exit(EncodeReactions(Msg.Theirs) = SetText);
  Result := False;
end;

procedure WaitForReactions(Session: TBarevSession; Store: TBarevStore; const Peer, SetText: string);
var Received: Boolean;
begin
  repeat
    Sleep(40);
    WithinDeadline;
    Session.Acquire;
    try
      if Session.Error <> '' then raise Exception.Create(Session.Error);
      Received := ReadReactions(Store, Peer, FirstWireID, SetText);
    finally
      Session.Release;
    end;
  until Received;
end;

function MessageID(Store: TBarevStore; const Peer, Wire: string): Int64;
var Msg: TChatMessage;
begin
  for Msg in Store.History(Peer) do
    if Msg.WireID = Wire then Exit(Msg.ID);
  raise Exception.Create('Reaction target not found');
end;

function NewDirectory: string;
begin
  Result := GetTempFileName;
  DeleteFile(Result);
end;

begin
  SetMultiByteConversionCodePage(CP_UTF8);
  Host := BarevHost(ParamStr(1));
  if Host = '' then raise Exception.Create('Pass a local Yggdrasil IPv6 address');
  DirA := NewDirectory;
  try
    A := TBarevStore.Create(DirA);
    DirB := NewDirectory;
    B := TBarevStore.Create(DirB);
    A.Setup('Անի@' + Host, 49171);
    B.Setup('Aram@' + Host, 49172);
    A.Approve(B.JID, KeyHex(B.Key), '', B.Port);
    B.Approve(A.JID, KeyHex(A.Key), '', A.Port);
    A.Enqueue(B.JID, Greeting);
    FirstWireID := A.History(B.JID)[0].WireID;
    FreeAndNil(A);
    A := TBarevStore.Create(DirA);
    Alice := TBarevSession.Create(A, nil, @NetworkAllowed);
    Bob := TBarevSession.Create(B);
    Deadline := GetTickCount64 + 15000;
    repeat
      Sleep(50);
      Alice.Acquire;
      try
        if Alice.Error <> '' then raise Exception.Create(Alice.Error);
        Sent := not A.History(B.JID)[0].Pending;
      finally
        Alice.Release;
      end;
      Bob.Acquire;
      try
        if Bob.Error <> '' then raise Exception.Create(Bob.Error);
        History := B.History(A.JID);
        Got := (Length(History) = 1) and (History[0].Body = Greeting)
          and (Bob.Status(A.JID) = 'Online');
      finally
        Bob.Release;
      end;
      if GetTickCount64 > Deadline then raise Exception.Create('Session timeout');
    until Got and Sent;
    Bob.Acquire;
    try
      if (FirstWireID = '') or (History[0].WireID <> FirstWireID) then
        raise Exception.Create('Message ID did not survive reopen and delivery');
      FirstID := History[0].ID;
      Bob.Send(A.JID, Answer, FirstID);
    finally Bob.Release; end;
    repeat
      Sleep(40);
      WithinDeadline;
      Alice.Acquire;
      try
        History := A.History(B.JID);
        Got := (Length(History) = 2) and (History[0].Body = Answer) and not History[0].Outgoing;
      finally Alice.Release; end;
    until Got;
    Alice.Acquire;
    try
      ReplyID := History[0].ID;
      ReplyWireID := History[0].WireID;
      if (ReplyWireID = '') or (History[0].Reply.ID <> FirstWireID) or
        not A.ReplySource(B.JID, History[0].Reply, Original, Author) or
        (Original <> Greeting) or (Author <> A.JID) then
        raise Exception.Create('Missing original message for reply');
      Alice.Send(B.JID, FollowUp, ReplyID);
    finally Alice.Release; end;
    repeat
      Sleep(40);
      WithinDeadline;
      Bob.Acquire;
      try
        History := B.History(A.JID);
        Got := (Length(History) = 3) and (History[0].Body = FollowUp);
        if Got and ((History[0].Reply.ID <> ReplyWireID) or
          not B.ReplySource(A.JID, History[0].Reply, Original, Author) or
          (Original <> Answer) or (Author <> B.JID)) then
          raise Exception.Create('A reply should only link to its immediate parent');
      finally Bob.Release; end;
    until Got;
    Deadline := GetTickCount64 + 15000;
    Bob.Acquire;
    try
      Bob.ToggleReaction(A.JID, FirstID, '👍');
      Bob.ToggleReaction(A.JID, FirstID, '❤️');
    finally
      Bob.Release;
    end;
    WaitForReactions(Alice, A, B.JID, '👍'#10'❤️');
    Alice.Acquire;
    try
      AliceFirstID := MessageID(A, B.JID, FirstWireID);
      Alice.ToggleReaction(B.JID, AliceFirstID, '👍');
    finally
      Alice.Release;
    end;
    WaitForReactions(Bob, B, A.JID, '👍');
    Bob.Acquire;
    try Bob.ToggleReaction(A.JID, FirstID, '👍'); finally Bob.Release; end;
    WaitForReactions(Alice, A, B.JID, '❤️');
    Bob.Acquire;
    try Bob.ToggleReaction(A.JID, FirstID, '❤'); finally Bob.Release; end;
    WaitForReactions(Alice, A, B.JID, '');
    Alice.Acquire;
    try Alice.Typing(B.JID,True); finally Alice.Release; end;
    repeat
      Sleep(40);
      WithinDeadline;
      Bob.Acquire;
      try Got := Bob.Status(A.JID) = 'Typing…'; finally Bob.Release; end;
    until Got;
    Photo := DecodeStringBase64('iVBORw0KGgoAAAANSUhEUgAAAAIAAAABCAIAAAB7QOjdAAAAD0lEQVR4nGNITEpOSU0DAAgfAlYJqTdaAAAAAElFTkSuQmCC');
    Alice.Acquire;
    try
      Alice.Typing(B.JID,False);
      Alice.SetAvatar(Photo);
      Alice.SendImage(B.JID,Photo);
      SavedAvatar := A.Avatar(A.JID);
    finally Alice.Release; end;
    repeat
      Sleep(40);
      WithinDeadline;
      Bob.Acquire;
      try
        History := B.History(A.JID);
        Got := (Bob.Status(A.JID) = 'Online') and (B.Avatar(A.JID) = SavedAvatar) and
          (Length(History) = 4) and (PictureType(History[0].Thumbnail) = 'image/jpeg') and
          (B.ImageBytes(History[0].ID) = Photo);
      finally Bob.Release; end;
    until Got;
    Alice.Acquire;
    try Alice.SetStatus(bsAway); finally Alice.Release; end;
    repeat
      Sleep(40);
      WithinDeadline;
      Bob.Acquire;
      try Got := Bob.Status(A.JID) = 'Away'; finally Bob.Release; end;
    until Got;
    Alice.Acquire;
    try Alice.SetStatus(bsDoNotDisturb); finally Alice.Release; end;
    repeat
      Sleep(40);
      WithinDeadline;
      Bob.Acquire;
      try Got := Bob.Status(A.JID) = 'Busy'; finally Bob.Release; end;
    until Got;
    Alice.Acquire;
    try Alice.SetStatus(bsAvailable); finally Alice.Release; end;
    repeat
      Sleep(40);
      WithinDeadline;
      Bob.Acquire;
      try Got := Bob.Status(A.JID) = 'Online'; finally Bob.Release; end;
    until Got;
    InterlockedExchange(NetworkEnabled, 0);
    Deadline := GetTickCount64 + 15000;
    repeat
      Sleep(40);
      WithinDeadline;
      Alice.Acquire;
      try Got := Alice.Status(B.JID) = 'Offline'; finally Alice.Release; end;
      Bob.Acquire;
      try Got := Got and (Bob.Status(A.JID) = 'Offline'); finally Bob.Release; end;
    until Got;
    Alice.Acquire;
    try Alice.ToggleReaction(B.JID, AliceFirstID, '🎉'); finally Alice.Release; end;
    InterlockedExchange(NetworkEnabled, 1);
    repeat
      Sleep(40);
      WithinDeadline;
      Bob.Acquire;
      try Got := Bob.Status(A.JID) = 'Online'; finally Bob.Release; end;
    until Got;
    WaitForReactions(Bob, B, A.JID, '👍'#10'🎉');
    FreeAndNil(Bob);
    FreeAndNil(B);
    B := TBarevStore.Create(DirB);
    if (B.Avatar(A.JID) <> SavedAvatar) or (B.ImageBytes(History[0].ID) <> Photo) then
      raise Exception.Create('Lost media on reopening profile');
    WriteLn('Pinned chat, replies, reactions, typing, presence, avatar, image and network restart: OK');
  finally
    Alice.Free;
    Bob.Free;
    A.Free;
    B.Free;
    DeleteFile(DirA + '/barev.sqlite');
    DeleteFile(DirB + '/barev.sqlite');
    RemoveDir(DirA);
    RemoveDir(DirB);
  end;
end.
