unit BarevSession;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, Barev, BarevTypes, BarevStore, BarevDirect, BarevStream, BarevReactions;

type
  TBarevAllowNetwork = function: Boolean;
  TBarevSession = class(TThread)
  private
    FStore: TBarevStore;
    Client: TBarevClient;
    Lock: TRTLCriticalSection;
    FRevision: QWord;
    FError: string;
    FMyStatus: TBuddyStatus;
    FMyStatusMessage: string;
    Flights: array of record
      ID: Int64;
      CheckQueue: Boolean;
      CheckReactions: Boolean;
      Reaction: TPendingReaction;
      Image: Boolean;
      Offer: Integer;
      Progress: Integer;
      DirectState: TDirectPhase;
    end;
    FOnIncoming: TNotifyEvent;
    FAllowNetwork: TBarevAllowNetwork;
    procedure Received(Buddy: TBarevBuddy; const Body: string);
    procedure ReceivedChat(Buddy: TBarevBuddy; const Packet: TBarevPacket);
    procedure ReceivedReaction(Buddy: TBarevBuddy; const Packet: TBarevPacket);
    procedure ReceivedImage(Buddy: TBarevBuddy; const Data: string);
    procedure AvatarChanged(Buddy: TBarevBuddy; const Data: string);
    procedure Presence(Buddy: TBarevBuddy; OldStatus, NewStatus: TBuddyStatus);
    procedure RemoteTyping(Buddy: TBarevBuddy; IsTyping: Boolean);
    function Connection(const Peer: string): TBarevConnection;
    procedure Changed(Buddy: TBarevBuddy; State: TConnectionState);
    procedure Pump;
  protected
    procedure Execute; override;
  public
    constructor Create(Store: TBarevStore; OnIncoming: TNotifyEvent = nil;
      AllowNetwork: TBarevAllowNetwork = nil);
    destructor Destroy; override;
    { Hold the session lock while reading status or using the store. }
    procedure Acquire;
    procedure Release;
    procedure Send(const Peer, Body: string; ReplyTo: Int64 = 0);
    procedure ToggleReaction(const Peer: string; ID: Int64; const Emoji: string);
    procedure SendImage(const Peer, Data: string);
    procedure SetAvatar(const Data: string);
    procedure SetStatus(Status: TBuddyStatus; const Message: string = '');
    procedure ExportBackup(const OutputFile, Password: string);
    function MyStatus: TBuddyStatus;
    function MyStatusMessage: string;
    function AvatarPreview(const Peer: string): string;
    function SendingPercent(const Peer: string; ID: Int64): Integer;
    procedure Typing(const Peer: string; Active: Boolean);
    function OfferSize(const Peer: string): Integer;
    procedure Answer(const Peer: string; Yes: Boolean);
    function DirectFile(const Peer: string): TDirectReceiver;
    procedure AnswerFile(const Peer: string; Yes: Boolean);
    function Status(const Peer: string): string;
    property Revision: QWord read FRevision;
    property Error: string read FError;
  end;

implementation

uses BarevImages, BarevPictures, BarevXML;

constructor TBarevSession.Create(Store: TBarevStore; OnIncoming: TNotifyEvent;
  AllowNetwork: TBarevAllowNetwork);
begin
  inherited Create(True);
  InitCriticalSection(Lock);
  FStore := Store;
  FMyStatus := bsAvailable;
  FMyStatusMessage := '';
  FOnIncoming := OnIncoming;
  FAllowNetwork := AllowNetwork;
  Start;
end;

destructor TBarevSession.Destroy;
begin
  Terminate;
  WaitFor;
  DoneCriticalSection(Lock);
  inherited;
end;

procedure TBarevSession.Acquire;
begin
  EnterCriticalSection(Lock);
end;

procedure TBarevSession.Release;
begin
  LeaveCriticalSection(Lock);
end;

procedure TBarevSession.Received(Buddy: TBarevBuddy; const Body: string);
begin
  FStore.Receive(Buddy.JID, Body);
  Inc(FRevision);
  if Assigned(FOnIncoming) then FOnIncoming(Self);
end;

procedure TBarevSession.ReceivedChat(Buddy: TBarevBuddy; const Packet: TBarevPacket);
begin
  FStore.ReceiveChat(Buddy.JID, Packet.ReplyBody, Packet.WireID, Packet.Reply);
  Inc(FRevision);
  if Assigned(FOnIncoming) then FOnIncoming(Self);
end;

procedure TBarevSession.ReceivedReaction(Buddy: TBarevBuddy; const Packet: TBarevPacket);
begin
  if Packet.ReactionRejected then
  begin
    if FStore.RejectReaction(Buddy.JID, Packet.ID) then Inc(FRevision);
  end else if FStore.ReceiveReactions(Buddy.JID, Packet.ReactionTarget, Packet.Reactions) then
    Inc(FRevision);
end;

procedure TBarevSession.Changed(Buddy: TBarevBuddy; State: TConnectionState);
var
  I: Integer;
begin
  Inc(FRevision);
  if State = csAuthenticated then Client.EnableDirectReceive(Buddy);
  if State in [csAuthenticated, csDisconnected] then
    for I := 0 to High(Flights) do
      if Client.GetBuddyByIndex(I) = Buddy then
      begin
        Flights[I].ID := 0;
        Flights[I].Image := False;
        Flights[I].Offer := 0;
        Flights[I].DirectState := dfIdle;
        Flights[I].CheckQueue := State = csAuthenticated;
        Flights[I].CheckReactions := State = csAuthenticated;
        Flights[I].Reaction := Default(TPendingReaction);
        Break;
      end;
end;

function TBarevSession.Connection(const Peer: string): TBarevConnection;
var
  Buddy: TBarevBuddy;
begin
  Result := nil;
  if Client = nil then Exit;
  Buddy := Client.GetBuddy(Peer);
  if (Buddy <> nil) and (Buddy.Connection <> nil) and
    (Buddy.Connection.State = csAuthenticated) then Result := Buddy.Connection;
end;

procedure TBarevSession.Presence(Buddy: TBarevBuddy; OldStatus, NewStatus: TBuddyStatus);
begin
  Inc(FRevision);
end;

procedure TBarevSession.RemoteTyping(Buddy: TBarevBuddy; IsTyping: Boolean);
begin
  if (Buddy.Connection.TypingUntil > 0) <> IsTyping then Inc(FRevision);
  if IsTyping then Buddy.Connection.TypingUntil := GetTickCount64 + 10000
  else Buddy.Connection.TypingUntil := 0;
end;

procedure TBarevSession.Typing(const Peer: string; Active: Boolean);
var
  C: TBarevConnection;
begin
  C := Connection(Peer);
  if C = nil then Exit;
  if Active then
  begin
    if GetTickCount64 >= C.RepeatAt then
    begin
      Client.SendTyping(Peer);
      C.RepeatAt := GetTickCount64 + 4000;
    end;
    C.PauseAt := GetTickCount64 + 4500;
  end else if C.PauseAt <> 0 then
  begin
    Client.SendPaused(Peer);
    C.PauseAt := 0;
    C.RepeatAt := 0;
  end;
end;

procedure TBarevSession.ReceivedImage(Buddy: TBarevBuddy; const Data: string);
begin
  try
    FStore.Picture(Buddy.JID, Data, False);
  except
    on E: EBarevStore do FStore.Receive(Buddy.JID,'Unreadable image');
  end;
  Inc(FRevision);
  if Assigned(FOnIncoming) then FOnIncoming(Self);
end;

procedure TBarevSession.SendImage(const Peer, Data: string);
var
  I: Integer;
begin
  FStore.Picture(Peer,Data,True);
  Inc(FRevision);
  for I := 0 to High(Flights) do
    if Client.GetBuddyByIndex(I).JID = Peer then Flights[I].CheckQueue := True;
end;

procedure TBarevSession.AvatarChanged(Buddy: TBarevBuddy; const Data: string);
begin
  Buddy.AvatarPreview := PreviewJPEG(Data,96);
  if (Data <> '') and (Buddy.AvatarPreview = '') then
  begin
    Buddy.AvatarHash := '';
    Exit;
  end;
  FStore.SaveAvatar(Buddy.JID, Data);
  Inc(FRevision);
end;

function TBarevSession.AvatarPreview(const Peer: string): string;
var B: TBarevBuddy;
begin
  if Client = nil then Exit('');
  B := Client.GetBuddy(Peer);
  if B = nil then Exit('');
  Result := B.AvatarPreview;
end;

function TBarevSession.SendingPercent(const Peer: string; ID: Int64): Integer;
var I: Integer;
begin
  for I := 0 to High(Flights) do
    if Flights[I].Image and (Flights[I].ID = ID) and (Client.GetBuddyByIndex(I).JID = Peer) then
      Exit(Flights[I].Progress);
  Result := -1;
end;

procedure TBarevSession.SetAvatar(const Data: string);
var
  Small: string;
begin
  if Data = '' then Small := '' else
  begin
    Small := PreviewJPEG(Data,160);
    if Small = '' then raise EBarevStore.Create('Cannot display this avatar');
  end;
  FStore.SaveAvatar(FStore.JID,Small);
  if Client <> nil then
  begin
    Client.AvatarManager.SetMyAvatar(Small);
    Client.ResendPresence;
  end;
  Inc(FRevision);
end;

procedure TBarevSession.SetStatus(Status: TBuddyStatus; const Message: string);
begin
  FMyStatus := Status;
  FMyStatusMessage := Message;
  if Client <> nil then Client.SendPresence(Status, Message);
  Inc(FRevision);
end;

procedure TBarevSession.ExportBackup(const OutputFile, Password: string);
begin
  Acquire;
  try
    FStore.ExportBackup(OutputFile, Password);
  finally
    Release;
  end;
end;

function TBarevSession.MyStatus: TBuddyStatus;
begin
  Result := FMyStatus;
end;

function TBarevSession.MyStatusMessage: string;
begin
  Result := FMyStatusMessage;
end;

function TBarevSession.OfferSize(const Peer: string): Integer;
var C: TBarevConnection;
begin
  C := Connection(Peer);
  if C = nil then Exit(0);
  Result := C.Stream.Images.OfferedSize;
end;

function TBarevSession.DirectFile(const Peer: string): TDirectReceiver;
var C: TBarevConnection;
begin
  C := Connection(Peer);
  if C = nil then Exit(nil);
  Result := C.Stream.Direct;
end;

procedure TBarevSession.AnswerFile(const Peer: string; Yes: Boolean);
var F: TDirectReceiver;
begin
  F := DirectFile(Peer);
  if F = nil then Exit;
  if Yes then F.Accept(FStore.FileDir) else F.Cancel;
  Inc(FRevision);
end;

procedure TBarevSession.Answer(const Peer: string; Yes: Boolean);
var C: TBarevConnection;
begin
  C := Connection(Peer);
  if C <> nil then C.Stream.Images.Accept(Yes);
  Inc(FRevision);
end;

procedure TBarevSession.Send(const Peer, Body: string; ReplyTo: Int64);
var
  I: Integer;
begin
  FStore.Enqueue(Peer, Body, ReplyTo);
  Typing(Peer, False);
  Inc(FRevision);
  for I := 0 to High(Flights) do
    if Client.GetBuddyByIndex(I).JID = Peer then Flights[I].CheckQueue := True;
end;

procedure TBarevSession.ToggleReaction(const Peer: string; ID: Int64; const Emoji: string);
var I: Integer;
begin
  FStore.ToggleReaction(Peer, ID, Emoji);
  Inc(FRevision);
  for I := 0 to High(Flights) do
    if Client.GetBuddyByIndex(I).JID = Peer then Flights[I].CheckReactions := True;
end;

function TBarevSession.Status(const Peer: string): string;
var
  Buddy: TBarevBuddy;
begin
  if Client = nil then Exit('Offline');
  Buddy := Client.GetBuddy(Peer);
  if (Buddy = nil) or (Buddy.Connection = nil) then Exit('Offline');
  if Buddy.Connection.State <> csAuthenticated then Exit('Connecting');
  if (Buddy.Connection.Stream.Direct <> nil) and
    (Buddy.Connection.Stream.Direct.State = dfOffer) then Exit('File offer');
  if Buddy.Connection.Stream.Images.OfferedSize > 0 then Exit('Image offer');
  if Buddy.Connection.TypingUntil <> 0 then Exit('Typing…');
  case Buddy.Status of
    bsOffline: Result := 'Offline';
    bsAvailable: Result := 'Online';
    bsAway: Result := 'Away';
    bsExtendedAway: Result := 'Extended away';
    bsDoNotDisturb: Result := 'Busy';
  end;
end;

procedure TBarevSession.Pump;
var
  I: Integer;
  Buddy: TBarevBuddy;
  Msg: TChatMessage;
  Reaction: TPendingReaction;
  C: TBarevConnection;
  Data, Name, Path, Problem: string;
  F: TDirectReceiver;
begin
  Client.Process;
  for I := 0 to High(Flights) do
  begin
    Buddy := Client.GetBuddyByIndex(I);
    C := Buddy.Connection;
    if (C = nil) or (C.State <> csAuthenticated) then Continue;
    F := C.Stream.Direct;
    if F <> nil then
    begin
      if F.TakeResult(Name,Path,Problem) then
      begin
        if Problem <> '' then Received(Buddy,'File transfer: '+Name+' — '+Problem)
        else begin
          try
            FStore.ReceiveFile(Buddy.JID,Name,Path);
          except
            DeleteFile(Path);
            raise;
          end;
          if Assigned(FOnIncoming) then FOnIncoming(Self);
        end;
        Inc(FRevision);
      end;
      if F.State <> Flights[I].DirectState then
      begin
        Flights[I].DirectState := F.State;
        Inc(FRevision);
      end;
    end;
    if (C.TypingUntil <> 0) and (GetTickCount64 >= C.TypingUntil) then RemoteTyping(Buddy,False);
    if (C.PauseAt <> 0) and (GetTickCount64 >= C.PauseAt) then Typing(Buddy.JID,False);
    if Flights[I].Offer <> C.Stream.Images.OfferedSize then
    begin
      Flights[I].Offer := C.Stream.Images.OfferedSize;
      Inc(FRevision);
    end;
    if Flights[I].Image and (C.Stream.Images.State = imSending) and
      (C.Stream.Images.Progress div 10 <> Flights[I].Progress div 10) then
    begin
      Flights[I].Progress := C.Stream.Images.Progress;
      Inc(FRevision);
    end;
    if not C.Stream.OutputEmpty then Continue;
    { A successful Queue only copies bytes into memory. Keep the durable
      row pending until all those bytes have passed through the TLS writer. }
    if Flights[I].ID <> 0 then
    begin
      if Flights[I].Image and (C.Stream.Images.State = imSending) then Continue;
      FStore.MarkWritten(Flights[I].ID, Flights[I].Image and (C.Stream.Images.State = imFailed));
      Flights[I].ID := 0;
      Flights[I].Image := False;
      Flights[I].CheckReactions := True;
      Inc(FRevision);
    end;
    if Flights[I].Reaction.ID <> 0 then
    begin
      FStore.ReactionWritten(Flights[I].Reaction);
      Flights[I].Reaction := Default(TPendingReaction);
    end;
    if Flights[I].CheckReactions then
    begin
      if not FStore.NextReaction(Buddy.JID, Reaction) then Flights[I].CheckReactions := False
      else if C.Stream.Queue(BuildReactions(FStore.JID, Buddy.JID, Reaction.StanzaID,
        Reaction.Target, DecodeReactions(Reaction.Data))) then
      begin
        Flights[I].Reaction := Reaction;
        FStore.ReactionQueued(Reaction);
        Continue;
      end;
    end;
    if not Flights[I].CheckQueue then Continue;
    if not FStore.NextPending(Buddy.JID, Msg) then Flights[I].CheckQueue := False
    else
    begin
      Data := FStore.ImageBytes(Msg.ID);
      if Data <> '' then
      begin
        if C.Stream.Images.Send(Data) then
        begin
          Flights[I].Image := True;
          Flights[I].Progress := 0;
          Inc(FRevision);
          Flights[I].ID := Msg.ID;
        end else begin
          FStore.MarkWritten(Msg.ID,True);
          Inc(FRevision);
        end;
      end else if Client.SendChatMessage(Buddy.JID, Msg.Body, Msg.WireID, Msg.Reply) then
        Flights[I].ID := Msg.ID;
    end;
  end;
end;

procedure TBarevSession.Execute;
var
  I: Integer;
  RetryAt: QWord;
begin
  RetryAt := 0;
  try
    while not Terminated do
    begin
      Acquire;
      try
        try
          if Assigned(FAllowNetwork) and not FAllowNetwork() then
          begin
            if Client <> nil then
            begin
              FreeAndNil(Client);
              Flights := nil;
              Inc(FRevision);
            end;
            FError := '';
            RetryAt := 0;
          end
          else if (Client = nil) and (GetTickCount64 >= RetryAt) then
          begin
            Client := FStore.NewClient;
            SetLength(Flights, Client.GetBuddyCount);
            Client.OnChatReceived := @ReceivedChat;
            Client.OnReactionReceived := @ReceivedReaction;
            Client.OnImageReceived := @ReceivedImage;
            Client.OnTypingNotification := @RemoteTyping;
            Client.OnBuddyStatus := @Presence;
            Client.OnAvatar := @AvatarChanged;
            Client.OnConnectionState := @Changed;
            if not Client.Start then
              raise EBarevStore.CreateFmt('Cannot listen on port %d', [FStore.Port]);
            Client.SendPresence(FMyStatus, FMyStatusMessage);
            FError := '';
            Inc(FRevision);
            for I := 0 to High(Flights) do
              Client.GetBuddyByIndex(I).LastActivity := 0;
          end;
          if Client <> nil then Pump;
        except
          on E: Exception do
          begin
            FreeAndNil(Client);
            Flights := nil;
            FError := E.Message;
            Inc(FRevision);
            RetryAt := GetTickCount64 + 5000;
          end;
        end;
      finally
        Release;
      end;
      Sleep(40);
    end;
  finally
    FreeAndNil(Client);
  end;
end;

end.
