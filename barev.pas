{
  Barev Protocol - Main Client
  High-level API for Barev messaging
}

unit Barev;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Sockets, DateUtils,
  BarevTypes, BarevConfig, BarevAvatar, BarevChatStates, BarevXML, BarevNet, BarevFT,
  BarevStream, BarevTLS, BarevReply;

type
  TypingNotificationProc =  procedure(Buddy: TBarevBuddy; IsTyping: Boolean) of object;
  TChatReceivedEvent = procedure(Buddy: TBarevBuddy; const Packet: TBarevPacket) of object;
  { Main Barev client }
  TBarevClient = class
  private
    FNick: string;
    FMyJID: string;
    FMyIPv6: string;
    FSeed: TBarevKey;
    FRequirePins: Boolean;
    FPort: Word;
    FFileTransfer: TBarevFTManager;
    FSocketManager: TBarevSocketManager;
    FBuddies: TList; // List of TBarevBuddy
    FRunning: Boolean;
    FContactsFile: string;
    FAvatarManager: TBarevAvatarManager;
    FConfig: TBarevConfig;
    FTypingNotificationsEnabled: Boolean;
    FMyStatus: TBuddyStatus;
    FMyStatusMessage: string;
    FOnTypingNotification: procedure(Buddy: TBarevBuddy; IsTyping: Boolean) of object;

    { Event handlers }
    FOnBuddyStatus: TBuddyStatusEvent;
    FOnImageReceived, FOnAvatar: TMessageReceivedEvent;
    FOnMessageReceived: TMessageReceivedEvent;
    FOnChatReceived, FOnReactionReceived: TChatReceivedEvent;
    FOnConnectionState: TConnectionStateEvent;
    FOnLog: TLogEvent;

    procedure Log(const Level, Message: string);

    function StripLeadingXMLDecl(const S: string): string;
    function StripXMLDeclForStanza(const S: string): string;

    function GetMyJID_Internal: string;
    function GetMyIPv6_Internal: string;
    procedure SendRawToBuddy(Buddy: TBarevBuddy; const Data: string);
    procedure SendPingToBuddy(Buddy: TBarevBuddy);
    function SendToBuddy(Buddy: TBarevBuddy; const Stanza: string): Boolean;
    procedure HandleIncomingConnection;
    procedure HandleBuddyConnection(Buddy: TBarevBuddy);
    procedure Disconnect(Buddy: TBarevBuddy);
    procedure HandlePresence(Buddy: TBarevBuddy; const Packet: TBarevPacket);
    procedure HandleMessage(Buddy: TBarevBuddy; const Packet: TBarevPacket);
    procedure HandlePong(Buddy: TBarevBuddy; const XML: string);
    procedure HandleIQ(Buddy: TBarevBuddy; const Packet: TBarevPacket);
    procedure TriggerBuddyStatus(Buddy: TBarevBuddy; OldStatus, NewStatus: TBuddyStatus);
    procedure TriggerMessageReceived(Buddy: TBarevBuddy; const MessageText: string);
    procedure TriggerConnectionState(Buddy: TBarevBuddy; State: TConnectionState);
  public
    constructor Create(const ANick, AMyIPv6: string; APort: Word = BAREV_DEFAULT_PORT);
    constructor CreatePinned(const ANick, AMyIPv6: string; const Seed: TBarevKey;
      APort: Word = BAREV_DEFAULT_PORT);
    destructor Destroy; override;

    { Client control }
    function Start: Boolean;
    procedure Stop;
    procedure Process; // Call this regularly in your main loop

    { Buddy management }
    function AddBuddy(const BuddyNick, BuddyIPv6: string; BuddyPort: Word = BAREV_DEFAULT_PORT): TBarevBuddy;
    function RemoveBuddy(const BuddyJID: string): Boolean;
    function GetBuddy(const BuddyJID: string): TBarevBuddy;
    function GetBuddyCount: Integer;
    function GetBuddyByIndex(Index: Integer): TBarevBuddy;
    function FindBuddyByJID(const JID: string): TBarevBuddy;
    function FindBuddyByIP(const IP: string): TBarevBuddy;
    // This one apparently is not needed because source port is chosen by OS randomly
    function FindBuddyByIPAndPort(const IP: string; Port: Word): TBarevBuddy;

    { Config file }
    function LoadContactsFromFile(const FileName: string): Boolean;
    function SaveContactsToFile(const FileName: string): Boolean;
    function LoadConfig(const ConfigFile: string): Boolean;
    function SaveConfig: Boolean;

    { Avatar }
    function LoadMyAvatar(const FilePath: string): Boolean;
    procedure ClearMyAvatar;
    function GetMyAvatarHash: string;
    function RequestBuddyAvatar(const BuddyJid: string): Boolean;

    { Typing notifications }
    function SendTyping(const BuddyJID: string): Boolean;
    function SendPaused(const BuddyJID: string): Boolean;

    { Communication }
    function ConnectToBuddy(const BuddyJID: string): Boolean;
    function SendMessage(const BuddyJID, MessageText: string): Boolean;
    function SendChatMessage(const BuddyJID, MessageText, WireID: string;
      const Reply: TReplyReference): Boolean;
    function SendPresence(Status: TBuddyStatus = bsAvailable; const StatusMessage: string = ''): Boolean;
    function ResendPresence: Boolean;
    function SendPresenceToBuddy(const BuddyJID: string; Status: TBuddyStatus = bsAvailable; const StatusMessage: string = ''): Boolean;

    { Properties }
    property Nick: string read FNick;
    property MyJID: string read FMyJID;
    property MyIPv6: string read FMyIPv6;
    property Port: Word read FPort;
    property Running: Boolean read FRunning;
    property ContactsFile: string read FContactsFile write FContactsFile;
    property AvatarManager: TBarevAvatarManager read FAvatarManager;
    property TypingNotificationsEnabled: Boolean read FTypingNotificationsEnabled write FTypingNotificationsEnabled;
    property MyStatus: TBuddyStatus read FMyStatus;
    property MyStatusMessage: string read FMyStatusMessage;

    { Event handlers }
    property OnBuddyStatus: TBuddyStatusEvent read FOnBuddyStatus write FOnBuddyStatus;
    property OnImageReceived: TMessageReceivedEvent read FOnImageReceived write FOnImageReceived;
    property OnAvatar: TMessageReceivedEvent read FOnAvatar write FOnAvatar;
    property OnMessageReceived: TMessageReceivedEvent read FOnMessageReceived write FOnMessageReceived;
    property OnChatReceived: TChatReceivedEvent read FOnChatReceived write FOnChatReceived;
    property OnReactionReceived: TChatReceivedEvent read FOnReactionReceived write FOnReactionReceived;
    property OnConnectionState: TConnectionStateEvent read FOnConnectionState write FOnConnectionState;
    property OnLog: TLogEvent read FOnLog write FOnLog;
    property FileTransfer: TBarevFTManager read FFileTransfer;
    procedure EnableDirectReceive(Buddy: TBarevBuddy);
    property OnTypingNotification: TypingNotificationProc read FOnTypingNotification write FOnTypingNotification;
  end;

implementation

uses
  StrUtils, BarevAddress, BarevPictures, Base64;

{ TBarevClient }

constructor TBarevClient.Create(const ANick, AMyIPv6: string; APort: Word);
begin
  inherited Create;

  FAvatarManager := TBarevAvatarManager.Create;
  FConfig := nil; // Will be created when LoadConfig is called
  FOnTypingNotification := nil;
  FTypingNotificationsEnabled := True;
  FMyStatus := bsAvailable;
  FMyStatusMessage := '';

  FNick := ANick;
  FMyIPv6 := BarevHost(AMyIPv6);
  FPort := APort;
  FMyJID := FNick + '@' + FMyIPv6;

  FSocketManager := TBarevSocketManager.Create(APort);
  FSocketManager.OnLog := @Log;

  FFileTransfer := TBarevFTManager.Create(
    @SendRawToBuddy,
    @Log,
    @GetMyJID_Internal,
    @GetMyIPv6_Internal
  );


  FBuddies := TList.Create;
  FRunning := False;
  FContactsFile := '';

  Randomize;
end;

constructor TBarevClient.CreatePinned(const ANick, AMyIPv6: string; const Seed: TBarevKey;
  APort: Word);
begin
  Create(ANick, AMyIPv6, APort);
  FSeed := Seed;
  FRequirePins := True;
end;

destructor TBarevClient.Destroy;
var
  i: Integer;
begin
  FOnBuddyStatus := nil;
  FOnConnectionState := nil;
  FOnLog := nil;
  Stop;
  ClearSeed(FSeed);

  // Free all buddies
  if Assigned(FBuddies) then
    for i := 0 to FBuddies.Count - 1 do
      TBarevBuddy(FBuddies[i]).Free;
  FBuddies.Free;

  FreeAndNil(FFileTransfer);
  FSocketManager.Free;

  FreeAndNil(FAvatarManager);
  FreeAndNil(FConfig);

  inherited;
end;

// config
function TBarevClient.LoadConfig(const ConfigFile: string): Boolean;
var
  i: Integer;
  Contact: TConfigContact;
begin
  Result := False;

  if not Assigned(FConfig) then
    FConfig := TBarevConfig.Create(ConfigFile);

  if not FConfig.Load then
    Exit;

  // Load user settings only if they exist in config.
  // This allows using a contacts-only config file without wiping
  // the identity that was already provided by the caller.
  if FConfig.HasUserInfo then
  begin
    FNick := FConfig.UserNick;
    FMyIPv6 := BarevHost(FConfig.UserIPv6);
    FPort := FConfig.UserPort;
    FMyJID := FNick + '@' + FMyIPv6;
  end;

  // Load avatar if configured
  if (FConfig.UserAvatarPath <> '') and FileExists(FConfig.UserAvatarPath) then
    FAvatarManager.LoadMyAvatar(FConfig.UserAvatarPath);

  // Load contacts as buddies
  for i := 0 to FConfig.GetContactCount - 1 do
  begin
    Contact := FConfig.GetContact(i);
    AddBuddy(Contact.Nick, Contact.IPv6, Contact.Port);
  end;

  Result := True;
end;

function TBarevClient.SaveConfig: Boolean;
var
  i: Integer;
  Buddy: TBarevBuddy;
  DefaultConfigPath: string;
begin
  Result := False;

  // If config not loaded, create one with default path
  if not Assigned(FConfig) then
  begin
    DefaultConfigPath := GetUserDir + '.barev' + PathDelim + 'barev.ini';
    if not DirectoryExists(GetUserDir + '.barev') then
      ForceDirectories(GetUserDir + '.barev');
    FConfig := TBarevConfig.Create(DefaultConfigPath);
    Log('INFO', 'Created new config file: ' + DefaultConfigPath);
  end;

  // Save user settings
  FConfig.UserNick := FNick;
  FConfig.UserIPv6 := FMyIPv6;
  FConfig.UserPort := FPort;
  FConfig.UserAvatarPath := FAvatarManager.MyAvatarPath;

  // Save contacts
  FConfig.ClearContactList;
  for i := 0 to FBuddies.Count - 1 do
  begin
    Buddy := TBarevBuddy(FBuddies[i]);
    FConfig.AddContact(Buddy.Nick, Buddy.IPv6Address, Buddy.Port, Buddy.AvatarPath);
  end;

  Result := FConfig.Save;
end;

// avatar

function TBarevClient.LoadMyAvatar(const FilePath: string): Boolean;
begin
  Result := FAvatarManager.LoadMyAvatar(FilePath);

  if Result then
  begin
    Log('INFO', 'Avatar loaded: ' + FilePath);
    Log('INFO', 'Avatar hash: ' + FAvatarManager.MyAvatarHash);

    // Update config if we have one
    if Assigned(FConfig) then
    begin
      FConfig.UserAvatarPath := FilePath;
      SaveConfig;
    end;
  end;
end;

procedure TBarevClient.ClearMyAvatar;
begin
  FAvatarManager.ClearMyAvatar;

  if Assigned(FConfig) then
  begin
    FConfig.UserAvatarPath := '';
    SaveConfig;
  end;
end;

function TBarevClient.GetMyAvatarHash: string;
begin
  Result := FAvatarManager.MyAvatarHash;
end;

function TBarevClient.RequestBuddyAvatar(const BuddyJID: string): Boolean;
var
  Buddy: TBarevBuddy;
  IQ: string;
  IQ_ID: string;
begin
  Result := False;

  Buddy := FindBuddyByJID(BuddyJID);
  if not Assigned(Buddy) then
    Exit;

  if not Assigned(Buddy.Connection) then
    Exit;

  // Check if connection is authenticated (csOnline might not be set in all cases)
  if not (Buddy.Connection.State in [csAuthenticated, csOnline]) then
    Exit;

  IQ_ID := GenerateID('vcard');

  IQ := '<iq type=''get'' to=''' + XMLEscape(Buddy.JID) + ''' id=''' + IQ_ID + '''>' +
        '<vCard xmlns=''vcard-temp''/>' +
        '</iq>';

  Result := SendToBuddy(Buddy, IQ);

  if Result then
  begin
    Buddy.Connection.AvatarID := IQ_ID;
    Buddy.Connection.AvatarDeadline := GetTickCount64 + 15000;
  end;
end;

// typing

function TBarevClient.SendTyping(const BuddyJID: string): Boolean;
var
  Buddy: TBarevBuddy;
  Stanza: string;
begin
  Result := False;
  if not FTypingNotificationsEnabled then
    Exit;

  Buddy := FindBuddyByJID(BuddyJID);
  if not Assigned(Buddy) then
    Exit;

  Stanza := TBarevChatStates.GenerateChatState(csComposing, Buddy.JID);
  Result := SendToBuddy(Buddy, Stanza);
end;

function TBarevClient.SendPaused(const BuddyJID: string): Boolean;
var
  Buddy: TBarevBuddy;
  Stanza: string;
begin
  Result := False;

  if not FTypingNotificationsEnabled then
    Exit;

  Buddy := FindBuddyByJID(BuddyJID);
  if not Assigned(Buddy) then
    Exit;

  // Bonjour compatibility: send 'active' instead of 'paused'
  // Pidgins Bonjour implementation only recognizes composing and active
  Stanza := TBarevChatStates.GenerateChatState(csActive, Buddy.JID);
  Result := SendToBuddy(Buddy, Stanza);
end;



// file transfers

function TBarevClient.StripLeadingXMLDecl(const S: string): string;
var
  P: SizeInt;
begin
  Result := S;

  { Strip '<?xml ... ?>' if it is at the start }
  if Pos('<?xml', Result) = 1 then
  begin
    P := Pos('?>', Result);
    if P > 0 then
    begin
      Delete(Result, 1, P + 1); { remove through '?>' }

      { trim leading whitespace/newlines after the declaration }
      while (Length(Result) > 0) and (Result[1] in [#9, #10, #13, ' ']) do
        Delete(Result, 1, 1);
    end;
  end;
end;

function TBarevClient.StripXMLDeclForStanza(const S: string): string;
begin
  { Keep XML declaration ONLY for the opening stream header.
    Everything else (iq/message/presence/stream end) must NOT include it. }
  if (Pos('<?xml', S) = 1) and (Pos('<stream:stream', S) = 0) then
    Result := StripLeadingXMLDecl(S)
  else
    Result := S;
end;

function TBarevClient.SendToBuddy(Buddy: TBarevBuddy; const Stanza: string): Boolean;
begin
  Result := False;
  if (Buddy = nil) or (Buddy.Connection = nil) then Exit;
  Result := Buddy.Connection.Stream.Queue(Stanza);
end;

procedure TBarevClient.HandleIQ(Buddy: TBarevBuddy; const Packet: TBarevPacket);
var
  Data, Mime: string;
  Conn: TBarevConnection;
begin
  if Packet.Handled then Exit;
  Conn := Buddy.Connection;
  if Packet.DiscoRequest and Assigned(FOnReactionReceived) and Conn.Stream.Authenticated then
  begin
    if ValidMessageID(Packet.ID) then
    begin
      Data := BuildReactionDisco(FMyJID, Buddy.JID, Packet.ID, Packet.DiscoNode);
      if Data <> '' then SendToBuddy(Buddy, Data);
    end;
    Exit;
  end;
  if (Packet.ID <> '') and (Packet.ID = Conn.AvatarID) and
    ((Packet.Kind = 'result') or (Packet.Kind = 'error')) then
  begin
    Conn.AvatarID := '';
    if (Packet.Kind <> 'result') or not Packet.HasVCard or
      (GetTickCount64 > Conn.AvatarDeadline) then Exit;
    Data := DecodeBytes(Packet.Avatar, MaxAvatarBytes);
    Mime := PictureType(Data,2048);
    if (Mime = '') or (Mime <> Packet.AvatarMime) or
      ((Conn.ExpectedPhoto <> '') and (PictureHash(Data) <> Conn.ExpectedPhoto)) then Exit;
    Buddy.AvatarData := EncodeStringBase64(Data);
    Buddy.AvatarMimeType := Mime;
    Buddy.AvatarHash := PictureHash(Data);
    if Assigned(FOnAvatar) then FOnAvatar(Buddy, Data)
    else Buddy.AvatarPath := FAvatarManager.SaveBuddyAvatar(Buddy.Nick,
      Buddy.IPv6Address, Buddy.AvatarData, Mime);
    Exit;
  end;
  if Packet.HasVCard then
  begin
    if (Packet.Kind = 'get') and (Packet.ID <> '') and (Length(Packet.ID) <= 128) then
      SendToBuddy(Buddy, '<iq type="result" id="' + XMLEscape(Packet.ID) + '">' +
        FAvatarManager.GenerateMyVCard + '</iq>');
    Exit;
  end;
  if (Conn.Stream.Direct = nil) and Assigned(FFileTransfer) then
    FFileTransfer.HandleIQ(Buddy, Packet.XML);
end;

procedure TBarevClient.EnableDirectReceive(Buddy: TBarevBuddy);
begin
  Buddy.Connection.Stream.EnableDirect(@FSocketManager.ConnectTo);
end;

function TBarevClient.GetMyJID_Internal: string;
begin
  Result := FMyJID;
end;

function TBarevClient.GetMyIPv6_Internal: string;
begin
  Result := FMyIPv6;
end;

procedure TBarevClient.SendRawToBuddy(Buddy: TBarevBuddy; const Data: string);
var
  OutData: string;
begin
  if (Buddy = nil) or (Buddy.Connection = nil) then
    Exit;

  { Prevent sending XML declarations inside an established stream }
  OutData := StripXMLDeclForStanza(Data);

  SendToBuddy(Buddy, OutData);
end;


procedure TBarevClient.Log(const Level, Message: string);
begin
  if Assigned(FOnLog) then
    FOnLog(Level, Message);
end;

function TBarevClient.Start: Boolean;
begin
  if FRunning then
  begin
    Log('WARN', 'Client already running');
    Exit(True);
  end;

  if BarevJID(FMyJID) = '' then Exit(False);
  Log('INFO', 'Starting Barev client as ' + FMyJID);

  if not FSocketManager.StartListening then
  begin
    Log('ERROR', 'Failed to start listening');
    Exit(False);
  end;

  FRunning := True;
  Log('INFO', 'Barev client started successfully');
  Result := True;
end;

procedure TBarevClient.Stop;
var
  I: Integer;
begin
  if FRunning then FSocketManager.StopListening;
  FRunning := False;
  if Assigned(FBuddies) then
    for I := 0 to FBuddies.Count - 1 do Disconnect(TBarevBuddy(FBuddies[I]));
end;

procedure TBarevClient.Process;
var
  i: Integer;
  Buddy: TBarevBuddy;
  CurrentTime: TDateTime;
begin
  if not FRunning then Exit;

  // Check for incoming connections
  HandleIncomingConnection;

  // Process each buddy connection
  for i := 0 to FBuddies.Count - 1 do
  begin
    Buddy := TBarevBuddy(FBuddies[i]);

    if Assigned(Buddy.Connection) then
      HandleBuddyConnection(Buddy)
    else
    begin
      // Try to auto-connect to offline buddies
      CurrentTime := Now;
      if SecondsBetween(CurrentTime, Buddy.LastActivity) > RECONNECT_INTERVAL then
      begin
        Buddy.LastActivity := CurrentTime;
        if Buddy.Status = bsOffline then
          ConnectToBuddy(Buddy.JID);
      end;
    end;
  end;
end;

procedure TBarevClient.HandleIncomingConnection;
var
  NewSocket: TSocket;
  ClientAddr: string;
  ClientPort: Word;
  Buddy: TBarevBuddy;
  Conn: TBarevConnection;
begin
  NewSocket := FSocketManager.AcceptConnection(ClientAddr, ClientPort);
  if NewSocket < 0 then Exit;

  Log('INFO', 'Incoming connection from ' + ClientAddr + ':' + IntToStr(ClientPort));

  Buddy := FindBuddyByIP(ClientAddr);

  Log('INFO', 'Incoming connection from ' + ClientAddr + ':' + IntToStr(ClientPort) +
           ' buddy=' + BoolToStr(Assigned(Buddy), True));

  if not Assigned(Buddy) or (Buddy.Pinned <> FRequirePins) then
  begin
    Log('WARN', 'Security: Connection from unknown IP:Port ' + ClientAddr + ':' +
                IntToStr(ClientPort) + ', closing');
    CloseSocket(NewSocket);
    Exit;
  end;

  { In a simultaneous dial the lower JID keeps its outgoing connection. }
  if Assigned(Buddy.Connection) then
  begin
    Conn := Buddy.Connection;
    if Conn.Stream.Ready or not Conn.WeInitiated or
       (LowerCase(FMyJID) < LowerCase(Buddy.JID)) or
       ((LowerCase(FMyJID) = LowerCase(Buddy.JID)) and (FMyJID < Buddy.JID)) then
    begin
      CloseSocket(NewSocket);
      Exit;
    end;
    Disconnect(Buddy);
  end;

  Conn := TBarevConnection.Create(Buddy, NewSocket, False, FMyJID, FSeed);
  Buddy.Connection := Conn;
  Buddy.LastActivity := Now;
  Buddy.PingFailures := 0;

  TriggerConnectionState(Buddy, csConnecting);
end;

procedure TBarevClient.Disconnect(Buddy: TBarevBuddy);
var
  Conn: TBarevConnection;
  OldStatus: TBuddyStatus;
begin
  Conn := Buddy.Connection;
  if Conn = nil then Exit;
  Buddy.Connection := nil;
  Conn.Free;
  OldStatus := Buddy.Status;
  Buddy.Status := bsOffline;
  Buddy.LastActivity := Now;
  TriggerBuddyStatus(Buddy, OldStatus, bsOffline);
  TriggerConnectionState(Buddy, csDisconnected);
end;

procedure TBarevClient.HandleBuddyConnection(Buddy: TBarevBuddy);
var
  Conn: TBarevConnection;
  Packet: TBarevPacket;
  Event: TStreamEvent;
  Picture: string;
  I: Integer;
begin
  Conn := Buddy.Connection;
  for I := 1 to 16 do
  begin
    Event := Conn.Stream.Poll(Packet);
    if Event = seClosed then
    begin
      Log('WARN', Buddy.JID + ': ' + Conn.Stream.LastError);
      Disconnect(Buddy);
      Exit;
    end;
    if Event = seWait then Break;
    Buddy.LastActivity := Now;
    Buddy.PingFailures := 0;
    Conn.LastPingTime := 0;
    case Event of
      seReady:
        begin
          if Conn.Stream.Authenticated then Conn.State := csAuthenticated
          else Conn.State := csOnline;
          Conn.Stream.Images.SupportsReplies := Assigned(FOnChatReceived);
          SendPresenceToBuddy(Buddy.JID, FMyStatus, FMyStatusMessage);
          TriggerConnectionState(Buddy, Conn.State);
        end;
      sePresence: HandlePresence(Buddy, Packet);
      seMessage: HandleMessage(Buddy, Packet);
      seIQ:
        if Packet.PingID <> '' then SendToBuddy(Buddy, BuildPong(Buddy.JID, Packet.PingID))
        else if (Conn.LastPingID <> '') and (Packet.ID = Conn.LastPingID) and (Packet.Kind = 'result') then HandlePong(Buddy, Packet.XML)
        else HandleIQ(Buddy, Packet);
    end;
    if Assigned(FOnImageReceived) then
      for Picture in Packet.Pictures do FOnImageReceived(Buddy, Picture);
    if Buddy.Connection <> Conn then Exit;
  end;
  if not Conn.Stream.Ready then Exit;
  if (Conn.LastPingTime > 0) and (SecondsBetween(Now, Conn.LastPingTime) > PING_TIMEOUT) then
  begin
    Buddy.PingFailures := Buddy.PingFailures + 1;
    Conn.LastPingTime := 0;
    if Buddy.PingFailures >= MAX_PING_FAILURES then Disconnect(Buddy);
  end else if (Conn.LastPingTime = 0) and (SecondsBetween(Now, Buddy.LastActivity) > PING_INTERVAL) then
    SendPingToBuddy(Buddy);
end;

procedure TBarevClient.HandlePresence(Buddy: TBarevBuddy; const Packet: TBarevPacket);
var
  OldStatus: TBuddyStatus;
  Conn: TBarevConnection;
  C: Char;
begin
  OldStatus := Buddy.Status;
  Conn := Buddy.Connection;
  if Packet.Kind = 'unavailable' then
  begin
    Buddy.Status := bsOffline;
    Buddy.StatusMessage := '';
    Conn.TypingUntil := 0;
    TriggerBuddyStatus(Buddy, OldStatus, bsOffline);
    Exit;
  end;
  if (Packet.Kind <> '') and (Packet.Kind <> 'available') then Exit;
  Buddy.Status := StringToStatus(Packet.Show);
  Buddy.StatusMessage := Packet.Status;
  TriggerBuddyStatus(Buddy, OldStatus, Buddy.Status);
  if not Packet.HasPhoto then Exit;
  if Packet.Photo <> '' then
  begin
    if Length(Packet.Photo) <> 40 then Exit;
    for C in Packet.Photo do if not (C in ['0'..'9','a'..'f']) then Exit;
  end;
  if Conn.ExpectedPhoto <> Packet.Photo then Conn.AvatarID := '';
  Conn.ExpectedPhoto := Packet.Photo;
  if Packet.Photo = Buddy.AvatarHash then Exit;
  if Packet.Photo = '' then
  begin
    Buddy.AvatarHash := '';
    Buddy.AvatarData := '';
    Buddy.AvatarMimeType := '';
    Buddy.AvatarPath := '';
    if Assigned(FOnAvatar) then FOnAvatar(Buddy,'');
  end else if (Conn.AvatarID = '') or (GetTickCount64 >= Conn.AvatarDeadline) then
    RequestBuddyAvatar(Buddy.JID);
end;

procedure TBarevClient.HandleMessage(Buddy: TBarevBuddy; const Packet: TBarevPacket);
begin
  if Assigned(FOnReactionReceived) and ((Packet.ReactionTarget <> '') or Packet.ReactionRejected) then
    FOnReactionReceived(Buddy, Packet);
  if Packet.Kind = 'error' then Exit;
  if Packet.Body <> '' then
  begin
    if Assigned(FOnChatReceived) then FOnChatReceived(Buddy, Packet);
    TriggerMessageReceived(Buddy, Packet.Body);
  end;
  if FTypingNotificationsEnabled and Assigned(FOnTypingNotification) and
    ((Packet.ChatState <> '') or (Packet.Body <> '') or Packet.Handled) then
    FOnTypingNotification(Buddy, (Packet.ChatState = 'composing') and
      (Packet.Body = '') and not Packet.Handled);
end;

procedure TBarevClient.SendPingToBuddy(Buddy: TBarevBuddy);
var
  PingID: string;
  PingXML: string;
begin
  if not Assigned(Buddy.Connection) then Exit;

  PingID := GenerateID('ping');
  PingXML := BuildPing(FMyJID, Buddy.JID, PingID);

  if SendToBuddy(Buddy, PingXML) then
  begin
    Buddy.Connection.LastPingID := PingID;
    Buddy.Connection.LastPingTime := Now;
    Log('DEBUG', 'Sent ping to ' + Buddy.JID + ' ID: ' + PingID);
  end;
end;

procedure TBarevClient.HandlePong(Buddy: TBarevBuddy; const XML: string);
begin
  Log('DEBUG', 'Pong received from ' + Buddy.JID);
  Buddy.Connection.LastPingTime := 0; // Clear ping timeout
  Buddy.PingFailures := 0;
end;

function TBarevClient.FindBuddyByJID(const JID: string): TBarevBuddy;
var
  i: Integer;
  NormalizedSearchJID: string;
begin
  Result := nil;
  NormalizedSearchJID := BarevJID(JID);
  if NormalizedSearchJID = '' then Exit;
  for i := 0 to FBuddies.Count - 1 do
  begin
    if TBarevBuddy(FBuddies[i]).JID = NormalizedSearchJID then
    begin
      Result := TBarevBuddy(FBuddies[i]);
      Break;
    end;
  end;
end;

// This one apparently is not needed because source port is chosen by OS randomly
function TBarevClient.FindBuddyByIPAndPort(const IP: string; Port: Word): TBarevBuddy;
var
  i: Integer;
  B: TBarevBuddy;
begin
  Result := nil;
  for i := 0 to FBuddies.Count - 1 do
  begin
    B := TBarevBuddy(FBuddies[i]);
    if (NormalizeIPv6(B.IPv6Address) = NormalizeIPv6(IP)) and (B.Port = Port) then
    begin
      Result := B;
      Break;
    end;
  end;
end;

function TBarevClient.FindBuddyByIP(const IP: string): TBarevBuddy;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to FBuddies.Count - 1 do
  begin
    if TBarevBuddy(FBuddies[i]).IPv6Address = NormalizeIPv6(IP) then
    begin
      Result := TBarevBuddy(FBuddies[i]);
      Break;
    end;
  end;
end;

procedure TBarevClient.TriggerBuddyStatus(Buddy: TBarevBuddy; OldStatus, NewStatus: TBuddyStatus);
begin
  if Assigned(FOnBuddyStatus) then
    FOnBuddyStatus(Buddy, OldStatus, NewStatus);
end;

procedure TBarevClient.TriggerMessageReceived(Buddy: TBarevBuddy; const MessageText: string);
begin
  if Assigned(FOnMessageReceived) then
    FOnMessageReceived(Buddy, MessageText);
end;

procedure TBarevClient.TriggerConnectionState(Buddy: TBarevBuddy; State: TConnectionState);
begin
  if Assigned(FOnConnectionState) then
    FOnConnectionState(Buddy, State);
end;

function TBarevClient.AddBuddy(const BuddyNick, BuddyIPv6: string; BuddyPort: Word): TBarevBuddy;
var
  JID: string;
begin
  JID := BarevJID(BuddyNick + '@' + BuddyIPv6);
  if (JID = '') or (JID = FMyJID) or (BuddyPort = 0) then Exit(nil);
  Result := FindBuddyByJID(JID);
  if Assigned(Result) then Exit;
  Result := TBarevBuddy.Create(BuddyNick, BuddyIPv6, BuddyPort);
  FBuddies.Add(Result);
  Log('INFO', 'Added buddy: ' + Result.JID);
end;

function TBarevClient.RemoveBuddy(const BuddyJID: string): Boolean;
var
  Buddy: TBarevBuddy;
begin
  Result := False;
  Buddy := FindBuddyByJID(BuddyJID);
  if Assigned(Buddy) then
  begin
    FBuddies.Remove(Buddy);
    Buddy.Free;
    Log('INFO', 'Removed buddy: ' + BuddyJID);
    Result := True;
  end;
end;

function TBarevClient.GetBuddy(const BuddyJID: string): TBarevBuddy;
begin
  Result := FindBuddyByJID(BuddyJID);
end;

function TBarevClient.GetBuddyCount: Integer;
begin
  Result := FBuddies.Count;
end;

function TBarevClient.GetBuddyByIndex(Index: Integer): TBarevBuddy;
begin
  if (Index >= 0) and (Index < FBuddies.Count) then
    Result := TBarevBuddy(FBuddies[Index])
  else
    Result := nil;
end;

function TBarevClient.LoadContactsFromFile(const FileName: string): Boolean;
var
  ContactsList: TStringList;
  i: Integer;
  Line, BuddyNick, Address: string;
  Sep, PortNum: Integer;
begin
  Result := False;

  if not FileExists(FileName) then
  begin
    Log('WARN', 'Contacts file not found: ' + FileName);
    Exit;
  end;

  ContactsList := TStringList.Create;
  try
    ContactsList.LoadFromFile(FileName);

    for i := 0 to ContactsList.Count - 1 do
    begin
      Line := Trim(ContactsList[i]);
      if (Line = '') or (Line[1] = '#') then Continue;

      if ParseJID(Line, BuddyNick, Address) then
      begin
        PortNum := BAREV_DEFAULT_PORT;
        if Address[1] = '[' then
        begin
          Sep := Pos(']:', Address);
          if Sep = 0 then Continue;
          PortNum := StrToIntDef(Copy(Address, Sep + 2, MaxInt), -1);
          Address := Copy(Address, 2, Sep - 2);
        end else if BarevHost(Address) = '' then
        begin
          { Legacy port suffixes are unambiguous only for invalid IPv6 literals. }
          Sep := LastDelimiter(':', Address);
          if Sep = 0 then Continue;
          PortNum := StrToIntDef(Copy(Address, Sep + 1, MaxInt), -1);
          SetLength(Address, Sep - 1);
        end;
        if (PortNum > 0) and (PortNum <= High(Word)) then
          AddBuddy(BuddyNick, Address, PortNum);
      end;
    end;

    FContactsFile := FileName;
    Log('INFO', 'Loaded ' + IntToStr(FBuddies.Count) + ' contacts from ' + FileName);
    Result := True;
  finally
    ContactsList.Free;
  end;
end;

function TBarevClient.SaveContactsToFile(const FileName: string): Boolean;
var
  ContactsList: TStringList;
  i: Integer;
  Buddy: TBarevBuddy;
begin
  Result := False;

  ContactsList := TStringList.Create;
  try
    ContactsList.Add('# Barev Contacts');
    ContactsList.Add('# Format: nick@ipv6_address or nick@[ipv6_address]:port');
    ContactsList.Add('');

    for i := 0 to FBuddies.Count - 1 do
    begin
      Buddy := TBarevBuddy(FBuddies[i]);
      if Buddy.Port = BAREV_DEFAULT_PORT then
        ContactsList.Add(Buddy.JID)
      else
        ContactsList.Add(Buddy.Nick + '@[' + Buddy.IPv6Address + ']:' + IntToStr(Buddy.Port));
    end;

    ContactsList.SaveToFile(FileName);
    FContactsFile := FileName;
    Log('INFO', 'Saved ' + IntToStr(FBuddies.Count) + ' contacts to ' + FileName);
    Result := True;
  finally
    ContactsList.Free;
  end;
end;

function TBarevClient.ConnectToBuddy(const BuddyJID: string): Boolean;
var
  Buddy: TBarevBuddy;
  NewSocket: TSocket;
  Conn: TBarevConnection;
begin
  Result := False;

  Buddy := FindBuddyByJID(BuddyJID);
  if not Assigned(Buddy) then
  begin
    Log('ERROR', 'Buddy not found: ' + BuddyJID);
    Exit;
  end;

  if (Buddy.Pinned <> FRequirePins) or (BarevJID(FMyJID) = '') then Exit;
  // If already connected, nothing to do
  if Assigned(Buddy.Connection) then
  begin
    Log('WARN', 'Already connected to ' + BuddyJID);
    Exit(True);
  end;

  Log('INFO', 'Connecting to ' + Buddy.JID + ' at ' + Buddy.IPv6Address + ':' + IntToStr(Buddy.Port));

  NewSocket := FSocketManager.ConnectTo(Buddy.IPv6Address, Buddy.Port);
  if NewSocket < 0 then
  begin
    Log('ERROR', 'Failed to connect to ' + BuddyJID);
    Exit;
  end;

  // Create connection
  Conn := TBarevConnection.Create(Buddy, NewSocket, True, FMyJID, FSeed);
  Buddy.Connection := Conn;
  Buddy.LastActivity := Now;

  Conn.State := csStreamInit;
  TriggerConnectionState(Buddy, csStreamInit);

  Result := True;
end;

function TBarevClient.SendMessage(const BuddyJID, MessageText: string): Boolean;
begin
  Result := SendChatMessage(BuddyJID, MessageText, '', Default(TReplyReference));
end;

function TBarevClient.SendChatMessage(const BuddyJID, MessageText, WireID: string;
  const Reply: TReplyReference): Boolean;
var
  Buddy: TBarevBuddy;
  MessageXML: string;
begin
  Result := False;

  Buddy := FindBuddyByJID(BuddyJID);
  if not Assigned(Buddy) then
  begin
    Log('ERROR', 'Buddy not found: ' + BuddyJID);
    Exit;
  end;

  if not Assigned(Buddy.Connection) then
  begin
    Log('ERROR', 'Not connected to ' + BuddyJID);
    Exit;
  end;

  MessageXML := BuildChatMessage(FMyJID, Buddy.JID, MessageText, WireID, Reply);
  Result := SendToBuddy(Buddy, MessageXML);

  if Result then
    Log('INFO', 'Queued message to ' + BuddyJID)
  else
    Log('ERROR', 'Failed to send message to ' + BuddyJID);
end;

function TBarevClient.SendPresence(Status: TBuddyStatus; const StatusMessage: string): Boolean;
begin
  FMyStatus := Status;
  FMyStatusMessage := StatusMessage;
  Result := ResendPresence;
end;

function TBarevClient.ResendPresence: Boolean;
var
  i: Integer;
  Buddy: TBarevBuddy;
begin
  Result := True;

  for i := 0 to FBuddies.Count - 1 do
  begin
    Buddy := TBarevBuddy(FBuddies[i]);
    if Assigned(Buddy.Connection) and Buddy.Connection.Stream.Ready then
    begin
      if not SendPresenceToBuddy(Buddy.JID, FMyStatus, FMyStatusMessage) then
        Result := False;
    end;
  end;
end;

function TBarevClient.SendPresenceToBuddy(const BuddyJID: string;
  Status: TBuddyStatus; const StatusMessage: string): Boolean;
var
  Buddy: TBarevBuddy;
  PresenceXML: string;
  AvatarUpdate: string;
  InsertPos: Integer;
begin
  Result := False;

  Buddy := FindBuddyByJID(BuddyJID);
  if not Assigned(Buddy) or not Assigned(Buddy.Connection) then Exit;

  PresenceXML := BuildPresence(Buddy.JID, Status, StatusMessage);

  if Status <> bsOffline then
  begin
    AvatarUpdate := FAvatarManager.GenerateAvatarUpdate;
    if Assigned(FOnReactionReceived) and Buddy.Connection.Stream.Authenticated then
      AvatarUpdate := AvatarUpdate + BuildReactionCapabilities;
    InsertPos := Pos('</presence>', PresenceXML);
    if InsertPos > 0 then
      Insert(AvatarUpdate, PresenceXML, InsertPos);
  end;

  Result := SendToBuddy(Buddy, PresenceXML);

  if Result then
    Log('INFO', 'Sent presence to ' + BuddyJID + ': ' + StatusToString(Status))
  else
    Log('ERROR', 'Failed to send presence to ' + BuddyJID);
end;

end.
