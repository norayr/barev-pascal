{
  Barev Protocol - Basic Types and Constants
  A simplified peer-to-peer XMPP protocol for Yggdrasil networks
}

unit BarevTypes;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Sockets, BarevStream, BarevTLS;

const
  { Protocol constants }
  BAREV_VERSION = '0.1';
  BAREV_DEFAULT_PORT = 1337;
  BAREV_DEFAULT_PORT_STR = '1337';

  { Timing constants }
  PING_INTERVAL = 30;         // Send ping every 30 seconds
  PING_TIMEOUT = 10;          // Wait 10 seconds for response
  MAX_PING_FAILURES = 3;      // Mark offline after 3 consecutive failures
  RECONNECT_INTERVAL = 5;     // Try to reconnect every 5 seconds

  { Buffer sizes }
  RECV_BUFFER_SIZE = 4096;
  SEND_BUFFER_SIZE = 4096;

  { XML constants }
  XML_HEADER = '<?xml version="1.0" encoding="UTF-8" ?>';
  STREAM_NAMESPACE = 'http://etherx.jabber.org/streams';
  JABBER_CLIENT_NS = 'jabber:client';
  PING_NAMESPACE = 'urn:xmpp:ping';
  VCARD_NAMESPACE = 'vcard-temp';
  VCARD_UPDATE_NAMESPACE = 'vcard-temp:x:update';
  CHATSTATES_NAMESPACE = 'http://jabber.org/protocol/chatstates';

type
  { Connection state }
  TConnectionState = (
    csDisconnected,
    csConnecting,
    csStreamInit,          // Waiting for stream headers
    csAuthenticated,       // Pinned TLS and SASL EXTERNAL completed
    csOnline               // Legacy chat stream
  );

  { Buddy status }
  TBuddyStatus = (
    bsOffline,
    bsAvailable,
    bsAway,
    bsExtendedAway,
    bsDoNotDisturb
  );

  { Message type }
  TMessageType = (
    mtChat,
    mtGroupChat,
    mtHeadline,
    mtError
  );

type
  { Forward declarations }
  TBarevBuddy = class;
  TBarevConnection = class;
  //TBarevClient = class;

  { Event handlers }
  TBuddyStatusEvent = procedure(Buddy: TBarevBuddy; OldStatus, NewStatus: TBuddyStatus) of object;
  TMessageReceivedEvent = procedure(Buddy: TBarevBuddy; const MessageText: string) of object;
  TConnectionStateEvent = procedure(Buddy: TBarevBuddy; State: TConnectionState) of object;
  TLogEvent = procedure(const LogLevel, Message: string) of object;

  { Buddy information }
  TBarevBuddy = class
  private
    FNick: string;
    FIPv6Address: string;
    FPort: Word;
    FJID: string;              // Full JID: nick@ipv6_address
    FStatus: TBuddyStatus;
    FStatusMessage: string;
    FConnection: TBarevConnection;
    FPin: TBarevKey;
    FPinned: Boolean;
    FLastActivity: TDateTime;
    FPingFailures: Integer;
    FAvatarHash: string;       // SHA1 hash of avatar
    FAvatarData: string;       // Base64 encoded avatar image data
    FAvatarMimeType: string;   // MIME type of avatar (e.g., image/png)
    FAvatarPath: string;       // Local filesystem path to saved avatar
  public
    AvatarPreview: string;
    constructor Create(const ANick, AIPv6: string; APort: Word = BAREV_DEFAULT_PORT);
    destructor Destroy; override;
    procedure PinKey(const Key: TBarevKey);

    property Nick: string read FNick;
    property IPv6Address: string read FIPv6Address;
    property Port: Word read FPort;
    property JID: string read FJID;
    property Status: TBuddyStatus read FStatus write FStatus;
    property StatusMessage: string read FStatusMessage write FStatusMessage;
    property Connection: TBarevConnection read FConnection write FConnection;
    property Pinned: Boolean read FPinned;
    property Pin: TBarevKey read FPin;
    property LastActivity: TDateTime read FLastActivity write FLastActivity;
    property PingFailures: Integer read FPingFailures write FPingFailures;
    property AvatarHash: string read FAvatarHash write FAvatarHash;
    property AvatarData: string read FAvatarData write FAvatarData;
    property AvatarMimeType: string read FAvatarMimeType write FAvatarMimeType;
    property AvatarPath: string read FAvatarPath write FAvatarPath;
  end;

  { Connection to a single buddy }
  TBarevConnection = class
  private
    FSocket: TSocket;
    FBuddy: TBarevBuddy;
    FState: TConnectionState;
    FStream: TBarevStream;
    FLastPingID: string;
    FLastPingTime: TDateTime;
    FWeInitiated: Boolean;     // Did we initiate this connection?
  public
    AvatarID, ExpectedPhoto: string;
    AvatarDeadline, TypingUntil, PauseAt, RepeatAt: QWord;
    constructor Create(ABuddy: TBarevBuddy; ASocket: TSocket; AWeInitiated: Boolean;
      const LocalJID: string; const Seed: TBarevKey);
    destructor Destroy; override;

    property Socket: TSocket read FSocket;
    property Buddy: TBarevBuddy read FBuddy;
    property State: TConnectionState read FState write FState;
    property Stream: TBarevStream read FStream;
    property LastPingID: string read FLastPingID write FLastPingID;
    property LastPingTime: TDateTime read FLastPingTime write FLastPingTime;
    property WeInitiated: Boolean read FWeInitiated;
  end;

{ Helper functions }
function StatusToString(Status: TBuddyStatus): string;
function StringToStatus(const StatusStr: string): TBuddyStatus;
function GenerateID(const Prefix: string = ''): string;
function IsYggdrasilAddress(const Address: string): Boolean;
function ParseJID(const JID: string; out Nick, Address: string): Boolean;
function NormalizeIPv6(const S: string): string;
function ComputeSHA1Hash(const Data: string): string;

implementation

uses
  DateUtils, SHA1, BarevAddress;

function NormalizeIPv6(const S: string): string;
begin
  Result := BarevHost(S);
end;

{ TBarevBuddy }

constructor TBarevBuddy.Create(const ANick, AIPv6: string; APort: Word);
begin
  inherited Create;
  FNick := ANick;
  FIPv6Address := NormalizeIPv6(AIPv6);
  FPort := APort;
  FJID := ANick + '@' + FIPv6Address;  // Use normalized IPv6 for JID
  FStatus := bsOffline;
  FStatusMessage := '';
  FConnection := nil;
  FLastActivity := Now;
  FPingFailures := 0;
  FAvatarHash := '';
  FAvatarData := '';
  FAvatarMimeType := '';
  FAvatarPath := '';
end;

destructor TBarevBuddy.Destroy;
begin
  if Assigned(FConnection) then
    FreeAndNil(FConnection);
  inherited;
end;

procedure TBarevBuddy.PinKey(const Key: TBarevKey);
begin
  if Assigned(FConnection) then
    raise EBarevTLS.Create('Disconnect before changing a contact key');
  FPin := Key;
  FPinned := True;
end;

{ TBarevConnection }

constructor TBarevConnection.Create(ABuddy: TBarevBuddy; ASocket: TSocket; AWeInitiated: Boolean;
  const LocalJID: string; const Seed: TBarevKey);
begin
  inherited Create;
  FBuddy := ABuddy;
  FSocket := ASocket;
  FWeInitiated := AWeInitiated;
  FState := csConnecting;
  if ABuddy.Pinned then
    FStream := TBarevStream.CreatePinned(ASocket, not AWeInitiated, LocalJID,
      ABuddy.JID, Seed, ABuddy.Pin)
  else
    FStream := TBarevStream.Create(ASocket, not AWeInitiated, LocalJID, ABuddy.JID);
  FLastPingID := '';
  FLastPingTime := 0;
end;

destructor TBarevConnection.Destroy;
begin
  FStream.Free;
  if FSocket <> -1 then
  begin
    CloseSocket(FSocket);
    FSocket := -1;
  end;
  inherited;
end;

{ Helper functions }

function StatusToString(Status: TBuddyStatus): string;
begin
  case Status of
    bsOffline: Result := 'offline';
    bsAvailable: Result := 'available';
    bsAway: Result := 'away';
    bsExtendedAway: Result := 'xa';
    bsDoNotDisturb: Result := 'dnd';
  else
    Result := 'available';
  end;
end;

function StringToStatus(const StatusStr: string): TBuddyStatus;
begin
  if StatusStr = 'away' then
    Result := bsAway
  else if StatusStr = 'xa' then
    Result := bsExtendedAway
  else if StatusStr = 'dnd' then
    Result := bsDoNotDisturb
  else if StatusStr = 'offline' then
    Result := bsOffline
  else
    Result := bsAvailable;
end;

function GenerateID(const Prefix: string): string;
var
  Timestamp: Int64;
begin
  Timestamp := DateTimeToUnix(Now);
  if Prefix <> '' then
    Result := Prefix + '-' + IntToStr(Timestamp) + '-' + IntToStr(Random(10000))
  else
    Result := 'id-' + IntToStr(Timestamp) + '-' + IntToStr(Random(10000));
end;

function IsYggdrasilAddress(const Address: string): Boolean;
begin
  Result := BarevHost(Address) <> '';
end;

function ParseJID(const JID: string; out Nick, Address: string): Boolean;
var
  AtPos: Integer;
begin
  Result := False;
  Nick := '';
  Address := '';

  AtPos := Pos('@', JID);
  if AtPos <= 1 then Exit;  // @ not found or at beginning

  Nick := Copy(JID, 1, AtPos - 1);
  Address := Copy(JID, AtPos + 1, Length(JID));

  Result := (Nick <> '') and (Address <> '');
end;

function ComputeSHA1Hash(const Data: string): string;
var
  Digest: TSHA1Digest;
  i: Integer;
begin
  Result := '';
  if Data = '' then Exit;
  
  Digest := SHA1String(Data);
  
  // Convert to hex string
  Result := '';
  for i := 0 to 19 do
    Result := Result + LowerCase(IntToHex(Digest[i], 2));
end;

end.
