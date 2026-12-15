unit BarevTLS;

{$mode objfpc}{$H+}

interface

uses SysUtils, Sockets;

const
  TLSWouldBlock = -2;
  TLSRecordLimit = 16384;

type
  TBarevKey = array[0..31] of Byte;
  EBarevTLS = class(Exception);

  { One session per connected socket. The caller owns the socket and must
    close it on failure. All operations run on the same event-loop thread. }
  TBarevTLS = class
  private
    FSocket: TSocket;
    FSSL: Pointer;
    FPin: TBarevKey;
    FVerified, FSentCert, FPeerCert, FInvalidCert: Boolean;
    FReady, FFailed, FClosed, FHandshakeWrite, FReadWrite, FWriteWrite: Boolean;
    FWriteBuffer: array[0..TLSRecordLimit - 1] of Byte;
    FWriteLength: Integer;
    FError: string;
    function Fail(const Reason: string): Integer;
    function IOResult(Code: Integer; var NeedWrite: Boolean): Integer;
    function GetWantsWrite: Boolean;
    function GetPending: Boolean;
    function GetAuthenticated: Boolean;
  public
    constructor Create(Socket: TSocket; Server: Boolean; const Seed, PeerPin: TBarevKey);
    destructor Destroy; override;
    { 1 = mutual TLS established, 0 = pending, -1 = terminal failure. }
    function Handshake: Integer;
    { Positive byte count, TLSWouldBlock, 0 for clean EOF, or -1 on failure.
      After a blocked write, retry with the same unconsumed prefix. }
    function Read(var Buffer; Count: Integer): Integer;
    function Write(const Buffer; Count: Integer): Integer;
    function Certificate: TBytes;
    property Authenticated: Boolean read GetAuthenticated;
    property WantsWrite: Boolean read GetWantsWrite;
    property Pending: Boolean read GetPending;
    property LastError: string read FError;
  end;

procedure GenerateSeed(out Seed: TBarevKey);
procedure ClearSeed(var Seed: TBarevKey);
function PublicKey(const Seed: TBarevKey): TBarevKey;
function Digest256(const Data; Count: SizeInt): TBarevKey;
function KeyHex(const Key: TBarevKey): string;
function Fingerprint(const Key: TBarevKey): string;
function ParseKey(const Hex: string; out Key: TBarevKey): Boolean;

implementation

uses BaseUnix, ctypes, BarevOpenSSL, BarevSocket;

var
  SocketMethod: Pointer;

function ErrorText: string;
var
  Code: culong;
  Text: array[0..255] of Char;
begin
  Code := ERR_get_error;
  if Code = 0 then Exit('TLS connection failed or ended without close_notify');
  ERR_error_string_n(Code, @Text[0], SizeOf(Text));
  Result := StrPas(@Text[0]);
end;

procedure Require(OK: Boolean);
begin
  if not OK then raise EBarevTLS.Create(ErrorText);
end;

procedure ClearSeed(var Seed: TBarevKey);
begin
  OPENSSL_cleanse(@Seed, SizeOf(Seed));
end;

procedure GenerateSeed(out Seed: TBarevKey);
begin
  ERR_clear_error;
  if RAND_priv_bytes(@Seed, SizeOf(Seed)) <> 1 then
  begin
    ClearSeed(Seed);
    raise EBarevTLS.Create(ErrorText);
  end;
end;

function PrivateKey(const Seed: TBarevKey): Pointer;
begin
  Result := EVP_PKEY_new_raw_private_key(NID_ED25519, nil, @Seed, SizeOf(Seed));
  Require(Result <> nil);
end;

function PublicKey(const Seed: TBarevKey): TBarevKey;
var
  Key: Pointer;
  Size: csize_t;
begin
  ERR_clear_error;
  Key := PrivateKey(Seed);
  try
    Size := SizeOf(Result);
    Require((EVP_PKEY_get_raw_public_key(Key, @Result, Size) = 1) and
      (Size = SizeOf(Result)));
  finally
    EVP_PKEY_free(Key);
  end;
end;

function Digest256(const Data; Count: SizeInt): TBarevKey;
begin
  Require(SHA256(@Data, Count, @Result) <> nil);
end;

function KeyHex(const Key: TBarevKey): string;
var
  I: Integer;
begin
  Result := '';
  for I := Low(Key) to High(Key) do
    Result := Result + LowerCase(IntToHex(Key[I], 2));
end;

function Fingerprint(const Key: TBarevKey): string;
begin
  Result := 'SHA256:' + KeyHex(Digest256(Key, SizeOf(Key)));
end;

function ParseKey(const Hex: string; out Key: TBarevKey): Boolean;
var
  I: Integer;
begin
  Result := False;
  FillChar(Key, SizeOf(Key), 0);
  if Length(Hex) <> 2 * SizeOf(Key) then Exit;
  for I := 1 to Length(Hex) do
    if not (Hex[I] in ['0'..'9', 'a'..'f', 'A'..'F']) then Exit;
  for I := Low(Key) to High(Key) do
    Key[I] := StrToInt('$' + Copy(Hex, 2 * I + 1, 2));
  Result := True;
end;

procedure InstallIdentity(Ctx: Pointer; const Seed: TBarevKey);
var
  Key, Cert, Name: Pointer;
  Serial: QWord;
begin
  Key := PrivateKey(Seed);
  Cert := X509_new;
  try
    Require(Cert <> nil);
    Require(RAND_priv_bytes(@Serial, SizeOf(Serial)) = 1);
    Require(ASN1_INTEGER_set_uint64(X509_get_serialNumber(Cert), Serial or 1) = 1);
    Require(X509_set_version(Cert, 2) = 1);
    Require(X509_gmtime_adj(X509_getm_notBefore(Cert), 0) <> nil);
    Require(X509_gmtime_adj(X509_getm_notAfter(Cert), 365 * 86400) <> nil);
    Require(X509_set_pubkey(Cert, Key) = 1);
    Name := X509_get_subject_name(Cert);
    Require((Name <> nil) and
      (X509_NAME_add_entry_by_txt(Name, 'CN', MBSTRING_ASC, 'barev', -1, -1, 0) = 1));
    Require(X509_set_issuer_name(Cert, Name) = 1);
    Require(X509_sign(Cert, Key, nil) > 0);
    Require(SSL_CTX_use_certificate(Ctx, Cert) = 1);
    Require(SSL_CTX_use_PrivateKey(Ctx, Key) = 1);
    Require(SSL_CTX_check_private_key(Ctx) = 1);
  finally
    X509_free(Cert);
    EVP_PKEY_free(Key);
  end;
end;

function VerifyPeer(Store, Arg: Pointer): cint; cdecl;
var
  Session: TBarevTLS;
  Cert, Key: Pointer;
  Raw: TBarevKey;
  Size: csize_t;
begin
  Session := TBarevTLS(Arg);
  Result := 0;
  Cert := X509_STORE_CTX_get0_cert(Store);
  if (Cert = nil) or Session.FInvalidCert or not Session.FPeerCert then Exit;
  Key := X509_get0_pubkey(Cert);
  Size := SizeOf(Raw);
  { Only this connection's pinned, self-signed leaf may be a trust anchor.
    OpenSSL still checks times, critical extensions and TLS role constraints. }
  if (Key <> nil) and (EVP_PKEY_is_a(Key, 'ED25519') = 1) and
     (EVP_PKEY_get_raw_public_key(Key, @Raw, Size) = 1) and (Size = SizeOf(Raw)) and
     (CRYPTO_memcmp(@Raw, @Session.FPin, Size) = 0) and
     (X509_get_signature_nid(Cert) = NID_ED25519) and (X509_self_signed(Cert, 1) = 1) and
     (X509_STORE_add_cert(X509_STORE_CTX_get0_store(Store), Cert) = 1) and
     (X509_verify_cert(Store) = 1) then
  begin
    Session.FVerified := True;
    Result := 1;
  end else
    X509_STORE_CTX_set_error(Store, X509_V_ERR_CERT_REJECTED);
end;

function UInt24(P: PByte): Cardinal; inline;
begin
  Result := (Cardinal(P[0]) shl 16) or (Cardinal(P[1]) shl 8) or P[2];
end;

procedure ObserveHandshake(Sent, Version, Kind: cint; Data: PByte;
  Size: csize_t; SSL, Arg: Pointer); cdecl;
var
  Session: TBarevTLS;
begin
  if (Kind <> SSL3_RT_HANDSHAKE) or (Size = 0) or (Data[0] <> SSL3_MT_CERTIFICATE) then Exit;
  Session := TBarevTLS(Arg);
  { TLS 1.3 Certificate: empty request context, one DER entry, no extensions.
    In client mode a successful handshake alone does not prove mutual auth. }
  if (Size < 14) or (Size > 32768) or (UInt24(Data + 1) <> Size - 4) or
     (Data[4] <> 0) or (UInt24(Data + 5) <> Size - 8) or
     (UInt24(Data + 8) <> Size - 13) or (Data[Size - 2] <> 0) or
     (Data[Size - 1] <> 0) then
    Session.FInvalidCert := True
  else if Sent <> 0 then Session.FSentCert := True
  else Session.FPeerCert := True;
end;

function Retryable: Boolean;
var
  E: Integer;
begin
  E := LastSocketError;
  Result := (E = ESysEAGAIN) or (E = ESysEWOULDBLOCK) or (E = ESysEINTR);
end;

function SocketRead(Bio, Data: Pointer; Size: cint): cint; cdecl;
begin
  BIO_clear_flags(Bio, BIO_FLAGS_RWS or BIO_FLAGS_SHOULD_RETRY);
  Result := SocketReadBytes(TBarevTLS(BIO_get_data(Bio)).FSocket, Data, Size);
  if (Result < 0) and Retryable then
    BIO_set_flags(Bio, BIO_FLAGS_READ or BIO_FLAGS_SHOULD_RETRY);
end;

function SocketWrite(Bio, Data: Pointer; Size: cint): cint; cdecl;
begin
  BIO_clear_flags(Bio, BIO_FLAGS_RWS or BIO_FLAGS_SHOULD_RETRY);
  Result := SocketWriteBytes(TBarevTLS(BIO_get_data(Bio)).FSocket, Data, Size);
  if (Result < 0) and Retryable then
    BIO_set_flags(Bio, BIO_FLAGS_WRITE or BIO_FLAGS_SHOULD_RETRY);
end;

function SocketControl(Bio: Pointer; Cmd: cint; Value: clong; Data: Pointer): clong; cdecl;
begin
  case Cmd of
    BIO_CTRL_FLUSH: Result := 1;
    BIO_C_GET_FD:
      begin
        Result := TBarevTLS(BIO_get_data(Bio)).FSocket;
        if Data <> nil then Pcint(Data)^ := Result;
      end;
  else
    Result := 0;
  end;
end;

function CreateSocketMethod: Pointer;
begin
  Result := BIO_meth_new(BIO_get_new_index or BIO_TYPE_SOURCE_SINK, 'Barev socket');
  Require(Result <> nil);
  try
    Require(BIO_meth_set_read(Result, @SocketRead) = 1);
    Require(BIO_meth_set_write(Result, @SocketWrite) = 1);
    Require(BIO_meth_set_ctrl(Result, @SocketControl) = 1);
  except
    BIO_meth_free(Result);
    raise;
  end;
end;

constructor TBarevTLS.Create(Socket: TSocket; Server: Boolean; const Seed, PeerPin: TBarevKey);
var
  Flags, Mode: cint;
  Ctx, Bio: Pointer;
begin
  inherited Create;
  FSocket := Socket;
  FPin := PeerPin;
  Flags := fpFcntl(Socket, F_GETFL, 0);
  if (Flags < 0) or (fpFcntl(Socket, F_SETFL, Flags or O_NONBLOCK) < 0) then
    raise EBarevTLS.Create('Cannot enable nonblocking socket I/O');
  {$ifdef darwin}
  Flags := 1;
  if fpSetSockOpt(Socket, SOL_SOCKET, SO_NOSIGPIPE, @Flags, SizeOf(Flags)) <> 0 then
    raise EBarevTLS.Create('Cannot suppress socket SIGPIPE');
  {$endif}
  ERR_clear_error;
  Ctx := SSL_CTX_new(TLS_method);
  Require(Ctx <> nil);
  try
    Require(SSL_CTX_ctrl(Ctx, SSL_CTRL_SET_MIN_PROTO_VERSION, TLS1_3_VERSION, nil) = 1);
    Require(SSL_CTX_ctrl(Ctx, SSL_CTRL_SET_MAX_PROTO_VERSION, TLS1_3_VERSION, nil) = 1);
    Require(SSL_CTX_set_ciphersuites(Ctx, 'TLS_AES_128_GCM_SHA256') = 1);
    Require(SSL_CTX_ctrl(Ctx, SSL_CTRL_SET_GROUPS_LIST, 0, PChar('X25519:P-256')) = 1);
    Require(SSL_CTX_ctrl(Ctx, SSL_CTRL_SET_SIGALGS_LIST, 0, PChar('ed25519')) = 1);
    Require(SSL_CTX_set_num_tickets(Ctx, 0) = 1);
    SSL_CTX_ctrl(Ctx, SSL_CTRL_SET_SESS_CACHE_MODE, 0, nil);
    SSL_CTX_ctrl(Ctx, SSL_CTRL_SET_MAX_CERT_LIST, 32768, nil);
    InstallIdentity(Ctx, Seed);
    Mode := SSL_VERIFY_PEER;
    if Server then Mode := Mode or SSL_VERIFY_FAIL_IF_NO_PEER_CERT;
    SSL_CTX_set_verify(Ctx, Mode, nil);
    SSL_CTX_set_cert_verify_callback(Ctx, @VerifyPeer, Self);
    SSL_CTX_set_msg_callback(Ctx, @ObserveHandshake);
    SSL_CTX_ctrl(Ctx, SSL_CTRL_SET_MSG_CALLBACK_ARG, 0, Self);
    FSSL := SSL_new(Ctx);
    Require(FSSL <> nil);
  finally
    SSL_CTX_free(Ctx);
  end;
  Bio := BIO_new(SocketMethod);
  Require(Bio <> nil);
  BIO_set_data(Bio, Self);
  BIO_set_init(Bio, 1);
  SSL_set_bio(FSSL, Bio, Bio);
  if Server then SSL_set_accept_state(FSSL) else SSL_set_connect_state(FSSL);
end;

destructor TBarevTLS.Destroy;
begin
  SSL_free(FSSL);
  OPENSSL_cleanse(@FWriteBuffer, SizeOf(FWriteBuffer));
  inherited;
end;

function TBarevTLS.Certificate: TBytes;
var
  Cert: Pointer;
  Size: Integer;
  P: PByte;
begin
  Result := nil;
  Cert := SSL_get_certificate(FSSL);
  Size := i2d_X509(Cert, nil);
  Require(Size > 0);
  SetLength(Result, Size);
  P := @Result[0];
  Require(i2d_X509(Cert, @P) = Size);
end;

function TBarevTLS.Fail(const Reason: string): Integer;
begin
  FFailed := True;
  FError := Reason;
  Result := -1;
end;

function TBarevTLS.IOResult(Code: Integer; var NeedWrite: Boolean): Integer;
var
  Error: Integer;
begin
  NeedWrite := False;
  if Code > 0 then Exit(Code);
  Error := SSL_get_error(FSSL, Code);
  case Error of
    SSL_ERROR_WANT_READ, SSL_ERROR_WANT_WRITE:
      begin
        NeedWrite := Error = SSL_ERROR_WANT_WRITE;
        Result := TLSWouldBlock;
      end;
    SSL_ERROR_ZERO_RETURN:
      begin
        FClosed := True;
        Result := 0;
      end;
  else
    Result := Fail(ErrorText);
  end;
end;

function TBarevTLS.Handshake: Integer;
begin
  if FFailed or FClosed then Exit(-1);
  if FReady then Exit(1);
  ERR_clear_error;
  Result := IOResult(SSL_do_handshake(FSSL), FHandshakeWrite);
  if Result = TLSWouldBlock then Exit(0);
  if Result < 0 then Exit;
  if (Result <> 1) or FInvalidCert or not FVerified or not FSentCert or not FPeerCert then
    Exit(Fail('Mutual Ed25519 authentication did not complete'));
  FReady := True;
end;

function TBarevTLS.GetAuthenticated: Boolean;
begin
  Result := FReady and not FClosed and not FFailed;
end;

function TBarevTLS.GetWantsWrite: Boolean;
begin
  Result := not FClosed and not FFailed and (FHandshakeWrite or FWriteWrite or FReadWrite);
end;

function TBarevTLS.GetPending: Boolean;
begin
  Result := Authenticated and (SSL_pending(FSSL) > 0);
end;

function TBarevTLS.Read(var Buffer; Count: Integer): Integer;
begin
  if FClosed then Exit(0);
  if not Authenticated or (Count <= 0) then Exit(-1);
  if Count > TLSRecordLimit then Count := TLSRecordLimit;
  ERR_clear_error;
  Result := IOResult(SSL_read(FSSL, @Buffer, Count), FReadWrite);
end;

function TBarevTLS.Write(const Buffer; Count: Integer): Integer;
begin
  if not Authenticated or (Count <= 0) then Exit(-1);
  if FWriteLength = 0 then
  begin
    if Count > TLSRecordLimit then Count := TLSRecordLimit;
    FWriteLength := Count;
    Move(Buffer, FWriteBuffer, Count);
  end else if (Count < FWriteLength) or not CompareMem(@Buffer, @FWriteBuffer, FWriteLength) then
    Exit(Fail('TLS write retry changed the pending bytes'));
  ERR_clear_error;
  Result := IOResult(SSL_write(FSSL, @FWriteBuffer, FWriteLength), FWriteWrite);
  if Result > 0 then
  begin
    OPENSSL_cleanse(@FWriteBuffer, FWriteLength);
    FWriteLength := 0;
  end;
end;

initialization
  SocketMethod := CreateSocketMethod;
finalization
  BIO_meth_free(SocketMethod);
end.
