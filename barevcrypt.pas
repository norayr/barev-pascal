unit BarevCrypt;

{$mode objfpc}{$H+}

interface

uses SysUtils;

const
  BackupKDFIterations = 600000;
  BackupMinimumKDFIterations = 100000;
  BackupMaximumKDFIterations = 2000000;
  BackupMaximumSize = Int64(2) * 1024 * 1024 * 1024;

type
  EBarevCrypt = class(Exception);

{ Encrypts a file into a versioned, password-authenticated envelope. The
  envelope uses PBKDF2-HMAC-SHA256 and AES-256-GCM. }
procedure EncryptBackupFile(const InputFile, OutputFile, Password: string;
  Iterations: Cardinal = BackupKDFIterations);

{ Decrypts and authenticates a backup envelope. }
procedure DecryptBackupFile(const InputFile, OutputFile, Password: string);

implementation

uses Classes, BaseUnix, BarevOpenSSL;

const
  EnvelopeMagic = 'BAREVENC';
  EnvelopeVersion = 1;
  KDFPBKDF2SHA256 = 1;
  CipherAES256GCM = 1;
  SaltSize = 16;
  NonceSize = 12;
  TagSize = 16;
  KeySize = 32;
  FixedHeaderSize = 56;
  PrefixSize = FixedHeaderSize + SaltSize + NonceSize;
  ChunkSize = 65536;

type
  TBytes32 = array[0..31] of Byte;

function OpenSSLError: string;
var
  Code: culong;
  Text: array[0..255] of Char;
begin
  Code := ERR_get_error;
  if Code = 0 then Exit('OpenSSL encryption failed');
  ERR_error_string_n(Code, @Text[0], SizeOf(Text));
  Result := StrPas(@Text[0]);
end;

procedure RequireOpenSSL(OK: Boolean);
begin
  if not OK then raise EBarevCrypt.Create(OpenSSLError);
end;

procedure PutU32(var Data: TBytes; Offset: Integer; Value: LongWord);
begin
  Data[Offset] := Byte(Value and $ff);
  Data[Offset + 1] := Byte((Value shr 8) and $ff);
  Data[Offset + 2] := Byte((Value shr 16) and $ff);
  Data[Offset + 3] := Byte((Value shr 24) and $ff);
end;

procedure PutU64(var Data: TBytes; Offset: Integer; Value: QWord);
var
  I: Integer;
begin
  for I := 0 to 7 do
    Data[Offset + I] := Byte((Value shr (I * 8)) and $ff);
end;

function GetU32(const Data: TBytes; Offset: Integer): LongWord;
begin
  Result := LongWord(Data[Offset]) or
    (LongWord(Data[Offset + 1]) shl 8) or
    (LongWord(Data[Offset + 2]) shl 16) or
    (LongWord(Data[Offset + 3]) shl 24);
end;

function GetU64(const Data: TBytes; Offset: Integer): QWord;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 7 do
    Result := Result or (QWord(Data[Offset + I]) shl (I * 8));
end;

procedure PasswordBytes(const Password: string; out Bytes: TBytes);
var
  Length_: Integer;
begin
  Length_ := Length(Password);
  if (Length_ < 8) or (Length_ > 1024) or (Pos(#0, Password) <> 0) then
    raise EBarevCrypt.Create('Use a password of at least 8 characters');
  SetLength(Bytes, Length_);
  if Length_ > 0 then Move(Password[1], Bytes[0], Length_);
end;

procedure DeriveKey(const Password: string; const Salt: TBytes;
  Iterations: Cardinal; out Key: TBytes);
var
  PasswordData: TBytes;
begin
  PasswordBytes(Password, PasswordData);
  SetLength(Key, KeySize);
  try
    RequireOpenSSL(PKCS5_PBKDF2_HMAC(PChar(@PasswordData[0]),
      Length(PasswordData), @Salt[0], Length(Salt), Iterations,
      EVP_sha256(), KeySize, @Key[0]) = 1);
  finally
    if Length(PasswordData) > 0 then
      OPENSSL_cleanse(@PasswordData[0], Length(PasswordData));
    SetLength(PasswordData, 0);
  end;
end;

procedure RandomBytes(out Data: TBytes; Size: Integer);
begin
  SetLength(Data, Size);
  if Length(Data) > 0 then
    RequireOpenSSL(RAND_bytes(@Data[0], Length(Data)) = 1);
end;

procedure EncryptBackupFile(const InputFile, OutputFile, Password: string;
  Iterations: Cardinal);
var
  Input, Output: TFileStream;
  Context: Pointer;
  Header, AAD: TBytes;
  Salt, Nonce, Tag: TBytes;
  Key: TBytes;
  Chunk: array[0..ChunkSize - 1] of Byte;
  OutputBuffer: array[0..ChunkSize + 15] of Byte;
  Count, OutputLength, FinalLength: Integer;
  TempFile: string;
begin
  if (InputFile = '') or (OutputFile = '') or (ExpandFileName(InputFile) = ExpandFileName(OutputFile)) then
    raise EBarevCrypt.Create('Invalid backup file path');
  if (Iterations < BackupMinimumKDFIterations) or
    (Iterations > BackupMaximumKDFIterations) then
    raise EBarevCrypt.Create('Invalid password derivation cost');
  if not FileExists(InputFile) then raise EBarevCrypt.Create('Missing backup source');
  Input := TFileStream.Create(InputFile, fmOpenRead or fmShareDenyWrite);
  TempFile := OutputFile + '.tmp';
  DeleteFile(TempFile);
  DeleteFile(OutputFile);
  Output := TFileStream.Create(TempFile, fmCreate, &600);
  Context := nil;
  SetLength(Header, PrefixSize);
  SetLength(AAD, PrefixSize);
  SetLength(Salt, SaltSize);
  SetLength(Nonce, NonceSize);
  SetLength(Tag, TagSize);
  SetLength(Key, KeySize);
  try
    if (Input.Size < 1) or (Input.Size > BackupMaximumSize) then
      raise EBarevCrypt.Create('Invalid backup size');
    RandomBytes(Salt, SaltSize);
    RandomBytes(Nonce, NonceSize);
    DeriveKey(Password, Salt, Iterations, Key);
    Move(EnvelopeMagic[1], Header[0], 8);
    PutU32(Header, 8, EnvelopeVersion);
    PutU32(Header, 12, KDFPBKDF2SHA256);
    PutU32(Header, 16, CipherAES256GCM);
    PutU32(Header, 20, Iterations);
    PutU32(Header, 24, SaltSize);
    PutU32(Header, 28, NonceSize);
    PutU32(Header, 32, TagSize);
    PutU32(Header, 36, 0);
    PutU64(Header, 40, QWord(Input.Size));
    PutU64(Header, 48, 0);
    Move(Salt[0], Header[FixedHeaderSize], SaltSize);
    Move(Nonce[0], Header[FixedHeaderSize + SaltSize], NonceSize);
    Move(Header[0], AAD[0], PrefixSize);
    Output.WriteBuffer(Header[0], Length(Header));

    ERR_clear_error;
    Context := EVP_CIPHER_CTX_new;
    RequireOpenSSL(Context <> nil);
    RequireOpenSSL(EVP_EncryptInit_ex(Context, EVP_aes_256_gcm(), nil, nil, nil) = 1);
    RequireOpenSSL(EVP_CIPHER_CTX_ctrl(Context, EVP_CTRL_GCM_SET_IVLEN,
      NonceSize, nil) = 1);
    RequireOpenSSL(EVP_EncryptInit_ex(Context, nil, nil, @Key[0], @Nonce[0]) = 1);
    OutputLength := 0;
    RequireOpenSSL(EVP_EncryptUpdate(Context, nil, OutputLength,
      @AAD[0], Length(AAD)) = 1);
    while Input.Position < Input.Size do
    begin
      Count := Input.Read(Chunk, SizeOf(Chunk));
      if Count <= 0 then raise EBarevCrypt.Create('Cannot read backup source');
      OutputLength := 0;
      RequireOpenSSL(EVP_EncryptUpdate(Context, @OutputBuffer[0], OutputLength,
        @Chunk[0], Count) = 1);
      if OutputLength > 0 then Output.WriteBuffer(OutputBuffer[0], OutputLength);
    end;
    FinalLength := 0;
    RequireOpenSSL(EVP_EncryptFinal_ex(Context, @OutputBuffer[0], FinalLength) = 1);
    if FinalLength > 0 then Output.WriteBuffer(OutputBuffer[0], FinalLength);
    RequireOpenSSL(EVP_CIPHER_CTX_ctrl(Context, EVP_CTRL_GCM_GET_TAG,
      TagSize, @Tag[0]) = 1);
    Output.WriteBuffer(Tag[0], TagSize);
    Output.Free;
    Output := nil;
    Input.Free;
    Input := nil;
    EVP_CIPHER_CTX_free(Context);
    Context := nil;
    if fpChmod(TempFile, &600) <> 0 then
      raise EBarevCrypt.Create('Cannot protect encrypted backup');
    if not RenameFile(TempFile, OutputFile) then
      raise EBarevCrypt.Create('Cannot finish encrypted backup (' +
        IntToStr(fpGetErrNo) + ')');
  except
    if Output <> nil then Output.Free;
    if Input <> nil then Input.Free;
    if Context <> nil then EVP_CIPHER_CTX_free(Context);
    DeleteFile(TempFile);
    if Length(Key) > 0 then
    begin
      OPENSSL_cleanse(@Key[0], Length(Key));
      SetLength(Key, 0);
    end;
    raise;
  end;
  if Length(Key) > 0 then
  begin
    OPENSSL_cleanse(@Key[0], Length(Key));
    SetLength(Key, 0);
  end;
  if Length(Salt) > 0 then OPENSSL_cleanse(@Salt[0], Length(Salt));
end;

procedure DecryptBackupFile(const InputFile, OutputFile, Password: string);
var
  Input, Output: TFileStream;
  Context: Pointer;
  Header, AAD, Salt, Nonce, Tag: TBytes;
  Key: TBytes;
  Chunk: array[0..ChunkSize - 1] of Byte;
  OutputBuffer: array[0..ChunkSize + 15] of Byte;
  Count, OutputLength, FinalLength: Integer;
  Iterations: LongWord;
  CipherLength, CipherEnd: QWord;
  Remaining: Int64;
  TempFile: string;
begin
  if (InputFile = '') or (OutputFile = '') or (ExpandFileName(InputFile) = ExpandFileName(OutputFile)) then
    raise EBarevCrypt.Create('Invalid backup file path');
  if not FileExists(InputFile) then raise EBarevCrypt.Create('Missing backup file');
  Input := TFileStream.Create(InputFile, fmOpenRead or fmShareDenyWrite);
  TempFile := OutputFile + '.tmp';
  DeleteFile(TempFile);
  DeleteFile(OutputFile);
  Output := TFileStream.Create(TempFile, fmCreate, &600);
  Context := nil;
  SetLength(Header, PrefixSize);
  SetLength(AAD, PrefixSize);
  SetLength(Salt, SaltSize);
  SetLength(Nonce, NonceSize);
  SetLength(Tag, TagSize);
  SetLength(Key, KeySize);
  try
    Input.ReadBuffer(Header[0], Length(Header));
    if not CompareMem(@Header[0], @EnvelopeMagic[1], 8) then
      raise EBarevCrypt.Create('Not a Barev backup');
    if (GetU32(Header, 8) <> EnvelopeVersion) or
      (GetU32(Header, 12) <> KDFPBKDF2SHA256) or
      (GetU32(Header, 16) <> CipherAES256GCM) then
      raise EBarevCrypt.Create('Unsupported backup format');
    Iterations := GetU32(Header, 20);
    if (Iterations < BackupMinimumKDFIterations) or
      (Iterations > BackupMaximumKDFIterations) then
      raise EBarevCrypt.Create('Invalid password derivation cost');
    if (GetU32(Header, 24) <> SaltSize) or
      (GetU32(Header, 28) <> NonceSize) or
      (GetU32(Header, 32) <> TagSize) or (GetU32(Header, 36) <> 0) then
      raise EBarevCrypt.Create('Invalid backup header');
    CipherLength := GetU64(Header, 40);
    if (GetU64(Header, 48) <> 0) or (CipherLength < 1) or
      (CipherLength > BackupMaximumSize) then
      raise EBarevCrypt.Create('Invalid backup size');
    CipherEnd := Int64(PrefixSize) + CipherLength;
    if Input.Size <> CipherEnd + TagSize then
      raise EBarevCrypt.Create('Truncated backup file');
    Move(Header[FixedHeaderSize], Salt[0], SaltSize);
    Move(Header[FixedHeaderSize + SaltSize], Nonce[0], NonceSize);
    Move(Header[0], AAD[0], PrefixSize);
    DeriveKey(Password, Salt, Iterations, Key);

    ERR_clear_error;
    Context := EVP_CIPHER_CTX_new;
    RequireOpenSSL(Context <> nil);
    RequireOpenSSL(EVP_DecryptInit_ex(Context, EVP_aes_256_gcm(), nil, nil, nil) = 1);
    RequireOpenSSL(EVP_CIPHER_CTX_ctrl(Context, EVP_CTRL_GCM_SET_IVLEN,
      NonceSize, nil) = 1);
    RequireOpenSSL(EVP_DecryptInit_ex(Context, nil, nil, @Key[0], @Nonce[0]) = 1);
    OutputLength := 0;
    RequireOpenSSL(EVP_DecryptUpdate(Context, nil, OutputLength,
      @AAD[0], Length(AAD)) = 1);
    while Input.Position < CipherEnd do
    begin
      Remaining := CipherEnd - Input.Position;
      if Remaining > SizeOf(Chunk) then Remaining := SizeOf(Chunk);
      Count := Input.Read(Chunk, Remaining);
      if Count <= 0 then raise EBarevCrypt.Create('Truncated backup file');
      OutputLength := 0;
      RequireOpenSSL(EVP_DecryptUpdate(Context, @OutputBuffer[0], OutputLength,
        @Chunk[0], Count) = 1);
      if OutputLength > 0 then Output.WriteBuffer(OutputBuffer[0], OutputLength);
    end;
    Input.ReadBuffer(Tag[0], TagSize);
    RequireOpenSSL(EVP_CIPHER_CTX_ctrl(Context, EVP_CTRL_GCM_SET_TAG,
      TagSize, @Tag[0]) = 1);
    FinalLength := 0;
    if EVP_DecryptFinal_ex(Context, @OutputBuffer[0], FinalLength) <> 1 then
    begin
      ERR_clear_error;
      raise EBarevCrypt.Create('Wrong password or damaged backup');
    end;
    if FinalLength > 0 then Output.WriteBuffer(OutputBuffer[0], FinalLength);
    Output.Free;
    Output := nil;
    Input.Free;
    Input := nil;
    EVP_CIPHER_CTX_free(Context);
    Context := nil;
    if fpChmod(TempFile, &600) <> 0 then
      raise EBarevCrypt.Create('Cannot protect decrypted backup');
    if not RenameFile(TempFile, OutputFile) then
      raise EBarevCrypt.Create('Cannot finish decrypted backup');
  except
    if Output <> nil then Output.Free;
    if Input <> nil then Input.Free;
    if Context <> nil then EVP_CIPHER_CTX_free(Context);
    DeleteFile(TempFile);
    if Length(Key) > 0 then
    begin
      OPENSSL_cleanse(@Key[0], Length(Key));
      SetLength(Key, 0);
    end;
    raise;
  end;
  if Length(Key) > 0 then
  begin
    OPENSSL_cleanse(@Key[0], Length(Key));
    SetLength(Key, 0);
  end;
  if Length(Salt) > 0 then OPENSSL_cleanse(@Salt[0], Length(Salt));
end;

end.
