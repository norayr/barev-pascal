program CryptTest;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads,{$endif}
  SysUtils, Classes, BarevCrypt;

procedure Check(OK: Boolean; const Detail: string);
begin
  if not OK then raise Exception.Create(Detail);
end;

function NewPath(const Suffix: string): string;
begin
  Result := GetTempFileName(GetTempDir, 'barev');
  DeleteFile(Result);
  Result := Result + Suffix;
end;

procedure WriteFile(const Path, Data: string);
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(Path, fmCreate, &600);
  try
    if Data <> '' then Stream.WriteBuffer(Data[1], Length(Data));
  finally
    Stream.Free;
  end;
end;

function ReadFile(const Path: string): string;
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(Path, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result, Stream.Size);
    if Stream.Size > 0 then Stream.ReadBuffer(Result[1], Stream.Size);
  finally
    Stream.Free;
  end;
end;

var
  PlainPath, EncryptedPath, DecryptedPath, TamperedPath: string;
  Plain, Encrypted, Decrypted: string;
  Failed: Boolean;
begin
  PlainPath := NewPath('.plain');
  EncryptedPath := NewPath('.encrypted');
  DecryptedPath := NewPath('.decrypted');
  TamperedPath := NewPath('.tampered');
  Plain := 'Barev backup test' + StringOfChar('x', 4096);
  try
    WriteFile(PlainPath, Plain);
    EncryptBackupFile(PlainPath, EncryptedPath, 'correct horse battery staple',
      BackupMinimumKDFIterations);
    Encrypted := ReadFile(EncryptedPath);
    Check((Length(Encrypted) > Length(Plain)) and
      (Pos(Plain, Encrypted) = 0), 'encrypted envelope');
    DecryptBackupFile(EncryptedPath, DecryptedPath, 'correct horse battery staple');
    Decrypted := ReadFile(DecryptedPath);
    Check(Decrypted = Plain, 'decrypted contents');

    Failed := False;
    try
      DecryptBackupFile(EncryptedPath, DecryptedPath, 'wrong password');
    except
      on E: EBarevCrypt do Failed := True;
    end;
    Check(Failed, 'wrong password');

    Encrypted[Length(Encrypted) - 20] := Chr(Ord(Encrypted[Length(Encrypted) - 20]) xor 1);
    WriteFile(TamperedPath, Encrypted);
    Failed := False;
    try
      DecryptBackupFile(TamperedPath, DecryptedPath, 'correct horse battery staple');
    except
      on E: EBarevCrypt do Failed := True;
    end;
    Check(Failed, 'tampered ciphertext');
  finally
    DeleteFile(PlainPath);
    DeleteFile(EncryptedPath);
    DeleteFile(DecryptedPath);
    DeleteFile(TamperedPath);
    DeleteFile(EncryptedPath + '.tmp');
    DeleteFile(DecryptedPath + '.tmp');
  end;
  WriteLn('Encrypted backup checks passed');
end.
