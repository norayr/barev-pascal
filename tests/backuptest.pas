program BackupTest;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads,{$endif}
  SysUtils, Classes, BaseUnix, Barev, BarevStore, BarevTLS, BarevAddress, BarevReactions;

const
  Peer = 'Անի@200::2';
  ContactKey = 'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a';
  Password = 'correct horse battery staple';

procedure Check(OK: Boolean; const Detail: string);
begin
  if not OK then raise Exception.Create(Detail);
end;

function NewDirectory: string;
begin
  Result := GetTempFileName(GetTempDir, 'barev');
  DeleteFile(Result);
  Check(fpMkDir(Result, &700) = 0, 'Cannot create temporary profile');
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

procedure Cleanup(const Directory: string);
var
  Entry: TSearchRec;
  Path: string;
begin
  if not DirectoryExists(Directory) then Exit;
  if FindFirst(IncludeTrailingPathDelimiter(Directory) + '*', faAnyFile, Entry) = 0 then
  try
    repeat
      if (Entry.Name <> '.') and (Entry.Name <> '..') then
      begin
        Path := IncludeTrailingPathDelimiter(Directory) + Entry.Name;
        if (Entry.Attr and faDirectory) <> 0 then Cleanup(Path)
        else DeleteFile(Path);
      end;
    until FindNext(Entry) <> 0;
  finally
    FindClose(Entry);
  end;
  RemoveDir(Directory);
end;

var
  SourceDirectory, TargetDirectory, FailedDirectory, BackupDirectory: string;
  BackupFile, ReceivedFile: string;
  Source, Target, Failed: TBarevStore;
  History: THistory;
  Rejected: Boolean;
  LocalKey, Original, Author: string;
begin
  SourceDirectory := NewDirectory;
  TargetDirectory := NewDirectory;
  FailedDirectory := NewDirectory;
  BackupDirectory := GetTempFileName(GetTempDir, 'barev');
  DeleteFile(BackupDirectory);
  Check(fpMkDir(BackupDirectory, &700) = 0, 'Cannot create temporary backup directory');
  BackupFile := IncludeTrailingPathDelimiter(BackupDirectory) + 'profile.barev';
  Source := TBarevStore.Create(SourceDirectory);
  Target := TBarevStore.Create(TargetDirectory);
  Failed := TBarevStore.Create(FailedDirectory);
  try
    Source.Setup('Անի😀@200::1', 49185);
    LocalKey := KeyHex(Source.Key);
    Source.Approve(Peer, ContactKey, '', 49186);
    Source.Receive(Peer, 'Backup message');
    Source.Enqueue(Peer, 'Original');
    History := Source.History(Peer);
    Source.ToggleReaction(Peer, History[0].ID, '👍');
    Check(Source.ReceiveReactions(Peer, History[0].WireID, DecodeReactions('🎉')),
      'stored remote reaction');
    Source.Enqueue(Peer, 'Reply', History[0].ID);
    Check(fpMkDir(Source.FileDir, &700) = 0, 'Cannot create downloads directory');
    ReceivedFile := IncludeTrailingPathDelimiter(Source.FileDir) + 'sample.file';
    WriteFile(ReceivedFile, 'received file contents');
    Source.ReceiveFile(Peer, 'sample.file', ReceivedFile);

    Rejected := False;
    try
      Source.ExportBackup(Source.DatabaseFile, Password);
    except
      on E: EBarevStore do Rejected := True;
    end;
    Check(Rejected and FileExists(Source.DatabaseFile),
      'refuse to overwrite the profile database');

    Rejected := False;
    try
      Source.ExportBackup(IncludeTrailingPathDelimiter(Source.FileDir) + 'backup.barev',
        Password);
    except
      on E: EBarevStore do Rejected := True;
    end;
    Check(Rejected, 'refuse to overwrite a received file');

    Source.ExportBackup(BackupFile, Password);
    Check(FileExists(BackupFile), 'encrypted backup file');

    Rejected := False;
    try
      Source.ImportBackup(BackupFile, Password);
    except
      on E: EBarevStore do Rejected := True;
    end;
    Check(Rejected, 'restore into non-empty profile');

    Rejected := False;
    try
      Failed.ImportBackup(BackupFile, 'wrong password');
    except
      on E: Exception do Rejected := True;
    end;
    Check(Rejected and (Failed.JID = ''), 'wrong backup password');

    Target.ImportBackup(BackupFile, Password);
    Check((Target.JID = 'Անի😀@200::1') and
      (KeyHex(Target.Key) = LocalKey) and (Target.Port = 49185),
      'imported account identity');
    Check((Length(Target.Contacts) = 1) and
      (Target.Contacts[0].JID = Peer) and
      (KeyHex(Target.Contacts[0].Key) = ContactKey) and
      (Target.Contacts[0].Port = 49186), 'imported contact');
    History := Target.History(Peer);
    Check((Length(History) = 4) and (History[0].Body = 'sample.file') and
      FileExists(History[0].FilePath), 'imported history and received file');
    Check((History[1].Body = 'Reply') and Target.ReplySource(Peer, History[1].Reply, Original, Author)
      and (Original = 'Original') and (Author = Target.JID), 'imported reply link');
    Check((EncodeReactions(History[2].Mine) = '👍') and
      (EncodeReactions(History[2].Theirs) = '🎉'), 'imported reactions');
    Check(ExtractFileName(History[0].FilePath) = 'sample.file',
      'imported received file path');
  finally
    Source.Free;
    Target.Free;
    Failed.Free;
    DeleteFile(BackupFile);
    DeleteFile(BackupFile + '.tmp');
    Cleanup(SourceDirectory);
    Cleanup(TargetDirectory);
    Cleanup(FailedDirectory);
    Cleanup(BackupDirectory);
  end;
  WriteLn('Encrypted account backup checks passed');
end.
