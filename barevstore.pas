unit BarevStore;

{$mode objfpc}{$H+}

interface

uses SysUtils, SQLite3Conn, SQLDB, BarevTLS, Barev, BarevReply, BarevReactions;

type
  EBarevStore = class(Exception);
  TContact = record
    JID, Preview: string;
    Key: TBarevKey;
    Port: Word;
    Unread: Integer;
  end;
  TContacts = array of TContact;
  TChatMessage = record
    ID, Stamp: Int64;
    Body, Thumbnail, FilePath, WireID: string;
    Reply: TReplyReference;
    Mine, Theirs: TReactions;
    Outgoing, Pending, Failed: Boolean;
  end;
  THistory = array of TChatMessage;
  TPendingReaction = record
    ID: Int64;
    Target, StanzaID, Data: string;
  end;

  { A private profile has one local identity. All access is serialized by
    the session, including calls from the network thread. }
  TBarevStore = class
  private
    DB: TSQLite3Connection;
    Tx: TSQLTransaction;
    Q: TSQLQuery;
    FJID: string;
    FDirectory, FFileDir, FDatabaseFile: string;
    FKey: TBarevKey;
    FPort: Word;
    procedure Query(const SQL: string; const Peer: string = '');
    procedure Finish;
    function ReactionMessage(const Peer, WireID: string): Int64;
    procedure OpenDatabase;
    procedure CloseDatabase;
    procedure LoadAccount(out Seed: TBarevKey);
    function ProfileIsEmpty: Boolean;
    procedure ReplaceWithImported(const StagingDirectory: string);
    function ReadPin(const JID: string): TBarevKey;
    procedure AddMessage(const Peer, Body: string; Outgoing: Boolean;
      const Image: string = ''; const Thumbnail: string = ''; const FilePath: string = '';
      const WireID: string = ''; const ReplyTo: string = ''; const ReplyAuthor: string = '';
      const ReplyPreview: string = '');
  public
    constructor Create(const Directory: string);
    destructor Destroy; override;
    procedure Setup(const Address: string; Port: Integer);
    procedure ExportBackup(const OutputFile, Password: string);
    procedure ImportBackup(const InputFile, Password: string);
    function NewClient: TBarevClient;
    function Contacts: TContacts;
    function SavedKey(const Address: string): string;
    procedure Approve(const Address, Hex, Previous: string; Port: Integer);
    procedure Remove(const Address: string);
    procedure Enqueue(const Peer, Body: string; ReplyTo: Int64 = 0);
    procedure Receive(const Peer, Body: string);
    procedure ReceiveChat(const Peer, Body, WireID: string; const Reply: TReplyReference);
    procedure ToggleReaction(const Peer: string; ID: Int64; const Emoji: string);
    function ReceiveReactions(const Peer, WireID: string; const Emojis: TReactions): Boolean;
    function NextReaction(const Peer: string; out Pending: TPendingReaction): Boolean;
    procedure ReactionQueued(const Pending: TPendingReaction);
    procedure ReactionWritten(const Pending: TPendingReaction);
    function RejectReaction(const Peer, StanzaID: string): Boolean;
    procedure ReceiveFile(const Peer, Name, FilePath: string);
    property FileDir: string read FFileDir;
    procedure Picture(const Peer, Data: string; Outgoing: Boolean);
    function ImageBytes(ID: Int64): string;
    procedure SaveAvatar(const Peer, Data: string);
    function Avatar(const Peer: string): string;
    procedure MarkRead(const Peer: string);
    function History(const Peer: string; Before: Int64 = 0): THistory;
    function ReplySource(const Peer: string; const Reply: TReplyReference;
      out Body, Author: string): Boolean;
    function NextPending(const Peer: string; out Msg: TChatMessage): Boolean;
    procedure MarkWritten(ID: Int64; Failed: Boolean = False);
    property JID: string read FJID;
    property Key: TBarevKey read FKey;
    property Port: Word read FPort;
    property Directory: string read FDirectory;
    property DatabaseFile: string read FDatabaseFile;
  end;

implementation

uses Classes, DateUtils, BaseUnix, DB, {$ifdef android}SQLite3Dyn,{$endif}
  BarevAddress, BarevTypes, BarevPictures, BarevCrypt;

type
  TMagic = array[0..7] of Char;
  TIdentity = packed record
    Magic: TMagic;
    Seed, Key: TBarevKey;
  end;
  TPin = packed record
    Magic: TMagic;
    Local, Hash, Key: TBarevKey;
  end;

const
  BackupArchiveMagic = 'BAREVBK1';
  BackupArchiveVersion = 1;
  BackupSectionProfile = 1;
  BackupSectionFile = 2;
  MaxBackupSections = 100000;
  MaxBackupNameBytes = 512;
  MaxBackupArchiveSize = Int64(2) * 1024 * 1024 * 1024;

procedure Check(Valid: Boolean; const Reason: string);
begin
  if not Valid then raise EBarevStore.Create(Reason);
end;

procedure DeleteDirectoryTree(const Path: string);
var
  Entry: TSearchRec;
  Child: string;
begin
  if not DirectoryExists(Path) then Exit;
  if FindFirst(IncludeTrailingPathDelimiter(Path)+'*', faAnyFile, Entry) = 0 then
  try
    repeat
      if (Entry.Name <> '.') and (Entry.Name <> '..') then
      begin
        Child := IncludeTrailingPathDelimiter(Path) + Entry.Name;
        if (Entry.Attr and faDirectory) <> 0 then DeleteDirectoryTree(Child)
        else DeleteFile(Child);
      end;
    until FindNext(Entry) <> 0;
  finally
    FindClose(Entry);
  end;
  RemoveDir(Path);
end;

procedure CopyFile(const SourceFile, TargetFile: string);
var
  Source, Target: TFileStream;
  Size: Int64;
begin
  Source := TFileStream.Create(SourceFile, fmOpenRead or fmShareDenyWrite);
  try
    Target := TFileStream.Create(TargetFile, fmCreate, &600);
    try
      Size := Source.Size;
      Target.CopyFrom(Source, Size);
    finally
      Target.Free;
    end;
  finally
    Source.Free;
  end;
end;

function PathIsInsideDirectory(const Path, Directory: string): Boolean;
var
  ExpandedPath, ExpandedDirectory: string;
begin
  ExpandedPath := ExpandFileName(Path);
  ExpandedDirectory := IncludeTrailingPathDelimiter(ExpandFileName(Directory));
  Result := Copy(ExpandedPath, 1, Length(ExpandedDirectory)) = ExpandedDirectory;
end;

procedure WriteU32(Stream: TStream; Value: LongWord);
var
  Data: TBytes;
begin
  SetLength(Data, 4);
  Data[0] := Byte(Value and $ff);
  Data[1] := Byte((Value shr 8) and $ff);
  Data[2] := Byte((Value shr 16) and $ff);
  Data[3] := Byte((Value shr 24) and $ff);
  Stream.WriteBuffer(Data[0], 4);
end;

procedure WriteU64(Stream: TStream; Value: QWord);
var
  Data: TBytes;
  I: Integer;
begin
  SetLength(Data, 8);
  for I := 0 to 7 do
    Data[I] := Byte((Value shr (I * 8)) and $ff);
  Stream.WriteBuffer(Data[0], 8);
end;

function ReadU32(Stream: TStream; out Value: LongWord): Boolean;
var
  Data: TBytes;
begin
  Value := 0;
  if Stream.Size - Stream.Position < 4 then Exit(False);
  SetLength(Data, 4);
  try
    Stream.ReadBuffer(Data[0], 4);
  except
    Exit(False);
  end;
  Value := LongWord(Data[0]) or (LongWord(Data[1]) shl 8) or
    (LongWord(Data[2]) shl 16) or (LongWord(Data[3]) shl 24);
  Result := True;
end;

function ReadU64(Stream: TStream; out Value: QWord): Boolean;
var
  Data: TBytes;
  I: Integer;
begin
  Value := 0;
  if Stream.Size - Stream.Position < 8 then Exit(False);
  SetLength(Data, 8);
  try
    Stream.ReadBuffer(Data[0], 8);
  except
    Exit(False);
  end;
  for I := 0 to 7 do
    Value := Value or (QWord(Data[I]) shl (I * 8));
  Result := True;
end;

procedure WriteArchiveSection(Stream: TStream; Kind: LongWord;
  const Name: string; const SourceFile: string);
var
  Source: TFileStream;
  NameBytes: RawByteString;
  Size: Int64;
begin
  Source := TFileStream.Create(SourceFile, fmOpenRead or fmShareDenyWrite);
  try
    Size := Source.Size;
    NameBytes := Name;
    WriteU32(Stream, Kind);
    WriteU32(Stream, Length(NameBytes));
    WriteU64(Stream, QWord(Size));
    if Length(NameBytes) > 0 then Stream.WriteBuffer(NameBytes[1], Length(NameBytes));
    Stream.CopyFrom(Source, Size);
  finally
    Source.Free;
  end;
end;

function ValidBackupToken(const Value: string): Boolean;
begin
  Result := (Value <> '') and (Length(Value) <= 200) and
    (Value = ExtractFileName(Value)) and
    (Pos('/', Value) = 0) and (Pos('\', Value) = 0) and
    (Value <> '.') and (Value <> '..') and
    (LowerCase(ExtractFileExt(Value)) = '.file');
end;

procedure ExtractArchive(const ArchiveFile, StagingDirectory: string;
  ArchiveFiles: TStringList);
var
  Stream, Target: TFileStream;
  Kind, NameLength, Terminator, SectionCount, ArchiveVersion: LongWord;
  I: Integer;
  DataLength, Remaining: QWord;
  Name: string;
  NameBytes: RawByteString;
  TargetFile: string;
  HaveProfile: Boolean;
begin
  HaveProfile := False;
  Stream := TFileStream.Create(ArchiveFile, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(NameBytes, 8);
    Stream.ReadBuffer(NameBytes[1], 8);
    if NameBytes <> BackupArchiveMagic then
      raise EBarevStore.Create('Unsupported Barev backup archive');
    if not ReadU32(Stream, ArchiveVersion) or
      (ArchiveVersion <> BackupArchiveVersion) then
      raise EBarevStore.Create('Unsupported Barev backup archive');
    if not ReadU32(Stream, SectionCount) or (SectionCount < 1) or
      (SectionCount > MaxBackupSections) then
      raise EBarevStore.Create('Invalid Barev backup archive');
    for I := 1 to SectionCount do
    begin
      if not ReadU32(Stream, Kind) then
        raise EBarevStore.Create('Truncated Barev backup archive');
      if not ReadU32(Stream, NameLength) or (NameLength > MaxBackupNameBytes) then
        raise EBarevStore.Create('Invalid Barev backup archive');
      if not ReadU64(Stream, DataLength) or
        (DataLength > QWord(MaxBackupArchiveSize)) then
        raise EBarevStore.Create('Invalid Barev backup archive');
      Remaining := QWord(Stream.Size - Stream.Position);
      if (Remaining < NameLength) or (DataLength > Remaining - NameLength) then
        raise EBarevStore.Create('Truncated Barev backup archive');
      SetLength(NameBytes, NameLength);
      if NameLength > 0 then Stream.ReadBuffer(NameBytes[1], NameLength);
      Name := NameBytes;
      if Kind = BackupSectionProfile then
      begin
        if HaveProfile or (Name <> 'profile.sqlite') then
          raise EBarevStore.Create('Invalid Barev backup profile');
        TargetFile := IncludeTrailingPathDelimiter(StagingDirectory) + 'barev.sqlite';
        HaveProfile := True;
      end else if Kind = BackupSectionFile then
      begin
        if not ValidBackupToken(Name) or (ArchiveFiles.IndexOf(Name) >= 0) then
          raise EBarevStore.Create('Invalid file in Barev backup');
        ArchiveFiles.Add(Name);
        TargetFile := IncludeTrailingPathDelimiter(
          IncludeTrailingPathDelimiter(StagingDirectory) + 'downloads') + Name;
      end else
        raise EBarevStore.Create('Unsupported Barev backup section');
      Target := TFileStream.Create(TargetFile, fmCreate, &600);
      try
        Target.CopyFrom(Stream, Int64(DataLength));
      finally
        Target.Free;
      end;
    end;
    if not ReadU32(Stream, Terminator) or (Terminator <> 0) or
      (Stream.Position <> Stream.Size) then
      raise EBarevStore.Create('Invalid Barev backup archive');
  finally
    Stream.Free;
  end;
  if not HaveProfile then raise EBarevStore.Create('Missing Barev backup profile');
end;

procedure ValidateBackupFiles(const SnapshotFile: string; ArchiveFiles: TStringList);
var
  Connection: TSQLite3Connection;
  Transaction: TSQLTransaction;
  Query: TSQLQuery;
  Tokens: TStringList;
  Token: string;
begin
  Connection := TSQLite3Connection.Create(nil);
  Transaction := TSQLTransaction.Create(Connection);
  Query := TSQLQuery.Create(Connection);
  Tokens := TStringList.Create;
  try
    Connection.DatabaseName := SnapshotFile;
    Connection.Transaction := Transaction;
    Query.Database := Connection;
    Connection.Open;
    Query.SQL.Text := 'select token from received_files';
    Query.Open;
    while not Query.EOF do
    begin
      Token := Query.Fields[0].AsString;
      Check(ValidBackupToken(Token) and (Tokens.IndexOf(Token) < 0),
        'Invalid received file in Barev backup');
      Check(ArchiveFiles.IndexOf(Token) >= 0,
        'Missing received file in Barev backup');
      Tokens.Add(Token);
      Query.Next;
    end;
    Check(Tokens.Count = ArchiveFiles.Count, 'Unexpected file in Barev backup');
  finally
    Tokens.Free;
    Query.Free;
    Transaction.Free;
    Connection.Free;
  end;
end;

function PinHash(const Local: TBarevKey; const Peer: string): TBarevKey;
var
  Raw, Data: RawByteString;
begin
  SetString(Raw, PAnsiChar(@Local), SizeOf(Local));
  Data := 'Barev peer pin v1'#10 + Raw + RawByteString(Peer);
  Result := Digest256(Data[1], Length(Data));
end;

procedure BindRecord(Param: TParam; const Data; Size: Integer);
var
  Bytes: TBytes;
begin
  SetLength(Bytes, Size);
  Move(Data, Bytes[0], Size);
  Param.AsBlob := Bytes;
end;

procedure ReadRecord(Field: TField; out Data; Size: Integer);
var
  Bytes: TBytes;
begin
  Bytes := Field.AsBytes;
  Check(Length(Bytes) = Size, 'Invalid Barev record size');
  Move(Bytes[0], Data, Size);
end;

constructor TBarevStore.Create(const Directory: string);
var
  Info: Stat;
  FileName: string;
  Seed: TBarevKey;
  Existing: Boolean;
  Entry: TSearchRec;
begin
  inherited Create;
  {$ifdef android}SQLiteDefaultLibrary := 'libbarevdb.so';{$endif}
  Check(Directory <> '', 'Missing profile directory');
  if not DirectoryExists(Directory) then
  begin
    ForceDirectories(ExtractFileDir(Directory));
    Check(fpMkDir(Directory, &700) = 0, 'Cannot create private profile');
  end;
  Check((fpLStat(Directory, Info) = 0) and fpS_ISDIR(Info.st_mode) and
    (Info.st_uid = fpGetUID) and (Info.st_mode and &077 = 0),
    'Barev needs a private profile directory (0700)');
  DeleteDirectoryTree(IncludeTrailingPathDelimiter(Directory) + 'backup-export.tmp');
  DeleteDirectoryTree(IncludeTrailingPathDelimiter(Directory) + 'backup-import.tmp');
  FDirectory := Directory;
  FileName := IncludeTrailingPathDelimiter(Directory) + 'barev.sqlite';
  FDatabaseFile := FileName;
  FFileDir := IncludeTrailingPathDelimiter(Directory) + 'downloads';
  if FindFirst(IncludeTrailingPathDelimiter(FFileDir)+'{*}.part',faAnyFile,Entry) = 0 then
  try
    repeat
      if (Entry.Attr and faDirectory) = 0 then DeleteFile(IncludeTrailingPathDelimiter(FFileDir)+Entry.Name);
    until FindNext(Entry) <> 0;
  finally
    FindClose(Entry);
  end;
  Existing := fpLStat(FileName, Info) = 0;
  if Existing then
    Check(fpS_ISREG(Info.st_mode) and (Info.st_uid = fpGetUID) and
      (Info.st_nlink = 1) and (Info.st_size > 0), 'Invalid profile file')
  else Check(fpGetErrNo = ESysENOENT, 'Cannot inspect profile');
  OpenDatabase;
  Check(fpChmod(FileName, &600) = 0, 'Cannot protect profile');
  if not Existing then
  begin
    DB.ExecuteDirect('create table account (id integer primary key check(id=1), ' +
      'jid text not null, port integer not null, identity blob not null, pub text not null)');
    DB.ExecuteDirect('create table contacts (jid text primary key, port integer not null, ' +
      'pin blob not null, active integer not null)');
    DB.ExecuteDirect('create table messages (id integer primary key, jid text not null, ' +
      'stamp bigint not null, body text not null, outgoing integer not null, ' +
      'pending integer not null, unread integer not null)');
    DB.ExecuteDirect('create index history on messages(jid,id)');
    DB.ExecuteDirect('create index outbox on messages(jid,id) where pending=1');
    DB.ExecuteDirect('create index inbox on messages(jid) where unread=1');
    DB.ExecuteDirect('pragma user_version=1');
    Tx.Commit;
  end;
  Query('pragma user_version');
  Q.Open;
  Check(Q.Fields[0].AsInteger = 1, 'Unknown profile format');
  Finish;
  DB.ExecuteDirect('create table if not exists pictures (id integer primary key, original blob not null,'+
    'thumb blob not null, failed integer not null default 0)');
  DB.ExecuteDirect('create table if not exists avatars (jid text primary key, original blob not null)');
  DB.ExecuteDirect('create table if not exists received_files (id integer primary key, token text not null)');
  DB.ExecuteDirect('create table if not exists message_links (id integer primary key, '+
    'wire_id text not null, reply_to text not null, reply_author text not null, reply_preview text not null)');
  DB.ExecuteDirect('create index if not exists message_wire_id on message_links(wire_id) where wire_id<>''''');
  DB.ExecuteDirect('create table if not exists message_reactions (id integer primary key, '+
    'mine text not null default '''', theirs text not null default '''', pending integer not null default 0, '+
    'local_id text not null default '''', sent_id text not null default '''', '+
    'sent_set text not null default '''', previous_set text not null default '''')');
  DB.ExecuteDirect('create index if not exists pending_reactions on message_reactions(id) where pending=1');
  Tx.Commit;
  try
    LoadAccount(Seed);
  finally
    ClearSeed(Seed);
  end;
end;

destructor TBarevStore.Destroy;
begin
  CloseDatabase;
  inherited;
end;

procedure TBarevStore.OpenDatabase;
begin
  DB := TSQLite3Connection.Create(nil);
  DB.DatabaseName := FDatabaseFile;
  Tx := TSQLTransaction.Create(DB);
  DB.Transaction := Tx;
  Q := TSQLQuery.Create(DB);
  Q.Database := DB;
  DB.Open;
end;

procedure TBarevStore.CloseDatabase;
begin
  FreeAndNil(Q);
  FreeAndNil(Tx);
  FreeAndNil(DB);
end;

procedure TBarevStore.Query(const SQL: string; const Peer: string);
begin
  Q.Close;
  Q.SQL.Text := SQL;
  if Peer <> '' then Q.ParamByName('jid').AsUnicodeString := UTF8Decode(Peer);
end;

procedure TBarevStore.Finish;
begin
  Q.Close;
  if Tx.Active then Tx.Rollback;
end;

procedure TBarevStore.LoadAccount(out Seed: TBarevKey);
var
  Rec: TIdentity;
  Address: string;
  Number: Integer;
begin
  try
    Query('select * from account where id=1');
    Q.Open;
    if Q.EOF then
    begin
      Query('select 1 from contacts union all select 1 from messages limit 1');
      Q.Open;
      Check((FJID = '') and Q.EOF, 'Missing account identity');
      Exit;
    end;
    ReadRecord(Q.FieldByName('identity'), Rec, SizeOf(Rec));
    Address := Q.FieldByName('jid').AsString;
    Number := Q.FieldByName('port').AsInteger;
    Check((Rec.Magic = 'BAREVID1') and
      (KeyHex(PublicKey(Rec.Seed)) = KeyHex(Rec.Key)) and
      (KeyHex(Rec.Key) = Q.FieldByName('pub').AsString) and
      ((FJID = '') or (KeyHex(Rec.Key) = KeyHex(FKey))) and
      (Address <> '') and (BarevJID(Address) = Address) and
      (Number > 0) and (Number <= High(Word)), 'Invalid account identity');
    FJID := Address;
    FPort := Number;
    FKey := Rec.Key;
    Seed := Rec.Seed;
  finally
    ClearSeed(Rec.Seed);
    Finish;
  end;
end;

procedure TBarevStore.Setup(const Address: string; Port: Integer);
var
  Rec: TIdentity;
  Canonical: string;
begin
  Canonical := BarevJID(Address);
  Check((FJID = '') and (Canonical <> ''), 'Enter a nickname and Yggdrasil IPv6 address');
  Check((Port > 0) and (Port <= High(Word)), 'Invalid port');
  Rec.Magic := 'BAREVID1';
  GenerateSeed(Rec.Seed);
  try
    Rec.Key := PublicKey(Rec.Seed);
    Query('insert into account values (1,:jid,:port,:identity,:pub)', Canonical);
    Q.ParamByName('port').AsInteger := Port;
    BindRecord(Q.ParamByName('identity'), Rec, SizeOf(Rec));
    Q.ParamByName('pub').AsString := KeyHex(Rec.Key);
    Q.ExecSQL;
    Tx.Commit;
    FJID := Canonical;
    FPort := Port;
    FKey := Rec.Key;
  finally
    ClearSeed(Rec.Seed);
    Q.Params.Clear;
    Finish;
  end;
end;

function TBarevStore.ProfileIsEmpty: Boolean;
begin
  Result := False;
  try
    Query('select 1 from account union all select 1 from contacts union all ' +
      'select 1 from messages union all select 1 from pictures union all ' +
      'select 1 from avatars union all select 1 from received_files limit 1');
    Q.Open;
    Result := (FJID = '') and Q.EOF;
  finally
    Finish;
  end;
end;

procedure TBarevStore.ExportBackup(const OutputFile, Password: string);
var
  TempDirectory, SnapshotFile, ArchiveFile: string;
  Tokens: TStringList;
  Token: string;
  Archive: TFileStream;
  Magic: RawByteString;
  I: Integer;
begin
  Check(FJID <> '', 'Set up an account before exporting a backup');
  Check((OutputFile <> '') and (Password <> ''), 'Missing backup file or password');
  Check(ExpandFileName(OutputFile) <> ExpandFileName(FDatabaseFile),
    'Cannot overwrite the profile database');
  Check(not PathIsInsideDirectory(OutputFile, FFileDir),
    'Cannot overwrite a received file');
  TempDirectory := IncludeTrailingPathDelimiter(FDirectory) + 'backup-export.tmp';
  SnapshotFile := IncludeTrailingPathDelimiter(TempDirectory) + 'profile.sqlite';
  ArchiveFile := IncludeTrailingPathDelimiter(TempDirectory) + 'profile.barev';
  DeleteDirectoryTree(TempDirectory);
  ForceDirectories(TempDirectory);
  Check(fpChmod(TempDirectory, &700) = 0, 'Cannot protect backup staging directory');
  Tokens := TStringList.Create;
  Archive := nil;
  try
    try
      Query('select token from received_files order by id');
      Q.Open;
      while not Q.EOF do
      begin
        Token := Q.Fields[0].AsString;
        Check(ValidBackupToken(Token), 'Invalid received file name');
        if Tokens.IndexOf(Token) < 0 then Tokens.Add(Token);
        Q.Next;
      end;
    finally
      Finish;
    end;
    DeleteFile(SnapshotFile);
    CopyFile(FDatabaseFile, SnapshotFile);
    Check(fpChmod(SnapshotFile, &600) = 0, 'Cannot protect backup profile');
    Archive := TFileStream.Create(ArchiveFile, fmCreate, &600);
    Magic := BackupArchiveMagic;
    Archive.WriteBuffer(Magic[1], Length(Magic));
    WriteU32(Archive, BackupArchiveVersion);
    WriteU32(Archive, LongWord(Tokens.Count + 1));
    WriteArchiveSection(Archive, BackupSectionProfile, 'profile.sqlite', SnapshotFile);
    for I := 0 to Tokens.Count - 1 do
    begin
      Token := Tokens[I];
      Check(FileExists(IncludeTrailingPathDelimiter(FFileDir) + Token),
        'Missing received file ' + Token);
      WriteArchiveSection(Archive, BackupSectionFile, Token,
        IncludeTrailingPathDelimiter(FFileDir) + Token);
    end;
    WriteU32(Archive, 0);
    Archive.Free;
    Archive := nil;
    EncryptBackupFile(ArchiveFile, OutputFile, Password);
  finally
    if Archive <> nil then Archive.Free;
    Tokens.Free;
    DeleteDirectoryTree(TempDirectory);
  end;
end;

procedure TBarevStore.ImportBackup(const InputFile, Password: string);
var
  TempDirectory, ArchiveFile, DownloadsDirectory: string;
  ArchiveFiles: TStringList;
  Validation: TBarevStore;
begin
  Check(ProfileIsEmpty, 'Restore is only possible in an empty profile');
  Check((InputFile <> '') and (Password <> ''), 'Missing backup file or password');
  TempDirectory := IncludeTrailingPathDelimiter(FDirectory) + 'backup-import.tmp';
  ArchiveFile := IncludeTrailingPathDelimiter(TempDirectory) + 'profile.barev';
  DownloadsDirectory := IncludeTrailingPathDelimiter(TempDirectory) + 'downloads';
  DeleteDirectoryTree(TempDirectory);
  ForceDirectories(TempDirectory);
  Check(fpChmod(TempDirectory, &700) = 0, 'Cannot protect backup staging directory');
  ArchiveFiles := TStringList.Create;
  try
    DecryptBackupFile(InputFile, ArchiveFile, Password);
    ForceDirectories(DownloadsDirectory);
    Check(fpChmod(DownloadsDirectory, &700) = 0, 'Cannot protect backup files');
    ExtractArchive(ArchiveFile, TempDirectory, ArchiveFiles);
    Validation := TBarevStore.Create(TempDirectory);
    try
      Check(Validation.JID <> '', 'Barev backup has no account identity');
      Validation.Contacts;
      ValidateBackupFiles(Validation.DatabaseFile, ArchiveFiles);
    finally
      Validation.Free;
    end;
    ReplaceWithImported(TempDirectory);
  finally
    ArchiveFiles.Free;
    DeleteDirectoryTree(TempDirectory);
  end;
end;

procedure TBarevStore.ReplaceWithImported(const StagingDirectory: string);
var
  StagedDatabase, StagedDownloads: string;
  NewDatabase, OldDatabase, NewDownloads, OldDownloads: string;
  HadDownloads, ImportSucceeded: Boolean;
  DownloadsMovedToOld, DownloadsInstalled, DatabaseInstalled: Boolean;
  Seed: TBarevKey;
begin
  StagedDatabase := IncludeTrailingPathDelimiter(StagingDirectory) + 'barev.sqlite';
  StagedDownloads := IncludeTrailingPathDelimiter(StagingDirectory) + 'downloads';
  NewDatabase := FDatabaseFile + '.new';
  OldDatabase := FDatabaseFile + '.old';
  NewDownloads := IncludeTrailingPathDelimiter(FDirectory) + 'downloads.new';
  OldDownloads := IncludeTrailingPathDelimiter(FDirectory) + 'downloads.old';
  HadDownloads := DirectoryExists(FFileDir);
  ImportSucceeded := False;
  DownloadsMovedToOld := False;
  DownloadsInstalled := False;
  DatabaseInstalled := False;
  CloseDatabase;
  DeleteDirectoryTree(NewDownloads);
  DeleteDirectoryTree(OldDownloads);
  DeleteFile(NewDatabase);
  DeleteFile(OldDatabase);
  try
    CopyFile(FDatabaseFile, OldDatabase);
    CopyFile(StagedDatabase, NewDatabase);
    Check(fpChmod(NewDatabase, &600) = 0, 'Cannot protect imported profile');
    Check(RenameFile(StagedDownloads, NewDownloads), 'Cannot stage imported files');
    if HadDownloads then
    begin
      Check(RenameFile(FFileDir, OldDownloads), 'Cannot replace received files');
      DownloadsMovedToOld := True;
    end;
    Check(RenameFile(NewDownloads, FFileDir), 'Cannot install received files');
    DownloadsInstalled := True;
    DeleteFile(FDatabaseFile);
    Check(RenameFile(NewDatabase, FDatabaseFile), 'Cannot install imported profile');
    DatabaseInstalled := True;
    OpenDatabase;
    FJID := '';
    FillChar(FKey, SizeOf(FKey), 0);
    FPort := 0;
    LoadAccount(Seed);
    ClearSeed(Seed);
    ImportSucceeded := True;
  except
    CloseDatabase;
    if DatabaseInstalled then DeleteFile(FDatabaseFile);
    DeleteFile(NewDatabase);
    if FileExists(OldDatabase) then RenameFile(OldDatabase, FDatabaseFile);
    if DownloadsInstalled then DeleteDirectoryTree(FFileDir);
    if DownloadsMovedToOld and DirectoryExists(OldDownloads) then
      RenameFile(OldDownloads, FFileDir);
    DeleteDirectoryTree(NewDownloads);
    OpenDatabase;
    FJID := '';
    FillChar(FKey, SizeOf(FKey), 0);
    FPort := 0;
    raise;
  end;
  if ImportSucceeded then
  begin
    DeleteFile(OldDatabase);
    DeleteDirectoryTree(OldDownloads);
  end;
end;

function TBarevStore.NewClient: TBarevClient;
var
  Seed: TBarevKey;
  Nick, Host: string;
  Peer: TContact;
  Buddy: TBarevBuddy;
  Data: string;
begin
  try
    LoadAccount(Seed);
    Check(ParseJID(FJID, Nick, Host), 'Set up an account first');
    Result := TBarevClient.CreatePinned(Nick, Host, Seed, FPort);
  finally
    ClearSeed(Seed);
  end;
  try
    Result.AvatarManager.SetMyAvatar(Avatar(FJID));
    for Peer in Contacts do
    begin
      ParseJID(Peer.JID, Nick, Host);
      Buddy := Result.AddBuddy(Nick, Host, Peer.Port);
      Buddy.PinKey(Peer.Key);
      Data := Avatar(Peer.JID);
      Buddy.AvatarPreview := PreviewJPEG(Data,96);
      if Buddy.AvatarPreview <> '' then Buddy.AvatarHash := PictureHash(Data);
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TBarevStore.ReadPin(const JID: string): TBarevKey;
var
  Pin: TPin;
begin
  ReadRecord(Q.FieldByName('pin'), Pin, SizeOf(Pin));
  Check((Pin.Magic = 'BAREVPN1') and (KeyHex(Pin.Local) = KeyHex(FKey)) and
    (KeyHex(Pin.Hash) = KeyHex(PinHash(FKey, JID))), 'Invalid pin for ' + JID);
  Result := Pin.Key;
end;

function TBarevStore.Contacts: TContacts;
var
  N, Number: Integer;
begin
  Result := nil;
  try
    Query('select c.jid,c.port,c.pin,m.body, ' +
      '(select count(*) from messages where jid=c.jid and unread=1) as unread ' +
      'from contacts c left join messages m on m.id=' +
      '(select max(id) from messages where jid=c.jid) ' +
      'where active=1 order by m.id desc,c.jid');
    Q.Open;
    while not Q.EOF do
    begin
      N := Length(Result);
      SetLength(Result, N + 1);
      Result[N].JID := Q.Fields[0].AsString;
      Number := Q.Fields[1].AsInteger;
      Check((Number > 0) and (Number <= High(Word)) and (Result[N].JID <> '') and
        (Result[N].JID <> FJID) and (BarevJID(Result[N].JID) = Result[N].JID),
        'Invalid contact');
      Result[N].Port := Number;
      Result[N].Key := ReadPin(Result[N].JID);
      Result[N].Preview := Q.Fields[3].AsString;
      Result[N].Unread := Q.Fields[4].AsInteger;
      Q.Next;
    end;
  finally
    Finish;
  end;
end;

function TBarevStore.SavedKey(const Address: string): string;
var
  Peer: string;
begin
  Peer := BarevJID(Address);
  Check((Peer <> '') and (Peer <> FJID) and (FJID <> ''), 'Invalid contact address');
  try
    Query('select pin from contacts where jid=:jid', Peer);
    Q.Open;
    if Q.EOF then Result := '' else Result := KeyHex(ReadPin(Peer));
  finally
    Finish;
  end;
end;

procedure TBarevStore.Approve(const Address, Hex, Previous: string; Port: Integer);
var
  Peer, Old: string;
  Pin: TPin;
begin
  Peer := BarevJID(Address);
  Check((Peer <> '') and (Peer <> FJID) and (FJID <> ''), 'Invalid contact address');
  Check((Port > 0) and (Port <= High(Word)), 'Invalid port');
  Check(ParseKey(Hex, Pin.Key), 'Enter the 64 hexadecimal public key digits');
  Pin.Magic := 'BAREVPN1';
  Pin.Local := FKey;
  Pin.Hash := PinHash(FKey, Peer);
  try
    Query('select pin from contacts where jid=:jid', Peer);
    Q.Open;
    if Q.EOF then Old := '' else Old := KeyHex(ReadPin(Peer));
    Check(Old = Previous, 'Saved key changed. Compare again.');
    if (Old <> '') and (Old <> KeyHex(Pin.Key)) then
    begin
      Query('select 1 from messages where jid=:jid and pending=1 limit 1', Peer);
      Q.Open;
      Check(Q.EOF, 'Cannot change a key with pending messages');
      Query('delete from avatars where jid=:jid', Peer);
      Q.ExecSQL;
    end;
    Query('insert or replace into contacts values (:jid,:port,:pin,1)', Peer);
    Q.ParamByName('port').AsInteger := Port;
    BindRecord(Q.ParamByName('pin'), Pin, SizeOf(Pin));
    Q.ExecSQL;
    Tx.Commit;
  finally
    Finish;
  end;
end;

procedure TBarevStore.Remove(const Address: string);
begin
  try
    Query('update contacts set active=0 where jid=:jid', BarevJID(Address));
    Q.ExecSQL;
    Tx.Commit;
  finally
    Finish;
  end;
end;

procedure TBarevStore.AddMessage(const Peer, Body: string; Outgoing: Boolean;
  const Image, Thumbnail, FilePath, WireID, ReplyTo, ReplyAuthor, ReplyPreview: string);
begin
  try
    Query('insert into messages(jid,stamp,body,outgoing,pending,unread) ' +
      'select jid,:stamp,:body,:outgoing,:pending,:unread from contacts ' +
      'where jid=:jid and active=1', Peer);
    Q.ParamByName('stamp').AsLargeInt := DateTimeToUnix(Now, False);
    Q.ParamByName('body').AsUnicodeString := UTF8Decode(Body);
    Q.ParamByName('outgoing').AsInteger := Ord(Outgoing);
    Q.ParamByName('pending').AsInteger := Ord(Outgoing);
    Q.ParamByName('unread').AsInteger := Ord(not Outgoing);
    Q.ExecSQL;
    Check(Q.RowsAffected = 1, 'Unknown contact');
    if (WireID <> '') or (ReplyTo <> '') then
    begin
      Query('insert into message_links values(last_insert_rowid(),:wire,:reply,:author,:preview)');
      Q.ParamByName('wire').AsUnicodeString := UTF8Decode(WireID);
      Q.ParamByName('reply').AsUnicodeString := UTF8Decode(ReplyTo);
      Q.ParamByName('author').AsUnicodeString := UTF8Decode(ReplyAuthor);
      Q.ParamByName('preview').AsUnicodeString := UTF8Decode(ReplyPreview);
      Q.ExecSQL;
    end;
    if Image <> '' then
    begin
      Query('insert into pictures(id,original,thumb) values(last_insert_rowid(),:original,:thumb)');
      BindRecord(Q.ParamByName('original'), Image[1], Length(Image));
      BindRecord(Q.ParamByName('thumb'), Thumbnail[1], Length(Thumbnail));
      Q.ExecSQL;
    end;
    if FilePath <> '' then
    begin
      Query('insert into received_files values(last_insert_rowid(),:token)');
      Q.ParamByName('token').AsString := ExtractFileName(FilePath);
      Q.ExecSQL;
    end;
    Tx.Commit;
  finally
    Finish;
  end;
end;

procedure TBarevStore.ReceiveFile(const Peer, Name, FilePath: string);
begin
  Check((ExtractFileDir(FilePath) = FFileDir) and FileExists(FilePath),'Missing received file');
  AddMessage(Peer,Name,False,'','',FilePath);
end;

procedure TBarevStore.Picture(const Peer, Data: string; Outgoing: Boolean);
var
  Thumbnail: string;
begin
  Thumbnail := PreviewJPEG(Data,192);
  Check(Thumbnail <> '', 'Cannot display this image');
  AddMessage(Peer, 'Image', Outgoing, Data, Thumbnail);
end;

function ReadBlob(Field: TField): string;
var
  B: TBytes;
begin
  B := Field.AsBytes;
  if Length(B) = 0 then Exit('');
  SetString(Result,PAnsiChar(@B[0]),Length(B));
end;

function TBarevStore.ImageBytes(ID: Int64): string;
begin
  try
    Query('select original from pictures where id=:id');
    Q.ParamByName('id').AsLargeInt := ID;
    Q.Open;
    if Q.EOF then Result := '' else Result := ReadBlob(Q.Fields[0]);
  finally
    Finish;
  end;
end;

procedure TBarevStore.SaveAvatar(const Peer, Data: string);
begin
  try
    if Data = '' then Query('delete from avatars where jid=:jid',Peer)
    else
    begin
      Check((Length(Data) <= MaxAvatarBytes) and (PictureType(Data,2048) <> ''), 'Invalid avatar');
      Query('insert or replace into avatars values(:jid,:data)',Peer);
      BindRecord(Q.ParamByName('data'), Data[1], Length(Data));
    end;
    Q.ExecSQL;
    Tx.Commit;
  finally
    Finish;
  end;
end;

function TBarevStore.Avatar(const Peer: string): string;
begin
  try
    Query('select original from avatars where jid=:jid',Peer);
    Q.Open;
    if Q.EOF then Result := '' else Result := ReadBlob(Q.Fields[0]);
  finally
    Finish;
  end;
end;

procedure TBarevStore.Enqueue(const Peer, Body: string; ReplyTo: Int64);
var
  C: Char;
  G: TGUID;
  Target, Author, Preview: string;
begin
  Check((Trim(Body) <> '') and (Length(Body) <= 16384), 'Enter up to 16 KiB of text');
  for C in Body do
    Check(not (C in [#0..#8,#11,#12,#14..#31]), 'Invalid text character');
  Target := '';
  Author := '';
  Preview := '';
  if ReplyTo <> 0 then
    try
      Query('select l.wire_id,m.outgoing,m.body from messages m join message_links l on l.id=m.id '+
        'where m.jid=:jid and m.id=:reply_id', Peer);
      Q.ParamByName('reply_id').AsLargeInt := ReplyTo;
      Q.Open;
      Check(not Q.EOF, 'Original message unavailable');
      Target := Q.Fields[0].AsString;
      Check(ValidMessageID(Target), 'Original message has no reply ID');
      if Q.Fields[1].AsBoolean then Author := FJID else Author := Peer;
      Preview := ReplyExcerpt(Q.Fields[2].AsString);
    finally
      Finish;
    end;
  Check(CreateGUID(G) = 0, 'Cannot create a message ID');
  AddMessage(Peer, Body, True, '', '', '', Copy(GUIDToString(G), 2, 36), Target, Author, Preview);
end;

procedure TBarevStore.Receive(const Peer, Body: string);
begin
  AddMessage(Peer, Body, False);
end;

procedure TBarevStore.ReceiveChat(const Peer, Body, WireID: string; const Reply: TReplyReference);
begin
  AddMessage(Peer, Body, False, '', '', '', WireID, Reply.ID, Reply.Author);
end;

function TBarevStore.ReactionMessage(const Peer, WireID: string): Int64;
begin
  Result := 0;
  if not ValidMessageID(WireID) then Exit;
  try
    Query('select m.id from message_links l join messages m on m.id=l.id '+
      'where m.jid=:jid and l.wire_id<>'''' and l.wire_id=:wire limit 2', Peer);
    Q.ParamByName('wire').AsUnicodeString := UTF8Decode(WireID);
    Q.Open;
    if Q.EOF then Exit;
    Result := Q.Fields[0].AsLargeInt;
    Q.Next;
    if not Q.EOF then Result := 0;
  finally
    Finish;
  end;
end;

procedure TBarevStore.ToggleReaction(const Peer: string; ID: Int64; const Emoji: string);
var
  G: TGUID;
  WireID: string;
  Emojis: TReactions;
  I, N: Integer;
begin
  Check(ValidReaction(Emoji), 'Choose one emoji');
  try
    Query('select l.wire_id,r.mine from messages m join message_links l on l.id=m.id '+
      'left join message_reactions r on r.id=m.id where m.jid=:jid and m.id=:id', Peer);
    Q.ParamByName('id').AsLargeInt := ID;
    Q.Open;
    Check(not Q.EOF, 'Message unavailable');
    WireID := Q.Fields[0].AsString;
    Emojis := DecodeReactions(Q.Fields[1].AsString);
  finally
    Finish;
  end;
  Check((ID > 0) and (ReactionMessage(Peer, WireID) = ID), 'Message has no unique reaction ID');
  N := Length(Emojis);
  I := ReactionIndex(Emojis, Emoji);
  if I >= 0 then
  begin
    for I := I to N-2 do Emojis[I] := Emojis[I+1];
    SetLength(Emojis, N-1);
  end else
  begin
    Check(N < MaxReactions, 'Too many reactions');
    SetLength(Emojis, N+1);
    Emojis[N] := Emoji;
  end;
  Check(CreateGUID(G) = 0, 'Cannot create a reaction ID');
  try
    Query('insert into message_reactions (id,mine,pending,local_id) values(:id,:emoji,1,:token) '+
      'on conflict(id) do update set mine=excluded.mine,pending=1,local_id=excluded.local_id');
    Q.ParamByName('id').AsLargeInt := ID;
    Q.ParamByName('emoji').AsUnicodeString := UTF8Decode(EncodeReactions(Emojis));
    Q.ParamByName('token').AsString := Copy(GUIDToString(G), 2, 36);
    Q.ExecSQL;
    Tx.Commit;
  finally
    Finish;
  end;
end;

function TBarevStore.ReceiveReactions(const Peer, WireID: string; const Emojis: TReactions): Boolean;
var ID: Int64;
begin
  ID := ReactionMessage(Peer, WireID);
  if ID = 0 then Exit(False);
  try
    Query('insert into message_reactions (id,theirs) values(:id,:emoji) '+
      'on conflict(id) do update set theirs=excluded.theirs where theirs<>excluded.theirs');
    Q.ParamByName('id').AsLargeInt := ID;
    Q.ParamByName('emoji').AsUnicodeString := UTF8Decode(EncodeReactions(Emojis));
    Q.ExecSQL;
    Result := Q.RowsAffected > 0;
    Tx.Commit;
  finally
    Finish;
  end;
end;

function TBarevStore.NextReaction(const Peer: string; out Pending: TPendingReaction): Boolean;
begin
  Pending := Default(TPendingReaction);
  try
    Query('select r.id,l.wire_id,r.local_id,r.mine from message_reactions r '+
      'join messages m on m.id=r.id join message_links l on l.id=r.id '+
      'where r.pending=1 and m.pending=0 and m.jid=:jid order by r.id limit 1', Peer);
    Q.Open;
    Result := not Q.EOF;
    if Result then
    begin
      Pending.ID := Q.Fields[0].AsLargeInt;
      Pending.Target := Q.Fields[1].AsString;
      Pending.StanzaID := Q.Fields[2].AsString;
      Pending.Data := Q.Fields[3].AsString;
    end;
  finally
    Finish;
  end;
end;

procedure TBarevStore.ReactionQueued(const Pending: TPendingReaction);
begin
  try
    Query('update message_reactions set previous_set=sent_set,sent_set=:emoji,sent_id=:token '+
      'where id=:id and sent_id<>:token');
    Q.ParamByName('id').AsLargeInt := Pending.ID;
    Q.ParamByName('token').AsString := Pending.StanzaID;
    Q.ParamByName('emoji').AsUnicodeString := UTF8Decode(Pending.Data);
    Q.ExecSQL;
    Tx.Commit;
  finally
    Finish;
  end;
end;

procedure TBarevStore.ReactionWritten(const Pending: TPendingReaction);
begin
  try
    Query('update message_reactions set pending=0 where id=:id and local_id=:token');
    Q.ParamByName('id').AsLargeInt := Pending.ID;
    Q.ParamByName('token').AsString := Pending.StanzaID;
    Q.ExecSQL;
    Tx.Commit;
  finally
    Finish;
  end;
end;

function TBarevStore.RejectReaction(const Peer, StanzaID: string): Boolean;
begin
  if not ValidMessageID(StanzaID) then Exit(False);
  try
    Query('update message_reactions set mine=case when local_id=sent_id then previous_set else mine end,'+
      'pending=case when local_id=sent_id then 0 else pending end,sent_set=previous_set,sent_id='''' '+
      'where sent_id=:token and id in (select id from messages where jid=:jid)', Peer);
    Q.ParamByName('token').AsUnicodeString := UTF8Decode(StanzaID);
    Q.ExecSQL;
    Result := Q.RowsAffected > 0;
    Tx.Commit;
  finally
    Finish;
  end;
end;

function TBarevStore.ReplySource(const Peer: string; const Reply: TReplyReference;
  out Body, Author: string): Boolean;
begin
  Body := '';
  Author := '';
  if not ValidMessageID(Reply.ID) then Exit(False);
  if (Reply.Author <> '') and (Reply.Author <> Peer) and (Reply.Author <> FJID) then Exit(False);
  try
    Query('select m.body,m.outgoing from messages m join message_links l on l.id=m.id '+
      'where m.jid=:jid and l.wire_id<>'''' and l.wire_id=:wire '+
      'and (:author=-1 or m.outgoing=:author) order by m.id limit 2', Peer);
    Q.ParamByName('wire').AsUnicodeString := UTF8Decode(Reply.ID);
    if Reply.Author = '' then Q.ParamByName('author').AsInteger := -1
    else Q.ParamByName('author').AsInteger := Ord(Reply.Author = FJID);
    Q.Open;
    if Q.EOF then Exit(False);
    Body := Q.Fields[0].AsString;
    if Q.Fields[1].AsBoolean then Author := FJID else Author := Peer;
    Q.Next;
    Result := (Reply.Author <> '') or Q.EOF;
  finally
    Finish;
  end;
end;

procedure TBarevStore.MarkRead(const Peer: string);
begin
  try
    Query('update messages set unread=0 where unread=1 and jid=:jid', Peer);
    Q.ExecSQL;
    Tx.Commit;
  finally
    Finish;
  end;
end;

function TBarevStore.History(const Peer: string; Before: Int64): THistory;
var
  N: Integer;
begin
  Result := nil;
  try
    Query('select m.id,m.stamp,m.body,m.outgoing,m.pending,p.thumb,p.failed,f.token,'+
      'l.wire_id,l.reply_to,l.reply_author,r.mine,r.theirs from messages m '+
      'left join pictures p on p.id=m.id left join received_files f on f.id=m.id '+
      'left join message_links l on l.id=m.id left join message_reactions r on r.id=m.id '+
      'where jid=:jid and m.id<:before order by m.id desc limit 40', Peer);
    if Before = 0 then Before := High(Int64);
    Q.ParamByName('before').AsLargeInt := Before;
    Q.Open;
    while not Q.EOF do
    begin
      N := Length(Result);
      SetLength(Result, N + 1);
      Result[N].ID := Q.Fields[0].AsLargeInt;
      Result[N].Stamp := Q.Fields[1].AsLargeInt;
      Result[N].Body := Q.Fields[2].AsString;
      Result[N].Outgoing := Q.Fields[3].AsBoolean;
      Result[N].Pending := Q.Fields[4].AsBoolean;
      if not Q.Fields[5].IsNull then Result[N].Thumbnail := ReadBlob(Q.Fields[5]);
      Result[N].Failed := Q.Fields[6].AsBoolean;
      if not Q.Fields[7].IsNull and (ExtractFileExt(Q.Fields[7].AsString) = '.file') and
        (ExtractFileName(Q.Fields[7].AsString) = Q.Fields[7].AsString) then
        Result[N].FilePath := IncludeTrailingPathDelimiter(FFileDir)+Q.Fields[7].AsString;
      Result[N].WireID := Q.Fields[8].AsString;
      Result[N].Reply.ID := Q.Fields[9].AsString;
      Result[N].Reply.Author := Q.Fields[10].AsString;
      Result[N].Mine := DecodeReactions(Q.Fields[11].AsString);
      Result[N].Theirs := DecodeReactions(Q.Fields[12].AsString);
      Q.Next;
    end;
  finally
    Finish;
  end;
end;

function TBarevStore.NextPending(const Peer: string; out Msg: TChatMessage): Boolean;
begin
  Msg := Default(TChatMessage);
  try
    Query('select m.id,m.body,l.wire_id,l.reply_to,l.reply_author,l.reply_preview from messages m '+
      'left join message_links l on l.id=m.id where jid=:jid and pending=1 order by m.id limit 1', Peer);
    Q.Open;
    Result := not Q.EOF;
    if Result then
    begin
      Msg.ID := Q.Fields[0].AsLargeInt;
      Msg.Body := Q.Fields[1].AsString;
      Msg.WireID := Q.Fields[2].AsString;
      Msg.Reply.ID := Q.Fields[3].AsString;
      Msg.Reply.Author := Q.Fields[4].AsString;
      Msg.Reply.Preview := Q.Fields[5].AsString;
    end;
  finally
    Finish;
  end;
end;

procedure TBarevStore.MarkWritten(ID: Int64; Failed: Boolean);
begin
  try
    Query('update messages set pending=0 where id=:id');
    Q.ParamByName('id').AsLargeInt := ID;
    Q.ExecSQL;
    if Failed then
    begin
      Query('update pictures set failed=1 where id=:id');
      Q.ParamByName('id').AsLargeInt := ID;
      Q.ExecSQL;
    end;
    Tx.Commit;
  finally
    Finish;
  end;
end;

end.
