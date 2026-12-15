unit ChatView;

{$mode objfpc}{$H+}

interface

implementation

uses UnicodeDUCET, FPWideString, Classes, SysUtils, DateUtils, Math, CastleWindow, CastleUIControls,
  CastleControls, CastleFonts, CastleColors, CastleVectors, CastleKeysMouse,
  CastleUnicode, CastleUriUtils, BarevNet, BarevAddress, BarevTypes,
  BarevTLS, BarevStore, BarevSession, BarevPictures, BarevDirect, BarevQR,
  BarevQRCode, BarevQRDecode, CastleImages
  {$ifdef android}, CastleMessaging, CastleStringUtils{$endif};

const
  Teal: TCastleColor = (X: 0.07; Y: 0.41; Z: 0.40; W: 1);
  Ink: TCastleColor = (X: 0.09; Y: 0.17; Z: 0.19; W: 1);
  Muted: TCastleColor = (X: 0.32; Y: 0.40; Z: 0.42; W: 1);
  Paper: TCastleColor = (X: 0.94; Y: 0.96; Z: 0.96; W: 1);
  Mint: TCastleColor = (X: 0.81; Y: 0.94; Z: 0.90; W: 1);
  Warning: TCastleColor = (X: 0.70; Y: 0.21; Z: 0.14; W: 1);
  RowAction = 100;
  PictureAction = 1000000;
  SaveFileAction = PictureAction + 40;

type
  TBarevEdit = class(TCastleEdit)
  public
    function Press(const Event: TInputPressRelease): Boolean; override;
  end;

  TPage = (pgSetup, pgContacts, pgIdentity, pgAdd, pgScan, pgVerify, pgRemove,
    pgChat, pgPicture, pgError, pgBackup, pgRestore, pgQR);
  TAction = (acBack, acSetup, acAdd, acIdentity, acCompare, acApprove, acSend,
    acCopyAddress, acCopyKey, acEdit, acMore, acRecent, acDetect, acBackground,
    acRemove, acConfirmRemove, acPicture, acAvatar, acClearAvatar, acOnline, acAway,
    acDND, acAccept, acDecline, acAcceptFile, acDeclineFile, acExportBackup,
    acRestoreBackup, acSaveBackup, acImportBackup, acShowQR, acSaveQR,
    acCopyQR, acScan, acScanCamera, acScanImage);
  TChatView = class(TCastleView)
  private
    Store: TBarevStore;
    Session: TBarevSession;
    Profile, Peer, Previous, Notice, LastDraft, PickerPeer: string;
    BackupPath, BackupPassword, ViewedQR: string;
    Page, BackupReturnPage: TPage;
    Rows: TContacts;
    PictureIDs: array[0..39] of Int64;
    Files: array[0..39] of record Name, Path: string; end;
    ViewedImage: string;
    Fields: array[0..3] of string;
    Edits: array[0..3] of TCastleEdit;
    ChatEdit, BackupEdit: TCastleEdit;
    Dynamic: TComponent;
    Area: TCastleScrollView;
    Revision: QWord;
    Before, Oldest: Int64;
    Dirty, Background, Editing: Boolean;
    W, H: Single;
    LastPixelsWidth: Cardinal;
    AndroidScale, KeyboardInset: Single;
    procedure Switch(ToPage: TPage);
    procedure Connect;
    procedure Incoming(Sender: TObject);
    procedure Detect;
    procedure Click(Sender: TObject);
    procedure Act(Action: Integer);
    procedure Rebuild;
    procedure DrawContacts;
    procedure DrawChat;
    procedure DrawForm;
    procedure ScrollBox(Y1, Y2: Single);
    function Panel(Host: TCastleUserInterface; X,Y,AW,AH: Single;
      Color: TCastleColor): TCastleRectangleControl;
    function TextAt(Host: TCastleUserInterface; X,Y,Size: Single;
      const Value: string; Color: TCastleColor): TCastleLabel;
    function Button(Host: TCastleUserInterface; X,Y,AW,AH: Single;
      const Title: string; Action: Integer; Light: Boolean = False): TCastleButton;
    procedure Input(Index: Integer; X,Y,AW: Single; const Hint: string);
    procedure ChatInput(X,Y,AW: Single);
    procedure StyleEdit(E: TCastleEdit; const Hint: string; MaxLength: Cardinal);
    procedure SaveFields;
    procedure CopyText(const S: string);
    procedure ChooseBackup;
    procedure ExportBackup;
    procedure ImportBackup;
    procedure SelectQRImage;
    procedure UseQRImage(const Data: string);
    procedure SaveQR;
    function BuildQRPayload: string;
    function BuildQR: string;
    procedure SelectPicture(Avatar: Boolean);
    procedure UsePicture(const Data: string);
    procedure ExportFile(const SuggestedName, SourcePath: string);
    procedure ShowPicture(Host: TCastleUserInterface; const Data: string; X,Y,Side: Single);
    {$ifdef android}
    function Received(const Parts: TCastleStringList; const Data: TMemoryStream): Boolean;
    {$endif}
  public
    procedure Start; override;
    procedure Stop; override;
    procedure Resize; override;
    procedure Update(const SecondsPassed: Single; var HandleInput: Boolean); override;
    function Press(const Event: TInputPressRelease): Boolean; override;
  end;

var
  Window: TCastleWindow;

function ShortText(const S: string; Limit: Integer): string;
begin
  Result := StringReplace(StringCopy(S, 1, Limit + 1), #10, ' ', [rfReplaceAll]);
  if StringLength(Result) > Limit then Result := StringCopy(Result, 1, Limit) + '…';
end;

procedure TChatView.ChooseBackup;
{$ifndef android}
var
  Url: string;
{$endif}
begin
  {$ifdef android}
  Messaging.Send(['barev-open-backup']);
  {$else}
  Url := '';
  if not Window.FileDialog('Open encrypted Barev backup', Url, True,
    'Barev backup|*.barev;*.bkp') then Exit;
  BackupPath := UriToFilenameSafe(Url);
  if not FileExists(BackupPath) then
    raise EBarevStore.Create('The selected backup file does not exist');
  BackupPassword := '';
  BackupReturnPage := pgSetup;
  Switch(pgRestore);
  {$endif}
end;

procedure TChatView.ExportBackup;
{$ifndef android}
var
  Url: string;
{$endif}
var
  TempPath: string;
begin
  if Length(BackupPassword) < 8 then
    raise EBarevStore.Create('Use a password of at least 8 characters');
  if Session = nil then
    raise EBarevStore.Create('Set up an account before exporting a backup');
  {$ifndef android}
  Url := FilenameToUriSafe(IncludeTrailingPathDelimiter(GetUserDir) + 'barev-backup.barev');
  if not Window.FileDialog('Save encrypted Barev backup', Url, False,
    'Barev backup|*.barev') then Exit;
  {$endif}
  {$ifdef android}
  TempPath := Profile + '/backup-export.barev';
  Session.ExportBackup(TempPath, BackupPassword);
  Messaging.Send(['barev-save-backup', 'barev-backup.barev', TempPath]);
  {$else}
  Session.ExportBackup(UriToFilenameSafe(Url), BackupPassword);
  {$endif}
  Switch(pgContacts);
  {$ifdef android}
  Notice := 'Backup created; choose where to save it';
  {$else}
  Notice := 'Encrypted backup saved';
  {$endif}
end;

procedure TChatView.ImportBackup;
begin
  if Length(BackupPassword) < 8 then
    raise EBarevStore.Create('Use a password of at least 8 characters');
  if Store.JID <> '' then
    raise EBarevStore.Create('Restore is only possible in an empty profile');
  FreeAndNil(Session);
  try
    Store.ImportBackup(BackupPath, BackupPassword);
  finally
    {$ifdef android}
    if BackupPath <> '' then DeleteFile(BackupPath);
    BackupPath := '';
    {$endif}
    BackupPassword := '';
    if BackupEdit <> nil then BackupEdit.Text := '';
    if Store.JID <> '' then Connect;
  end;
  Switch(pgContacts);
  Notice := 'Backup restored';
end;

function TChatView.BuildQRPayload: string;
begin
  Result := QRContactPayload(Store.JID, Store.Port, Store.Key);
end;

function TChatView.BuildQR: string;
begin
  Result := QRCodePNG(BuildQRPayload, 6, 4);
end;

procedure TChatView.SaveQR;
{$ifndef android}
var
  Url: string;
{$endif}
var
  Data, TempPath: string;
  Stream: TFileStream;
begin
  Data := BuildQR;
  {$ifdef android}
  TempPath := Profile + '/identity-qr.png';
  Stream := TFileStream.Create(TempPath, fmCreate, &600);
  try
    Stream.WriteBuffer(Data[1], Length(Data));
  finally
    Stream.Free;
  end;
  Messaging.Send(['barev-save-qr', 'barev-identity-qr.png', TempPath]);
  {$else}
  Url := FilenameToUriSafe(IncludeTrailingPathDelimiter(GetUserDir) + 'barev-identity-qr.png');
  if not Window.FileDialog('Save Barev QR code', Url, False, 'PNG image|*.png') then Exit;
  Stream := TFileStream.Create(UriToFilenameSafe(Url), fmCreate);
  try
    Stream.WriteBuffer(Data[1], Length(Data));
  finally
    Stream.Free;
  end;
  Notice := 'QR code saved';
  {$endif}
end;

procedure TChatView.SelectQRImage;
{$ifndef android}
var
  Url, Data: string;
  F: TFileStream;
{$endif}
begin
  {$ifdef android}
  Messaging.Send(['barev-scan-qr-image']);
  {$else}
  Url := '';
  if not Window.FileDialog('Choose a Barev contact QR image', Url, True,
    'Pictures|*.png;*.jpg;*.jpeg') then Exit;
  F := TFileStream.Create(UriToFilenameSafe(Url), fmOpenRead or fmShareDenyWrite);
  try
    if (F.Size < 1) or (F.Size > MaxImageBytes) then
      raise EBarevStore.Create('Choose an image up to 16 MiB');
    SetLength(Data, F.Size);
    F.ReadBuffer(Data[1], Length(Data));
  finally
    F.Free;
  end;
  UseQRImage(Data);
  {$endif}
end;

procedure TChatView.UseQRImage(const Data: string);
var
  Contact: TQRContact;
begin
  if not DecodeQRContactImage(Data, Contact) then
    raise EBarevQRDecode.Create('This QR code is not a Barev contact');
  Fields[0] := Contact.Address;
  Fields[1] := KeyHex(Contact.Key);
  Fields[2] := IntToStr(Contact.Port);
  Switch(pgAdd);
  Notice := 'Contact loaded; compare its fingerprint before trusting it';
end;

procedure TChatView.SelectPicture(Avatar: Boolean);
{$ifndef android}
var
  Url, Data: string;
  F: TFileStream;
{$endif}
begin
  if Avatar then PickerPeer := '' else PickerPeer := Peer;
  {$ifdef android}
  Messaging.Send(['barev-pick']);
  {$else}
  Url := '';
  if not Window.FileDialog('Choose image',Url,True,'Pictures|*.png;*.jpg;*.jpeg') then Exit;
  F := TFileStream.Create(UriToFilenameSafe(Url),fmOpenRead or fmShareDenyWrite);
  try
    if (F.Size < 1) or (F.Size > MaxImageBytes) then raise EBarevStore.Create('Choose an image up to 16 MiB');
    SetLength(Data,F.Size);
    F.ReadBuffer(Data[1],Length(Data));
  finally
    F.Free;
  end;
  UsePicture(Data);
  {$endif}
end;

procedure TChatView.UsePicture(const Data: string);
begin
  if PictureType(Data) = '' then raise EBarevStore.Create('Choose a static PNG or JPEG up to 16 megapixels');
  Session.Acquire;
  try
    if PickerPeer = '' then Session.SetAvatar(Data)
    else Session.SendImage(PickerPeer,Data);
  finally
    Session.Release;
  end;
end;

procedure TChatView.ExportFile(const SuggestedName, SourcePath: string);
{$ifndef android}
var
  Url: string;
  Source, Target: TFileStream;
{$endif}
begin
  {$ifdef android}
  Messaging.Send(['barev-save',SuggestedName,SourcePath]);
  {$else}
  Url := FilenameToUriSafe(IncludeTrailingPathDelimiter(GetUserDir)+SuggestedName);
  if not Window.FileDialog('Save received file',Url,False,'All files|*') then Exit;
  if ExpandFileName(UriToFilenameSafe(Url)) = ExpandFileName(SourcePath) then Exit;
  Source := TFileStream.Create(SourcePath,fmOpenRead);
  try
    Target := TFileStream.Create(UriToFilenameSafe(Url),fmCreate);
    try Target.CopyFrom(Source,0); finally Target.Free; end;
  finally Source.Free; end;
  Notice := 'File saved';
  {$endif}
end;

procedure TChatView.ShowPicture(Host: TCastleUserInterface; const Data: string; X,Y,Side: Single);
var
  S: TStringStream;
  Image: TCastleImageControl;
  Mime: string;
begin
  Mime := PictureType(Data);
  if Mime = '' then Exit;
  Image := TCastleImageControl.Create(Dynamic);
  S := TStringStream.Create(Data);
  try
    try
      Image.Image := LoadImage(S,Mime,[TRGBImage,TRGBAlphaImage]);
    except
      on E: Exception do Exit;
    end;
  finally
    S.Free;
  end;
  Image.Stretch := True;
  Image.ProportionalScaling := psFit;
  Image.Width := Side;
  Image.Height := Side;
  Image.Translation := Vector2(X,Y);
  Host.InsertFront(Image);
end;

function Nick(const Address: string): string;
begin
  Result := Copy(Address, 1, Pos('@', Address) - 1);
end;

function StatusLabel(Status: TBuddyStatus): string;
begin
  case Status of
    bsAway: Result := 'Away';
    bsExtendedAway: Result := 'Extended away';
    bsDoNotDisturb: Result := 'Busy';
    bsOffline: Result := 'Offline';
    else Result := 'Online';
  end;
end;

function Grouped(const S: string): string;
var
  I: Integer;
begin
  Result := S;
  for I := 7 downto 1 do
    if I mod 4 = 0 then Insert(#10, Result, I * 8 + 1)
    else Insert(' ', Result, I * 8 + 1);
end;

function PrintKey(const Hex: string): string;
var
  Key: TBarevKey;
begin
  if not ParseKey(Hex, Key) then raise EBarevStore.Create('Invalid public key');
  Result := Grouped(Copy(Fingerprint(Key), 8, 64));
end;

function TBarevEdit.Press(const Event: TInputPressRelease): Boolean;
{$ifdef android}
var
  HadKeyboard: Boolean;
{$endif}
begin
  {$ifdef android}
  HadKeyboard := Container.ForceCaptureInput = Self;
  {$endif}
  Result := inherited Press(Event);
  {$ifdef android}
  { Some IMEs hide the keyboard without notifying Castle, leaving this edit as
    the keyboard target. Tapping the already focused edit then does nothing. }
  if HadKeyboard and (Container.ForceCaptureInput = Self) and
    Event.IsMouseButton(TCastleMouseButton.buttonLeft) then
    Container.ShowOnScreenKeyboard(Self, Text, PasswordChar <> #0);
  {$endif}
end;

procedure TChatView.Start;
begin
  inherited;
  ChatEdit := TBarevEdit.Create(Self);
  ChatEdit.AutoSizeHeight := False;
  StyleEdit(ChatEdit, 'Write a message', 4096);
  ChatEdit.KeepInFront := True;
  ChatEdit.Exists := False;
  BackupEdit := TBarevEdit.Create(Self);
  BackupEdit.AutoSizeHeight := False;
  StyleEdit(BackupEdit, 'Backup password', 1024);
  BackupEdit.PasswordChar := '*';
  BackupEdit.KeepInFront := True;
  BackupEdit.Exists := False;
  {$ifdef android}Messaging.OnReceive.Add(@Received);{$endif}
  try
    Profile := UriToFilenameSafe('castle-config:/profile');
    {$ifndef android}
    if GetEnvironmentVariable('BAREV_PROFILE') <> '' then
      Profile := ExpandFileName(GetEnvironmentVariable('BAREV_PROFILE'));
    {$endif}
    Store := TBarevStore.Create(Profile);
    if Store.JID = '' then
    begin
      Switch(pgSetup);
      Fields[2] := BAREV_DEFAULT_PORT_STR;
      Detect;
    end else
    begin
      Switch(pgContacts);
      Connect;
    end;
  except
    on E: Exception do
    begin
      Switch(pgError);
      Notice := E.Message;
    end;
  end;
end;

procedure TChatView.Stop;
begin
  {$ifdef android}Messaging.OnReceive.Remove(@Received);{$endif}
  BackupPassword := '';
  if Profile <> '' then
  begin
    DeleteFile(Profile + '/backup-export.barev');
    DeleteFile(Profile + '/backup-export.barev.tmp');
    DeleteFile(Profile + '/identity-qr.png');
    DeleteFile(Profile + '/identity-qr.png.tmp');
    {$ifdef android}
    if BackupPath <> '' then
    begin
      DeleteFile(BackupPath);
      BackupPath := '';
    end;
    {$endif}
  end;
  if ChatEdit <> nil then
  begin
    ChatEdit.Focused := False;
    FreeAndNil(ChatEdit);
  end;
  if BackupEdit <> nil then
  begin
    BackupEdit.Focused := False;
    FreeAndNil(BackupEdit);
  end;
  FreeAndNil(Session);
  FreeAndNil(Store);
  FreeAndNil(Dynamic);
  inherited;
end;

procedure TChatView.Connect;
begin
  FreeAndNil(Session);
  Session := TBarevSession.Create(Store, @Incoming);
end;

procedure TChatView.Incoming(Sender: TObject);
{$ifdef android}
var
  F: THandle;
{$endif}
begin
  {$ifdef android}
  F := FileCreate(Profile + '/incoming');
  if F <> THandle(-1) then FileClose(F);
  {$endif}
end;

procedure TChatView.Detect;
{$ifndef android}
var
  IPs: TStringList;
{$endif}
begin
  {$ifdef android}
  Messaging.Send(['barev-address']);
  {$else}
  IPs := GetLocalYggdrasilIPs;
  try
    if IPs.Count > 0 then Fields[1] := BarevHost(IPs[0]);
  finally
    IPs.Free;
  end;
  {$endif}
  Dirty := True;
end;

procedure TChatView.CopyText(const S: string);
begin
  {$ifdef android}
  Messaging.Send(['barev-copy', S]);
  {$else}
  Clipboard.AsText := S;
  {$endif}
end;

{$ifdef android}
function TChatView.Received(const Parts: TCastleStringList; const Data: TMemoryStream): Boolean;
var
  Bytes: string;
  Inset: Single;
begin
  if Parts.Count = 0 then Exit(False);
  Result := True;
  if Parts[0] = 'barev-file-saved' then Notice := 'File saved'
  else if Parts[0] = 'barev-file-error' then Notice := 'Could not save the file'
  else if Parts[0] = 'barev-backup-opened' then
  begin
    if (Parts.Count > 1) and FileExists(Parts[1]) then
    begin
      {$ifdef android}
      if (BackupPath <> '') and (BackupPath <> Parts[1]) then DeleteFile(BackupPath);
      {$endif}
      BackupPath := Parts[1];
      BackupPassword := '';
      BackupReturnPage := pgSetup;
      Switch(pgRestore);
    end else Notice := 'Could not open the backup file';
  end else if Parts[0] = 'barev-backup-open-error' then
    Notice := 'Could not open the backup file'
  else if Parts[0] = 'barev-backup-open-cancelled' then
    Notice := 'Backup selection cancelled'
  else if Parts[0] = 'barev-backup-save-error' then
  begin
    DeleteFile(Profile + '/backup-export.barev');
    Notice := 'Could not save the backup';
  end else if Parts[0] = 'barev-backup-saved' then
  begin
    DeleteFile(Profile + '/backup-export.barev');
    Notice := 'Encrypted backup saved';
  end else if Parts[0] = 'barev-backup-save-cancelled' then
  begin
    DeleteFile(Profile + '/backup-export.barev');
    Notice := 'Backup was not saved';
  end else if Parts[0] = 'barev-qr-save-error' then
  begin
    DeleteFile(Profile + '/identity-qr.png');
    Notice := 'Could not save the QR code';
  end else if Parts[0] = 'barev-qr-saved' then
  begin
    DeleteFile(Profile + '/identity-qr.png');
    Notice := 'QR code saved';
  end else if Parts[0] = 'barev-qr-save-cancelled' then
  begin
    DeleteFile(Profile + '/identity-qr.png');
    Notice := 'QR code was not saved';
  end else if Parts[0] = 'barev-qr-image' then
  begin
    try
      if (Data = nil) or (Data.Size = 0) or (Data.Size > MaxImageBytes) then
        raise EBarevQRDecode.Create('Choose an image up to 16 MiB');
      SetString(Bytes, PAnsiChar(Data.Memory), Data.Size);
      UseQRImage(Bytes);
    except
      on E: Exception do Notice := E.Message;
    end;
  end else if Parts[0] = 'barev-qr-error' then
    Notice := 'Could not read the QR image'
  else if Parts[0] = 'barev-qr-cancelled' then
    Notice := 'QR scan cancelled'
  else if Parts[0] = 'barev-picture' then
  begin
    try
      if (Data = nil) or (Data.Size = 0) or (Data.Size > MaxImageBytes) then
        raise EBarevStore.Create('Choose an image up to 16 MiB');
      SetString(Bytes,PAnsiChar(Data.Memory),Data.Size);
      UsePicture(Bytes);
    except
      on E: Exception do Notice := E.Message;
    end;
  end else if Parts[0] = 'keyboard-inset' then
  begin
    Inset := 0;
    if (Parts.Count > 1) and (Container.UIScale > 0) then
      Inset := StrToIntDef(Parts[1], 0) / Container.UIScale;
    KeyboardInset := Inset;
  end else if Parts[0] = 'barev-host' then
  begin
    if (Page = pgSetup) and (Parts.Count > 1) and (BarevHost(Parts[1]) <> '') then
      Fields[1] := BarevHost(Parts[1])
    else Notice := 'Start Yggdrasil, then tap Detect.';
  end else Exit(False);
  Dirty := True;
end;
{$endif}

procedure TChatView.Switch(ToPage: TPage);
begin
  if Page in [pgBackup, pgRestore] then
  begin
    BackupPassword := '';
    if BackupEdit <> nil then BackupEdit.Text := '';
  end;
  if (Page = pgChat) and (Session <> nil) then
  begin
    Session.Acquire;
    try Session.Typing(Peer,False); finally Session.Release; end;
  end;
  if (Page = pgChat) and (ChatEdit <> nil) then
  begin
    ChatEdit.Focused := False;
    ChatEdit.Exists := False;
  end;
  LastDraft := '';
  Page := ToPage;
  Dirty := True;
  Notice := '';
  Before := 0;
end;

procedure TChatView.SaveFields;
var
  I: Integer;
begin
  if ChatEdit <> nil then Fields[3] := ChatEdit.Text;
  if (BackupEdit <> nil) and (Page in [pgBackup, pgRestore]) then
    BackupPassword := BackupEdit.Text;
  for I := 0 to High(Edits) do
    if Edits[I] <> nil then Fields[I] := Edits[I].Text;
end;

procedure TChatView.Click(Sender: TObject);
begin
  Act(TCastleButton(Sender).Tag);
end;

procedure TChatView.Act(Action: Integer);
var
  I, Port: Integer;
  Key: TBarevKey;
begin
  SaveFields;
  Notice := '';
  Dirty := True;
  try
    if Action >= RowAction then
    begin
      if Action >= SaveFileAction then
      begin
        I := Action-SaveFileAction;
        ExportFile(Files[I].Name,Files[I].Path);
        Exit;
      end;
      if Action >= PictureAction then
      begin
        Session.Acquire;
        try ViewedImage := Store.ImageBytes(PictureIDs[Action-PictureAction]); finally Session.Release; end;
        Switch(pgPicture);
        Exit;
      end;
      Peer := Rows[Action - RowAction].JID;
      Fields[3] := '';
      if ChatEdit <> nil then ChatEdit.Text := '';
      Switch(pgChat);
      Exit;
    end;
    Port := StrToIntDef(Trim(Fields[2]), 0);
    case TAction(Action) of
      acBack:
        case Page of
          pgVerify, pgRemove: Switch(pgAdd);
          pgPicture:
            begin
              ViewedImage := '';
              Switch(pgChat);
            end;
          pgAdd: if Editing then Switch(pgChat) else Switch(pgContacts);
          pgScan: Switch(pgAdd);
          pgChat, pgIdentity: Switch(pgContacts);
          pgBackup: Switch(BackupReturnPage);
          pgRestore:
            begin
              {$ifdef android}
              if BackupPath <> '' then
              begin
                DeleteFile(BackupPath);
                BackupPath := '';
              end;
              {$endif}
              Switch(pgSetup);
            end;
          pgQR: Switch(pgIdentity);
        end;
      acDetect: Detect;
      acSetup:
        begin
          Store.Setup(Trim(Fields[0]) + '@' + Trim(Fields[1]), Port);
          Connect;
          Switch(pgIdentity);
        end;
      acIdentity: Switch(pgIdentity);
      acExportBackup:
        begin
          BackupPassword := '';
          BackupReturnPage := pgContacts;
          Switch(pgBackup);
        end;
      acRestoreBackup: ChooseBackup;
      acSaveBackup: ExportBackup;
      acImportBackup: ImportBackup;
      acShowQR:
        begin
          ViewedQR := BuildQR;
          Switch(pgQR);
        end;
      acSaveQR: SaveQR;
      acCopyQR:
        begin
          CopyText(BuildQRPayload);
          Notice := 'Contact code copied';
        end;
      acScan: Switch(pgScan);
      acScanCamera:
        begin
          {$ifdef android}Messaging.Send(['barev-scan-qr-camera']);{$endif}
        end;
      acScanImage: SelectQRImage;
      acPicture, acAvatar: SelectPicture(Action = Ord(acAvatar));
      acClearAvatar:
        begin
          Session.Acquire;
          try Session.SetAvatar(''); finally Session.Release; end;
        end;
      acOnline, acAway, acDND:
        begin
          Session.Acquire;
          try
            case TAction(Action) of
              acAway: Session.SetStatus(bsAway);
              acDND: Session.SetStatus(bsDoNotDisturb);
              else Session.SetStatus(bsAvailable);
            end;
          finally Session.Release; end;
        end;
      acAccept, acDecline:
        begin
          Session.Acquire;
          try Session.Answer(Peer, Action = Ord(acAccept)); finally Session.Release; end;
        end;
      acAcceptFile, acDeclineFile:
        begin
          Session.Acquire;
          try Session.AnswerFile(Peer,Action = Ord(acAcceptFile)); finally Session.Release; end;
        end;
      acCopyAddress: CopyText(Store.JID);
      acCopyKey: CopyText(KeyHex(Store.Key));
      acAdd, acEdit:
        begin
          Editing := Action = Ord(acEdit);
          Fields[0] := '';
          Fields[1] := '';
          Fields[2] := BAREV_DEFAULT_PORT_STR;
          if Editing then
            for I := 0 to High(Rows) do
              if Rows[I].JID = Peer then
              begin
                Fields[0] := Peer;
                Fields[1] := KeyHex(Rows[I].Key);
                Fields[2] := IntToStr(Rows[I].Port);
              end;
          Switch(pgAdd);
        end;
      acCompare:
        begin
          Fields[0] := Trim(Fields[0]);
          Fields[1] := LowerCase(Trim(Fields[1]));
          if (Port <= 0) or (Port > High(Word)) then raise EBarevStore.Create('Invalid port');
          if not ParseKey(Fields[1], Key) then raise EBarevStore.Create('Enter a 64-digit public key');
          Session.Acquire;
          try
            Previous := Store.SavedKey(Fields[0]);
          finally
            Session.Release;
          end;
          Switch(pgVerify);
        end;
      acRemove: Switch(pgRemove);
      acConfirmRemove:
        begin
          FreeAndNil(Session);
          try
            Store.Remove(Peer);
          finally
            Connect;
          end;
          Switch(pgContacts);
        end;
      acApprove:
        begin
          FreeAndNil(Session);
          try
            Store.Approve(Fields[0], Fields[1], Previous, Port);
          finally
            Connect;
          end;
          Peer := BarevJID(Fields[0]);
          Fields[3] := '';
          if ChatEdit <> nil then ChatEdit.Text := '';
          Switch(pgChat);
        end;
      acSend:
        begin
          if Trim(Fields[3]) = '' then Exit;
          Session.Acquire;
          try
            Session.Send(Peer, Fields[3]);
            Fields[3] := '';
            if ChatEdit <> nil then ChatEdit.Text := '';
            Before := 0;
          finally
            Session.Release;
          end;
        end;
      acMore: Before := Oldest;
      acRecent: Before := 0;
      acBackground:
        begin
          Background := not Background;
          {$ifdef android}
          if Background then Messaging.Send(['barev-background', 'on'])
          else Messaging.Send(['barev-background', 'off']);
          {$endif}
        end;
    end;
  except
    on E: Exception do Notice := E.Message;
  end;
end;

function TChatView.Panel(Host: TCastleUserInterface; X,Y,AW,AH: Single;
  Color: TCastleColor): TCastleRectangleControl;
begin
  Result := TCastleRectangleControl.Create(Dynamic);
  Result.Color := Color;
  Result.Width := AW;
  Result.Height := AH;
  Result.Translation := Vector2(X,Y);
  Host.InsertFront(Result);
end;

function TChatView.TextAt(Host: TCastleUserInterface; X,Y,Size: Single;
  const Value: string; Color: TCastleColor): TCastleLabel;
begin
  Result := TCastleLabel.Create(Dynamic);
  Result.Caption := Value;
  Result.FontSize := Size;
  Result.Color := Color;
  Result.Translation := Vector2(X,Y);
  Host.InsertFront(Result);
end;

function TChatView.Button(Host: TCastleUserInterface; X,Y,AW,AH: Single;
  const Title: string; Action: Integer; Light: Boolean): TCastleButton;
begin
  Result := TCastleButton.Create(Dynamic);
  Result.AutoSize := False;
  Result.Width := AW;
  Result.Height := AH;
  Result.Translation := Vector2(X,Y);
  Result.CustomBackground := True;
  Result.CustomTextColorUse := True;
  if Light then
  begin
    Result.CustomColorNormal := White;
    Result.CustomColorFocused := Mint;
    Result.CustomColorPressed := Paper;
    Result.CustomTextColor := Teal;
  end else
  begin
    Result.CustomColorNormal := Teal;
    Result.CustomColorFocused := Teal;
    Result.CustomColorPressed := Ink;
    Result.CustomTextColor := White;
  end;
  Result.Caption := Title;
  Result.FontSize := 15;
  Result.Tag := Action;
  Result.OnClick := @Click;
  Host.InsertFront(Result);
end;

procedure TChatView.StyleEdit(E: TCastleEdit; const Hint: string; MaxLength: Cardinal);
begin
  E.Placeholder := Hint;
  E.FontSize := 16;
  E.Padding := 10;
  E.Frame := False;
  E.BackgroundColor := White;
  E.FocusedColor := Ink;
  E.UnfocusedColor := Ink;
  E.PlaceholderColor := Muted;
  E.AutoOnScreenKeyboard := True;
  E.MaxLength := MaxLength;
  E.Translation := Vector2(0,0);
end;

procedure TChatView.Input(Index: Integer; X,Y,AW: Single; const Hint: string);
begin
  Edits[Index] := TBarevEdit.Create(Dynamic);
  with Edits[Index] do
  begin
    Text := Fields[Index];
    AutoSizeHeight := True;
    Width := AW;
    StyleEdit(Edits[Index], Hint, 384);
    Translation := Vector2(X,Y);
  end;
  InsertFront(Edits[Index]);
end;

procedure TChatView.ChatInput(X,Y,AW: Single);
begin
  if ChatEdit = nil then Exit;
  ChatEdit.Exists := True;
  ChatEdit.Width := AW;
  ChatEdit.Height := 40;
  ChatEdit.Translation := Vector2(X,Y);
  if not ChatEdit.Focused and (ChatEdit.Text <> Fields[3]) then
    ChatEdit.Text := Fields[3];
  InsertFrontIfNotExists(ChatEdit);
end;

procedure TChatView.ScrollBox(Y1, Y2: Single);
begin
  Area := TCastleScrollView.Create(Dynamic);
  Area.Translation := Vector2(0, Y1);
  Area.Width := W;
  Area.Height := Max(1, Y2 - Y1);
  Area.ScrollBarWidth := 5;
  Area.ScrollArea.AutoSizeToChildren := False;
  Area.ScrollArea.Width := W;
  InsertFront(Area);
end;

procedure TChatView.DrawContacts;
var
  I: Integer;
  Y: Single;
  C: TContact;
  Row: TCastleButton;
  State, Preview: string;
begin
  TextAt(Self, 18,H-43,23,'Barev',White);
  Button(Self,W-270,H-54,80,44,'Backup',Ord(acExportBackup));
  Button(Self,W-184,H-54,84,44,'My ID',Ord(acIdentity));
  Button(Self,W-94,H-54,88,44,'+ Contact',Ord(acAdd));
  if Length(Rows) = 0 then
  begin
    TextAt(Self,22,H-139,21,'Your contacts',Ink);
    TextAt(Self,22,H-216,15,'Share your address and public key from My ID. Add a contact and compare fingerprints before chatting.',Muted).MaxWidth := W-44;
    Exit;
  end;
  ScrollBox(0, H-64);
  Area.ScrollArea.Height := Length(Rows)*80;
  for I := 0 to High(Rows) do
  begin
    C := Rows[I];
    Y := Area.ScrollArea.Height - (I+1)*80;
    Row := Button(Area.ScrollArea,0,Y,W-5,79,'',RowAction+I,True);
    State := Session.Status(C.JID);
    Preview := C.Preview;
    if Preview = '' then Preview := C.JID;
    ShowPicture(Row,Session.AvatarPreview(C.JID),8,16,46);
    TextAt(Row,62,42,18,ShortText(Nick(C.JID),Trunc((W-192)/12)),Ink);
    TextAt(Row,62,15,14,ShortText(Preview,Trunc((W-124)/10)),Muted);
    TextAt(Row,W-124,44,13,State,Teal);
    if C.Unread > 0 then TextAt(Row,W-53,13,15,IntToStr(C.Unread),Teal);
  end;
end;

procedure TChatView.DrawChat;
var
  Messages: THistory;
  Msg: TChatMessage;
  Y,X,BW,BH: Single;
  Bubble: TCastleRectangleControl;
  Body: TCastleLabel;
  Stamp: string;
  ChatBottom: Single;
  Offer: Integer;
  ImageIndex, FileIndex, Percent: Integer;
  OpenButton: TCastleButton;
  Direct: TDirectReceiver;
  {$ifdef android}Kb: Single;{$endif}
begin
  TextAt(Self,84,H-31,18,ShortText(Nick(Peer),Trunc((W-175)/12)),White);
  TextAt(Self,84,H-51,13,Session.Status(Peer),Mint);
  Button(Self,W-82,H-54,76,44,'Key',Ord(acEdit));
  ShowPicture(Self,Session.AvatarPreview(Peer),W-133,H-55,44);
  {$ifdef android}
  Kb := KeyboardInset;
  Button(Self,8,32+Kb,60,42,'Image',Ord(acPicture),True);
  ChatInput(74,32+Kb,W-168);
  Button(Self,W-86,32+Kb,74,40,'Send',Ord(acSend));
  ChatBottom := 86+Kb;
  {$else}
  Button(Self,8,12,60,42,'Image',Ord(acPicture),True);
  ChatInput(74,12,W-168);
  Button(Self,W-86,12,74,40,'Send',Ord(acSend));
  ChatBottom := 66;
  {$endif}
  Offer := Session.OfferSize(Peer);
  if Offer > 0 then
  begin
    Button(Self,10,ChatBottom,W-114,40,'Receive image ('+IntToStr((Offer+1023) div 1024)+' KiB)',Ord(acAccept));
    Button(Self,W-100,ChatBottom,90,40,'Decline',Ord(acDecline),True);
    ChatBottom := ChatBottom+48;
  end;
  Direct := Session.DirectFile(Peer);
  if (Direct <> nil) and (Direct.State in [dfOffer..dfPayload]) then
  begin
    if Direct.State = dfOffer then
    begin
      Button(Self,10,ChatBottom,100,40,'Accept file',Ord(acAcceptFile));
      Button(Self,116,ChatBottom,90,40,'Decline',Ord(acDeclineFile),True);
    end else Button(Self,10,ChatBottom,160,40,'Cancel download',Ord(acDeclineFile),True);
    TextAt(Self,12,ChatBottom+44,14,ShortText(Direct.Name,Trunc((W-105)/9))+
      '  ·  '+IntToStr(Direct.Size)+' B',Ink);
    ChatBottom := ChatBottom+72;
  end;
  ScrollBox(ChatBottom,H-64);
  if Before = 0 then Store.MarkRead(Peer);
  Messages := Store.History(Peer, Before);
  Y := 8;
  if Before <> 0 then
  begin
    Button(Area.ScrollArea,16,Y,W-32,40,'Latest messages',Ord(acRecent),True);
    Y := Y + 52;
  end;
  if Length(Messages) = 0 then
    TextAt(Area.ScrollArea,20,Y+14,14,'Messages wait here until you both connect.',Muted).MaxWidth := W-40;
  ImageIndex := 0;
  FileIndex := 0;
  for Msg in Messages do
  begin
    Oldest := Msg.ID;
    Bubble := Panel(Area.ScrollArea,0,Y,1,1,White);
    Body := TextAt(Bubble,12,29,16,Msg.Body,Ink);
    Body.MaxWidth := W*0.79-24;
    Stamp := FormatDateTime('dd mmm  hh:nn', UnixToDateTime(Msg.Stamp, False));
    if Msg.Failed then Stamp := Stamp + '   Failed'
    else if Msg.Pending then
    begin
      Percent := Session.SendingPercent(Peer,Msg.ID);
      if Percent < 0 then Stamp := Stamp + '   Queued'
      else Stamp := Stamp + '   Sending '+IntToStr(Percent)+'%';
    end;
    BW := Max(Body.EffectiveWidth,TextAt(Bubble,12,8,12,Stamp,Muted).EffectiveWidth) + 24;
    BH := Body.EffectiveHeight + 40;
    if Msg.Thumbnail <> '' then
    begin
      PictureIDs[ImageIndex] := Msg.ID;
      OpenButton := Button(Bubble,10,30,160,160,'',PictureAction+ImageIndex,True);
      ShowPicture(OpenButton,Msg.Thumbnail,2,2,156);
      Inc(ImageIndex);
      Body.Exists := False;
      BW := Max(BW,180);
      BH := 198;
    end;
    if Msg.FilePath <> '' then
    begin
      Files[FileIndex].Name := Msg.Body;
      Files[FileIndex].Path := Msg.FilePath;
      Button(Bubble,12,BH-2,105,38,'Save file…',SaveFileAction+FileIndex,True);
      Inc(FileIndex);
      BH := BH+44;
      BW := Max(BW,134);
    end;
    X := 14;
    if Msg.Outgoing then
    begin
      X := W - BW - 14;
      Bubble.Color := Mint;
    end;
    Bubble.Width := BW;
    Bubble.Height := BH;
    Bubble.Translation := Vector2(X,Y);
    Y := Y + BH + 9;
  end;
  if Length(Messages) = 40 then
  begin
    Button(Area.ScrollArea,16,Y,W-32,40,'Older messages',Ord(acMore),True);
    Y := Y + 52;
  end;
  Area.ScrollArea.Height := Max(Area.Height, Y);
  Area.Scroll := Area.ScrollMax;
end;

procedure TChatView.DrawForm;
var
  Size: Single;
  S: string;
begin
  Size := Min(15, (W-44)/24);
  case Page of
    pgSetup, pgAdd:
      begin
        if Page = pgSetup then
        begin
          TextAt(Self,20,H-44,24,'Barev',White);
          TextAt(Self,20,H-119,23,'Create your identity',Ink);
          TextAt(Self,20,H-169,15,'Start Yggdrasil, then choose a nickname for this device.',Muted).MaxWidth := W-40;
          Input(0,20,H-233,W-40,'Nickname');
          Input(1,20,H-294,W-133,'Yggdrasil IPv6');
          Button(Self,W-105,H-294,85,44,'Detect',Ord(acDetect));
          Button(Self,20,H-429,W-40,48,'Create identity',Ord(acSetup));
          Button(Self,20,H-490,W-40,44,'Restore encrypted backup',Ord(acRestoreBackup),True);
        end else
        begin
          TextAt(Self,85,H-42,20,'Contact identity',White);
          Button(Self,W-98,H-54,92,44,'Scan QR',Ord(acScan));
          TextAt(Self,20,H-125,15,'Use the public key from your contact’s Barev identity, or scan their contact QR code.',Muted).MaxWidth := W-40;
          TextAt(Self,20,H-178,13,'Barev address',Teal);
          Input(0,20,H-233,W-40,'nickname@IPv6');
          Input(1,20,H-294,W-40,'Ed25519 public key');
          Button(Self,20,H-429,W-40,48,'Compare fingerprints',Ord(acCompare));
          if Editing then
            Button(Self,20,H-490,W-40,44,'Remove contact',Ord(acRemove),True);
        end;
        TextAt(Self,20,H-341,15,'TCP port',Muted);
        Input(2,W-149,H-354,129,'Port');
      end;
    pgScan:
      begin
        TextAt(Self,85,H-42,20,'Scan contact QR',White);
        TextAt(Self,20,H-130,15,'Choose a photo or image containing a Barev contact code. Compare the fingerprint before trusting the contact.',Muted).MaxWidth := W-40;
        {$ifdef android}
        Button(Self,20,H-250,W-40,48,'Take photo',Ord(acScanCamera));
        Button(Self,20,H-310,W-40,48,'Choose image',Ord(acScanImage),True);
        {$else}
        Button(Self,20,H-250,W-40,48,'Choose image',Ord(acScanImage));
        {$endif}
      end;
    pgIdentity:
      begin
        TextAt(Self,85,H-42,20,'My identity  ·  '+StatusLabel(Session.MyStatus),White);
        ShowPicture(Self,Store.Avatar(Store.JID),W-58,H-55,44);
        TextAt(Self,20,H-104,14,'Address   /   port ' + IntToStr(Store.Port),Teal);
        TextAt(Self,20,H-162,15,Store.JID,Ink).MaxWidth := W-40;
        Button(Self,20,H-224,W*0.58,44,'Copy address',Ord(acCopyAddress),True);
        Button(Self,26+W*0.58,H-224,W*0.42-46,44,'QR code',Ord(acShowQR));
        TextAt(Self,20,H-265,14,'Ed25519 public key',Teal);
        TextAt(Self,20,H-319,Size,Grouped(KeyHex(Store.Key)),Ink);
        Button(Self,20,H-383,W-40,44,'Copy public key',Ord(acCopyKey),True);
        TextAt(Self,20,H-413,14,'SHA-256 fingerprint',Teal);
        TextAt(Self,20,H-461,Size,PrintKey(KeyHex(Store.Key)),Ink);
        Button(Self,20,H-514,W*0.55,42,'Choose avatar',Ord(acAvatar));
        Button(Self,W*0.55+26,H-514,W*0.45-46,42,'Clear',Ord(acClearAvatar),True);
        Button(Self,20,H-566,Trunc((W-56)/3),40,'Online',Ord(acOnline),
          Session.MyStatus <> bsAvailable);
        Button(Self,28+Trunc((W-56)/3),H-566,Trunc((W-56)/3),40,'Away',Ord(acAway),
          Session.MyStatus <> bsAway);
        Button(Self,36+2*Trunc((W-56)/3),H-566,Trunc((W-56)/3),40,'Busy',Ord(acDND),
          Session.MyStatus <> bsDoNotDisturb);
        {$ifdef android}
        if Background then S := 'Stop background listening' else S := 'Listen in background';
        Button(Self,20,H-622,W-40,44,S,Ord(acBackground));
        {$endif}
      end;
    pgVerify:
      begin
        TextAt(Self,85,H-42,20,'Verify identity',White);
        TextAt(Self,20,H-129,16,BarevJID(Fields[0]),Ink).MaxWidth := W-40;
        TextAt(Self,20,H-198,15,'Compare this SHA-256 fingerprint with your contact over a trusted channel.',Muted).MaxWidth := W-40;
        TextAt(Self,20,H-266,Size,PrintKey(Fields[1]),Teal);
        S := 'I verified this key';
        if (Previous <> '') and (Previous <> Fields[1]) then
        begin
          TextAt(Self,20,H-319,15,'Key changed. Previously trusted:',Warning);
          TextAt(Self,20,H-376,Size,PrintKey(Previous),Ink);
          S := 'Replace verified key';
        end;
        Button(Self,20,H-451,W-40,48,S,Ord(acApprove));
      end;
    pgRemove:
      begin
        TextAt(Self,85,H-42,20,'Remove contact?',White);
        TextAt(Self,20,H-132,16,Peer,Ink).MaxWidth := W-40;
        TextAt(Self,20,H-216,15,'The verified key and chat history stay on this device. Queued messages wait until you add this contact again.',Muted).MaxWidth := W-40;
        Button(Self,20,H-300,W-40,48,'Remove contact',Ord(acConfirmRemove));
      end;
    pgBackup:
      begin
        TextAt(Self,85,H-42,20,'Export backup',White);
        TextAt(Self,20,H-125,15,'This includes your identity, contacts, messages, images, avatars, and received files.',Muted).MaxWidth := W-40;
        TextAt(Self,20,H-205,14,'Backup password',Teal);
        BackupEdit.Text := BackupPassword;
        BackupEdit.Width := W-40;
        BackupEdit.Height := 46;
        BackupEdit.Translation := Vector2(20,H-248);
        BackupEdit.Exists := True;
        InsertFrontIfNotExists(BackupEdit);
        Button(Self,20,H-345,W-40,48,'Create encrypted backup',Ord(acSaveBackup));
      end;
    pgRestore:
      begin
        TextAt(Self,85,H-42,20,'Restore backup',White);
        TextAt(Self,20,H-125,15,'A backup can be restored only into an empty profile. The account identity and contacts will be replaced by the backup contents.',Muted).MaxWidth := W-40;
        TextAt(Self,20,H-230,14,'Backup password',Teal);
        BackupEdit.Text := BackupPassword;
        BackupEdit.Width := W-40;
        BackupEdit.Height := 46;
        BackupEdit.Translation := Vector2(20,H-273);
        BackupEdit.Exists := True;
        InsertFrontIfNotExists(BackupEdit);
        Button(Self,20,H-370,W-40,48,'Restore backup',Ord(acImportBackup));
      end;
    pgQR:
      begin
        TextAt(Self,85,H-42,20,'My Barev QR code',White);
        Size := Min(W-32,H-150);
        ShowPicture(Self,ViewedQR,(W-Size)/2,85,Size);
        Button(Self,20,H-105,W*0.5-26,44,'Save PNG',Ord(acSaveQR));
        Button(Self,W*0.5+6,H-105,W*0.5-26,44,'Copy contact code',Ord(acCopyQR),True);
      end;
    pgError: TextAt(Self,20,H-44,20,'Cannot open profile',White);
    pgPicture:
      begin
        TextAt(Self,85,H-42,20,'Image',White);
        Size := Min(W-16,H-80);
        ShowPicture(Self,ViewedImage,(W-Size)/2,(H-64-Size)/2,Size);
      end;
  end;
end;

procedure TChatView.Rebuild;
var
  ErrorText: string;
begin
  Dirty := False;
  FreeAndNil(Dynamic);
  FillChar(Edits, SizeOf(Edits), 0);
  if ChatEdit <> nil then ChatEdit.Exists := Page = pgChat;
  if BackupEdit <> nil then BackupEdit.Exists := Page in [pgBackup, pgRestore];
  Dynamic := TComponent.Create(nil);
  W := Container.UnscaledWidth;
  H := Container.UnscaledHeight;
  Panel(Self,0,0,W,H,Paper);
  {$ifdef android}H := H - 31;{$endif}
  Panel(Self,0,H-64,W,Container.UnscaledHeight-H+64,Teal);
  if not (Page in [pgSetup,pgContacts,pgError]) then
    Button(Self,4,H-54,72,44,'‹ Back',Ord(acBack));
  ErrorText := Notice;
  if Session <> nil then Session.Acquire;
  try
    if Session <> nil then
    begin
      Revision := Session.Revision;
      if ErrorText = '' then ErrorText := Session.Error;
    end;
    try
      if Page in [pgContacts,pgChat] then Rows := Store.Contacts;
      case Page of
        pgContacts: DrawContacts;
        pgChat: DrawChat;
        else DrawForm;
      end;
    except
      on E: Exception do ErrorText := E.Message;
    end;
  finally
    if Session <> nil then Session.Release;
  end;
  if ErrorText <> '' then
    TextAt(Self,18,74,14,ErrorText,Warning).MaxWidth := W-36;
end;

procedure TChatView.Resize;
var
  Scale: Single;
begin
  inherited;
  if (Container.PixelsWidth = 0) or (Container.PixelsHeight = 0) then Exit;
  {$ifdef android}
  { Keep the scale stable while the keyboard changes only the window height. }
  if LastPixelsWidth <> Container.PixelsWidth then
  begin
    LastPixelsWidth := Container.PixelsWidth;
    AndroidScale := Min(Container.PixelsWidth/390, Container.PixelsHeight/655);
  end;
  Scale := AndroidScale;
  {$else}
  Scale := Min(1.0, Min(Container.PixelsWidth/355, Container.PixelsHeight/570));
  {$endif}
  if Scale > 0 then Container.UIExplicitScale := Scale;
  if not Dirty then SaveFields;
  Dirty := True;
end;

procedure TChatView.Update(const SecondsPassed: Single; var HandleInput: Boolean);
begin
  inherited;
  if (not Dirty) and (Session <> nil) and (Page in [pgContacts,pgChat]) then
  begin
    Session.Acquire;
    try
      if (Page = pgChat) and (ChatEdit <> nil) and (ChatEdit.Text <> LastDraft) then
      begin
        LastDraft := ChatEdit.Text;
        Session.Typing(Peer,LastDraft <> '');
      end;
      if Revision <> Session.Revision then
      begin
        SaveFields;
        Dirty := True;
      end;
    finally
      Session.Release;
    end;
  end;
  if Dirty then Rebuild;
end;

function TChatView.Press(const Event: TInputPressRelease): Boolean;
begin
  if Event.IsKey(keyEscape) and
    (Page in [pgChat,pgIdentity,pgAdd,pgScan,pgVerify,pgRemove,pgPicture,
      pgBackup,pgRestore,pgQR]) then
  begin
    Act(Ord(acBack));
    Exit(True);
  end;
  if Event.IsKey(keyEnter) and (Page = pgChat) then
  begin
    Act(Ord(acSend));
    Exit(True);
  end;
  Result := inherited;
end;

procedure Initialize;
var
  Font: TCastleFont;
  S: string;
  I: Integer;
begin
  SetMultiByteConversionCodePage(CP_UTF8);
  S := '…‹’';
  for I := $a0 to $17f do S := S + UnicodeCharToString(I);
  for I := $400 to $58f do S := S + UnicodeCharToString(I);
  Font := TCastleFont.Create(Application);
  Font.OptimalSize := 48;
  Font.LoadCharacters := S;
  Font.Url := 'castle-data:/DejaVuSans.ttf';
  Window.Container.DefaultFont := Font;
  Window.Container.UIScaling := usExplicitScale;
  Window.Container.View := TChatView.Create(Application);
end;

initialization
  Application.OnInitialize := @Initialize;
  Window := TCastleWindow.Create(Application);
  Application.MainWindow := Window;
  Window.Width := 440;
  Window.Height := 740;
  Window.ParseParameters;
end.
