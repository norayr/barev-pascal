unit ChatView;

{$mode objfpc}{$H+}

interface

implementation

uses UnicodeDUCET, FPWideString, Classes, SysUtils, DateUtils, Math, CastleWindow, CastleUIControls,
  CastleControls, CastleFonts, CastleColors, CastleVectors, CastleKeysMouse,
  CastleUnicode, CastleUriUtils, CastleGLUtils, CastleRenderContext,
  CastleInternalRichText, CastleRectangles, BarevNet, BarevAddress, BarevTypes,
  BarevTLS, BarevStore, BarevSession, BarevPictures, BarevDirect, BarevQR,
  BarevQRCode, BarevQRDecode, BarevReply, BarevReactions, CastleImages
  {$ifdef android}, CastleMessaging, CastleStringUtils, BarevAndroidSession
  {$else}, CastleApplicationProperties{$endif};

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
  DraftLineSpacing = 3;
  MenuItemWidth = 82;
  MenuHeight = 44;
  PickerAction = 2000000;
  PickerColumns = 6;
  PickerRows = 2;
  QuickReactions: array[0..PickerColumns*PickerRows-1] of string =
    ('👍', '❤️', '😂', '😮', '😢', '🎉', '👎', '🔥', '👀', '🙏', '😄', '😡');

type
  TBarevEdit = class(TCastleEdit)
  public
    function Press(const Event: TInputPressRelease): Boolean; override;
  end;

  TChatEdit = class(TBarevEdit)
  private
    FScissor: TScissor;
    FBlinkTime: Single;
    FRichText: TRichText;
    FLastText: string;
    FLastWidth: Single;
    function WrappedText: TRichText;
  protected
    procedure DoChange; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Render; override;
    procedure Update(const SecondsPassed: Single; var HandleInput: Boolean); override;
    procedure FontChanged; override;
    function WrappedHeight: Single;
  end;

  TBarevBubble = class(TCastleRectangleControl)
  public
    Body: string;
    ReplyID: Int64;
    Outgoing: Boolean;
    Mine: TReactions;
  end;

  TPage = (pgSetup, pgContacts, pgIdentity, pgAdd, pgScan, pgVerify, pgRemove,
    pgChat, pgPicture, pgPreview, pgError, pgBackup, pgRestore, pgQR);
  {$ifdef android}
  TBackgroundListening = (blUnknown, blOff, blStarting, blListening, blStopped);
  {$endif}
  TAction = (acBack, acSetup, acAdd, acIdentity, acCompare, acApprove, acSend,
    acCopyAddress, acCopyKey, acEdit, acMore, acRecent, acDetect, acBackground,
    acRemove, acConfirmRemove, acPicture, acAvatar, acClearAvatar, acOnline, acAway,
    acDND, acAccept, acDecline, acAcceptFile, acDeclineFile, acExportBackup,
    acRestoreBackup, acSaveBackup, acImportBackup, acShowQR, acSaveQR,
    acCopyQR, acScan, acScanCamera, acScanImage, acSendPicture, acCancelPicture,
    acSavePicture, acCopyInput, acPasteInput, acPasteAddress, acPasteKey,
    acReply, acCopyMessage, acCancelReply, acReact);
  TChatView = class(TCastleView)
  private
    Store: TBarevStore;
    Session: TBarevSession;
    Profile, Peer, Previous, Notice, LastDraft, PickerPeer: string;
    BackupPath, BackupPassword, ViewedQR: string;
    PendingImage: string;
    Page, BackupReturnPage: TPage;
    Rows: TContacts;
    PictureIDs: array[0..39] of Int64;
    Files: array[0..39] of record Name, Path: string; end;
    ViewedImage: string;
    Fields: array[0..3] of string;
    Edits: array[0..3] of TCastleEdit;
    ChatEdit: TChatEdit;
    BackupEdit: TCastleEdit;
    HoldTarget: TCastleUserInterface;
    HoldStart: TVector2;
    HoldTime: QWord;
    EditMenu: TCastleRectangleControl;
    MenuCopy, MenuPaste, MenuReply, MenuCopyMessage, MenuReact: TCastleButton;
    Picker: array[Low(QuickReactions)..High(QuickReactions)] of TCastleButton;
    MenuReactions: TReactions;
    MenuTarget: TCastleEdit;
    MenuBody, MenuAuthor, DraftReplyBody, DraftReplyAuthor: string;
    MenuReplyID, DraftReplyID: Int64;
    {$ifdef android}
    PasteTarget: TCastleEdit;
    PasteRequest: QWord;
    BackgroundListening: TBackgroundListening;
    {$endif}
    Dynamic: TComponent;
    Area: TCastleScrollView;
    Revision: QWord;
    Before, Oldest: Int64;
    Dirty, Editing, YggdrasilOffline: Boolean;
    LastYggdrasilCheck: QWord;
    {$ifdef android}SavingPicture: Boolean;{$endif}
    W, H, ContentTop: Single;
    {$ifdef android}
    LastPixelsWidth, FullPixelsHeight: Cardinal;
    KeyboardPixels: Integer;
    procedure SafeBorderChanged(Sender: TObject);
    procedure ApplySafeArea;
    {$endif}
    procedure Switch(ToPage: TPage);
    procedure Connect;
    procedure Disconnect;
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
    procedure FocusCompose;
    procedure ClearReply;
    procedure ReplyTo;
    function ReplyCaption(const Author, Body: string; Limit: Integer): string;
    procedure FitReplyCaption(L: TCastleLabel; MaxWidth: Single);
    procedure CreateEditMenu;
    procedure ShowEditMenu(E: TCastleEdit);
    procedure ShowMessageMenu(Bubble: TBarevBubble; const Position: TVector2);
    procedure ShowReactionPicker;
    procedure ToggleReaction(const Emoji: string);
    function DrawReactionBadges(Host: TCastleUserInterface; const Msg: TChatMessage;
      BubbleX, BubbleWidth, Y: Single): Single;
    procedure HideEditMenu;
    procedure EditChanged(Sender: TObject);
    procedure RequestPaste(E: TCastleEdit);
    procedure PasteText(E: TCastleEdit; const S: string);
    procedure BeginHold(const Sender: TCastleUserInterface;
      const Event: TInputPressRelease; var Handled: Boolean);
    procedure UpdateHold;
    procedure LongPress(const Sender: TCastleUserInterface);
    procedure ChooseBackup;
    procedure ExportBackup;
    procedure ImportBackup;
    procedure SelectQRImage;
    procedure UseQRImage(const Data: string);
    procedure SaveQR;
    function BuildQRPayload: string;
    function BuildQR: string;
    procedure SelectPicture(Avatar: Boolean);
    procedure PreviewPicture(const Data: string);
    procedure SendPendingPicture;
    procedure ClosePreview;
    procedure SavePicture;
    procedure ExportFile(const SuggestedName, SourcePath: string);
    function ShowPicture(Host: TCastleUserInterface; const Data: string; X,Y,Side: Single): Boolean;
    procedure UpdateAddress(const Address: string; AutoFill: Boolean);
    {$ifdef android}
    function Received(const Parts: TCastleStringList; const Data: TMemoryStream): Boolean;
    {$endif}
  public
    procedure Start; override;
    procedure Stop; override;
    procedure Resize; override;
    {$ifndef android}
    function AllowSuspendForInput: Boolean; override;
    {$endif}
    procedure Update(const SecondsPassed: Single; var HandleInput: Boolean); override;
    function PreviewPress(const Event: TInputPressRelease): Boolean; override;
    function Press(const Event: TInputPressRelease): Boolean; override;
  end;

var
  Window: TCastleWindow;
  ReactionFont: TCastleFont;
  {$ifndef android}
  FocusedFPS: Single;
  {$endif}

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
  Disconnect;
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
  PreviewPicture(Data);
  {$endif}
end;

procedure TChatView.PreviewPicture(const Data: string);
begin
  if (PickerPeer = '') and (Page <> pgIdentity) then Exit;
  if (PickerPeer <> '') and ((Page <> pgChat) or (Peer <> PickerPeer)) then Exit;
  if PictureType(Data) = '' then
    raise EBarevStore.Create('Choose a static PNG or JPEG up to 16 megapixels');
  SaveFields;
  PendingImage := Data;
  Switch(pgPreview);
end;

procedure TChatView.SendPendingPicture;
begin
  if PendingImage = '' then Exit;
  Session.Acquire;
  try
    if PickerPeer = '' then Session.SetAvatar(PendingImage)
    else Session.SendImage(PickerPeer,PendingImage);
  finally
    Session.Release;
  end;
  ClosePreview;
  if Page = pgIdentity then Notice := 'Avatar updated';
end;

procedure TChatView.ClosePreview;
begin
  PendingImage := '';
  if PickerPeer = '' then Switch(pgIdentity) else Switch(pgChat);
  PickerPeer := '';
end;

procedure TChatView.SavePicture;
var
  Mime, Ext, FileName, Target: string;
  Stream: TFileStream;
begin
  Mime := PictureType(ViewedImage);
  if Mime = '' then raise EBarevStore.Create('Cannot save this image');
  if Mime = 'image/png' then Ext := '.png' else Ext := '.jpg';
  FileName := 'barev-' + FormatDateTime('yyyymmdd-hhnnss-zzz', Now) + Ext;
  {$ifdef android}
  if SavingPicture then Exit;
  Target := Profile + '/picture-export' + Ext;
  {$else}
  Target := FilenameToUriSafe(IncludeTrailingPathDelimiter(GetUserDir) + FileName);
  if not Window.FileDialog('Save image', Target, False, 'Image|*.png;*.jpg;*.jpeg') then Exit;
  Target := UriToFilenameSafe(Target);
  {$endif}
  try
    Stream := TFileStream.Create(Target, fmCreate, &600);
    try
      Stream.WriteBuffer(ViewedImage[1], Length(ViewedImage));
    finally
      Stream.Free;
    end;
    {$ifdef android}
    Messaging.Send(['barev-save-picture', FileName, Target, Mime]);
    SavingPicture := True;
    {$else}
    Notice := 'Image saved';
    {$endif}
  except
    {$ifdef android}DeleteFile(Target);{$endif}
    raise;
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

function TChatView.ShowPicture(Host: TCastleUserInterface; const Data: string; X,Y,Side: Single): Boolean;
var
  S: TStringStream;
  Image: TCastleImageControl;
  Mime: string;
begin
  Result := False;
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
  Image.Translation := Vector2(X + (Side-Image.EffectiveWidth)/2,
    Y + (Side-Image.EffectiveHeight)/2);
  Host.InsertFront(Image);
  Result := True;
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
  { The keyboard target also receives touches outside its bounds. }
  if Event.IsMouseButton(TCastleMouseButton.buttonLeft) and
    not RenderRect.Contains(Event.Position) then Exit(False);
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

constructor TChatEdit.Create(AOwner: TComponent);
begin
  inherited;
  FScissor := TScissor.Create;
  AutoSizeHeight := False;
end;

destructor TChatEdit.Destroy;
begin
  FreeAndNil(FRichText);
  FScissor.Free;
  inherited;
end;

procedure TChatEdit.FontChanged;
begin
  FreeAndNil(FRichText);
  inherited;
end;

procedure TChatEdit.DoChange;
begin
  FBlinkTime := 0;
  inherited;
end;

procedure TChatEdit.Update(const SecondsPassed: Single; var HandleInput: Boolean);
begin
  inherited;
  FBlinkTime := Frac(FBlinkTime + SecondsPassed);
end;

function TChatEdit.WrappedText: TRichText;
var
  Available: Single;
  S: string;
begin
  CheckFontChanged;
  Available := Max(1, (Width - 2*Padding)*UIScale - Font.TextWidth('|'));
  if Text = '' then S := Placeholder else S := Text;
  if (FRichText = nil) or (S <> FLastText) or (Available <> FLastWidth) then
  begin
    FreeAndNil(FRichText);
    FLastText := S;
    FLastWidth := Available;
    { TStringList.Text discards the final line terminator. }
    FRichText := TRichText.Create(Font, S + #10, False);
    FRichText.Wrap(Available);
    FRichText.Width;
  end;
  Result := FRichText;
end;

function TChatEdit.WrappedHeight: Single;
var
  N: Integer;
begin
  N := Min(6, WrappedText.Count);
  Result := Max(40, Ceil(N*Font.Height/UIScale + (N-1)*DraftLineSpacing + 2*Padding));
end;

procedure TChatEdit.Render;
var
  Lines: TRichText;
  R: TFloatRectangle;
  Tint: TCastleColor;
  Baseline, Caret, Spacing: Single;
begin
  Lines := WrappedText;
  DrawRectangle(RenderRect, BackgroundColor);
  R := RenderRect.Grow(-Padding*UIScale, -Padding*UIScale);
  if Text = '' then Tint := PlaceholderColor
  else if Focused then Tint := FocusedColor
  else Tint := UnfocusedColor;
  { Keep the last line and the insertion point visible for long drafts. }
  Spacing := DraftLineSpacing*UIScale;
  Baseline := R.Bottom + Font.DescenderHeight +
    Max(0, (R.Height - Lines.Count*Font.Height - (Lines.Count-1)*Spacing)/2);
  FScissor.Rect := R.Round;
  FScissor.Enabled := True;
  try
    Lines.Print(R.Left, Baseline, Tint, Spacing);
    if Focused and Enabled and (FBlinkTime < 0.5) then
    begin
      Caret := R.Left;
      if Text <> '' then Caret := Caret + Lines.Last.KnownWidth;
      Font.Print(Caret, Baseline, FocusedColor, '|');
    end;
  finally
    FScissor.Enabled := False;
  end;
end;

procedure TChatView.Start;
begin
  inherited;
  ChatEdit := TChatEdit.Create(Self);
  StyleEdit(ChatEdit, 'Write a message', 4096);
  ChatEdit.KeepInFront := True;
  ChatEdit.Exists := False;
  BackupEdit := TBarevEdit.Create(Self);
  BackupEdit.AutoSizeHeight := False;
  StyleEdit(BackupEdit, 'Backup password', 1024);
  BackupEdit.PasswordChar := '*';
  BackupEdit.KeepInFront := True;
  BackupEdit.Exists := False;
  {$ifdef android}
  Container.OnSafeBorderChanged := @SafeBorderChanged;
  Messaging.OnReceive.Add(@Received);
  {$endif}
  try
    Profile := UriToFilenameSafe('castle-config:/profile');
    {$ifndef android}
    if GetEnvironmentVariable('BAREV_PROFILE') <> '' then
      Profile := ExpandFileName(GetEnvironmentVariable('BAREV_PROFILE'));
    {$endif}
    {$ifdef android}
    Store := BarevAndroidSession.OpenProfile(Profile);
    {$else}
    Store := TBarevStore.Create(Profile);
    {$endif}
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
  {$ifdef android}
  Container.OnSafeBorderChanged := nil;
  Messaging.OnReceive.Remove(@Received);
  {$endif}
  BackupPassword := '';
  if Profile <> '' then
  begin
    DeleteFile(Profile + '/backup-export.barev');
    DeleteFile(Profile + '/backup-export.barev.tmp');
    DeleteFile(Profile + '/identity-qr.png');
    DeleteFile(Profile + '/identity-qr.png.tmp');
    {$ifdef android}
    DeleteFile(Profile + '/picture-export.png');
    DeleteFile(Profile + '/picture-export.jpg');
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
  {$ifdef android}
  Session := nil;
  Store := nil;
  {$else}
  Disconnect;
  FreeAndNil(Store);
  {$endif}
  EditMenu := nil;
  MenuTarget := nil;
  MenuBody := '';
  FreeAndNil(Dynamic);
  inherited;
end;

procedure TChatView.Connect;
begin
  {$ifdef android}
  Session := BarevAndroidSession.Connect;
  {$else}
  Disconnect;
  Session := TBarevSession.Create(Store);
  {$endif}
end;

procedure TChatView.Disconnect;
begin
  {$ifdef android}
  BarevAndroidSession.Disconnect;
  Session := nil;
  {$else}
  FreeAndNil(Session);
  {$endif}
end;

procedure TChatView.Detect;
{$ifndef android}
var
  IPs: TStringList;
{$endif}
begin
  LastYggdrasilCheck := GetTickCount64;
  {$ifdef android}
  if Page = pgSetup then Messaging.Send(['barev-address', 'detect'])
  else Messaging.Send(['barev-address', 'status']);
  {$else}
  IPs := GetLocalYggdrasilIPs;
  try
    if IPs.Count > 0 then UpdateAddress(IPs[0], Page = pgSetup)
    else UpdateAddress('', Page = pgSetup);
  finally
    IPs.Free;
  end;
  {$endif}
end;

procedure TChatView.UpdateAddress(const Address: string; AutoFill: Boolean);
var
  Host: string;
begin
  Host := BarevHost(Address);
  if AutoFill and (Page = pgSetup) then
  begin
    if Host <> '' then
    begin
      Fields[1] := Host;
      if Edits[1] <> nil then Edits[1].Text := Host;
    end else Notice := 'Start Yggdrasil, then tap Detect.';
    Dirty := True;
  end;
  if YggdrasilOffline <> (Host = '') then
  begin
    YggdrasilOffline := Host = '';
    if Page in [pgChat,pgContacts] then Dirty := True;
  end;
end;

procedure TChatView.CopyText(const S: string);
begin
  {$ifdef android}
  Messaging.Send(['barev-copy', S]);
  {$else}
  Clipboard.AsText := S;
  {$endif}
end;

procedure TChatView.FocusCompose;
begin
  {$ifndef android}
  { Desktop focus normally follows the pointer, which is still over the menu. }
  Container.ForceCaptureInput := ChatEdit;
  {$endif}
  ChatEdit.Focused := True;
end;

procedure TChatView.ClearReply;
begin
  DraftReplyID := 0;
  DraftReplyAuthor := '';
  DraftReplyBody := '';
end;

procedure TChatView.ReplyTo;
begin
  if MenuReplyID = 0 then Exit;
  DraftReplyID := MenuReplyID;
  DraftReplyBody := ReplyExcerpt(MenuBody);
  DraftReplyAuthor := MenuAuthor;
  SaveFields;
  Notice := '';
  Dirty := True;
  FocusCompose;
end;

function TChatView.ReplyCaption(const Author, Body: string; Limit: Integer): string;
var
  Nickname: string;
begin
  if Body = '' then Exit('Original message unavailable');
  if Author = Store.JID then Nickname := 'You' else Nickname := ShortText(Nick(Author),16);
  Result := ShortText(Nickname + ' · ' + ReplyExcerpt(Body), Limit);
end;

procedure TChatView.FitReplyCaption(L: TCastleLabel; MaxWidth: Single);
var
  S: string;
  N: Integer;
begin
  S := L.Caption;
  N := StringLength(S);
  while (N > 1) and (L.EffectiveWidth > MaxWidth) do
  begin
    Dec(N);
    L.Caption := StringCopy(S,1,N) + '…';
  end;
end;

procedure TChatView.CreateEditMenu;
var I: Integer;
begin
  if EditMenu <> nil then Exit;
  EditMenu := Panel(Self,0,0,MenuItemWidth*2,MenuHeight,Teal);
  MenuCopy := Button(EditMenu,0,0,MenuItemWidth,MenuHeight,'Copy',Ord(acCopyInput));
  MenuPaste := Button(EditMenu,0,0,MenuItemWidth,MenuHeight,'Paste',Ord(acPasteInput));
  MenuReply := Button(EditMenu,0,0,MenuItemWidth,MenuHeight,'Reply',Ord(acReply));
  MenuCopyMessage := Button(EditMenu,MenuItemWidth,0,MenuItemWidth,MenuHeight,'Copy',Ord(acCopyMessage));
  MenuReact := Button(EditMenu,0,0,MenuItemWidth,MenuHeight,'React',Ord(acReact));
  for I := Low(Picker) to High(Picker) do
  begin
    Picker[I] := Button(EditMenu,0,0,44,MenuHeight,StringCopy(QuickReactions[I],1,1),PickerAction+I);
    Picker[I].CustomFont := ReactionFont;
    Picker[I].FontSize := 24;
    Picker[I].Exists := False;
  end;
end;

procedure TChatView.ShowReactionPicker;
var I: Integer; Cell: Single;
begin
  MenuReact.Exists := False;
  MenuReply.Exists := False;
  MenuCopyMessage.Exists := False;
  EditMenu.Width := Min(W-8, PickerColumns*48);
  EditMenu.Height := MenuHeight*PickerRows;
  EditMenu.Translation := Vector2(EnsureRange(EditMenu.Translation.X,4,W-EditMenu.Width-4),
    Min(EditMenu.Translation.Y,ContentTop-EditMenu.Height));
  Cell := EditMenu.Width/PickerColumns;
  for I := Low(Picker) to High(Picker) do
  begin
    Picker[I].Width := Cell;
    Picker[I].Translation := Vector2((I mod PickerColumns)*Cell,
      (PickerRows-1-I div PickerColumns)*MenuHeight);
    if ReactionIndex(MenuReactions, QuickReactions[I]) >= 0 then
    begin
      Picker[I].CustomColorNormal := Mint;
      Picker[I].CustomColorFocused := Mint;
      Picker[I].CustomTextColor := Teal;
    end else
    begin
      Picker[I].CustomColorNormal := Teal;
      Picker[I].CustomColorFocused := Teal;
      Picker[I].CustomTextColor := White;
    end;
    Picker[I].Exists := True;
  end;
end;

procedure TChatView.ToggleReaction(const Emoji: string);
begin
  if (Session = nil) or (MenuReplyID = 0) then Exit;
  Notice := '';
  Session.Acquire;
  try
    try
      Session.ToggleReaction(Peer, MenuReplyID, Emoji);
    except
      on E: EBarevStore do Notice := E.Message;
    end;
  finally
    Session.Release;
  end;
  Dirty := True;
end;

procedure TChatView.ShowEditMenu(E: TCastleEdit);
var
  X, Y: Single;
  B: TCastleButton;
begin
  CreateEditMenu;
  MenuBody := '';
  MenuTarget := E;
  MenuReply.Exists := False;
  MenuReact.Exists := False;
  MenuCopyMessage.Exists := False;
  for B in Picker do B.Exists := False;
  EditMenu.Height := MenuHeight;
  MenuPaste.Exists := True;
  MenuCopy.Exists := (E.PasswordChar = #0) and (E.Text <> '');
  if MenuCopy.Exists then EditMenu.Width := 2*MenuItemWidth
  else EditMenu.Width := MenuItemWidth;
  MenuPaste.Translation := Vector2(EditMenu.Width-MenuItemWidth,0);
  X := E.Translation.X + (E.Width-EditMenu.Width)/2;
  Y := E.Translation.Y + E.EffectiveHeight + 5;
  EditMenu.Translation := Vector2(EnsureRange(X,4,W-EditMenu.Width-4),Y);
  EditMenu.Exists := True;
end;

procedure TChatView.ShowMessageMenu(Bubble: TBarevBubble; const Position: TVector2);
var
  P: TVector2;
  X, Y: Single;
  B: TCastleButton;
begin
  CreateEditMenu;
  MenuTarget := nil;
  MenuBody := Bubble.Body;
  MenuReplyID := Bubble.ReplyID;
  MenuReactions := Bubble.Mine;
  if Bubble.Outgoing then MenuAuthor := Store.JID else MenuAuthor := Peer;
  MenuCopy.Exists := False;
  MenuPaste.Exists := False;
  for B in Picker do B.Exists := False;
  EditMenu.Height := MenuHeight;
  MenuReply.Exists := MenuReplyID <> 0;
  MenuReact.Exists := MenuReply.Exists;
  MenuCopyMessage.Exists := True;
  if MenuReact.Exists then EditMenu.Width := 3*MenuItemWidth else EditMenu.Width := MenuItemWidth;
  MenuReact.Translation := Vector2(MenuItemWidth,0);
  MenuCopyMessage.Translation := Vector2(EditMenu.Width-MenuItemWidth,0);
  P := ContainerToLocalPosition(Position);
  X := EnsureRange(P.X-EditMenu.Width/2,4,W-EditMenu.Width-4);
  Y := P.Y + 12;
  if Y + MenuHeight > ContentTop then Y := P.Y - MenuHeight - 12;
  Y := Max(ChatEdit.Translation.Y, Y);
  EditMenu.Translation := Vector2(X,Y);
  EditMenu.Exists := True;
end;

procedure TChatView.HideEditMenu;
begin
  MenuTarget := nil;
  MenuBody := '';
  MenuAuthor := '';
  MenuReplyID := 0;
  MenuReactions := nil;
  if EditMenu <> nil then EditMenu.Exists := False;
end;

procedure TChatView.EditChanged(Sender: TObject);
begin
  HideEditMenu;
end;

function TChatView.PreviewPress(const Event: TInputPressRelease): Boolean;
begin
  {$ifndef android}
  if (ChatEdit <> nil) and (Container.ForceCaptureInput = ChatEdit) and
    Event.IsMouseButton(TCastleMouseButton.buttonLeft) and
    not ChatEdit.RenderRect.Contains(Event.Position) then
    Container.ForceCaptureInput := nil;
  {$endif}
  if (EditMenu <> nil) and EditMenu.Exists and Event.IsMouseButton(TCastleMouseButton.buttonLeft)
    and not EditMenu.RenderRect.Contains(Event.Position) then HideEditMenu;
  Result := inherited;
end;

procedure TChatView.RequestPaste(E: TCastleEdit);
begin
  {$ifdef android}
  Inc(PasteRequest);
  PasteTarget := E;
  Messaging.Send(['barev-paste', IntToStr(PasteRequest)]);
  {$else}
  PasteText(E, Clipboard.AsText);
  {$endif}
end;

procedure TChatView.PasteText(E: TCastleEdit; const S: string);
var
  Value, Problem: string;
  C: Char;
begin
  Value := S;
  if (E <> ChatEdit) and (E <> BackupEdit) then Value := Trim(Value);
  if (Page = pgAdd) and (E = Edits[1]) then
    for C in [#9,#10,#13,' '] do Value := StringReplace(Value,C,'',[rfReplaceAll]);
  Problem := '';
  if Value = '' then Problem := 'No text to paste';
  for C in Value do
    if (C < ' ') and not ((E = ChatEdit) and (C in [#9,#10,#13])) then
    begin
      Problem := 'Cannot paste this text into a single field';
      Break;
    end;
  if E = ChatEdit then Value := E.Text + Value;
  if Length(Value) > E.MaxLength then Problem := 'Text is too long to paste';
  if Problem <> '' then
  begin
    {$ifdef android}
    Messaging.Send(['barev-paste-error', Problem]);
    {$else}
    SaveFields;
    Notice := Problem;
    Dirty := True;
    {$endif}
    Exit;
  end;
  E.Text := Value;
  SaveFields;
  {$ifdef android}
  { Synchronize the keyboard's composing buffer with the edited text. }
  if Container.ForceCaptureInput = E then
    Container.ShowOnScreenKeyboard(E,Value,E.PasswordChar <> #0);
  {$endif}
end;

procedure TChatView.BeginHold(const Sender: TCastleUserInterface;
  const Event: TInputPressRelease; var Handled: Boolean);
begin
  {$ifdef android}
  if (Sender is TCastleEdit) and Event.IsKey(keyV,[mkCtrl]) then
  begin
    HideEditMenu;
    RequestPaste(TCastleEdit(Sender));
    Handled := True;
    Exit;
  end;
  {$endif}
  if not Event.IsMouseButton(TCastleMouseButton.buttonLeft) or
    (Event.FingerIndex <> 0) then Exit;
  { Leave pointer capture to the scroll view so dragging can start immediately. }
  HoldTarget := Sender;
  HoldStart := Event.Position;
  HoldTime := GetTickCount64;
end;

procedure TChatView.UpdateHold;
begin
  if HoldTarget = nil then Exit;
  if not (TCastleMouseButton.buttonLeft in Container.MousePressed) or
    (Container.TouchesCount > 1) or
    ((Container.MousePosition - HoldStart).Length > 20*UIScale) then
    HoldTarget := nil
  else if GetTickCount64 - HoldTime >= 500 then
  begin
    LongPress(HoldTarget);
    HoldTarget := nil;
  end;
end;

procedure TChatView.LongPress(const Sender: TCastleUserInterface);
begin
  if Sender is TBarevBubble then ShowMessageMenu(TBarevBubble(Sender), HoldStart)
  else ShowEditMenu(TCastleEdit(Sender));
end;

{$ifdef android}
function TChatView.Received(const Parts: TCastleStringList; const Data: TMemoryStream): Boolean;
var
  Bytes: string;
  Inset: Integer;
begin
  if Parts.Count = 0 then Exit(False);
  Result := True;
  if Parts[0] = 'barev-paste-result' then
  begin
    if (PasteTarget <> nil) and (Parts[1] = IntToStr(PasteRequest)) then
    begin
      Bytes := '';
      if (Data <> nil) and (Data.Size > 0) then
        SetString(Bytes,PAnsiChar(Data.Memory),Data.Size);
      PasteText(PasteTarget,Bytes);
      PasteTarget := nil;
    end;
    Exit;
  end else if Parts[0] = 'barev-file-saved' then Notice := 'File saved'
  else if Parts[0] = 'barev-file-error' then Notice := 'Could not save the file'
  else if Parts[0] = 'barev-picture-save' then
  begin
    SavingPicture := False;
    if Parts[1] = 'saved' then Notice := 'Saved to Pictures/Barev'
    else if Parts[1] = 'cancelled' then Notice := 'Image was not saved'
    else Notice := 'Could not save the image';
  end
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
      PreviewPicture(Bytes);
    except
      on E: Exception do Notice := E.Message;
    end;
  end else if Parts[0] = 'keyboard-inset' then
  begin
    Inset := 0;
    if Parts.Count > 1 then Inset := StrToIntDef(Parts[1], 0);
    if KeyboardPixels = Inset then Exit;
    KeyboardPixels := Inset;
    if Page <> pgChat then Exit;
  end else if Parts[0] = 'barev-host' then
  begin
    UpdateAddress(Parts[1], Parts[2] = 'detect');
    Exit;
  end else if Parts[0] = 'barev-background-state' then
  begin
    if Parts.Count <> 2 then Exit;
    if Parts[1] = 'off' then BackgroundListening := blOff
    else if Parts[1] = 'starting' then BackgroundListening := blStarting
    else if Parts[1] = 'listening' then BackgroundListening := blListening
    else if Parts[1] = 'stopped' then BackgroundListening := blStopped;
    if Page <> pgIdentity then Exit;
  end else Exit(False);
  Dirty := True;
end;
{$endif}

procedure TChatView.Switch(ToPage: TPage);
begin
  HoldTarget := nil;
  HideEditMenu;
  if ToPage in [pgSetup,pgContacts,pgError] then ClearReply;
  {$ifdef android}PasteTarget := nil;{$endif}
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
    {$ifndef android}
    if Container.ForceCaptureInput = ChatEdit then Container.ForceCaptureInput := nil;
    {$endif}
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
var
  Action: Integer;
begin
  Action := TCastleButton(Sender).Tag;
  if Action = Ord(acReact) then
  begin
    ShowReactionPicker;
    Exit;
  end;
  if (Action >= PickerAction) and (Action < PickerAction+Length(QuickReactions)) then
  begin
    ToggleReaction(QuickReactions[Action-PickerAction]);
    HideEditMenu;
    Exit;
  end;
  case Action of
    Ord(acCopyInput): CopyText(MenuTarget.Text);
    Ord(acPasteInput): RequestPaste(MenuTarget);
    Ord(acReply): ReplyTo;
    Ord(acCopyMessage): CopyText(MenuBody);
    Ord(acPasteAddress): RequestPaste(Edits[0]);
    Ord(acPasteKey): RequestPaste(Edits[1]);
    else Act(Action);
  end;
  HideEditMenu;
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
      ClearReply;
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
          pgPreview: ClosePreview;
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
      acIdentity:
        begin
          Switch(pgIdentity);
          {$ifdef android}Messaging.Send(['barev-background-query']);{$endif}
        end;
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
      acSendPicture: SendPendingPicture;
      acCancelPicture: ClosePreview;
      acSavePicture: SavePicture;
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
          Disconnect;
          try
            Store.Remove(Peer);
          finally
            Connect;
          end;
          Switch(pgContacts);
        end;
      acApprove:
        begin
          Disconnect;
          try
            Store.Approve(Fields[0], Fields[1], Previous, Port);
          finally
            Connect;
          end;
          Peer := BarevJID(Fields[0]);
          ClearReply;
          Fields[3] := '';
          if ChatEdit <> nil then ChatEdit.Text := '';
          Switch(pgChat);
        end;
      acSend:
        begin
          if Trim(Fields[3]) = '' then Exit;
          Session.Acquire;
          try
            Session.Send(Peer, Fields[3], DraftReplyID);
            ClearReply;
            Fields[3] := '';
            if ChatEdit <> nil then ChatEdit.Text := '';
            Before := 0;
          finally
            Session.Release;
          end;
        end;
      acCancelReply:
        begin
          ClearReply;
          FocusCompose;
        end;
      acMore: Before := Oldest;
      acRecent: Before := 0;
      acBackground:
        begin
          {$ifdef android}
          case BackgroundListening of
            blOff: Messaging.Send(['barev-background', 'on']);
            blStarting, blListening, blStopped: Messaging.Send(['barev-background', 'off']);
          end;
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
  E.OnPress := @BeginHold;
  E.OnChange := @EditChanged;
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
  ChatEdit.Translation := Vector2(X,Y);
  if not ChatEdit.Focused and (ChatEdit.Text <> Fields[3]) then
    ChatEdit.Text := Fields[3];
  InsertFrontIfNotExists(ChatEdit);
  ChatEdit.Height := ChatEdit.WrappedHeight;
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
    TextAt(Self,22,ContentTop-75,21,'Your contacts',Ink);
    TextAt(Self,22,ContentTop-152,15,'Share your address and public key from My ID. Add a contact and compare fingerprints before chatting.',Muted).MaxWidth := W-44;
    Exit;
  end;
  ScrollBox(0, ContentTop);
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

function ReactionGlyph(const Emoji: string): string;
begin
  Result := StringCopy(Emoji,1,1);
end;

function TChatView.DrawReactionBadges(Host: TCastleUserInterface; const Msg: TChatMessage;
  BubbleX, BubbleWidth, Y: Single): Single;
const
  BadgeWidth = 45;
  BadgeHeight = 26;
var
  Emojis: TReactions;
  Emoji: string;
  I, N, Capacity, HiddenCount, Slots: Integer;
  X: Single;
  Mine, Both: Boolean;
  Badge: TCastleRectangleControl;
  Bg, Fg: TCastleColor;
begin
  if (Length(Msg.Mine) = 0) and (Length(Msg.Theirs) = 0) then Exit(0);
  Emojis := Copy(Msg.Mine);
  for Emoji in Msg.Theirs do
    if ReactionIndex(Emojis, Emoji) < 0 then
    begin
      SetLength(Emojis, Length(Emojis)+1);
      Emojis[High(Emojis)] := Emoji;
    end;
  Capacity := Trunc((W*0.79-24)/BadgeWidth);
  if Capacity < 1 then Capacity := 1;
  N := Length(Emojis);
  HiddenCount := 0;
  if N > Capacity then
  begin
    N := Capacity - 1;
    HiddenCount := Length(Emojis) - N;
  end;
  Slots := N + Ord(HiddenCount > 0);
  if Msg.Outgoing then X := BubbleX + BubbleWidth - Slots*BadgeWidth + 3
  else X := BubbleX;
  X := EnsureRange(X,14,W-14-Slots*BadgeWidth);
  for I := 0 to N-1 do
  begin
    Emoji := Emojis[I];
    Mine := ReactionIndex(Msg.Mine, Emoji) >= 0;
    Both := Mine and (ReactionIndex(Msg.Theirs, Emoji) >= 0);
    if Mine then begin Bg := Teal; Fg := White; end
    else begin Bg := White; Fg := Ink; end;
    Badge := Panel(Host,X+I*BadgeWidth,Y,BadgeWidth-3,BadgeHeight,Bg);
    if Both then
    begin
      TextAt(Badge,5,4,19,ReactionGlyph(Emoji),Fg).CustomFont := ReactionFont;
      TextAt(Badge,27,6,13,'2',Fg);
    end else TextAt(Badge,11,4,19,ReactionGlyph(Emoji),Fg).CustomFont := ReactionFont;
  end;
  if HiddenCount > 0 then
  begin
    Badge := Panel(Host,X+N*BadgeWidth,Y,BadgeWidth-3,BadgeHeight,White);
    TextAt(Badge,8,6,13,'+'+IntToStr(HiddenCount),Muted);
  end;
  Result := BadgeHeight + 4;
end;

procedure TChatView.DrawChat;
var
  Messages: THistory;
  Msg: TChatMessage;
  Y,X,BW,BH: Single;
  Bubble: TBarevBubble;
  Body: TCastleLabel;
  Stamp, Original, Author, Caption: string;
  Quote: TCastleRectangleControl;
  QuoteText: TCastleLabel;
  InputY, ChatBottom: Single;
  Offer: Integer;
  ImageIndex, FileIndex, Percent: Integer;
  OpenButton: TCastleButton;
  Direct: TDirectReceiver;
begin
  TextAt(Self,84,H-31,18,ShortText(Nick(Peer),Trunc((W-175)/12)),White);
  TextAt(Self,84,H-51,13,Session.Status(Peer),Mint);
  Button(Self,W-82,H-54,76,44,'Key',Ord(acEdit));
  ShowPicture(Self,Session.AvatarPreview(Peer),W-133,H-55,44);
  InputY := 12;
  {$ifdef android}
  { Both insets start at the screen edge. The view already reserves the bottom border. }
  InputY := InputY + Max(0, KeyboardPixels/Container.UIScale - Border.Bottom);
  {$endif}
  Button(Self,8,InputY,60,42,'Image',Ord(acPicture),True);
  ChatInput(74,InputY,W-168);
  Button(Self,W-86,InputY,74,40,'Send',Ord(acSend));
  ChatBottom := InputY + Max(ChatEdit.Height,42) + 12;
  if DraftReplyID <> 0 then
  begin
    Quote := Panel(Self,8,ChatBottom,W-16,40,White);
    TextAt(Quote,10,26,12,'Replying to',Teal);
    QuoteText := TextAt(Quote,10,6,14,ReplyCaption(DraftReplyAuthor,DraftReplyBody,
      Trunc((W-80)/8.5)),Ink);
    FitReplyCaption(QuoteText,W-68);
    Button(Self,W-48,ChatBottom,40,40,'×',Ord(acCancelReply),True);
    ChatBottom := ChatBottom+48;
  end;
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
  ScrollBox(ChatBottom,ContentTop);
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
  Caption := ReactionFont.LoadCharacters;
  for Msg in Messages do
  begin
    for Original in Msg.Mine do
      if (Length(Caption) < 2048) and (Pos(ReactionGlyph(Original),Caption) = 0) then
        Caption := Caption + ReactionGlyph(Original);
    for Original in Msg.Theirs do
      if (Length(Caption) < 2048) and (Pos(ReactionGlyph(Original),Caption) = 0) then
        Caption := Caption + ReactionGlyph(Original);
  end;
  ReactionFont.LoadCharacters := Caption;
  ImageIndex := 0;
  FileIndex := 0;
  for Msg in Messages do
  begin
    Oldest := Msg.ID;
    Bubble := TBarevBubble.Create(Dynamic);
    Area.ScrollArea.InsertFront(Bubble);
    if (Msg.Thumbnail = '') and (Trim(Msg.Body) <> '') then
    begin
      Bubble.Body := Msg.Body;
      Bubble.Outgoing := Msg.Outgoing;
      Bubble.Mine := Msg.Mine;
      if Msg.WireID <> '' then Bubble.ReplyID := Msg.ID;
      Bubble.OnPress := @BeginHold;
    end;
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
    if Msg.Reply.ID <> '' then
    begin
      if not Store.ReplySource(Peer,Msg.Reply,Original,Author) then Original := '';
      Caption := ReplyCaption(Author,Original,Trunc((W*0.79-40)/8));
      Quote := Panel(Bubble,12,BH-2,1,25,Paper);
      Panel(Quote,0,0,3,25,Teal);
      QuoteText := TextAt(Quote,10,5,13,Caption,Muted);
      FitReplyCaption(QuoteText,W*0.79-42);
      BW := Max(BW,QuoteText.EffectiveWidth+42);
      Quote.Width := BW-24;
      BH := BH+32;
    end;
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
    Y := Y + DrawReactionBadges(Area.ScrollArea, Msg, X, BW, Y);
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
          TextAt(Self,20,H-169,15,'Yggdrasil runs separately. Start it, then choose a nickname for this device.',Muted).MaxWidth := W-40;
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
          Input(0,20,H-233,W-122,'nickname@IPv6');
          Button(Self,W-94,H-237,74,44,'Paste',Ord(acPasteAddress));
          Input(1,20,H-294,W-122,'Ed25519 public key');
          Button(Self,W-94,H-298,74,44,'Paste',Ord(acPasteKey));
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
        case BackgroundListening of
          blOff: S := 'Listen in background';
          blStarting, blStopped: S := 'Turn off background listening';
          blListening: S := 'Stop background listening';
          else S := '';
        end;
        if S <> '' then Button(Self,20,H-622,W-40,44,S,Ord(acBackground));
        if BackgroundListening = blStarting then
          TextAt(Self,20,H-650,14,'Starting background listening…',Muted).MaxWidth := W-40
        else if BackgroundListening = blStopped then
          TextAt(Self,20,H-650,14,'Background listening is not running.',Warning).MaxWidth := W-40;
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
        {$ifdef android}S := 'Save to gallery';{$else}S := 'Save image…';{$endif}
        Button(Self,W-159,H-54,153,44,S,Ord(acSavePicture));
        Size := Min(W-16,H-176);
        ShowPicture(Self,ViewedImage,(W-Size)/2,(H+32-Size)/2,Size);
      end;
    pgPreview:
      begin
        if PickerPeer = '' then S := 'Avatar preview'
        else S := 'Send to ' + ShortText(Nick(PickerPeer),Trunc((W-190)/12));
        TextAt(Self,85,H-42,20,S,White);
        Button(Self,16,32,W/2-22,44,'Cancel',Ord(acCancelPicture),True);
        Size := Min(W-16,H-220);
        if ShowPicture(Self,PendingImage,(W-Size)/2,(H+76-Size)/2,Size) then
        begin
          if PickerPeer = '' then S := 'Use avatar' else S := 'Send';
          Button(Self,W/2+6,32,W/2-22,44,S,Ord(acSendPicture));
        end else TextAt(Self,20,H/2,16,'Could not preview this image',Warning);
      end;
  end;
end;

{$ifdef android}
procedure TChatView.SafeBorderChanged(Sender: TObject);
var
  Safe: TBorder;
begin
  if Dirty then Exit;
  Safe := Container.SafeBorder;
  if (Safe.Top = Border.Top) and (Safe.Bottom = Border.Bottom) and
    (Safe.Left = Border.Left) and (Safe.Right = Border.Right) then Exit;
  SaveFields;
  Dirty := True;
end;

procedure TChatView.ApplySafeArea;
var
  Safe: TBorder;
  Scale: Single;
begin
  Safe := Container.SafeBorder;
  Scale := Min((Container.PixelsWidth - Round(Safe.TotalWidth*Container.UIScale))/390,
    (FullPixelsHeight - Round(Safe.TotalHeight*Container.UIScale))/640);
  if Scale > 0 then Container.UIExplicitScale := Scale;
  Border.Assign(Container.SafeBorder);
end;
{$endif}

procedure TChatView.Rebuild;
var
  ErrorText: string;
begin
  {$ifdef android}ApplySafeArea;{$endif}
  Dirty := False;
  if HoldTarget <> ChatEdit then HoldTarget := nil;
  if MenuTarget <> ChatEdit then MenuTarget := nil;
  EditMenu := nil;
  MenuBody := '';
  {$ifdef android}
  if (PasteTarget <> ChatEdit) and (PasteTarget <> BackupEdit) then PasteTarget := nil;
  {$endif}
  Area := nil;
  FreeAndNil(Dynamic);
  FillChar(Edits, SizeOf(Edits), 0);
  if ChatEdit <> nil then ChatEdit.Exists := Page = pgChat;
  if BackupEdit <> nil then BackupEdit.Exists := Page in [pgBackup, pgRestore];
  Dynamic := TComponent.Create(nil);
  W := Container.UnscaledWidth - Border.TotalWidth;
  H := Container.UnscaledHeight - Border.TotalHeight;
  Panel(Self,-Border.Left,-Border.Bottom,Container.UnscaledWidth,Container.UnscaledHeight,Paper);
  Panel(Self,-Border.Left,H-64,Container.UnscaledWidth,Border.Top+64,Teal);
  ContentTop := H-64;
  if YggdrasilOffline and (Page in [pgContacts,pgChat]) then
  begin
    ContentTop := ContentTop-50;
    Panel(Self,0,ContentTop,W,50,White);
    TextAt(Self,16,ContentTop+27,15,'Offline · No Yggdrasil address',Warning);
    TextAt(Self,16,ContentTop+8,14,'Start the separate Yggdrasil app to connect.',Ink);
  end;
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
    if Page = pgPreview then TextAt(Self,18,90,14,ErrorText,Warning).MaxWidth := W-36
    else TextAt(Self,18,74,14,ErrorText,Warning).MaxWidth := W-36;
  if MenuTarget <> nil then ShowEditMenu(MenuTarget);
end;

procedure TChatView.Resize;
begin
  inherited;
  if (Container.PixelsWidth = 0) or (Container.PixelsHeight = 0) then Exit;
  {$ifdef android}
  { Keep the scale stable while the keyboard changes only the window height. }
  if LastPixelsWidth <> Container.PixelsWidth then
  begin
    LastPixelsWidth := Container.PixelsWidth;
    FullPixelsHeight := Container.PixelsHeight;
  end;
  {$else}
  Container.UIExplicitScale := Min(1.0, Min(Container.PixelsWidth/355, Container.PixelsHeight/570));
  {$endif}
  if not Dirty then SaveFields;
  Dirty := True;
end;

{$ifndef android}
function TChatView.AllowSuspendForInput: Boolean;
begin
  { Session revisions must be picked up even without keyboard or mouse events. }
  Result := False;
end;
{$endif}

procedure TChatView.Update(const SecondsPassed: Single; var HandleInput: Boolean);
{$ifndef android}
const UnfocusedFPS = 10;
{$endif}
var
  PreviousScroll: Single;
begin
  {$ifndef android}
  if Window.AutoRedisplay <> Window.Focused then
  begin
    Window.AutoRedisplay := Window.Focused;
    if Window.Focused then ApplicationProperties.LimitFPS := FocusedFPS
    else if FocusedFPS > 0 then ApplicationProperties.LimitFPS := Min(FocusedFPS, UnfocusedFPS)
    else ApplicationProperties.LimitFPS := UnfocusedFPS;
    Window.Invalidate;
  end;
  {$endif}
  inherited;
  UpdateHold;
  PreviousScroll := -1;
  if (Page in [pgContacts,pgChat]) and
    ((LastYggdrasilCheck = 0) or (GetTickCount64 - LastYggdrasilCheck >= 5000)) then Detect;
  if (Page = pgChat) and (ChatEdit.Text <> Fields[3]) then SaveFields;
  if (not Dirty) and (Session <> nil) and (Page in [pgContacts,pgChat]) then
  begin
    Session.Acquire;
    try
      if (Page = pgChat) and (ChatEdit <> nil) and (ChatEdit.Text <> LastDraft) then
      begin
        LastDraft := ChatEdit.Text;
        Session.Typing(Peer,LastDraft <> '');
      end;
      { Keep the message menu in place while the user is choosing an action. }
      if (Revision <> Session.Revision) and (MenuBody = '') and
        not (TCastleMouseButton.buttonLeft in Container.MousePressed) then
      begin
        if (Area <> nil) and (Area.Scroll < Area.ScrollMax-1) then
          PreviousScroll := Area.Scroll;
        SaveFields;
        Dirty := True;
      end;
    finally
      Session.Release;
    end;
  end;
  if (Page = pgChat) and not Dirty and (ChatEdit.Height <> ChatEdit.WrappedHeight) then
    Dirty := True;
  if Dirty then
  begin
    Rebuild;
    if (PreviousScroll >= 0) and (Area <> nil) then Area.Scroll := PreviousScroll;
    {$ifndef android}Window.Invalidate;{$endif}
  end;
end;

function TChatView.Press(const Event: TInputPressRelease): Boolean;
begin
  if Event.IsKey(keyEscape) and (EditMenu <> nil) and EditMenu.Exists then
  begin
    HideEditMenu;
    Exit(True);
  end;
  if Event.IsKey(keyEscape) and
    (Page in [pgChat,pgIdentity,pgAdd,pgScan,pgVerify,pgRemove,pgPicture,
      pgBackup,pgRestore,pgQR,pgPreview]) then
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
  S, Emoji: string;
  I: Integer;
begin
  {$ifndef android}
  FocusedFPS := ApplicationProperties.LimitFPS;
  {$endif}
  SetMultiByteConversionCodePage(CP_UTF8);
  S := '…‹’';
  for I := $a0 to $17f do S := S + UnicodeCharToString(I);
  for I := $400 to $58f do S := S + UnicodeCharToString(I);
  Font := TCastleFont.Create(Application);
  Font.OptimalSize := 48;
  Font.LoadCharacters := S;
  Font.Url := 'castle-data:/DejaVuSans.ttf';
  Window.Container.DefaultFont := Font;
  ReactionFont := TCastleFont.Create(Application);
  ReactionFont.OptimalSize := 48;
  ReactionFont.LoadBasicCharacters := False;
  S := '';
  for Emoji in QuickReactions do S := S + ReactionGlyph(Emoji);
  ReactionFont.LoadCharacters := S;
  ReactionFont.Url := 'castle-data:/NotoEmoji-Regular.ttf';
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
