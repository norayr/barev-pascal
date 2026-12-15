{
  Barev Protocol - Avatar Management
  Handles avatar loading, caching, and vCard generation
}

unit BarevAvatar;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Base64, BarevTypes;

type
  { Avatar manager }
  TBarevAvatarManager = class
  private
    FMyAvatarPath: string;
    FMyAvatarHash: string;
    FMyAvatarData: string;
    FMyAvatarMimeType: string;
    FAvatarCacheDir: string;

  public
    constructor Create(const ACacheDir: string = '');
    destructor Destroy; override;

    { Load user's avatar }
    function LoadMyAvatar(const FilePath: string): Boolean;
    function SetMyAvatar(const Data: string): Boolean;
    procedure ClearMyAvatar;

    { Save buddy's avatar to cache }
    function SaveBuddyAvatar(const Nick, IPv6, AvatarData, MimeType: string): string;

    { vCard generation }
    function GenerateMyVCard: string;

    { Avatar update for presence }
    function GenerateAvatarUpdate: string;

    { Parse vCard from XML }
    function ParseVCardAvatar(const VCardXML: string; out AvatarData, MimeType, Hash: string): Boolean;

    property MyAvatarPath: string read FMyAvatarPath;
    property MyAvatarHash: string read FMyAvatarHash;
    property MyAvatarData: string read FMyAvatarData;
    property MyAvatarMimeType: string read FMyAvatarMimeType;
    property AvatarCacheDir: string read FAvatarCacheDir write FAvatarCacheDir;
  end;

implementation

uses
  BarevXML, BarevPictures;

{ TBarevAvatarManager }

constructor TBarevAvatarManager.Create(const ACacheDir: string);
begin
  inherited Create;

  if ACacheDir <> '' then
    FAvatarCacheDir := ACacheDir
  else
    FAvatarCacheDir := GetUserDir + '.barev' + PathDelim + 'avatars';

end;

destructor TBarevAvatarManager.Destroy;
begin
  inherited;
end;

function TBarevAvatarManager.SetMyAvatar(const Data: string): Boolean;
var
  Mime: string;
begin
  if Data = '' then
  begin
    ClearMyAvatar;
    Exit(True);
  end;
  Mime := PictureType(Data,2048);
  Result := (Length(Data) <= MaxAvatarBytes) and (Mime <> '');
  if not Result then Exit;
  FMyAvatarPath := '';
  FMyAvatarMimeType := Mime;
  FMyAvatarData := EncodeStringBase64(Data);
  FMyAvatarHash := PictureHash(Data);
end;

function TBarevAvatarManager.LoadMyAvatar(const FilePath: string): Boolean;
var
  FileStream: TFileStream;
  Data: string;
begin
  Result := False;

  if not FileExists(FilePath) then
    Exit;

  try
    FileStream := TFileStream.Create(FilePath, fmOpenRead or fmShareDenyWrite);
    try
      if (FileStream.Size < 1) or (FileStream.Size > MaxAvatarBytes) then Exit;
      SetLength(Data,FileStream.Size);
      FileStream.ReadBuffer(Data[1],Length(Data));
    finally
      FileStream.Free;
    end;

    Result := SetMyAvatar(Data);
    if Result then FMyAvatarPath := FilePath;
  except
    on E: Exception do Result := False;
  end;
end;

procedure TBarevAvatarManager.ClearMyAvatar;
begin
  FMyAvatarData := '';
  FMyAvatarHash := '';
  FMyAvatarMimeType := '';
  FMyAvatarPath := '';
end;

function TBarevAvatarManager.SaveBuddyAvatar(const Nick, IPv6, AvatarData, MimeType: string): string;
var
  FileName, Ext: string;
  FileStream: TFileStream;
  Decoder: TBase64DecodingStream;
  Base64Stream: TStringStream;
begin
  Result := '';

  if (AvatarData = '') or not ForceDirectories(FAvatarCacheDir) then
    Exit;

  // Determine file extension from MIME type
  if Pos('png', LowerCase(MimeType)) > 0 then
    Ext := '.png'
  else if Pos('jpeg', LowerCase(MimeType)) > 0 then
    Ext := '.jpg'
  else if Pos('gif', LowerCase(MimeType)) > 0 then
    Ext := '.gif'
  else
    Ext := '.dat';

  // Create filename: nick-ipv6-hash.ext
  FileName := FAvatarCacheDir + PathDelim + Nick + '-' +
              StringReplace(IPv6, ':', '_', [rfReplaceAll]) + Ext;

  try
    // Decode Base64 and save to file
    Base64Stream := TStringStream.Create(AvatarData);
    try
      Decoder := TBase64DecodingStream.Create(Base64Stream);
      try
        FileStream := TFileStream.Create(FileName, fmCreate);
        try
          FileStream.CopyFrom(Decoder, Decoder.Size);
        finally
          FileStream.Free;
        end;
      finally
        Decoder.Free;
      end;
    finally
      Base64Stream.Free;
    end;

    Result := FileName;
  except
    on E: Exception do
      Result := '';
  end;
end;

function TBarevAvatarManager.GenerateMyVCard: string;
var
  VCard: string;
begin
  VCard := '<vCard xmlns=''' + VCARD_NAMESPACE + '''>';

  if FMyAvatarData <> '' then
  begin
    VCard := VCard + '<PHOTO>';
    VCard := VCard + '<TYPE>' + XMLEscape(FMyAvatarMimeType) + '</TYPE>';
    VCard := VCard + '<BINVAL>' + FMyAvatarData + '</BINVAL>';
    VCard := VCard + '</PHOTO>';
  end;

  VCard := VCard + '</vCard>';
  Result := VCard;
end;

function TBarevAvatarManager.GenerateAvatarUpdate: string;
var
  Update: string;
begin
  Update := '<x xmlns=''' + VCARD_UPDATE_NAMESPACE + '''>';

  if FMyAvatarHash <> '' then
    Update := Update + '<photo>' + FMyAvatarHash + '</photo>'
  else
    Update := Update + '<photo/>';

  Update := Update + '</x>';
  Result := Update;
end;

function TBarevAvatarManager.ParseVCardAvatar(const VCardXML: string;
  out AvatarData, MimeType, Hash: string): Boolean;
var
  PhotoStart, PhotoEnd: Integer;
  TypeStart, TypeEnd: Integer;
  BinvalStart, BinvalEnd: Integer;
  PhotoXML, Data: string;
begin
  Result := False;
  AvatarData := '';
  MimeType := '';
  Hash := '';

  // Find <PHOTO> element
  PhotoStart := Pos('<PHOTO>', VCardXML);
  if PhotoStart = 0 then
    Exit;

  PhotoEnd := Pos('</PHOTO>', VCardXML);
  if PhotoEnd = 0 then
    Exit;

  PhotoXML := Copy(VCardXML, PhotoStart + 7, PhotoEnd - PhotoStart - 7);

  // Extract TYPE
  TypeStart := Pos('<TYPE>', PhotoXML);
  TypeEnd := Pos('</TYPE>', PhotoXML);
  if (TypeStart > 0) and (TypeEnd > 0) then
    MimeType := Copy(PhotoXML, TypeStart + 6, TypeEnd - TypeStart - 6);

  // Extract BINVAL
  BinvalStart := Pos('<BINVAL>', PhotoXML);
  BinvalEnd := Pos('</BINVAL>', PhotoXML);
  if (BinvalStart > 0) and (BinvalEnd > 0) then
  begin
    AvatarData := Copy(PhotoXML, BinvalStart + 8, BinvalEnd - BinvalStart - 8);
    Data := DecodeBytes(AvatarData,MaxAvatarBytes);
    if (MimeType = '') or (PictureType(Data,2048) <> MimeType) then Exit;
    Hash := PictureHash(Data);
    Result := True;
  end;
end;

end.
