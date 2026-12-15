unit BarevQRDecode;

{$mode delphi}{$H+}

interface

uses SysUtils, BarevQR;

type
  EBarevQRDecode = class(Exception);

{ Decodes the first QR code in a static PNG or JPEG image. The returned text
  is not interpreted. Raises EBarevQRDecode when the image cannot be read or
  does not contain a QR code. }
function DecodeQRCodeImage(const ImageData: string): string;

{ Decodes a Barev contact QR code. Returns false when the image contains a
  valid QR code with a payload that is not a supported Barev contact URI. }
function DecodeQRContactImage(const ImageData: string;
  out Contact: TQRContact): Boolean;

implementation

uses Classes, Math, BarevPictures, FPImage, FPReadPNG, FPReadJPEG,
  ZXing.Types, ZXing.RGBLuminanceSource, ZXing.HybridBinarizer,
  ZXing.BinaryBitmap, ZXing.QrCode.QRCodeReader, ZXing.ReadResult;

type
  TByteArray = TArray<Byte>;

const
  MaxQRSourceSide = 4096;
  MaxQRScanSide = 2048;
  MaxQRJPEGSide = 8192;
  MaxQRJPEGPixels = 32 * 1024 * 1024;

function LoadImage(const Data: string): TFPCompactImgRGBA8Bit;
var
  Input: TStringStream;
  Reader: TFPCustomImageReader;
  Kind: string;
begin
  Result := nil;
  Kind := PictureType(Data, MaxQRSourceSide);
  if Kind = 'image/png' then
    Reader := TFPReaderPNG.Create
  else if Kind = 'image/jpeg' then
    Reader := TFPReaderJPEG.Create
  else if PictureType(Data, MaxQRJPEGSide, MaxQRJPEGPixels) = 'image/jpeg' then
  begin
    Reader := TFPReaderJPEG.Create;
    TFPReaderJPEG(Reader).Scale := jsHalf;
  end else
    raise EBarevQRDecode.Create('Choose a supported PNG or JPEG up to 16 MiB');
  try
    Input := TStringStream.Create(Data);
    try
      Result := TFPCompactImgRGBA8Bit.Create(0, 0);
      try
        Result.LoadFromStream(Input, Reader);
      except
        Result.Free;
        raise;
      end;
    finally
      Input.Free;
    end;
  finally
    Reader.Free;
  end;
end;

function RGBPixels(const Image: TFPCompactImgRGBA8Bit;
  out Width, Height: Integer): TByteArray;
var
  X, Y, SourceX, SourceY, Offset: Integer;
  Color: TFPColor;
begin
  Result := nil;
  Width := Image.Width;
  Height := Image.Height;
  if (Width > MaxQRScanSide) or (Height > MaxQRScanSide) then
  begin
    if Width >= Height then
    begin
      Width := MaxQRScanSide;
      Height := Max(1, Image.Height * MaxQRScanSide div Image.Width);
    end else
    begin
      Height := MaxQRScanSide;
      Width := Max(1, Image.Width * MaxQRScanSide div Image.Height);
    end;
  end;
  SetLength(Result, Width * Height * 3);
  for Y := 0 to Height - 1 do
  begin
    SourceY := Min(Image.Height - 1, Y * Image.Height div Height);
    for X := 0 to Width - 1 do
    begin
      SourceX := Min(Image.Width - 1, X * Image.Width div Width);
      Offset := (Y * Width + X) * 3;
      Color := Image.Colors[SourceX, SourceY];
      Result[Offset] := Color.Red shr 8;
      Result[Offset + 1] := Color.Green shr 8;
      Result[Offset + 2] := Color.Blue shr 8;
    end;
  end;
end;

function DecodePixels(const Pixels: TByteArray; Width, Height: Integer): string;
var
  Source: TRGBLuminanceSource;
  Binarizer: THybridBinarizer;
  Bitmap: TBinaryBitmap;
  QRReader: TQRCodeReader;
  Decoded: TReadResult;
begin
  Source := nil;
  Binarizer := nil;
  Bitmap := nil;
  Result := '';
  QRReader := TQRCodeReader.Create;
  try
    Source := TRGBLuminanceSource.Create(Pixels, Width, Height, TBitmapFormat.RGB24);
    Binarizer := THybridBinarizer.Create(Source);
    Bitmap := TBinaryBitmap.Create(Binarizer);
    Decoded := QRReader.Decode(Bitmap);
    if Decoded <> nil then
      try
        Result := Decoded.Text;
      finally
        Decoded.Free;
      end;
  finally
    QRReader.Free;
    Bitmap.Free;
    Binarizer.Free;
    Source.Free;
  end;
end;

function DecodeQRCodeImage(const ImageData: string): string;
var
  Image: TFPCompactImgRGBA8Bit;
  Pixels: TByteArray;
  Width, Height, I: Integer;
begin
  try
    Image := LoadImage(ImageData);
    try
      Pixels := RGBPixels(Image, Width, Height);
    finally
      Image.Free;
    end;
    Result := DecodePixels(Pixels, Width, Height);
    if Result = '' then
    begin
      for I := 0 to High(Pixels) do Pixels[I] := not Pixels[I];
      Result := DecodePixels(Pixels, Width, Height);
    end;
  except
    on E: EBarevQRDecode do raise;
    on E: Exception do
      raise EBarevQRDecode.Create('Cannot decode the QR image: ' + E.Message);
  end;
  if Result = '' then
    raise EBarevQRDecode.Create('No QR code was found in the image');
end;

function DecodeQRContactImage(const ImageData: string;
  out Contact: TQRContact): Boolean;
var
  Payload: string;
begin
  FillChar(Contact, SizeOf(Contact), 0);
  Payload := DecodeQRCodeImage(ImageData);
  Result := ParseQRContact(Payload, Contact);
end;

end.
