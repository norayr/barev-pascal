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

uses Classes, Math, Generics.Collections, BarevPictures, FPImage, FPReadPNG, FPReadJPEG,
  ZXing.Types, ZXing.RGBLuminanceSource, ZXing.HybridBinarizer,
  ZXing.BinaryBitmap, ZXing.DecodeHintType, ZXing.QrCode.QRCodeReader,
  ZXing.ReadResult;

type
  TByteArray = TArray<Byte>;

const
  MaxQRSourceSide = 4096;
  MaxQRScanSide = 2048;
  ReducedQRScanSide = 1024;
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

function Luminance(const Color: TFPColor): Integer; inline;
begin
  Result := (77 * Color.Red + 150 * Color.Green + 29 * Color.Blue) shr 16;
end;

function ScanPixels(const Image: TFPCompactImgRGBA8Bit; MaxSide: Integer;
  out Width, Height: Integer): TByteArray;
var
  X, Y, SourceX, SourceY, NextX, NextY, XF, YF, Top, Bottom: Integer;
begin
  Result := nil;
  Width := Image.Width;
  Height := Image.Height;
  if (Width > MaxSide) or (Height > MaxSide) then
  begin
    if Width >= Height then
    begin
      Width := MaxSide;
      Height := Max(1, Image.Height * MaxSide div Image.Width);
    end else
    begin
      Height := MaxSide;
      Width := Max(1, Image.Width * MaxSide div Image.Height);
    end;
  end;
  SetLength(Result, Width * Height);
  if (Width = Image.Width) and (Height = Image.Height) then
  begin
    for Y := 0 to Height - 1 do
      for X := 0 to Width - 1 do
        Result[Y * Width + X] := Luminance(Image.Colors[X, Y]);
    Exit;
  end;
  { Filter the reduced image to suppress aliasing from the photographed
    display's pixel grid. The fractional weights use units of 1/256 pixel. }
  for Y := 0 to Height - 1 do
  begin
    YF := (2 * Y + 1) * Image.Height * 128 div Height - 128;
    SourceY := YF shr 8;
    NextY := Min(Image.Height - 1, SourceY + 1);
    YF := YF and 255;
    for X := 0 to Width - 1 do
    begin
      XF := (2 * X + 1) * Image.Width * 128 div Width - 128;
      SourceX := XF shr 8;
      NextX := Min(Image.Width - 1, SourceX + 1);
      XF := XF and 255;
      Top := Luminance(Image.Colors[SourceX, SourceY]) * (256 - XF) +
        Luminance(Image.Colors[NextX, SourceY]) * XF;
      Bottom := Luminance(Image.Colors[SourceX, NextY]) * (256 - XF) +
        Luminance(Image.Colors[NextX, NextY]) * XF;
      Result[Y * Width + X] := (Top * (256 - YF) + Bottom * YF) shr 16;
    end;
  end;
end;

function DecodePixels(const Pixels: TByteArray; Width, Height: Integer): string;
var
  Source: TRGBLuminanceSource;
  Binarizer: THybridBinarizer;
  Bitmap: TBinaryBitmap;
  QRReader: TQRCodeReader;
  Hints: TDictionary<TDecodeHintType, TObject>;
  Decoded: TReadResult;
begin
  Source := nil;
  Binarizer := nil;
  Bitmap := nil;
  Hints := nil;
  Result := '';
  QRReader := TQRCodeReader.Create;
  try
    Source := TRGBLuminanceSource.Create(Pixels, Width, Height, TBitmapFormat.Gray8);
    Binarizer := THybridBinarizer.Create(Source);
    Bitmap := TBinaryBitmap.Create(Binarizer);
    Hints := TDictionary<TDecodeHintType, TObject>.Create;
    Hints.Add(TDecodeHintType.TRY_HARDER, nil);
    Decoded := QRReader.Decode(Bitmap, Hints);
    if Decoded <> nil then
      try
        Result := Decoded.Text;
      finally
        Decoded.Free;
      end;
  finally
    Hints.Free;
    QRReader.Free;
    Bitmap.Free;
    Binarizer.Free;
    Source.Free;
  end;
end;

function ScanImage(const Image: TFPCompactImgRGBA8Bit; MaxSide: Integer): string;
var
  Pixels: TByteArray;
  Width, Height, I: Integer;
begin
  Pixels := ScanPixels(Image, MaxSide, Width, Height);
  Result := DecodePixels(Pixels, Width, Height);
  if Result = '' then
  begin
    for I := 0 to High(Pixels) do Pixels[I] := not Pixels[I];
    Result := DecodePixels(Pixels, Width, Height);
  end;
end;

function DecodeQRCodeImage(const ImageData: string): string;
var
  Image: TFPCompactImgRGBA8Bit;
begin
  try
    Image := LoadImage(ImageData);
    try
      Result := ScanImage(Image, MaxQRScanSide);
      if (Result = '') and (Max(Image.Width, Image.Height) > ReducedQRScanSide) then
        Result := ScanImage(Image, ReducedQRScanSide);
    finally
      Image.Free;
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
