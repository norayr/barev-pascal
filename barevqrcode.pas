unit BarevQRCode;

{$mode objfpc}{$H+}

interface

uses Classes;

{ Renders a UTF-8 payload as a PNG QR code using FPC's pure-Pascal QR and
  PNG implementations. }
function QRCodePNG(const Payload: string; PixelSize, Border: Integer): string;

implementation

uses SysUtils, FPQRCodeGen, FPImgQRCode, FPImage, FPWritePNG;

function QRCodePNG(const Payload: string; PixelSize, Border: Integer): string;
var
  Generator: TImageQRCodeGenerator;
  Writer: TFPWriterPNG;
  Stream: TMemoryStream;
begin
  if (Payload = '') or (PixelSize < 1) or (PixelSize > 16) or
    (Border < 0) or (Border > 64) then
    raise Exception.Create('Invalid QR code parameters');
  Generator := TImageQRCodeGenerator.Create;
  Writer := TFPWriterPNG.Create;
  Stream := TMemoryStream.Create;
  try
    Generator.ErrorCorrectionLevel := EccMEDIUM;
    Generator.PixelSize := PixelSize;
    Generator.Border := Border;
    Generator.Generate(UTF8String(Payload));
    if not Generator.SaveToStream(Stream, Writer) then
      raise Exception.Create('Cannot generate QR code');
    SetLength(Result, Stream.Size);
    if Length(Result) > 0 then
    begin
      Stream.Position := 0;
      Stream.ReadBuffer(Result[1], Length(Result));
    end;
  finally
    Stream.Free;
    Writer.Free;
    Generator.Free;
  end;
end;

end.
