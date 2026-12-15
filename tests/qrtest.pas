program QRTest;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads,{$endif}
  Classes, SysUtils, FPImage, FPReadPNG, FPWritePNG, FPWriteJPEG,
  BarevTLS, BarevQR, BarevQRCode, BarevQRDecode;

procedure Check(OK: Boolean; const Detail: string);
begin
  if not OK then raise Exception.Create(Detail);
end;

function PhotoFixture(const Data: string; LargeJPEG: Boolean): string;
var
  Input, Output: TStringStream;
  Code, Photo: TFPCompactImgGray8Bit;
  Reader: TFPReaderPNG;
  Writer: TFPCustomImageWriter;
  X, Y, Left, Top: Integer;
  Color: TFPColor;
begin
  Input := TStringStream.Create(Data);
  Output := TStringStream.Create('');
  Code := TFPCompactImgGray8Bit.Create(0, 0);
  Photo := TFPCompactImgGray8Bit.Create(0, 0);
  Reader := TFPReaderPNG.Create;
  Writer := nil;
  try
    Code.LoadFromStream(Input, Reader);
    if LargeJPEG then
    begin
      Photo.SetSize(5504, 4128);
      Left := (Photo.Width - Code.Width) div 2;
      Top := (Photo.Height - Code.Height) div 2;
      for Y := 0 to Photo.Height - 1 do
        for X := 0 to Photo.Width - 1 do
          Photo.Colors[X, Y] := colWhite;
      for Y := 0 to Code.Height - 1 do
        for X := 0 to Code.Width - 1 do
          Photo.Colors[Left + X, Top + Y] := Code.Colors[X, Y];
      Writer := TFPWriterJPEG.Create;
      Photo.SaveToStream(Output, Writer);
    end else
    begin
      for Y := 0 to Code.Height - 1 do
        for X := 0 to Code.Width - 1 do
        begin
          Color := Code.Colors[X, Y];
          if Color.Red = 0 then Code.Colors[X, Y] := colWhite
          else Code.Colors[X, Y] := colBlack;
        end;
      Writer := TFPWriterPNG.Create;
      Code.SaveToStream(Output, Writer);
    end;
    Result := Output.DataString;
  finally
    Writer.Free;
    Reader.Free;
    Photo.Free;
    Code.Free;
    Output.Free;
    Input.Free;
  end;
end;

var
  Contact, Scanned: TQRContact;
  Payload, ImageData, ExpectedAddress, ExpectedKey: string;
  Key: TBarevKey;
  ExpectedPort: Word;
  InvalidRejected: Boolean;
begin
  Check(ParseKey('d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a', Key),
    'test key');
  Payload := QRContactPayload('Alice😀@300::1', 49185, Key);
  Check(Pos('Alice%F0%9F%98%80%40300%3A%3A1', Payload) > 0, 'encoded address');
  Check(ParseQRContact(Payload, Contact), 'valid contact payload');
  Check((Contact.Address = 'Alice😀@300::1') and (Contact.Port = 49185) and
    (KeyHex(Contact.Key) = KeyHex(Key)), 'contact round trip');
  ExpectedAddress := Contact.Address;
  ExpectedPort := Contact.Port;
  ExpectedKey := KeyHex(Contact.Key);
  Check(ParseQRContact('https://example.com/?port=1337&key=' + KeyHex(Key), Contact) = False,
    'foreign URI');
  Check(ParseQRContact('barev://contact/v2/Alice%40300%3A%3A1?port=1337&key=' +
    KeyHex(Key), Contact) = False, 'unsupported version');
  Check(ParseQRContact('barev://contact/v1/Alice%40300%3A%3A1?port=0&key=' +
    KeyHex(Key), Contact) = False, 'invalid port');
  Check(ParseQRContact('barev://contact/v1/Alice%40300%3A%3A1?port=65536&key=' +
    KeyHex(Key), Contact) = False, 'oversized port');
  Check(ParseQRContact('barev://contact/v1/Alice%40300%3A%3A1?port=1337&key=00', Contact) = False,
    'invalid key');
  Check(ParseQRContact('barev://contact/v1/Alice%40300%3A%3A1?port=1337&key=' +
    KeyHex(Key) + '&extra=1', Contact) = False, 'extra parameter');
  Check(ParseQRContact('barev://contact/v1/Alice%40300%3A%3A01?port=1337&key=' +
    KeyHex(Key), Contact) = False, 'noncanonical address');

  ImageData := QRCodePNG(Payload, 6, 4);
  Check(DecodeQRCodeImage(ImageData) = Payload, 'decoded QR payload');
  Check(DecodeQRContactImage(ImageData, Scanned), 'decoded Barev contact');
  Check((Scanned.Address = ExpectedAddress) and (Scanned.Port = ExpectedPort) and
    (KeyHex(Scanned.Key) = ExpectedKey), 'decoded contact round trip');
  Check(DecodeQRCodeImage(PhotoFixture(ImageData, False)) = Payload,
    'inverted QR payload');
  Check(DecodeQRCodeImage(PhotoFixture(QRCodePNG(Payload, 16, 4), True)) = Payload,
    'QR payload in a full-resolution camera JPEG');
  ImageData := QRCodePNG('https://example.com/', 4, 4);
  Check(DecodeQRContactImage(ImageData, Scanned) = False, 'foreign QR payload');
  InvalidRejected := False;
  try
    DecodeQRCodeImage('not an image');
  except
    on E: EBarevQRDecode do InvalidRejected := True;
  end;
  Check(InvalidRejected, 'invalid QR image');
  WriteLn('QR contact payload and image checks passed');
end.
