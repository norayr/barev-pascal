unit BarevPictures;

{$mode objfpc}{$H+}

interface

const
  MaxImageBytes = 16 * 1024 * 1024;
  MaxAvatarBytes = 65535;
  MaxBoBBytes = 256 * 1024;
  SendBoBBytes = 64 * 1024;

function PictureType(const Data: string; MaxSide: Integer = 8192;
  MaxPixels: Integer = 16777216): string;
function PictureHash(const Data: string): string;
function DecodeBytes(const Encoded: string; Limit: Integer): string;
function PreviewJPEG(const Data: string; Side: Integer): string;

implementation

uses Classes, SysUtils, Math, SHA1, Base64, FPImage, FPReadJPEG, FPReadPNG, FPWriteJPEG;

function PictureHash(const Data: string): string;
begin
  Result := LowerCase(SHA1Print(SHA1String(Data)));
end;

function DecodeBytes(const Encoded: string; Limit: Integer): string;
var
  Clean: string;
  C: Char;
  N: Integer;
begin
  Result := '';
  if Length(Encoded) > 4*((Limit+2) div 3) + 4096 then Exit;
  SetLength(Clean, Length(Encoded));
  N := 0;
  for C in Encoded do
    if not (C in [#9,#10,#13,' ']) then
    begin
      Inc(N);
      Clean[N] := C;
    end;
  if (N = 0) or (N mod 4 <> 0) or (N > 4*((Limit+2) div 3)) then Exit;
  SetLength(Clean, N);
  try
    Result := DecodeStringBase64(Clean, True);
    if (Length(Result) > Limit) or (EncodeStringBase64(Result) <> Clean) then Result := '';
  except
    on E: EBase64DecodingException do Result := '';
  end;
end;

{ Check framing and pixel bounds before allocating a pixel buffer. }
function PictureType(const Data: string; MaxSide, MaxPixels: Integer): string;
var
  P: PByte;
  N, I, Count, Marker, Start: Integer;
  Frame, Scan: Boolean;

  function BE16(Offset: Integer): Integer;
  begin
    Result := P[Offset]*256 + P[Offset+1];
  end;

  function Fits(W,H: Integer): Boolean;
  begin
    Result := (W > 0) and (H > 0) and (W <= MaxSide) and (H <= MaxSide)
      and (W <= MaxPixels div H);
  end;

begin
  Result := '';
  N := Length(Data);
  if (N < 4) or (N > MaxImageBytes) then Exit;
  P := @Data[1];
  Scan := False;
  if (N >= 33) and (Copy(Data,1,16) = #137'PNG'#13#10#26#10#0#0#0#13'IHDR') then
  begin
    if (BE16(16) <> 0) or (BE16(20) <> 0) or not Fits(BE16(18), BE16(22)) then Exit;
    I := 33;
    while I+12 <= N do
    begin
      if P[I] <> 0 then Exit;
      Count := P[I+1]*65536 + BE16(I+2);
      if Count > N-I-12 then Exit;
      case Copy(Data,I+5,4) of
        'acTL','IHDR': Exit;
        'IDAT': Scan := True;
        'IEND':
          begin
            if Scan and (Count = 0) and (I+12 = N) then Result := 'image/png';
            Exit;
          end;
      end;
      Inc(I, Count+12);
    end;
    Exit;
  end;
  if BE16(0) <> $FFD8 then Exit;
  I := 2;
  Frame := False;
  while I+2 <= N do
  begin
    if P[I] <> 255 then Exit;
    while (I < N) and (P[I] = 255) do Inc(I);
    if I = N then Exit;
    Marker := P[I];
    Inc(I);
    if Marker = $D9 then
    begin
      if Frame and Scan and (I = N) then Result := 'image/jpeg';
      Exit;
    end;
    if (Marker in [$D8,$DC]) or (I+2 > N) then Exit;
    Count := BE16(I);
    if (Count < 2) or (I+Count > N) then Exit;
    case Marker of
      $C0..$C2:
        begin
          if Frame or (Count < 8) or (P[I+2] <> 8) or
            not Fits(BE16(I+5),BE16(I+3)) or not (P[I+7] in [1,3]) or
            (Count <> 8+3*P[I+7]) then Exit;
          Frame := True;
        end;
      $C3,$C5..$CB,$CD..$CF: Exit;
    end;
    Inc(I, Count);
    if Marker <> $DA then Continue;
    if not Frame then Exit;
    Scan := True;
    while I < N do
    begin
      if P[I] <> 255 then
      begin
        Inc(I);
        Continue;
      end;
      Start := I;
      while (I < N) and (P[I] = 255) do Inc(I);
      if I = N then Exit;
      if P[I] in [0,$D0..$D7] then Inc(I)
      else
      begin
        I := Start;
        Break;
      end;
    end;
  end;
end;

function PreviewJPEG(const Data: string; Side: Integer): string;
var
  Input, Output: TStringStream;
  Reader: TFPCustomImageReader;
  Writer: TFPWriterJPEG;
  Source, Small: TFPCustomImage;
  X,Y,W,H,D: Integer;
begin
  Result := '';
  case PictureType(Data) of
    'image/png': Reader := TFPReaderPNG.Create;
    'image/jpeg': Reader := TFPReaderJPEG.Create;
    else Exit;
  end;
  Input := TStringStream.Create(Data);
  Output := TStringStream.Create('');
  Source := TFPCompactImgRGBA8Bit.Create(0,0);
  Small := nil;
  Writer := TFPWriterJPEG.Create;
  try
    try
      Source.LoadFromStream(Input, Reader);
      D := Max(Side, Max(Source.Width, Source.Height));
      W := Max(1, Side*Source.Width div D);
      H := Max(1, Side*Source.Height div D);
      Small := TFPCompactImgRGB8Bit.Create(W,H);
      for Y := 0 to H-1 do
        for X := 0 to W-1 do
          Small.Colors[X,Y] := Source.Colors[X*Source.Width div W,Y*Source.Height div H];
      Writer.CompressionQuality := 84;
      Small.SaveToStream(Output, Writer);
      Result := Output.DataString;
    except
      on E: Exception do Result := '';
    end;
  finally
    Writer.Free;
    Small.Free;
    Source.Free;
    Reader.Free;
    Output.Free;
    Input.Free;
  end;
end;

end.
