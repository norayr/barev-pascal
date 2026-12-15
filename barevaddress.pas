unit BarevAddress;

{$mode objfpc}{$H+}

interface

{ Both spellings refer to the same contact. The nickname is case-sensitive. }
function BarevHost(const Address: string; Encoded: Boolean = False): string;
function BarevJID(const JID: string; Encoded: Boolean = False): string;

implementation

uses
  SysUtils, Sockets;

const
  Suffix = '.barev.v6.alt';
  Alphabet = 'abcdefghijklmnopqrstuvwxyz234567';

function EncodeHost(const IP: in6_addr): string;
var
  I, Bits, Acc, Start, Best, Count: Integer;
begin
  Result := '';
  Bits := 0;
  Acc := 0;
  for I := 0 to 15 do
  begin
    Acc := (Acc shl 8) or IP.u6_addr8[I];
    Inc(Bits, 8);
    while Bits >= 5 do
    begin
      Dec(Bits, 5);
      Result := Result + Alphabet[1 + (Acc shr Bits)];
      Acc := Acc and ((1 shl Bits) - 1);
    end;
  end;
  Result := Result + Alphabet[1 + (Acc shl 2)];

  { Compress the first longest interior run of at least two zero digits. }
  I := 2;
  Best := 0;
  Count := 1;
  while I < 26 do
  begin
    Start := I;
    while (I < 26) and (Result[I] = 'a') do Inc(I);
    if I - Start > Count then
    begin
      Best := Start;
      Count := I - Start;
    end;
    Inc(I);
  end;
  if Best > 0 then
  begin
    Delete(Result, Best, Count);
    Insert('-', Result, Best);
  end;
  Result := Result + Suffix;
end;

function DecodeHost(Host: string; out IP: in6_addr): Boolean;
var
  I, At, Digit, Acc, Bits: Integer;
begin
  Result := False;
  Host := LowerCase(Host);
  if Copy(Host, Length(Host), 1) = '.' then Delete(Host, Length(Host), 1);
  I := Length(Host) - Length(Suffix);
  if (I < 3) or (I > 26) or (Copy(Host, I + 1, Length(Suffix)) <> Suffix) then Exit;
  SetLength(Host, I);
  At := Pos('-', Host);
  if At <> 0 then
  begin
    if (At = 1) or (At = I) or (I = 26) then Exit;
    Delete(Host, At, 1);
    Insert(StringOfChar('a', 27 - I), Host, At);
  end;
  if Length(Host) <> 26 then Exit;
  Acc := 0;
  Bits := 0;
  At := 0;
  for I := 1 to 26 do
  begin
    Digit := Pos(Host[I], Alphabet) - 1;
    if Digit < 0 then Exit;
    Acc := (Acc shl 5) or Digit;
    Inc(Bits, 5);
    if Bits >= 8 then
    begin
      Dec(Bits, 8);
      IP.u6_addr8[At] := Acc shr Bits;
      Inc(At);
      Acc := Acc and ((1 shl Bits) - 1);
    end;
  end;
  Result := Acc = 0;  { Two unused low bits in the last digit. }
end;

function NumericHost(const IP: in6_addr): string;
var
  I, Start, Best, Count: Integer;
begin
  { Pin records use lowercase inet_ntop spelling, including isolated zeroes. }
  Best := -1;
  Count := 1;
  I := 0;
  while I < 8 do
  begin
    Start := I;
    while (I < 8) and (IP.u6_addr16[I] = 0) do Inc(I);
    if I - Start > Count then
    begin
      Best := Start;
      Count := I - Start;
    end;
    Inc(I);
  end;
  Result := '';
  I := 0;
  while I < 8 do
    if I = Best then
    begin
      Result := Result + '::';
      Inc(I, Count);
    end else
    begin
      if (I > 0) and (Result[Length(Result)] <> ':') then Result := Result + ':';
      Result := Result + LowerCase(IntToHex(NToHs(IP.u6_addr16[I]), 1));
      Inc(I);
    end;
end;

function BarevHost(const Address: string; Encoded: Boolean): string;
var
  IP: in6_addr;
begin
  Result := '';
  if (Address = '') or (Length(Address) > 45) or (Pos(#0, Address) <> 0) then Exit;
  if Pos(':', Address) > 0 then
  begin
    if not TryStrToHostAddr6(Address, IP) then Exit;
  end else if not DecodeHost(Address, IP) then Exit;
  if not (IP.u6_addr8[0] in [2, 3]) then Exit;
  if Encoded then Result := EncodeHost(IP)
  else Result := NumericHost(IP);
end;

function BarevJID(const JID: string; Encoded: Boolean): string;
var
  At, I: Integer;
  Nick, Host: string;
  Chars: UnicodeString;
begin
  Result := '';
  if Length(JID) >= 384 then Exit;
  At := Pos('@', JID);
  if (At < 2) or (At > 257) then Exit;
  Nick := Copy(JID, 1, At - 1);
  Chars := UTF8Decode(Nick);
  if RawByteString(UTF8Encode(Chars)) <> RawByteString(Nick) then Exit;
  for I := 1 to Length(Chars) do
    case Ord(Chars[I]) of
      0..32, 47, 127..160, $1680, $2000..$200f, $2028..$202f,
      $205f..$206f, $3000, $feff, $fffe, $ffff: Exit;
    end;
  Host := BarevHost(Copy(JID, At + 1, Length(JID)), Encoded);
  if Host <> '' then Result := Nick + '@' + Host;
end;

end.
