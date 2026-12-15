unit BarevQR;

{$mode objfpc}{$H+}

interface

uses Classes, SysUtils, BarevTLS;

type
  EBarevQR = class(Exception);
  TQRContact = record
    Address: string;
    Port: Word;
    Key: TBarevKey;
  end;

{ Builds the versioned contact URI embedded in a Barev QR code. }
function QRContactPayload(const Address: string; Port: Word;
  const Key: TBarevKey): string;

{ Parses and validates a Barev contact URI. Only the exact versioned Barev
  contact URI is accepted; arbitrary URIs are never interpreted as contacts. }
function ParseQRContact(const Payload: string; out Contact: TQRContact): Boolean;

implementation

uses BarevAddress;

const
  Prefix = 'barev://contact/v1/';
  MaxPayloadBytes = 1024;

function PercentEncode(const Value: string): string;
var
  I: Integer;
  C: Byte;
begin
  Result := '';
  for I := 1 to Length(Value) do
  begin
    C := Byte(Value[I]);
    if ((C >= ord('A')) and (C <= ord('Z'))) or
      ((C >= ord('a')) and (C <= ord('z'))) or
      ((C >= ord('0')) and (C <= ord('9'))) or
      (C = ord('-')) or (C = ord('_')) or (C = ord('.')) or (C = ord('~')) then
      Result := Result + Chr(C)
    else
      Result := Result + '%' + UpperCase(IntToHex(C, 2));
  end;
end;

function PercentDecode(const Value: string; out Decoded: string): Boolean;
var
  I: Integer;
  C: Byte;
begin
  Result := False;
  Decoded := '';
  I := 1;
  while I <= Length(Value) do
  begin
    C := Byte(Value[I]);
    if C = ord('%') then
    begin
      if (I + 2 > Length(Value)) or
        not (Value[I + 1] in ['0'..'9', 'a'..'f', 'A'..'F']) or
        not (Value[I + 2] in ['0'..'9', 'a'..'f', 'A'..'F']) then Exit;
      C := StrToInt('$' + Copy(Value, I + 1, 2));
      Inc(I, 3);
    end else
    begin
      if C < $20 then Exit;
      Inc(I);
    end;
    Decoded := Decoded + Chr(C);
  end;
  Result := True;
end;

function QRContactPayload(const Address: string; Port: Word;
  const Key: TBarevKey): string;
begin
  Result := Prefix + PercentEncode(Address) + '?port=' + IntToStr(Port) +
    '&key=' + KeyHex(Key);
end;

function ParseQRContact(const Payload: string; out Contact: TQRContact): Boolean;
var
  AddressPart, Query, Address, EncodedAddress, KeyText, PortText: string;
  Params: TStringList;
  I, Equal: Integer;
  Port: Integer;
  HasPort, HasKey: Boolean;
begin
  Result := False;
  FillChar(Contact, SizeOf(Contact), 0);
  if (Payload = '') or (Length(Payload) > MaxPayloadBytes) or
    (Copy(Payload, 1, Length(Prefix)) <> Prefix) then Exit;
  AddressPart := Copy(Payload, Length(Prefix) + 1,
    Length(Payload) - Length(Prefix));
  if AddressPart = '' then Exit;
  I := Pos('?', AddressPart);
  if (I <= 1) or (I = Length(AddressPart)) then Exit;
  EncodedAddress := Copy(AddressPart, 1, I - 1);
  Query := Copy(AddressPart, I + 1, Length(AddressPart));
  if not PercentDecode(EncodedAddress, Address) then Exit;
  if BarevJID(Address) <> Address then Exit;

  Params := TStringList.Create;
  try
    Params.StrictDelimiter := True;
    Params.Delimiter := '&';
    Params.DelimitedText := Query;
    if Params.Count <> 2 then Exit;
    HasPort := False;
    HasKey := False;
    for I := 0 to Params.Count - 1 do
    begin
      Equal := Pos('=', Params[I]);
      if (Equal <= 1) or (Equal = Length(Params[I])) then Exit;
      if Copy(Params[I], 1, Equal - 1) = 'port' then
      begin
        if HasPort then Exit;
        HasPort := True;
        PortText := Copy(Params[I], Equal + 1, Length(Params[I]));
      end else if Copy(Params[I], 1, Equal - 1) = 'key' then
      begin
        if HasKey then Exit;
        HasKey := True;
        KeyText := Copy(Params[I], Equal + 1, Length(Params[I]));
      end else Exit;
    end;
    if not (HasPort and HasKey) then Exit;
    Port := StrToIntDef(PortText, 0);
    if (Port <= 0) or (Port > High(Word)) then Exit;
    if not ParseKey(KeyText, Contact.Key) then Exit;
    Contact.Address := Address;
    Contact.Port := Port;
    Result := True;
  finally
    Params.Free;
  end;
end;

end.
