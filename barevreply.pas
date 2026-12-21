unit BarevReply;

{$mode objfpc}{$H+}

interface

const
  ReplyNS = 'urn:xmpp:reply:0';
  FallbackNS = 'urn:xmpp:fallback:0';
  StanzaIDNS = 'urn:xmpp:sid:0';

type
  TReplyReference = record
    ID, Author, Preview: string;
  end;

function ValidMessageID(const ID: string): Boolean;
function ReplyExcerpt(const Body: string): string;
function ReplyFallback(const Preview: string): string;
function CodePointCount(const S: string): SizeInt;
function WithoutReplyFallback(const Body, First, AfterLast: string): string;

implementation

uses SysUtils;

const
  QuoteLimit = 512;
  Ellipsis = '…';

function Continuation(C: Char): Boolean;
begin
  Result := (Byte(C) and $C0) = $80;
end;

function ValidMessageID(const ID: string): Boolean;
var
  C: Char;
begin
  if (Length(ID) > 256) or (Trim(ID) = '') then Exit(False);
  for C in ID do
    if (C < ' ') or (C = #127) then Exit(False);
  Result := True;
end;

function ReplyExcerpt(const Body: string): string;
var
  Cut: SizeInt;
begin
  Result := Trim(StringReplace(StringReplace(Body, #13#10, #10, [rfReplaceAll]),
    #13, #10, [rfReplaceAll]));
  if Length(Result) > QuoteLimit then
  begin
    Cut := QuoteLimit - Length(Ellipsis);
    { Leave out the entire code point if the byte limit splits it. }
    while Continuation(Result[Cut+1]) do Dec(Cut);
    Result := Copy(Result, 1, Cut) + Ellipsis;
  end;
end;

function ReplyFallback(const Preview: string): string;
begin
  if Preview = '' then Exit('');
  Result := '> ' + StringReplace(Preview, #10, #10'> ', [rfReplaceAll]) + #10#10;
end;

function CodePointCount(const S: string): SizeInt;
var
  C: Char;
begin
  Result := 0;
  for C in S do
    if not Continuation(C) then Inc(Result);
end;

function WithoutReplyFallback(const Body, First, AfterLast: string): string;
var
  Count: Integer;
  I: SizeInt;
  C: Char;
begin
  Result := Body;
  if (First <> '0') or (Length(AfterLast) > 9) then Exit;
  for C in AfterLast do
    if not (C in ['0'..'9']) then Exit;
  if not TryStrToInt(AfterLast, Count) or (Count < 1) then Exit;
  { XEP-0428 offsets count Unicode code points, not bytes or UTF-16 units. }
  I := 1;
  while I <= Length(Body) do
  begin
    if not Continuation(Body[I]) then
    begin
      if Count = 0 then Break;
      Dec(Count);
    end;
    Inc(I);
  end;
  if (Count = 0) and (I > 1) and (I <= Length(Body)) and (Trim(Copy(Body, I, MaxInt)) <> '') then
    Result := Copy(Body, I, MaxInt);
end;

end.
