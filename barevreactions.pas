unit BarevReactions;

{$mode objfpc}{$H+}

interface

const
  ReactionsNS = 'urn:xmpp:reactions:0';
  MaxReactions = 32;

type
  TReactions = array of string;

function ValidReaction(const Emoji: string): Boolean;
function ReactionIndex(const SetOfReactions: TReactions; const Emoji: string): Integer;
function EncodeReactions(const Reactions: TReactions): string;
function DecodeReactions(const Data: string): TReactions;

implementation

uses SysUtils;

function ValidReaction(const Emoji: string): Boolean;
var
  U: UnicodeString;
  Points: array of Cardinal;
  I, N: Integer;
  P: Cardinal;

  function Component: Boolean;
  begin
    P := Points[I];
    if not ((P = $A9) or (P = $AE) or (P = $203C) or (P = $2049) or
      (P = $2122) or (P = $2139) or (P = $24C2) or
      ((P >= $2194) and (P <= $21FF)) or ((P >= $2300) and (P <= $23FF)) or
      ((P >= $25AA) and (P <= $27BF)) or ((P >= $2934) and (P <= $2935)) or
      ((P >= $2B05) and (P <= $2B55)) or (P = $3030) or (P = $303D) or
      (P = $3297) or (P = $3299) or ((P >= $1F000) and (P <= $1FAFF))) then Exit(False);
    if ((P >= $1F1E6) and (P <= $1F1FF)) or
      ((P >= $1F3FB) and (P <= $1F3FF)) then Exit(False);
    Inc(I);
    if (I < N) and (Points[I] = $FE0F) then Inc(I);
    if (I < N) and (Points[I] >= $1F3FB) and (Points[I] <= $1F3FF) then Inc(I);
    Result := True;
  end;

begin
  if (Length(Emoji) = 0) or (Length(Emoji) > 96) then Exit(False);
  U := UTF8Decode(Emoji);
  if UTF8Encode(U) <> Emoji then Exit(False);
  SetLength(Points, Length(U));
  I := 1;
  N := 0;
  while I <= Length(U) do
  begin
    P := Ord(U[I]);
    Inc(I);
    if (P >= $D800) and (P <= $DBFF) then
    begin
      if (I > Length(U)) or (Ord(U[I]) < $DC00) or (Ord(U[I]) > $DFFF) then Exit(False);
      P := $10000 + ((P - $D800) shl 10) + Ord(U[I]) - $DC00;
      Inc(I);
    end;
    Points[N] := P;
    Inc(N);
  end;
  if N = 0 then Exit(False);
  P := Points[0];
  if (P = Ord('#')) or (P = Ord('*')) or ((P >= Ord('0')) and (P <= Ord('9'))) then
    Exit(((N = 2) or ((N = 3) and (Points[1] = $FE0F))) and (Points[N-1] = $20E3));
  if (P >= $1F1E6) and (P <= $1F1FF) then
    Exit((N = 2) and (Points[1] >= $1F1E6) and (Points[1] <= $1F1FF));
  if (P = $1F3F4) and (N > 1) and (Points[N-1] = $E007F) then
  begin
    for I := 1 to N-2 do
      if (Points[I] < $E0020) or (Points[I] > $E007E) then Exit(False);
    Exit(N > 2);
  end;
  I := 0;
  if not Component then Exit(False);
  while I < N do
  begin
    if Points[I] <> $200D then Exit(False);
    Inc(I);
    if (I = N) or not Component then Exit(False);
  end;
  Result := True;
end;

function ReactionIndex(const SetOfReactions: TReactions; const Emoji: string): Integer;
const EmojiPresentation = #$EF#$B8#$8F;
var I: Integer; Key: string;
begin
  Key := StringReplace(Emoji, EmojiPresentation, '', [rfReplaceAll]);
  for I := 0 to High(SetOfReactions) do
    if StringReplace(SetOfReactions[I], EmojiPresentation, '', [rfReplaceAll]) = Key then Exit(I);
  Result := -1;
end;

function EncodeReactions(const Reactions: TReactions): string;
var Emoji: string;
begin
  Result := '';
  for Emoji in Reactions do
  begin
    if Result <> '' then Result := Result + #10;
    Result := Result + Emoji;
  end;
end;

function DecodeReactions(const Data: string): TReactions;
var I, Start, N: Integer; Emoji: string;
begin
  Result := nil;
  if Length(Data) > MaxReactions * 97 then Exit;
  Start := 1;
  for I := 1 to Length(Data) + 1 do
    if (I > Length(Data)) or (Data[I] = #10) then
    begin
      Emoji := Copy(Data, Start, I - Start);
      Start := I + 1;
      if not ValidReaction(Emoji) or (ReactionIndex(Result, Emoji) >= 0) then Continue;
      N := Length(Result);
      if N = MaxReactions then Break;
      SetLength(Result, N + 1);
      Result[N] := Emoji;
    end;
end;

end.
