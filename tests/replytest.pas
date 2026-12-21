program ReplyTest;

{$mode objfpc}{$H+}

uses SysUtils, BarevReply;

procedure Check(OK: Boolean; const Detail: string);
begin
  if not OK then raise Exception.Create(Detail);
end;

var
  Prefix: string;
begin
  Check(ValidMessageID('text-1') and not ValidMessageID('x'#10) and
    not ValidMessageID(StringOfChar('x',257)), 'wire ID bounds');
  Check(ReplyExcerpt(StringOfChar('x', 508) + '😀after') = StringOfChar('x', 508) + '…',
    'UTF-8 excerpt boundary');
  Prefix := ReplyFallback(ReplyExcerpt('Բարեւ 😀 &'#13#10'line'));
  Check(Prefix = '> Բարեւ 😀 &'#10'> line'#10#10, 'multiline fallback');
  Check(CodePointCount(Prefix) = 20, 'Unicode code point offsets');
  Check(WithoutReplyFallback(Prefix + 'Անի'#10'yes', '0', '20') = 'Անի'#10'yes',
    'fallback and body separated');
  Check(WithoutReplyFallback(Prefix, '0', '20') = Prefix, 'cannot hide the whole body');
  Check(WithoutReplyFallback('word', '0', '$1') = 'word', 'malformed fallback range');
  Check(WithoutReplyFallback('word', '1', '3') = 'word', 'non-prefix fallback range');
  Check(WithoutReplyFallback('word', '0', '40') = 'word', 'fallback exceeds body');
  WriteLn('Reply fallback checks passed');
end.
