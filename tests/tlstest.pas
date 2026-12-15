program TLSTest;

{$mode objfpc}{$H+}

uses
  cthreads, SysUtils, Sockets, BarevTLS;

var
  Deadline: QWord;

procedure Check(OK: Boolean; const Detail: string);
begin
  if not OK then raise Exception.Create(Detail);
  if GetTickCount64 > Deadline then raise Exception.Create('TLS deadline');
end;

procedure SelfTest;
var
  Pair: array[0..1] of LongInt;
  Seeds, Keys: array[0..1] of TBarevKey;
  Sessions: array[0..1] of TBarevTLS;
  Data, Received: array[0..TLSRecordLimit - 1] of Byte;
  I, N, Small, Total, Sent, Got: Integer;
begin
  Check(fpSocketPair(AF_UNIX, SOCK_STREAM, 0, @Pair[0]) = 0, 'socket pair');
  Small := 1024;
  Check(fpSetSockOpt(Pair[0], SOL_SOCKET, SO_SNDBUF, @Small, SizeOf(Small)) = 0, 'send buffer');
  for I := 0 to 1 do
  begin
    GenerateSeed(Seeds[I]);
    Keys[I] := PublicKey(Seeds[I]);
    Sessions[I] := nil;
  end;
  try
    for I := 0 to 1 do
      Sessions[I] := TBarevTLS.Create(Pair[I], I = 1, Seeds[I], Keys[1 - I]);
    repeat
      for I := 0 to 1 do
      begin
        N := Sessions[I].Handshake;
        Check(N >= 0, Sessions[I].LastError);
      end;
    until Sessions[0].Authenticated and Sessions[1].Authenticated;
    Total := 4 * TLSRecordLimit + 1;
    Sent := 0;
    Got := 0;
    while Got < Total do
    begin
      if Sent < Total then
      begin
        for I := 0 to High(Data) do Data[I] := ((Sent + I) * 7) and 255;
        N := Total - Sent;
        if N > SizeOf(Data) then N := SizeOf(Data);
        N := Sessions[0].Write(Data, N);
        Check((N > 0) or (N = TLSWouldBlock), 'write: ' + Sessions[0].LastError);
        if N > 0 then Inc(Sent, N);
      end;
      N := Sessions[1].Read(Received, SizeOf(Received));
      Check((N > 0) or (N = TLSWouldBlock), 'read: ' + Sessions[1].LastError);
      if N > 0 then
      begin
        for I := 0 to N - 1 do
          Check(Received[I] = (((Got + I) * 7) and 255), 'corrupt TLS payload');
        Inc(Got, N);
      end;
    end;
    Check((Got = Total) and (Sent = Total), 'incorrect byte count');
    repeat
      N := Sessions[0].Write(Data, SizeOf(Data));
      Check(N <> 0, 'premature EOF');
    until N < 0;
    Check((N = TLSWouldBlock) and Sessions[0].WantsWrite, 'missing backpressure');
    Data[0] := Data[0] xor 1;
    Check(Sessions[0].Write(Data, SizeOf(Data)) = -1, 'accepted changed write');
    Check(not Sessions[0].Authenticated, 'failed session still authenticated');
  finally
    for I := 0 to 1 do
    begin
      Sessions[I].Free;
      ClearSeed(Seeds[I]);
      CloseSocket(Pair[I]);
    end;
  end;
  WriteLn('Pascal TLS: mutual authentication and blocked writes passed');
end;

{ Transport test driver compatible with barev-purple/tests/check-tls.py.
  The command line keys are disposable test fixtures. }
procedure Interop;
var
  Seed, Pin: TBarevKey;
  FD, I, N, Got: Integer;
  Server: Boolean;
  Session: TBarevTLS;
  DER: TBytes;
  Incoming, Outgoing: string;

  procedure Send;
  begin
    repeat
      N := Session.Write(Outgoing[1], Length(Outgoing));
      Check((N > 0) or (N = TLSWouldBlock), Session.LastError);
      if N = TLSWouldBlock then Sleep(1);
    until N <> TLSWouldBlock;
    Check(N = 5, 'incomplete write');
  end;

begin
  Check(ParamCount = 5, 'usage: tlstest selftest | SEED PIN FD client|server EXPECT');
  Check(ParseKey(ParamStr(1), Seed), 'invalid seed');
  if not ParseKey(ParamStr(2), Pin) then
  begin
    Check(ParamStr(5) = 'begin-reject', 'invalid pin');
    Exit;
  end;
  Check(ParamStr(5) <> 'begin-reject', 'accepted invalid pin');
  FD := StrToInt(ParamStr(3));
  Server := ParamStr(4) = 'server';
  Session := TBarevTLS.Create(FD, Server, Seed, Pin);
  ClearSeed(Seed);
  try
    DER := Session.Certificate;
    Write('CERT ');
    for I := 0 to High(DER) do Write(IntToHex(DER[I], 2));
    WriteLn;
    Flush(Output);
    SetLength(Incoming, 5);
    if Server then Outgoing := 'world' else Outgoing := 'hello';
    Check(Session.Write(Outgoing[1], 5) = -1, 'early write');
    Check(Session.Read(Incoming[1], 5) = -1, 'early read');
    repeat
      N := Session.Handshake;
      Check(GetTickCount64 <= Deadline, 'handshake timeout');
      if N = 0 then Sleep(1);
    until N <> 0;
    if ParamStr(5) = 'reject' then
    begin
      Check((N = -1) and not Session.Authenticated and (Session.LastError <> ''), 'accepted peer');
      Check(Session.Write(Outgoing[1], 5) = -1, 'write after rejection');
      Check(Session.Read(Incoming[1], 5) = -1, 'read after rejection');
      Exit;
    end;
    Check((N = 1) and Session.Authenticated, Session.LastError);
    if not Server then Send;
    Got := 0;
    while Got < 5 do
    begin
      N := Session.Read(Incoming[Got + 1], 5 - Got);
      Check((N > 0) or (N = TLSWouldBlock), Session.LastError);
      if N > 0 then Inc(Got, N) else Sleep(1);
    end;
    if Server then
    begin
      Check(Incoming = 'hello', 'client payload');
      Send;
    end else Check(Incoming = 'world', 'server payload');
  finally
    Session.Free;
    CloseSocket(FD);
  end;
end;

begin
  Deadline := GetTickCount64 + 15000;
  if ParamStr(1) = 'selftest' then SelfTest else Interop;
end.
