unit BarevSocket;

{$mode objfpc}{$H+}

interface

uses Sockets;

function SocketReadBytes(FD: TSocket; Data: Pointer; Count: Integer): Integer;
function SocketWriteBytes(FD: TSocket; Data: Pointer; Count: Integer): Integer;
function SocketConnect(FD: TSocket; const Address: TInetSockAddr6): Integer;
function LastSocketError: Integer;

implementation

{$ifdef android}
uses BaseUnix, SysCall;

{ FPC 3.2.2 Android Sockets reads the RTL errno after Bionic socket calls.
  Use the RTL syscall path for nonblocking operations so their errors and
  fpGetErrno refer to the same thread-local storage. }
{$endif}

function SocketReadBytes(FD: TSocket; Data: Pointer; Count: Integer): Integer;
begin
  {$ifdef android}
  Result := do_syscall(syscall_nr_recvfrom, FD, TSysParam(Data), Count, 0, 0, 0);
  {$else}
  Result := fpRecv(FD, Data, Count, 0);
  {$endif}
end;

function SocketWriteBytes(FD: TSocket; Data: Pointer; Count: Integer): Integer;
begin
  {$ifdef android}
  Result := do_syscall(syscall_nr_sendto, FD, TSysParam(Data), Count, MSG_NOSIGNAL, 0, 0);
  {$else}
  Result := fpSend(FD, Data, Count, {$ifdef darwin}0{$else}MSG_NOSIGNAL{$endif});
  {$endif}
end;

function SocketConnect(FD: TSocket; const Address: TInetSockAddr6): Integer;
begin
  {$ifdef android}
  Result := do_syscall(syscall_nr_connect, FD, TSysParam(@Address), SizeOf(Address));
  {$else}
  Result := fpConnect(FD, @Address, SizeOf(Address));
  {$endif}
end;

function LastSocketError: Integer;
begin
  {$ifdef android}
  Result := fpGetErrno;
  {$else}
  Result := SocketError;
  {$endif}
end;

end.
