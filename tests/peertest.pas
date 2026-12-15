program PeerTest;

{$mode objfpc}{$H+}

uses CThreads, UnicodeDUCET, FPWideString, SysUtils, BarevTLS, BarevAddress,
  BarevStore, BarevSession;

const
  Greeting = 'Բարեւ, աշխարհ! <&>';

var
  Store: TBarevStore;
  Session: TBarevSession;
  Peer: string;
  Deadline: QWord;
  History: THistory;
  Ready: Boolean;

begin
  SetMultiByteConversionCodePage(CP_UTF8);
  if not (ParamCount in [3,4]) then
    raise Exception.Create('peertest PROFILE LOCAL-JID PORT | PROFILE PEER-JID PORT PUBLIC-KEY');
  Store := TBarevStore.Create(ParamStr(1));
  try
    if ParamCount = 3 then
    begin
      if Store.JID = '' then Store.Setup(ParamStr(2), StrToInt(ParamStr(3)));
      WriteLn(KeyHex(Store.Key));
      Exit;
    end;
    Peer := BarevJID(ParamStr(2));
    Store.Approve(Peer, ParamStr(4), '', StrToInt(ParamStr(3)));
    Store.Enqueue(Peer, Greeting);
    Session := TBarevSession.Create(Store);
    try
      Deadline := GetTickCount64 + 30000;
      repeat
        Sleep(100);
        Session.Acquire;
        try
          if Session.Error <> '' then raise Exception.Create(Session.Error);
          History := Store.History(Peer);
          Ready := (Session.Status(Peer) = 'Authenticated') and
            (Length(History) = 2) and (History[0].Body = Greeting) and
            not History[0].Outgoing and not History[1].Pending;
        finally
          Session.Release;
        end;
        if GetTickCount64 > Deadline then raise Exception.Create('Peer timeout');
      until Ready;
      WriteLn('Authenticated peer, sent and received UTF-8 chat');
      Sleep(500);
    finally
      Session.Free;
    end;
  finally
    Store.Free;
  end;
end.
