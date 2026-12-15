program ContactTest;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads,{$endif}
  SysUtils, Barev, BarevTypes, BarevAddress;

procedure Check(OK: Boolean; const Detail: string);
begin
  if not OK then raise Exception.Create(Detail);
end;

var
  Client, Reloaded: TBarevClient;
  Contact: TBarevBuddy;
  Path: string;
begin
  Check(BarevJID('Անի@AI-E.BAREV.V6.ALT.') = 'Անի@200::1', 'UTF-8 contact');
  Check(BarevJID('Alice😀@300::1') = 'Alice😀@300::1', 'emoji contact');
  Check(BarevJID(StringOfChar('a', 256) + '@300::1') <> '', '256-byte nickname');
  Check(BarevJID(StringOfChar('a', 257) + '@300::1') = '', '257-byte nickname');
  Check(BarevJID(UTF8Encode(UnicodeString('Alice') + UnicodeChar($200B) +
    '@300::1')) = '', 'zero-width-space nickname');
  Check(BarevJID('Bob@200::1', True) = 'Bob@ai-e.barev.v6.alt', 'short address');
  Check(BarevHost('200:cab8:deb4:ce60:4362:4492:e539:4b5', True) =
    'aiamvog6wthgaq3cisjokoiewu.barev.v6.alt', 'full address');
  Check(BarevHost('202:0:108:4210:0:842:1084:2109') =
    '202:0:108:4210:0:842:1084:2109', 'isolated zero');
  Check(BarevJID('Bob@ai-f.barev.v6.alt') = '', 'nonzero pad bits');
  Check(BarevJID('Bob@a-e.barev.v6.alt') = '', 'non-Yggdrasil host');
  Check(BarevJID('A B@200::1') = '', 'nickname with space');
  Check(BarevJID('A'#255'@200::1') = '', 'invalid UTF-8');

  Path := GetTempFileName(GetTempDir, 'barev');
  Client := TBarevClient.Create('Me', '200::3');
  Reloaded := TBarevClient.Create('Me', '200::3');
  try
    Contact := Client.AddBuddy('Bob', 'ai-e.barev.v6.alt');
    Check(Assigned(Contact) and (Contact.JID = 'Bob@200::1'), 'wire identity');
    Check(Client.GetBuddy('Bob@0200:0:0::1') = Contact, 'numeric lookup');
    Check(Client.GetBuddy('bob@200::1') = nil, 'case-sensitive nickname');
    Check(Client.AddBuddy('Bob', '200::1') = Contact, 'alias duplicate');
    Check(Client.AddBuddy('bob', '200::2', 2543) <> nil, 'custom port');
    Check(Client.SaveContactsToFile(Path), 'saving contacts');
    Check(Reloaded.LoadContactsFromFile(Path), 'loading contacts');
    Check(Reloaded.GetBuddyCount = 2, 'contact count');
    Contact := Reloaded.GetBuddy('Bob@ai-e.barev.v6.alt');
    Check(Assigned(Contact) and (Contact.Port = 1337), 'numeric final hextet');
    Contact := Reloaded.GetBuddy('bob@200::2');
    Check(Assigned(Contact) and (Contact.Port = 2543), 'port round trip');
  finally
    Client.Free;
    Reloaded.Free;
    DeleteFile(Path);
  end;
  WriteLn('Contact checks passed');
end.
