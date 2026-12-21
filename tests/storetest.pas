program StoreTest;

{$mode objfpc}{$H+}

uses UnicodeDUCET, FPWideString, SysUtils, SQLite3Conn, SQLDB, Barev, BarevStore,
  BarevTLS, BarevAddress, BarevReply, BarevReactions;

const
  Peer = 'Aram@200::2';
  Body = 'Բարեւ, աշխարհ! <&> '' "';
  A = 'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a';
  B = '3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c';

procedure Require(OK: Boolean);
begin
  if not OK then raise Exception.Create('Storage invariant failed');
end;

var
  Store: TBarevStore;
  Directory, FileName, Local, Original, Author: string;
  M: TChatMessage;
  Items: THistory;
  Client: TBarevClient;
  DB: TSQLite3Connection;
  Rejected: Boolean;
  Ref: TReplyReference;
  Pending, Superseded: TPendingReaction;
begin
  SetMultiByteConversionCodePage(CP_UTF8);
  Directory := GetTempFileName;
  DeleteFile(Directory);
  FileName := Directory + '/barev.sqlite';
  Store := TBarevStore.Create(Directory);
  try
    Store.Setup('Անի@200::1', 1400);
    Local := KeyHex(Store.Key);
    Store.Approve(BarevJID(Peer, True), A, '', 1401);
    Require(Store.SavedKey('aram@200::2') = '');
    Store.Receive(Peer, Body);
    Store.Enqueue(Peer, Body + StringOfChar('!', 500));
    Store.Enqueue(Peer, 'second');
    Store.Remove(Peer);
    Require((Length(Store.Contacts) = 0) and (Store.SavedKey(Peer) = A));
    Rejected := False;
    try Store.Approve(Peer, B, A, 1401);
    except on EBarevStore do Rejected := True; end;
    Require(Rejected);
    Store.Approve(Peer, A, A, 1401);
    FreeAndNil(Store);
    Store := TBarevStore.Create(Directory);
    Require((KeyHex(Store.Key) = Local) and (Store.Port = 1400));
    Require(Store.Contacts[0].Unread = 1);
    Client := Store.NewClient;
    try
      Require((Client.MyJID = 'Անի@200::1') and
        (Client.GetBuddy(Peer).Port = 1401) and (KeyHex(Client.GetBuddy(Peer).Pin) = A));
    finally
      Client.Free;
    end;
    Items := Store.History(Peer);
    Require((Length(Items) = 3) and Items[0].Pending and (Items[2].Body = Body));
    Require(Items[2].WireID = '');
    Require(Store.NextPending(Peer, M) and (M.Body = Body + StringOfChar('!', 500)) and
      (M.WireID = Items[1].WireID) and ValidMessageID(M.WireID));
    Ref := Default(TReplyReference);
    Ref.ID := M.WireID;
    Ref.Author := Store.JID;
    Require(Store.ReplySource(Peer, Ref, Original, Author) and (Author = Store.JID));
    Require(not Store.ReplySource('Other@200::3', Ref, Original, Author));
    Ref.Author := Peer;
    Require(not Store.ReplySource(Peer, Ref, Original, Author));
    Rejected := False;
    try Store.Enqueue(Peer, 'Cannot link a legacy message', Items[2].ID);
    except on EBarevStore do Rejected := True; end;
    Require(Rejected);
    Store.MarkWritten(M.ID);
    Require(Store.NextPending(Peer, M) and (M.Body = 'second'));
    Store.MarkWritten(M.ID);
    Store.MarkRead(Peer);
    Require(not Store.NextPending(Peer, M) and (Store.Contacts[0].Unread = 0));
    Require(not Store.ReceiveReactions('Other@200::3', Ref.ID, DecodeReactions('😄')));
    Require(Store.ReceiveReactions(Peer, Ref.ID, DecodeReactions('😄')));
    Store.ToggleReaction(Peer, Items[1].ID, '👍');
    Require(Store.NextReaction(Peer, Pending) and (Pending.Target = Ref.ID));
    Store.ReactionQueued(Pending);
    Store.ReactionWritten(Pending);
    Store.ToggleReaction(Peer, Items[1].ID, '❤️');
    Require(Store.NextReaction(Peer, Superseded));
    Store.ReactionQueued(Superseded);
    Store.ToggleReaction(Peer, Items[1].ID, '🎉');
    Store.ReactionWritten(Superseded);
    Require(Store.NextReaction(Peer, Pending) and (Pending.StanzaID <> Superseded.StanzaID));
    Require(Store.RejectReaction(Peer, Superseded.StanzaID));
    Store.ReactionQueued(Pending);
    Store.ReactionWritten(Pending);
    Require(Store.RejectReaction(Peer, Pending.StanzaID));
    Items := Store.History(Peer);
    Require((EncodeReactions(Items[1].Mine) = '👍') and
      (EncodeReactions(Items[1].Theirs) = '😄') and not Store.NextReaction(Peer, Pending));
    Store.ReceiveChat(Peer, 'Same wire ID', Ref.ID, Default(TReplyReference));
    Require(not Store.ReceiveReactions(Peer, Ref.ID, DecodeReactions('🎉')));
    Store.Approve(Peer, B, A, 1401);
    Rejected := False;
    try Store.Approve(Peer, A, A, 1401);
    except on EBarevStore do Rejected := True; end;
    Require(Rejected and (Store.SavedKey(Peer) = B));
    FreeAndNil(Store);
    DB := TSQLite3Connection.Create(nil);
    try
      DB.DatabaseName := FileName;
      DB.Transaction := TSQLTransaction.Create(DB);
      DB.Open;
      DB.ExecuteDirect('update account set identity=zeroblob(72)');
      DB.Transaction.Commit;
    finally
      DB.Free;
    end;
    Rejected := False;
    try Store := TBarevStore.Create(Directory);
    except on EBarevStore do Rejected := True; end;
    Require(Rejected);
  finally
    Store.Free;
    DeleteFile(FileName);
    RemoveDir(Directory);
  end;
  WriteLn('Private profile, pins, UTF-8 history and outbox: OK');
end.
