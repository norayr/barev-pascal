unit BarevAndroidSession;

{$mode objfpc}{$H+}

interface

uses BarevStore, BarevSession;

function OpenProfile(const Directory: string): TBarevStore;
function Connect: TBarevSession;
procedure Disconnect;
procedure SetNativeOwner(Env, Clazz: Pointer; Activity, Active: Byte); cdecl;

implementation

uses SysUtils;

type
  TProfile = class
    Directory: string;
    Store: TBarevStore;
    Session: TBarevSession;
    procedure Incoming(Sender: TObject);
    destructor Destroy; override;
  end;

var
  Profile: TProfile;
  ActivityActive, ListenerActive: LongInt;

procedure SetNativeOwner(Env, Clazz: Pointer; Activity, Active: Byte); cdecl;
begin
  if Activity <> 0 then InterlockedExchange(ActivityActive, Ord(Active <> 0))
  else InterlockedExchange(ListenerActive, Ord(Active <> 0));
end;

function NetworkAllowed: Boolean;
begin
  Result := (InterlockedCompareExchange(ActivityActive, 0, 0) <> 0) or
    (InterlockedCompareExchange(ListenerActive, 0, 0) <> 0);
end;

procedure TProfile.Incoming(Sender: TObject);
var F: THandle;
begin
  F := FileCreate(IncludeTrailingPathDelimiter(Directory) + 'incoming');
  if F <> THandle(-1) then FileClose(F);
end;

destructor TProfile.Destroy;
begin
  Session.Free;
  Store.Free;
  inherited;
end;

function OpenProfile(const Directory: string): TBarevStore;
begin
  if Profile = nil then
  begin
    Profile := TProfile.Create;
    try
      Profile.Directory := Directory;
      Profile.Store := TBarevStore.Create(Directory);
    except
      FreeAndNil(Profile);
      raise;
    end;
  end;
  Result := Profile.Store;
end;

function Connect: TBarevSession;
begin
  if Profile.Session = nil then
    Profile.Session := TBarevSession.Create(Profile.Store, @Profile.Incoming, @NetworkAllowed);
  Result := Profile.Session;
end;

procedure Disconnect;
begin
  if Profile <> nil then FreeAndNil(Profile.Session);
end;

finalization
  FreeAndNil(Profile);
end.
