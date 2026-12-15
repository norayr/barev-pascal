{$mode delphi}{$H+}
{ Free Pascal adaptation: modified from ZXing.Delphi v3.13.1 for
  Free Pascal 3.2.2. See ../NOTICE for attribution and changes. }



unit ZXing.ByteSegments;
interface
uses
  Generics.Collections,
  ZXing.Types;

type
  TByteArray = TArray<Byte>;

type
    /// <summary>
    ///  implements the ByteSegments (which was declared as a TList<TByteArray>
    ///  throughout the code as reference-counted interface object)
    /// </summary>
    IByteSegments = Interface
        ['{0994FC90-E8F5-40D8-8A48-9B05DFFF2635}']
        function Count:integer;
        procedure Clear;
        function GetCapacity: integer;
        procedure SetCapacity(const Value: integer);
        property Capacity:integer read GetCapacity write SetCapacity;
        function Add(const item:TByteArray):integer;
        function Get(index: integer):TByteArray;
     end;


function ByteSegmentsCreate:IByteSegments;

implementation
uses
  SysUtils;

type
  TByteSegments = class(TInterfacedObject,IByteSegments)
  private
     FList: TList<TByteArray>;
     function Count:integer;
     procedure Clear;
     constructor Create;
     function GetCapacity: integer;
     procedure SetCapacity(const Value: integer);
     function Add(const item:TByteArray):integer;
     function Get(index: integer):TByteArray;
  public
     destructor Destroy; override;
  end;




function ByteSegmentsCreate:IByteSegments;
begin
   result := TByteSegments.Create;

end;


{ TByteSegments }

function TByteSegments.Add(const item: TByteArray): integer;
begin
   result := FList.Add(item);
end;

procedure TByteSegments.Clear;
begin
   FList.Clear;
end;

function TByteSegments.Count: integer;
begin
   result := FList.Count;
end;

constructor TByteSegments.Create;
begin
   FList := TList<TByteArray>.Create;
   inherited Create;
end;

destructor TByteSegments.Destroy;
begin
  FList.Free;
  inherited;
end;

function TByteSegments.GetCapacity: integer;
begin
   result := FList.Capacity;
end;

procedure TByteSegments.SetCapacity(const Value: integer);
begin
  FList.Capacity := value;
end;

function TByteSegments.Get(index: Integer) : TByteArray;
begin
  Result := FList[index];
end;

end.
