{$mode delphi}{$H+}
{ Free Pascal adaptation: modified from ZXing.Delphi v3.13.1 for
  Free Pascal 3.2.2. See ../NOTICE for attribution and changes. }


unit ZXing.Helpers;

{
  * Copyright 2008 ZXing authors
  *
  * Licensed under the Apache License, Version 2.0 (the "License");
  * you may not use this file except in compliance with the License.
  * You may obtain a copy of the License at
  *
  *      http://www.apache.org/licenses/LICENSE-2.0
  *
  * Unless required by applicable law or agreed to in writing, software
  * distributed under the License is distributed on an "AS IS" BASIS,
  * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  * See the License for the specific language governing permissions and
  * limitations under the License.

  * Implemented by E. Spelt for Delphi
}
interface
uses
  Generics.Collections,
  ZXing.Types;
type
  TIntegerArray = TArray<Integer>;

type
  TArray = class
    class function Clone(original: TIntegerArray): TIntegerArray; static;
    class function CopyInSameArray(const Input: TIntegerArray;
      StartIndex: Integer; Len: Integer): TIntegerArray; static;
  end;

implementation

class function TArray.Clone(original: TIntegerArray): TIntegerArray;
var
  i: Integer;
  l: SmallInt;
begin
  l := Length(original);
  Result := nil;
  SetLength(Result, l);

  for i := 0 to l - 1 do
  begin
    Result[i] := original[i];
  end;
end;

class function TArray.CopyInSameArray(const Input: TIntegerArray;
  StartIndex: Integer; Len: Integer): TIntegerArray;
var
  i, y: Integer;
begin
  Result := TArray.Clone(Input);

  y := 0;
  for i := StartIndex to (StartIndex + Len -1) do
  begin
    Result[y] := Input[i];
    inc(y);
  end;

end;

end.
