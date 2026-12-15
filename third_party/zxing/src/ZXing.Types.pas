{
  * Copyright 2007 ZXing authors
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
}
{$mode delphi}{$H+}
{ Free Pascal adaptation: modified from ZXing.Delphi v3.13.1 for
  Free Pascal 3.2.2. See ../NOTICE for attribution and changes. }



unit ZXing.Types;



interface

uses
  Generics.Collections;

type
  TByteArray = TArray<Byte>;
  TIntegerArray = TArray<Integer>;
  TSingleArray = TArray<Single>;
  TStringArray = TArray<string>;
  TCharArray = TArray<Char>;
  TBooleanArray = TArray<Boolean>;
  TBooleanArrayMatrix = TArray<TBooleanArray>;
  TIntegerArrayMatrix = TArray<TIntegerArray>;

implementation

end.
