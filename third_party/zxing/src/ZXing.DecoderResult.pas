{$mode delphi}{$H+}
{ Free Pascal adaptation: modified from ZXing.Delphi v3.13.1 for
  Free Pascal 3.2.2. See ../NOTICE for attribution and changes. }



unit ZXing.DecoderResult;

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
  ZXing.Types,
  SysUtils,
     Generics.Collections,
     ZXIng.ByteSegments;

type
  TByteArray = TArray<Byte>;

type
  TDecoderResult = class
  private
    function GetStructuredAppend: boolean;
  public
    ByteSegments: IByteSegments;
    ECLevel: string;
    Erasures: Integer;
    ErrorsCorrected: Integer;
    Other: TObject;
    RawBytes: TByteArray;
    StructuredAppendParity: Integer;
    StructuredAppendSequenceNumber: Integer;
    Text: string;

    constructor Create(RawBytes: TByteArray; const Text: string;
      ByteSegments: IByteSegments; ECLevel: string); overload;
    constructor Create(RawBytes: TByteArray; const Text: string;
      ByteSegments: IByteSegments; ECLevel: string; saSequence: Integer;
      saParity: Integer); overload;
    destructor Destroy; override;

    property StructuredAppend: boolean read GetStructuredAppend;
  end;

implementation

{ TDecoderResult }

constructor TDecoderResult.Create(RawBytes: TByteArray; const Text: String;
  ByteSegments: IByteSegments; ECLevel: String);
begin
  Self.Create(RawBytes, Text, ByteSegments, ECLevel, -1, -1);
end;

constructor TDecoderResult.Create(RawBytes: TByteArray; const Text: string;
  ByteSegments: IByteSegments; ECLevel: string;
  saSequence, saParity: Integer);
begin
  if ((RawBytes = nil) and (Text = ''))
  then
     raise EArgumentException.Create('Text or rawbytes cannot be nil or empty');

  Self.RawBytes := RawBytes;
  Self.Text := Text;
  Self.ByteSegments := ByteSegments;
  Self.ECLevel := ECLevel;
  Self.StructuredAppendParity := saParity;
  Self.StructuredAppendSequenceNumber := saSequence
end;

destructor TDecoderResult.Destroy;
begin
  RawBytes := nil;
  FreeAndNil(Other);
  inherited;
end;

function TDecoderResult.GetStructuredAppend: boolean;
begin
  result := (StructuredAppendParity >= 0) and
    (StructuredAppendSequenceNumber >= 0);
end;

end.
