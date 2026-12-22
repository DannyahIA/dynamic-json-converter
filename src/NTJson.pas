{ NTJson - a small JSON DOM, parser and writer that compiles unchanged
  with Delphi and Free Pascal.

  Why not System.JSON (Delphi) or fpjson (Free Pascal)? The two libraries
  have different class hierarchies and method names, so using either one
  forces conditional code through the whole converter. This unit is the
  compatibility layer instead: one DOM, one parser, one writer, identical
  behaviour on both compilers, and no dependency beyond the RTL.

  Ownership: a TJsonValue owns its children (object members and array
  items). Freeing the root frees the whole tree. Whoever parses or creates
  a value frees it. }
unit NTJson;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  SysUtils, Classes, Generics.Collections;

type
  EJsonError = class(Exception);

  TJsonKind = (jkNull, jkBool, jkNumber, jkString, jkArray, jkObject);

  TJsonValue = class
  private
    FKind: TJsonKind;
    FBool: Boolean;
    FNumberText: string;   { raw literal, preserved for exact Int64 reads }
    FString: string;
    FItems: TObjectList<TJsonValue>; { array items / object member values }
    FNames: TStringList;             { object member names, parallel }
    function GetCount: Integer;
    function GetItem(Index: Integer): TJsonValue;
    function GetName(Index: Integer): string;
  public
    constructor CreateNull;
    constructor CreateBool(AValue: Boolean);
    constructor CreateNumber(const AText: string);
    constructor CreateInt(AValue: Int64);
    constructor CreateFloat(AValue: Double);
    constructor CreateString(const AValue: string);
    constructor CreateArray;
    constructor CreateObject;
    destructor Destroy; override;

    property Kind: TJsonKind read FKind;
    property Count: Integer read GetCount;
    property Items[Index: Integer]: TJsonValue read GetItem;
    property Names[Index: Integer]: string read GetName;

    function AsBool: Boolean;
    function AsString: string;
    function NumberText: string;
    function TryAsInt64(out AValue: Int64): Boolean;
    function AsDouble: Double;

    { Array: appends and takes ownership. Object: sets (replacing and
      freeing any previous member with the same name) and takes ownership. }
    procedure Add(AValue: TJsonValue);
    procedure SetMember(const AName: string; AValue: TJsonValue);
    function Find(const AName: string): TJsonValue; { nil when absent }
    procedure Clear;

    function ToJson: string;
    class function Parse(const AText: string): TJsonValue;
  end;

{ Invariant ('.' decimal separator) number formatting/parsing helpers,
  shared by the converter so locale never changes the wire format. }
function JsonFloatToText(AValue: Double): string;
function JsonTextToFloat(const AText: string; out AValue: Double): Boolean;
function JsonInvariantSettings: TFormatSettings;

implementation

function JsonInvariantSettings: TFormatSettings;
begin
  Result := DefaultFormatSettings;
  Result.DecimalSeparator := '.';
  Result.ThousandSeparator := #0;
  Result.DateSeparator := '-';
  Result.TimeSeparator := ':';
end;

function JsonFloatToText(AValue: Double): string;
begin
  if AValue = Trunc(AValue) then
  begin
    { Whole numbers print without a fraction, but stay exact only while
      they fit comfortably in a Double. }
    if (AValue >= -9007199254740991.0) and (AValue <= 9007199254740991.0) then
    begin
      Result := IntToStr(Trunc(AValue));
      Exit;
    end;
  end;
  Result := FloatToStrF(AValue, ffGeneral, 15, 0, JsonInvariantSettings);
end;

function JsonTextToFloat(const AText: string; out AValue: Double): Boolean;
begin
  Result := TryStrToFloat(Trim(AText), AValue, JsonInvariantSettings);
end;

{ TJsonValue }

constructor TJsonValue.CreateNull;
begin
  inherited Create;
  FKind := jkNull;
end;

constructor TJsonValue.CreateBool(AValue: Boolean);
begin
  inherited Create;
  FKind := jkBool;
  FBool := AValue;
end;

constructor TJsonValue.CreateNumber(const AText: string);
begin
  inherited Create;
  FKind := jkNumber;
  FNumberText := AText;
end;

constructor TJsonValue.CreateInt(AValue: Int64);
begin
  CreateNumber(IntToStr(AValue));
end;

constructor TJsonValue.CreateFloat(AValue: Double);
begin
  CreateNumber(JsonFloatToText(AValue));
end;

constructor TJsonValue.CreateString(const AValue: string);
begin
  inherited Create;
  FKind := jkString;
  FString := AValue;
end;

constructor TJsonValue.CreateArray;
begin
  inherited Create;
  FKind := jkArray;
  FItems := TObjectList<TJsonValue>.Create(True);
end;

constructor TJsonValue.CreateObject;
begin
  inherited Create;
  FKind := jkObject;
  FItems := TObjectList<TJsonValue>.Create(True);
  FNames := TStringList.Create;
end;

destructor TJsonValue.Destroy;
begin
  FItems.Free;
  FNames.Free;
  inherited Destroy;
end;

function TJsonValue.GetCount: Integer;
begin
  if Assigned(FItems) then
    Result := FItems.Count
  else
    Result := 0;
end;

function TJsonValue.GetItem(Index: Integer): TJsonValue;
begin
  Result := FItems[Index];
end;

function TJsonValue.GetName(Index: Integer): string;
begin
  Result := FNames[Index];
end;

function TJsonValue.AsBool: Boolean;
begin
  if FKind <> jkBool then
    raise EJsonError.Create('JSON value is not a boolean.');
  Result := FBool;
end;

function TJsonValue.AsString: string;
begin
  if FKind <> jkString then
    raise EJsonError.Create('JSON value is not a string.');
  Result := FString;
end;

function TJsonValue.NumberText: string;
begin
  if FKind <> jkNumber then
    raise EJsonError.Create('JSON value is not a number.');
  Result := FNumberText;
end;

function TJsonValue.TryAsInt64(out AValue: Int64): Boolean;
var
  D: Double;
begin
  Result := False;
  AValue := 0;
  if FKind <> jkNumber then
    Exit;
  if TryStrToInt64(FNumberText, AValue) then
    Exit(True);
  { Accept 42.0 / 4.2e1 style literals when they are whole. }
  if JsonTextToFloat(FNumberText, D) and (D = Trunc(D)) and
     (D >= -9223372036854775808.0) and (D < 9223372036854775808.0) then
  begin
    AValue := Trunc(D);
    Result := True;
  end;
end;

function TJsonValue.AsDouble: Double;
begin
  if (FKind <> jkNumber) or not JsonTextToFloat(FNumberText, Result) then
    raise EJsonError.Create('JSON value is not a valid number: ' + FNumberText);
end;

procedure TJsonValue.Add(AValue: TJsonValue);
begin
  if FKind <> jkArray then
    raise EJsonError.Create('Add is only valid on a JSON array.');
  FItems.Add(AValue);
end;

procedure TJsonValue.SetMember(const AName: string; AValue: TJsonValue);
var
  I: Integer;
begin
  if FKind <> jkObject then
    raise EJsonError.Create('SetMember is only valid on a JSON object.');
  I := FNames.IndexOf(AName);
  if I >= 0 then
    FItems[I] := AValue { TObjectList frees the replaced item }
  else
  begin
    FNames.Add(AName);
    FItems.Add(AValue);
  end;
end;

function TJsonValue.Find(const AName: string): TJsonValue;
var
  I: Integer;
begin
  Result := nil;
  if FKind <> jkObject then
    Exit;
  I := FNames.IndexOf(AName);
  if I >= 0 then
    Result := FItems[I];
end;

procedure TJsonValue.Clear;
begin
  if Assigned(FItems) then
    FItems.Clear;
  if Assigned(FNames) then
    FNames.Clear;
end;

{ Writer }

function EscapeJsonString(const S: string): string;
var
  I: Integer;
  C: Char;
begin
  Result := '"';
  for I := 1 to Length(S) do
  begin
    C := S[I];
    case C of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #8: Result := Result + '\b';
      #9: Result := Result + '\t';
      #10: Result := Result + '\n';
      #12: Result := Result + '\f';
      #13: Result := Result + '\r';
    else
      if Ord(C) < 32 then
        Result := Result + '\u' + IntToHex(Ord(C), 4)
      else
        Result := Result + C;
    end;
  end;
  Result := Result + '"';
end;

function TJsonValue.ToJson: string;
var
  I: Integer;
begin
  case FKind of
    jkNull: Result := 'null';
    jkBool:
      if FBool then Result := 'true' else Result := 'false';
    jkNumber: Result := FNumberText;
    jkString: Result := EscapeJsonString(FString);
    jkArray:
      begin
        Result := '[';
        for I := 0 to FItems.Count - 1 do
        begin
          if I > 0 then
            Result := Result + ',';
          Result := Result + FItems[I].ToJson;
        end;
        Result := Result + ']';
      end;
    jkObject:
      begin
        Result := '{';
        for I := 0 to FItems.Count - 1 do
        begin
          if I > 0 then
            Result := Result + ',';
          Result := Result + EscapeJsonString(FNames[I]) + ':' +
            FItems[I].ToJson;
        end;
        Result := Result + '}';
      end;
  end;
end;

{ Parser: recursive descent over the input text. Every malformed input
  raises EJsonError with the position; nothing returns nil. }

type
  TJsonParser = class
  private
    FText: string;
    FPos: Integer;
    FLength: Integer;
    procedure SkipWhitespace;
    function Peek: Char;
    function Next: Char;
    procedure Expect(C: Char);
    function ParseValue: TJsonValue;
    function ParseString: string;
    function ParseNumber: TJsonValue;
    function ParseLiteral(const AWord: string; AValue: TJsonValue): TJsonValue;
    procedure Fail(const Msg: string);
  public
    constructor Create(const AText: string);
    function ParseRoot: TJsonValue;
  end;

constructor TJsonParser.Create(const AText: string);
begin
  inherited Create;
  FText := AText;
  FPos := 1;
  FLength := Length(AText);
end;

procedure TJsonParser.Fail(const Msg: string);
begin
  raise EJsonError.CreateFmt('Invalid JSON at position %d: %s', [FPos, Msg]);
end;

procedure TJsonParser.SkipWhitespace;
begin
  while (FPos <= FLength) and (FText[FPos] in [' ', #9, #10, #13]) do
    Inc(FPos);
end;

function TJsonParser.Peek: Char;
begin
  if FPos <= FLength then
    Result := FText[FPos]
  else
    Result := #0;
end;

function TJsonParser.Next: Char;
begin
  Result := Peek;
  if FPos <= FLength then
    Inc(FPos);
end;

procedure TJsonParser.Expect(C: Char);
begin
  if Next <> C then
    Fail('expected "' + C + '"');
end;

function AppendCodePoint(const S: string; CodePoint: Cardinal): string;
begin
{$IFDEF FPC}
  { Free Pascal string is byte-based here: encode as UTF-8. }
  if CodePoint < $80 then
    Result := S + Chr(CodePoint)
  else if CodePoint < $800 then
    Result := S + Chr($C0 or (CodePoint shr 6)) +
      Chr($80 or (CodePoint and $3F))
  else if CodePoint < $10000 then
    Result := S + Chr($E0 or (CodePoint shr 12)) +
      Chr($80 or ((CodePoint shr 6) and $3F)) +
      Chr($80 or (CodePoint and $3F))
  else
    Result := S + Chr($F0 or (CodePoint shr 18)) +
      Chr($80 or ((CodePoint shr 12) and $3F)) +
      Chr($80 or ((CodePoint shr 6) and $3F)) +
      Chr($80 or (CodePoint and $3F));
{$ELSE}
  { Delphi string is UTF-16: encode, with a surrogate pair when needed. }
  if CodePoint < $10000 then
    Result := S + Char(CodePoint)
  else
  begin
    Dec(CodePoint, $10000);
    Result := S + Char($D800 + (CodePoint shr 10)) +
      Char($DC00 + (CodePoint and $3FF));
  end;
{$ENDIF}
end;

function TJsonParser.ParseString: string;
var
  C: Char;
  Hex: string;
  Code, Low: Cardinal;
  I: Integer;
begin
  Expect('"');
  Result := '';
  while True do
  begin
    if FPos > FLength then
      Fail('unterminated string');
    C := Next;
    case C of
      '"': Break;
      '\':
        begin
          C := Next;
          case C of
            '"': Result := Result + '"';
            '\': Result := Result + '\';
            '/': Result := Result + '/';
            'b': Result := Result + #8;
            'f': Result := Result + #12;
            'n': Result := Result + #10;
            'r': Result := Result + #13;
            't': Result := Result + #9;
            'u':
              begin
                if FPos + 3 > FLength then
                  Fail('truncated \u escape');
                Hex := Copy(FText, FPos, 4);
                Inc(FPos, 4);
                Code := 0;
                for I := 1 to 4 do
                begin
                  Code := Code shl 4;
                  case Hex[I] of
                    '0'..'9': Code := Code + Cardinal(Ord(Hex[I]) - Ord('0'));
                    'a'..'f': Code := Code + Cardinal(Ord(Hex[I]) - Ord('a') + 10);
                    'A'..'F': Code := Code + Cardinal(Ord(Hex[I]) - Ord('A') + 10);
                  else
                    Fail('invalid \u escape');
                  end;
                end;
                if (Code >= $D800) and (Code <= $DBFF) and
                   (Copy(FText, FPos, 2) = '\u') then
                begin
                  { Possible surrogate pair. }
                  Hex := Copy(FText, FPos + 2, 4);
                  Low := 0;
                  for I := 1 to 4 do
                  begin
                    Low := Low shl 4;
                    case Hex[I] of
                      '0'..'9': Low := Low + Cardinal(Ord(Hex[I]) - Ord('0'));
                      'a'..'f': Low := Low + Cardinal(Ord(Hex[I]) - Ord('a') + 10);
                      'A'..'F': Low := Low + Cardinal(Ord(Hex[I]) - Ord('A') + 10);
                    else
                      Low := $FFFFFFFF;
                    end;
                  end;
                  if (Low >= $DC00) and (Low <= $DFFF) then
                  begin
                    Inc(FPos, 6);
                    Code := $10000 + ((Code - $D800) shl 10) + (Low - $DC00);
                  end;
                end;
                Result := AppendCodePoint(Result, Code);
              end;
          else
            Fail('invalid escape sequence');
          end;
        end;
    else
      if Ord(C) < 32 then
        Fail('control character inside string');
      Result := Result + C;
    end;
  end;
end;

function TJsonParser.ParseNumber: TJsonValue;
var
  Start: Integer;
  Text: string;
  D: Double;
begin
  Start := FPos;
  if Peek = '-' then
    Next;
  if Peek = '0' then
    Next
  else if Peek in ['1'..'9'] then
    while Peek in ['0'..'9'] do
      Next
  else
    Fail('invalid number');
  if Peek = '.' then
  begin
    Next;
    if not (Peek in ['0'..'9']) then
      Fail('invalid number fraction');
    while Peek in ['0'..'9'] do
      Next;
  end;
  if Peek in ['e', 'E'] then
  begin
    Next;
    if Peek in ['+', '-'] then
      Next;
    if not (Peek in ['0'..'9']) then
      Fail('invalid number exponent');
    while Peek in ['0'..'9'] do
      Next;
  end;
  Text := Copy(FText, Start, FPos - Start);
  if not JsonTextToFloat(Text, D) then
    Fail('number out of range: ' + Text);
  Result := TJsonValue.CreateNumber(Text);
end;

function TJsonParser.ParseLiteral(const AWord: string;
  AValue: TJsonValue): TJsonValue;
begin
  if Copy(FText, FPos, Length(AWord)) <> AWord then
  begin
    AValue.Free;
    Fail('invalid literal');
  end;
  Inc(FPos, Length(AWord));
  Result := AValue;
end;

function TJsonParser.ParseValue: TJsonValue;
var
  Name: string;
  Member: TJsonValue;
begin
  SkipWhitespace;
  case Peek of
    '{':
      begin
        Next;
        Result := TJsonValue.CreateObject;
        try
          SkipWhitespace;
          if Peek = '}' then
          begin
            Next;
            Exit;
          end;
          while True do
          begin
            SkipWhitespace;
            if Peek <> '"' then
              Fail('expected object member name');
            Name := ParseString;
            SkipWhitespace;
            Expect(':');
            Member := ParseValue;
            Result.SetMember(Name, Member);
            SkipWhitespace;
            if Peek = ',' then
              Next
            else if Peek = '}' then
            begin
              Next;
              Break;
            end
            else
              Fail('expected "," or "}" in object');
          end;
        except
          Result.Free;
          raise;
        end;
      end;
    '[':
      begin
        Next;
        Result := TJsonValue.CreateArray;
        try
          SkipWhitespace;
          if Peek = ']' then
          begin
            Next;
            Exit;
          end;
          while True do
          begin
            Result.Add(ParseValue);
            SkipWhitespace;
            if Peek = ',' then
              Next
            else if Peek = ']' then
            begin
              Next;
              Break;
            end
            else
              Fail('expected "," or "]" in array');
          end;
        except
          Result.Free;
          raise;
        end;
      end;
    '"': Result := TJsonValue.CreateString(ParseString);
    't': Result := ParseLiteral('true', TJsonValue.CreateBool(True));
    'f': Result := ParseLiteral('false', TJsonValue.CreateBool(False));
    'n': Result := ParseLiteral('null', TJsonValue.CreateNull);
    '-', '0'..'9': Result := ParseNumber;
  else
    Fail('unexpected character');
    Result := nil;
  end;
end;

function TJsonParser.ParseRoot: TJsonValue;
begin
  if Trim(FText) = '' then
    raise EJsonError.Create('Empty JSON: nothing to parse.');
  Result := ParseValue;
  try
    SkipWhitespace;
    if FPos <= FLength then
      Fail('trailing content after the JSON value');
  except
    Result.Free;
    raise;
  end;
end;

class function TJsonValue.Parse(const AText: string): TJsonValue;
var
  Parser: TJsonParser;
begin
  Parser := TJsonParser.Create(AText);
  try
    Result := Parser.ParseRoot;
  finally
    Parser.Free;
  end;
end;

end.
