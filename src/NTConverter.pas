{ NTConverter - dynamic JSON / Dataset / Object converter based on RTTI.

  One codebase, two compilers: this unit compiles unchanged with Delphi
  and Free Pascal. It deliberately uses only the common denominator of
  both RTLs:

  - JSON: the bundled NTJson DOM/parser/writer (no System.JSON, no fpjson,
    so behaviour is identical on both sides).
  - RTTI: classic TypInfo RTTI over published properties. DTOs must
    descend from TPersistent (or be compiled with $M+ directive) and expose the
    mapped members as published properties. Extended RTTI is not used,
    because Free Pascal's support for it is still development-only.
  - Dataset: plain TDataSet. FireDAC, ClientDataSet, MemDataset or any
    other TDataSet descendant works; the library depends on none of them.
  - The facade is an interface (IJsonConverter); DTOs implement nothing.

  Ownership contract (memory):
  - Whoever creates an object/list frees it.
  - JsonToObject fills an object created by the caller. Nested objects,
    dynamic-array elements and TObjectList<T> items created by the
    converter become owned by the receiving DTO: its destructor must
    free them (see examples/).
  - Overwriting a nested-object, dynamic-array or TObjectList<T> property
    frees the previously owned value first.
  - List methods clear the receiving list first (freeing previous items
    when OwnsObjects is True, the TObjectList default).
  - DatasetToObjectArray returns a new array; the caller owns and must
    free every object in it.
  - A TObjectList<T> property whose element class must be created from
    JSON/dataset data needs that class resolvable by name: call
    TJsonConverter.RegisterClass(TMyItem) once (classes seen as nested
    objects or roots are registered automatically).

  Name mapping: JSON keys and dataset field names must match property
  names exactly. Unknown JSON keys are ignored. }
unit NTConverter;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  SysUtils, Classes, TypInfo, Generics.Collections,
{$IFDEF FPC}
  DB,
{$ELSE}
  Data.DB,
{$ENDIF}
  NTJson;

type
  { Raised for invalid JSON, nil arguments and unsupported/incompatible
    types, so callers never get an Access Violation for bad input. }
  ENTConverterError = EJsonError;

  { The facade. Program against this interface; DTOs stay plain classes
    with published properties and implement nothing. }
  IJsonConverter = interface
    ['{7C4E2A10-5B3D-4E8F-9A21-6D0C8B7E5F42}']
    procedure JsonToObject(const AJson: string; AObject: TObject);
    function ObjectToJson(AObject: TObject): string;
    procedure JsonToDataset(const AJson: string; ADataSet: TDataSet);
    function DatasetToJson(ADataSet: TDataSet): string;
    procedure DatasetToObject(ADataSet: TDataSet; AObject: TObject);
    procedure ObjectToDataset(AObject: TObject; ADataSet: TDataSet);
    procedure RegisterClass(AClass: TClass);
  end;

  TJsonConverter = class(TInterfacedObject, IJsonConverter)
  private
    { Non-generic cores behind TListConverter<T>. They live in the
      interface section because Free Pascal generic templates cannot
      reference implementation-only symbols. }
    class procedure JsonToListCore(const AJson: string; AList: TObject;
      AElementClass: TClass);
    class function ListToJsonCore(AList: TObject): string;
    class procedure DatasetToListCore(ADataSet: TDataSet; AList: TObject;
      AElementClass: TClass);
    class procedure ListToDatasetCore(AList: TObject; ADataSet: TDataSet);
    class function ResolveListElement(AList: TObject;
      const AWhat: string): TClass;
  public
    { IJsonConverter }
    procedure JsonToObject(const AJson: string; AObject: TObject);
    function ObjectToJson(AObject: TObject): string;
    procedure JsonToDataset(const AJson: string; ADataSet: TDataSet);
    function DatasetToJson(ADataSet: TDataSet): string;
    procedure DatasetToObject(ADataSet: TDataSet; AObject: TObject);
    procedure ObjectToDataset(AObject: TObject; ADataSet: TDataSet);
    procedure RegisterClass(AClass: TClass);

    { Class-level API (same operations, no instance needed). }
    class procedure RegisterDtoClass(AClass: TClass);
    class procedure JsonStringToObject(const AJson: string; AObject: TObject);
    class function ObjectToJsonString(AObject: TObject): string;

    class procedure JsonStringToDataset(const AJson: string; ADataSet: TDataSet);
    class function DatasetToJsonString(ADataSet: TDataSet): string;
    { Current record only; does not move the cursor. }
    class function DatasetRecordToJsonString(ADataSet: TDataSet): string;

    { Current record only; does not move the cursor. }
    class procedure DatasetRecordToObject(ADataSet: TDataSet; AObject: TObject);
    class procedure ObjectToDatasetRecord(AObject: TObject; ADataSet: TDataSet);
  end;

  { Root-list operations. A generic class (instead of generic methods on
    TJsonConverter) because Free Pascal 3.2 cannot implement generic
    methods on a non-generic class; this shape compiles on both. }
  TListConverter<T: class> = class
  public
    class procedure JsonToList(const AJson: string; AList: TObjectList<T>);
    class function ListToJson(AList: TObjectList<T>): string;
    { One object per record; restores the original cursor position. }
    class procedure DatasetToList(ADataSet: TDataSet; AList: TObjectList<T>);
    class procedure DatasetToArray(ADataSet: TDataSet; var AArray: TArray<T>);
    class procedure ListToDataset(AList: TObjectList<T>; ADataSet: TDataSet);
  end;

implementation

{ ------------------------------------------------------------------ }
{ Small helpers                                                       }
{ ------------------------------------------------------------------ }

procedure Fail(const Msg: string);
begin
  raise ENTConverterError.Create(Msg);
end;

procedure FailFmt(const Msg: string; const Args: array of const);
begin
  raise ENTConverterError.CreateFmt(Msg, Args);
end;

procedure CheckObject(AObject: TObject; const What: string);
begin
  if not Assigned(AObject) then
    Fail(What + ': object is nil.');
end;

procedure CheckDataSet(ADataSet: TDataSet; const What: string);
begin
  if not Assigned(ADataSet) then
    Fail(What + ': dataset is nil.');
  if not ADataSet.Active then
    Fail(What + ': dataset is not active.');
end;

function IsBoolType(AType: PTypeInfo): Boolean;
begin
  Result := AType = TypeInfo(Boolean);
end;

function IsDateType(AType: PTypeInfo): Boolean;
begin
  Result := (AType = TypeInfo(TDate)) or (AType = TypeInfo(TDateTime)) or
    (AType = TypeInfo(TTime));
end;

function KindName(AKind: TJsonKind): string;
begin
  case AKind of
    jkNull: Result := 'null';
    jkBool: Result := 'boolean';
    jkNumber: Result := 'number';
    jkString: Result := 'string';
    jkArray: Result := 'array';
    jkObject: Result := 'object';
  end;
end;

{ ISO 8601 dates, parsed/formatted by hand so both compilers agree and
  locale never leaks into the wire format. }
function FormatIsoDateTime(AValue: TDateTime; AType: PTypeInfo): string;
var
  FS: TFormatSettings;
begin
  FS := JsonInvariantSettings;
  if AType = TypeInfo(TDate) then
    Result := FormatDateTime('yyyy-mm-dd', AValue, FS)
  else if AType = TypeInfo(TTime) then
    Result := FormatDateTime('hh:nn:ss.zzz', AValue, FS)
  else
    Result := FormatDateTime('yyyy-mm-dd"T"hh:nn:ss.zzz', AValue, FS);
end;

function ParseIsoDateTime(const AText: string; AType: PTypeInfo): TDateTime;
var
  S: string;
  Y, Mo, D, H, Mi, Se, Ms: Integer;

  function Num(Start, Len: Integer): Integer;
  begin
    if not TryStrToInt(Copy(S, Start, Len), Result) then
      FailFmt('Invalid ISO 8601 date/time: "%s".', [AText]);
  end;

begin
  S := Trim(AText);
  Y := 1899; Mo := 12; D := 30; H := 0; Mi := 0; Se := 0; Ms := 0;
  if (Length(S) >= 10) and (S[5] = '-') and (S[8] = '-') then
  begin
    Y := Num(1, 4); Mo := Num(6, 2); D := Num(9, 2);
    if Length(S) > 10 then
    begin
      { separator at 11 ('T' or space), then hh:nn:ss[.zzz] }
      H := Num(12, 2); Mi := Num(15, 2);
      if Length(S) >= 19 then
        Se := Num(18, 2);
      if (Length(S) > 20) and (S[20] = '.') then
        Ms := Num(21, Length(S) - 20);
      while Ms > 999 do
        Ms := Ms div 10;
    end;
  end
  else if (Length(S) >= 5) and (S[3] = ':') then
  begin
    H := Num(1, 2); Mi := Num(4, 2);
    if Length(S) >= 8 then
      Se := Num(7, 2);
    if (Length(S) > 9) and (S[9] = '.') then
      Ms := Num(10, Length(S) - 9);
    while Ms > 999 do
      Ms := Ms div 10;
  end
  else
    FailFmt('Invalid ISO 8601 date/time: "%s".', [AText]);

  if AType = TypeInfo(TTime) then
    Result := EncodeTime(H, Mi, Se, Ms)
  else if AType = TypeInfo(TDate) then
    Result := EncodeDate(Y, Mo, D)
  else
    Result := EncodeDate(Y, Mo, D) + EncodeTime(H, Mi, Se, Ms);
end;

{ Published-property enumeration, the RTTI common denominator. }
type
  TPropInfoList = array of PPropInfo;

function PublishedProps(AClass: TClass): TPropInfoList;
var
  Count, I: Integer;
  List: PPropList;
begin
  Count := GetPropList(PTypeInfo(AClass.ClassInfo), tkAny, nil);
  SetLength(Result, Count);
  if Count = 0 then
    Exit;
  GetMem(List, Count * SizeOf(Pointer));
  try
    GetPropList(PTypeInfo(AClass.ClassInfo), tkAny, List);
    for I := 0 to Count - 1 do
      Result[I] := List^[I];
  finally
    FreeMem(List);
  end;
end;


{ TPropInfo.PropType is a PTypeInfo in Free Pascal but a PPTypeInfo in
  Delphi; same for the dynamic-array element type. One helper each. }
function PropTypeInfo(AProp: PPropInfo): PTypeInfo;
begin
{$IFDEF FPC}
  Result := AProp^.PropType;
{$ELSE}
  Result := AProp^.PropType^;
{$ENDIF}
end;

function PropName(AProp: PPropInfo): string;
begin
  Result := string(AProp^.Name);
end;

function IsWritable(AProp: PPropInfo): Boolean;
begin
  Result := Assigned(AProp^.SetProc);
end;

function IsReadable(AProp: PPropInfo): Boolean;
begin
  Result := Assigned(AProp^.GetProc);
end;

{ TObjectList<T> detection. The element class name is parsed from the
  generic type name and resolved through the Classes registry, which is
  why RegisterDtoClass exists. }
function ObjectListElementName(AClass: TClass; out AElement: string): Boolean;
var
  N: string;
begin
  N := AClass.ClassName;
  Result := (Copy(N, 1, 12) = 'TObjectList<') and (N[Length(N)] = '>');
  if Result then
    AElement := Copy(N, 13, Length(N) - 13)
  else
    AElement := '';
end;

function ResolveClassByName(const AName: string): TClass;
var
  P: Integer;
  Short: string;
begin
  Result := GetClass(AName);
  if Assigned(Result) then
    Exit;
  { Generic names may carry a unit prefix: TObjectList<Unit.TItem>. }
  P := Length(AName);
  while (P > 0) and (AName[P] <> '.') do
    Dec(P);
  if P > 0 then
  begin
    Short := Copy(AName, P + 1, MaxInt);
    Result := GetClass(Short);
  end;
end;

procedure AutoRegister(AClass: TClass);
begin
  if Assigned(AClass) and not Assigned(GetClass(AClass.ClassName)) then
    RegisterClass(TPersistentClass(AClass));
end;

{ A TObjectList<T> of classes has the same memory layout whatever T is,
  so the converter manipulates it through TObjectList<TObject>. Count,
  Clear (with OwnsObjects) and Add behave identically on both compilers. }
type
  TObjectListOfObject = TObjectList<TObject>;

function ListCount(AList: TObject): Integer;
begin
  Result := TObjectListOfObject(AList).Count;
end;

function ListItem(AList: TObject; Index: Integer): TObject;
begin
  Result := TObjectListOfObject(AList)[Index];
end;

{ Forward declarations for the mutually recursive core. }
procedure JsonValueToObject(AValue: TJsonValue; AObject: TObject); forward;
function ObjectToJsonValue(AObject: TObject): TJsonValue; forward;
procedure SetPropFromJson(AObject: TObject; AProp: PPropInfo;
  AValue: TJsonValue); forward;
function PropToJson(AObject: TObject; AProp: PPropInfo): TJsonValue; forward;

{ ------------------------------------------------------------------ }
{ Scalar conversion: JSON -> property                                 }
{ ------------------------------------------------------------------ }

procedure SetScalarFromJson(AObject: TObject; AProp: PPropInfo;
  AValue: TJsonValue);
var
  AType: PTypeInfo;
  I64: Int64;
  D: Double;
  EnumVal: Integer;
begin
  AType := PropTypeInfo(AProp);
  if AValue.Kind = jkNull then
  begin
    case AType^.Kind of
      tkInteger, tkInt64, tkEnumeration, tkBool:
        SetOrdProp(AObject, AProp, 0);
      tkFloat:
        SetFloatProp(AObject, AProp, 0);
      tkString, tkLString, tkAString, tkWString, tkUString:
        SetStrProp(AObject, AProp, '');
      tkChar, tkWChar:
        SetOrdProp(AObject, AProp, 0);
    else
      FailFmt('Property "%s": null is not supported for this type.',
        [PropName(AProp)]);
    end;
    Exit;
  end;

  if IsBoolType(AType) then
  begin
    if AValue.Kind <> jkBool then
      FailFmt('Property "%s": expected JSON boolean, got %s.',
        [PropName(AProp), KindName(AValue.Kind)]);
    SetOrdProp(AObject, AProp, Ord(AValue.AsBool));
    Exit;
  end;

  case AType^.Kind of
    tkInteger:
      begin
        if (AValue.Kind <> jkNumber) or not AValue.TryAsInt64(I64) then
          FailFmt('Property "%s": expected JSON integer, got %s.',
            [PropName(AProp), KindName(AValue.Kind)]);
        SetOrdProp(AObject, AProp, I64);
      end;
    tkInt64:
      begin
        if (AValue.Kind <> jkNumber) or not AValue.TryAsInt64(I64) then
          FailFmt('Property "%s": expected JSON integer, got %s.',
            [PropName(AProp), KindName(AValue.Kind)]);
        SetInt64Prop(AObject, AProp, I64);
      end;
    tkFloat:
      begin
        if IsDateType(AType) then
        begin
          if AValue.Kind = jkString then
            SetFloatProp(AObject, AProp,
              ParseIsoDateTime(AValue.AsString, AType))
          else if AValue.Kind = jkNumber then
            { Legacy numeric dates (days since 1899-12-30) stay readable. }
            SetFloatProp(AObject, AProp, AValue.AsDouble)
          else
            FailFmt('Property "%s": expected ISO 8601 date string, got %s.',
              [PropName(AProp), KindName(AValue.Kind)]);
        end
        else
        begin
          if AValue.Kind = jkNumber then
            D := AValue.AsDouble
          else if (AValue.Kind = jkString) and
                  JsonTextToFloat(AValue.AsString, D) then
            { numeric string accepted, invariant parsing }
          else
            FailFmt('Property "%s": expected JSON number, got %s.',
              [PropName(AProp), KindName(AValue.Kind)]);
          SetFloatProp(AObject, AProp, D);
        end;
      end;
    tkString, tkLString, tkAString, tkWString, tkUString:
      begin
        if AValue.Kind <> jkString then
          FailFmt('Property "%s": expected JSON string, got %s.',
            [PropName(AProp), KindName(AValue.Kind)]);
        SetStrProp(AObject, AProp, AValue.AsString);
      end;
    tkChar, tkWChar:
      begin
        if (AValue.Kind <> jkString) or (Length(AValue.AsString) <> 1) then
          FailFmt('Property "%s": expected single-character JSON string.',
            [PropName(AProp)]);
        SetOrdProp(AObject, AProp, Ord(AValue.AsString[1]));
      end;
    tkEnumeration:
      begin
        if AValue.Kind = jkString then
        begin
          EnumVal := GetEnumValue(AType, AValue.AsString);
          if EnumVal < 0 then
            FailFmt('Property "%s": "%s" is not a value of %s.',
              [PropName(AProp), AValue.AsString, string(AType^.Name)]);
          SetOrdProp(AObject, AProp, EnumVal);
        end
        else if (AValue.Kind = jkNumber) and AValue.TryAsInt64(I64) then
          SetOrdProp(AObject, AProp, I64)
        else
          FailFmt('Property "%s": expected enum name string, got %s.',
            [PropName(AProp), KindName(AValue.Kind)]);
      end;
    tkBool:
      begin
        if AValue.Kind <> jkBool then
          FailFmt('Property "%s": expected JSON boolean, got %s.',
            [PropName(AProp), KindName(AValue.Kind)]);
        SetOrdProp(AObject, AProp, Ord(AValue.AsBool));
      end;
  else
    FailFmt('Property "%s": unsupported type kind for JSON conversion.',
      [PropName(AProp)]);
  end;
end;

function ScalarToJson(AObject: TObject; AProp: PPropInfo): TJsonValue;
var
  AType: PTypeInfo;
begin
  AType := PropTypeInfo(AProp);
  if IsBoolType(AType) then
    Exit(TJsonValue.CreateBool(GetOrdProp(AObject, AProp) <> 0));
  case AType^.Kind of
    tkInteger:
      Result := TJsonValue.CreateInt(GetOrdProp(AObject, AProp));
    tkInt64:
      Result := TJsonValue.CreateInt(GetInt64Prop(AObject, AProp));
    tkFloat:
      if IsDateType(AType) then
        Result := TJsonValue.CreateString(
          FormatIsoDateTime(GetFloatProp(AObject, AProp), AType))
      else if AType = TypeInfo(Currency) then
        Result := TJsonValue.CreateNumber(
          FloatToStrF(GetFloatProp(AObject, AProp), ffFixed, 15, 4,
            JsonInvariantSettings))
      else
        Result := TJsonValue.CreateFloat(GetFloatProp(AObject, AProp));
    tkString, tkLString, tkAString, tkWString, tkUString:
      Result := TJsonValue.CreateString(GetStrProp(AObject, AProp));
    tkChar, tkWChar:
      Result := TJsonValue.CreateString(
        string(Char(GetOrdProp(AObject, AProp))));
    tkEnumeration:
      Result := TJsonValue.CreateString(
        GetEnumName(AType, GetOrdProp(AObject, AProp)));
    tkBool:
      Result := TJsonValue.CreateBool(GetOrdProp(AObject, AProp) <> 0);
  else
    FailFmt('Property "%s": unsupported type kind for JSON conversion.',
      [PropName(AProp)]);
    Result := nil;
  end;
end;

{ ------------------------------------------------------------------ }
{ Dynamic arrays                                                      }
{ ------------------------------------------------------------------ }

function DynArrayCount(Arr: Pointer): Integer;
begin
  if not Assigned(Arr) then
    Exit(0);
{$IFDEF FPC}
  Result := Integer(PSizeInt(PByte(Arr) - SizeOf(SizeInt))^) + 1; { FPC stores the high bound }
{$ELSE}
  Result := DynArrayCount(Arr);
{$ENDIF}
end;

function DynArrayElementType(AProp: PPropInfo): PTypeInfo;
var
  Data: PTypeData;
begin
  Data := GetTypeData(PropTypeInfo(AProp));
{$IFDEF FPC}
  Result := Data^.ElType2;
{$ELSE}
  if Assigned(Data^.ElType2) then
    Result := Data^.ElType2^
  else
    Result := nil;
{$ENDIF}
  if not Assigned(Result) then
    FailFmt('Property "%s": cannot determine dynamic array element type.',
      [PropName(AProp)]);
end;

function DynArrayElementSize(AProp: PPropInfo): Integer;
begin
  Result := GetTypeData(PropTypeInfo(AProp))^.ElSize;
end;

procedure FreeDynArrayObjects(AObject: TObject; AProp: PPropInfo);
var
  Arr: Pointer;
  I, Count, ElSize: Integer;
  ElemType: PTypeInfo;
  Item: TObject;
begin
  ElemType := DynArrayElementType(AProp);
  if ElemType^.Kind <> tkClass then
    Exit;
  Arr := GetDynArrayProp(AObject, AProp);
  if not Assigned(Arr) then
    Exit;
  Count := DynArrayCount(Arr);
  ElSize := DynArrayElementSize(AProp);
  for I := 0 to Count - 1 do
  begin
    Item := TObject(PPointer(PByte(Arr) + I * ElSize)^);
    Item.Free;
  end;
end;

procedure WriteElement(Ptr: Pointer; ElemType: PTypeInfo; ElSize: Integer;
  AValue: TJsonValue; const APropName: string);
var
  I64: Int64;
  D: Double;
  EnumVal: Integer;
  Child: TObject;
  ChildClass: TClass;
begin
  if AValue.Kind = jkNull then
  begin
    case ElemType^.Kind of
      tkString, tkLString, tkAString, tkWString, tkUString:
        PString(Ptr)^ := '';
      tkClass:
        PPointer(Ptr)^ := nil;
    else
      FillChar(Ptr^, ElSize, 0);
    end;
    Exit;
  end;

  if IsBoolType(ElemType) then
  begin
    if AValue.Kind <> jkBool then
      FailFmt('Property "%s": expected boolean array element, got %s.',
        [APropName, KindName(AValue.Kind)]);
    PByte(Ptr)^ := Ord(AValue.AsBool);
    Exit;
  end;

  case ElemType^.Kind of
    tkInteger:
      begin
        if (AValue.Kind <> jkNumber) or not AValue.TryAsInt64(I64) then
          FailFmt('Property "%s": expected integer array element.',
            [APropName]);
        case ElSize of
          1: PByte(Ptr)^ := Byte(I64);
          2: PWord(Ptr)^ := Word(I64);
          4: PInteger(Ptr)^ := Integer(I64);
        else
          FailFmt('Property "%s": unsupported integer element size.',
            [APropName]);
        end;
      end;
    tkInt64:
      begin
        if (AValue.Kind <> jkNumber) or not AValue.TryAsInt64(I64) then
          FailFmt('Property "%s": expected integer array element.',
            [APropName]);
        PInt64(Ptr)^ := I64;
      end;
    tkFloat:
      begin
        if IsDateType(ElemType) then
        begin
          if AValue.Kind = jkString then
            D := ParseIsoDateTime(AValue.AsString, ElemType)
          else if AValue.Kind = jkNumber then
            D := AValue.AsDouble
          else
            FailFmt('Property "%s": expected ISO date array element.',
              [APropName]);
        end
        else if AValue.Kind = jkNumber then
          D := AValue.AsDouble
        else
          FailFmt('Property "%s": expected numeric array element.',
            [APropName]);
        if ElemType = TypeInfo(Single) then
          PSingle(Ptr)^ := D
        else if ElemType = TypeInfo(Currency) then
          PCurrency(Ptr)^ := D
        else
          PDouble(Ptr)^ := D;
      end;
    tkString, tkLString, tkAString, tkWString, tkUString:
      begin
        if AValue.Kind <> jkString then
          FailFmt('Property "%s": expected string array element, got %s.',
            [APropName, KindName(AValue.Kind)]);
        PString(Ptr)^ := AValue.AsString;
      end;
    tkEnumeration:
      begin
        if AValue.Kind <> jkString then
          FailFmt('Property "%s": expected enum name array element.',
            [APropName]);
        EnumVal := GetEnumValue(ElemType, AValue.AsString);
        if EnumVal < 0 then
          FailFmt('Property "%s": "%s" is not a value of %s.',
            [APropName, AValue.AsString, string(ElemType^.Name)]);
        case ElSize of
          1: PByte(Ptr)^ := Byte(EnumVal);
          2: PWord(Ptr)^ := Word(EnumVal);
          4: PInteger(Ptr)^ := EnumVal;
        end;
      end;
    tkBool:
      begin
        if AValue.Kind <> jkBool then
          FailFmt('Property "%s": expected boolean array element.',
            [APropName]);
        PByte(Ptr)^ := Ord(AValue.AsBool);
      end;
    tkClass:
      begin
        if AValue.Kind <> jkObject then
          FailFmt('Property "%s": expected object array element, got %s.',
            [APropName, KindName(AValue.Kind)]);
        ChildClass := GetTypeData(ElemType)^.ClassType;
        AutoRegister(ChildClass);
        Child := ChildClass.Create;
        try
          JsonValueToObject(AValue, Child);
        except
          Child.Free;
          raise;
        end;
        PPointer(Ptr)^ := Child;
      end;
  else
    FailFmt('Property "%s": unsupported array element type.', [APropName]);
  end;
end;

function ReadElement(Ptr: Pointer; ElemType: PTypeInfo;
  ElSize: Integer; const APropName: string): TJsonValue;
var
  Child: TObject;
begin
  if IsBoolType(ElemType) then
    Exit(TJsonValue.CreateBool(PByte(Ptr)^ <> 0));
  case ElemType^.Kind of
    tkInteger:
      case ElSize of
        1: Result := TJsonValue.CreateInt(PByte(Ptr)^);
        2: Result := TJsonValue.CreateInt(PWord(Ptr)^);
        4: Result := TJsonValue.CreateInt(PInteger(Ptr)^);
      else
        FailFmt('Property "%s": unsupported integer element size.',
          [APropName]);
        Result := nil;
      end;
    tkInt64:
      Result := TJsonValue.CreateInt(PInt64(Ptr)^);
    tkFloat:
      if IsDateType(ElemType) then
        Result := TJsonValue.CreateString(
          FormatIsoDateTime(PDouble(Ptr)^, ElemType))
      else if ElemType = TypeInfo(Single) then
        Result := TJsonValue.CreateFloat(PSingle(Ptr)^)
      else if ElemType = TypeInfo(Currency) then
        Result := TJsonValue.CreateNumber(
          FloatToStrF(PCurrency(Ptr)^, ffFixed, 15, 4,
            JsonInvariantSettings))
      else
        Result := TJsonValue.CreateFloat(PDouble(Ptr)^);
    tkString, tkLString, tkAString, tkWString, tkUString:
      Result := TJsonValue.CreateString(PString(Ptr)^);
    tkEnumeration:
      case ElSize of
        1: Result := TJsonValue.CreateString(
             GetEnumName(ElemType, PByte(Ptr)^));
        2: Result := TJsonValue.CreateString(
             GetEnumName(ElemType, PWord(Ptr)^));
        4: Result := TJsonValue.CreateString(
             GetEnumName(ElemType, PInteger(Ptr)^));
      else
        FailFmt('Property "%s": unsupported enum element size.', [APropName]);
        Result := nil;
      end;
    tkBool:
      Result := TJsonValue.CreateBool(PByte(Ptr)^ <> 0);
    tkClass:
      begin
        Child := TObject(PPointer(Ptr)^);
        if Assigned(Child) then
          Result := ObjectToJsonValue(Child)
        else
          Result := TJsonValue.CreateNull;
      end;
  else
    FailFmt('Property "%s": unsupported array element type.', [APropName]);
    Result := nil;
  end;
end;

procedure SetDynArrayFromJson(AObject: TObject; AProp: PPropInfo;
  AValue: TJsonValue);
var
  ElemType: PTypeInfo;
  ElSize, I: Integer;
  Arr: Pointer;
  Len: NativeInt;
begin
  FreeDynArrayObjects(AObject, AProp);
  if AValue.Kind = jkNull then
  begin
    SetDynArrayProp(AObject, AProp, nil);
    Exit;
  end;
  if AValue.Kind <> jkArray then
    FailFmt('Property "%s": expected JSON array, got %s.',
      [PropName(AProp), KindName(AValue.Kind)]);
  ElemType := DynArrayElementType(AProp);
  ElSize := DynArrayElementSize(AProp);
  Arr := nil;
  Len := AValue.Count;
  DynArraySetLength(Arr, PropTypeInfo(AProp), 1, @Len);
  try
    for I := 0 to AValue.Count - 1 do
      WriteElement(PByte(Arr) + I * ElSize, ElemType, ElSize,
        AValue.Items[I], PropName(AProp));
  except
    { Free class elements already created, then the array itself. }
    if ElemType^.Kind = tkClass then
      for I := 0 to AValue.Count - 1 do
        TObject(PPointer(PByte(Arr) + I * ElSize)^).Free;
    DynArrayClear(Arr, PropTypeInfo(AProp));
    raise;
  end;
  SetDynArrayProp(AObject, AProp, Arr);
  { Release the local reference; the property holds its own. }
  DynArrayClear(Arr, PropTypeInfo(AProp));
end;

function DynArrayToJson(AObject: TObject; AProp: PPropInfo): TJsonValue;
var
  ElemType: PTypeInfo;
  ElSize, I, Count: Integer;
  Arr: Pointer;
begin
  Result := TJsonValue.CreateArray;
  try
    Arr := GetDynArrayProp(AObject, AProp);
    if not Assigned(Arr) then
      Exit;
    ElemType := DynArrayElementType(AProp);
    ElSize := DynArrayElementSize(AProp);
    Count := DynArrayCount(Arr);
    for I := 0 to Count - 1 do
      Result.Add(ReadElement(PByte(Arr) + I * ElSize, ElemType, ElSize,
        PropName(AProp)));
  except
    Result.Free;
    raise;
  end;
end;

{ ------------------------------------------------------------------ }
{ Objects and TObjectList<T> properties                               }
{ ------------------------------------------------------------------ }

procedure SetObjectListFromJson(AObject: TObject; AProp: PPropInfo;
  AValue: TJsonValue; AListClass: TClass; const AElementName: string);
var
  List: TObject;
  ElementClass: TClass;
  I: Integer;
  Child: TObject;
begin
  List := GetObjectProp(AObject, AProp);
  if AValue.Kind = jkNull then
  begin
    List.Free;
    SetObjectProp(AObject, AProp, nil);
    Exit;
  end;
  if AValue.Kind <> jkArray then
    FailFmt('Property "%s": expected JSON array, got %s.',
      [PropName(AProp), KindName(AValue.Kind)]);
  ElementClass := ResolveClassByName(AElementName);
  if not Assigned(ElementClass) then
    FailFmt('Property "%s": element class "%s" is not registered. ' +
      'Call TJsonConverter.RegisterClass(%s) once before converting.',
      [PropName(AProp), AElementName, AElementName]);
  if not Assigned(List) then
  begin
    List := AListClass.Create;
    { Created through the metaclass, so the TObjectList constructor did
      not run and OwnsObjects is still False; set it explicitly or the
      items would leak when the DTO is freed. }
    TObjectListOfObject(List).OwnsObjects := True;
    SetObjectProp(AObject, AProp, List);
  end
  else
    TObjectListOfObject(List).Clear;
  for I := 0 to AValue.Count - 1 do
  begin
    if AValue.Items[I].Kind = jkNull then
    begin
      TObjectListOfObject(List).Add(nil);
      Continue;
    end;
    if AValue.Items[I].Kind <> jkObject then
      FailFmt('Property "%s": expected object array element, got %s.',
        [PropName(AProp), KindName(AValue.Items[I].Kind)]);
    Child := ElementClass.Create;
    try
      JsonValueToObject(AValue.Items[I], Child);
    except
      Child.Free;
      raise;
    end;
    TObjectListOfObject(List).Add(Child);
  end;
end;

procedure SetPropFromJson(AObject: TObject; AProp: PPropInfo;
  AValue: TJsonValue);
var
  AType: PTypeInfo;
  PropClass: TClass;
  ElementName: string;
  Child, Old: TObject;
begin
  if not IsWritable(AProp) then
    FailFmt('Property "%s" of %s is read-only.',
      [PropName(AProp), AObject.ClassName]);
  AType := PropTypeInfo(AProp);
  case AType^.Kind of
    tkClass:
      begin
        PropClass := GetTypeData(AType)^.ClassType;
        if ObjectListElementName(PropClass, ElementName) then
          SetObjectListFromJson(AObject, AProp, AValue, PropClass,
            ElementName)
        else if AValue.Kind = jkNull then
        begin
          Old := GetObjectProp(AObject, AProp);
          Old.Free;
          SetObjectProp(AObject, AProp, nil);
        end
        else if AValue.Kind = jkObject then
        begin
          AutoRegister(PropClass);
          Child := PropClass.Create;
          try
            JsonValueToObject(AValue, Child);
          except
            Child.Free;
            raise;
          end;
          Old := GetObjectProp(AObject, AProp);
          Old.Free;
          SetObjectProp(AObject, AProp, Child);
        end
        else
          FailFmt('Property "%s": expected JSON object, got %s.',
            [PropName(AProp), KindName(AValue.Kind)]);
      end;
    tkDynArray:
      SetDynArrayFromJson(AObject, AProp, AValue);
  else
    SetScalarFromJson(AObject, AProp, AValue);
  end;
end;

function PropToJson(AObject: TObject; AProp: PPropInfo): TJsonValue;
var
  AType: PTypeInfo;
  PropClass: TClass;
  ElementName: string;
  Child: TObject;
  I: Integer;
begin
  if not IsReadable(AProp) then
    FailFmt('Property "%s" of %s is write-only.',
      [PropName(AProp), AObject.ClassName]);
  AType := PropTypeInfo(AProp);
  case AType^.Kind of
    tkClass:
      begin
        PropClass := GetTypeData(AType)^.ClassType;
        Child := GetObjectProp(AObject, AProp);
        if ObjectListElementName(PropClass, ElementName) then
        begin
          Result := TJsonValue.CreateArray;
          try
            if Assigned(Child) then
              for I := 0 to ListCount(Child) - 1 do
                if Assigned(ListItem(Child, I)) then
                  Result.Add(ObjectToJsonValue(ListItem(Child, I)))
                else
                  Result.Add(TJsonValue.CreateNull);
          except
            Result.Free;
            raise;
          end;
        end
        else if Assigned(Child) then
          Result := ObjectToJsonValue(Child)
        else
          Result := TJsonValue.CreateNull;
      end;
    tkDynArray:
      Result := DynArrayToJson(AObject, AProp);
  else
    Result := ScalarToJson(AObject, AProp);
  end;
end;

procedure JsonValueToObject(AValue: TJsonValue; AObject: TObject);
var
  Props: TPropInfoList;
  I: Integer;
  Member: TJsonValue;
begin
  if AValue.Kind <> jkObject then
    FailFmt('Expected a JSON object to fill %s, got %s.',
      [AObject.ClassName, KindName(AValue.Kind)]);
  AutoRegister(AObject.ClassType);
  Props := PublishedProps(AObject.ClassType);
  if Length(Props) = 0 then
    FailFmt('%s has no published properties. DTOs must descend from ' +
      'TPersistent (or use $M+ directive) and publish the mapped members.',
      [AObject.ClassName]);
  for I := 0 to High(Props) do
  begin
    Member := AValue.Find(PropName(Props[I]));
    if Assigned(Member) then
      SetPropFromJson(AObject, Props[I], Member);
  end;
end;

function ObjectToJsonValue(AObject: TObject): TJsonValue;
var
  Props: TPropInfoList;
  I: Integer;
begin
  AutoRegister(AObject.ClassType);
  Props := PublishedProps(AObject.ClassType);
  if Length(Props) = 0 then
    FailFmt('%s has no published properties. DTOs must descend from ' +
      'TPersistent (or use $M+ directive) and publish the mapped members.',
      [AObject.ClassName]);
  Result := TJsonValue.CreateObject;
  try
    for I := 0 to High(Props) do
      Result.SetMember(PropName(Props[I]), PropToJson(AObject, Props[I]));
  except
    Result.Free;
    raise;
  end;
end;

{ ------------------------------------------------------------------ }
{ Dataset conversion                                                  }
{ ------------------------------------------------------------------ }

function FieldToJson(AField: TField): TJsonValue;
begin
  if AField.IsNull then
    Exit(TJsonValue.CreateNull);
  case AField.DataType of
    ftString, ftWideString, ftMemo, ftWideMemo, ftFixedChar,
    ftFixedWideChar, ftGuid:
      Result := TJsonValue.CreateString(AField.AsString);
    ftSmallint, ftInteger, ftWord, ftAutoInc{$IFNDEF FPC}, ftShortint, ftByte{$ENDIF}:
      Result := TJsonValue.CreateInt(AField.AsInteger);
    ftLargeint:
      Result := TJsonValue.CreateInt(AField.AsLargeInt);
    ftFloat, ftCurrency, ftBCD, ftFMTBcd:
      Result := TJsonValue.CreateFloat(AField.AsFloat);
{$IFNDEF FPC}
    ftSingle:
      Result := TJsonValue.CreateFloat(AField.AsFloat);
{$ENDIF}
    ftBoolean:
      Result := TJsonValue.CreateBool(AField.AsBoolean);
    ftDate:
      Result := TJsonValue.CreateString(
        FormatIsoDateTime(AField.AsDateTime, TypeInfo(TDate)));
    ftTime:
      Result := TJsonValue.CreateString(
        FormatIsoDateTime(AField.AsDateTime, TypeInfo(TTime)));
    ftDateTime, ftTimeStamp:
      Result := TJsonValue.CreateString(
        FormatIsoDateTime(AField.AsDateTime, TypeInfo(TDateTime)));
  else
    FailFmt('Field "%s": unsupported field type for JSON conversion.',
      [AField.FieldName]);
    Result := nil;
  end;
end;

procedure JsonToField(AValue: TJsonValue; AField: TField);
var
  I64: Int64;
  D: Double;
begin
  if (not Assigned(AValue)) or (AValue.Kind = jkNull) then
  begin
    AField.Clear;
    Exit;
  end;
  case AField.DataType of
    ftString, ftWideString, ftMemo, ftWideMemo, ftFixedChar,
    ftFixedWideChar, ftGuid:
      begin
        if AValue.Kind = jkString then
          AField.AsString := AValue.AsString
        else if AValue.Kind = jkNumber then
          AField.AsString := AValue.NumberText
        else if AValue.Kind = jkBool then
          AField.AsString := BoolToStr(AValue.AsBool, True)
        else
          FailFmt('Field "%s": expected JSON string, got %s.',
            [AField.FieldName, KindName(AValue.Kind)]);
      end;
    ftSmallint, ftInteger, ftWord, ftAutoInc{$IFNDEF FPC}, ftShortint, ftByte{$ENDIF}:
      begin
        if (AValue.Kind = jkNumber) and AValue.TryAsInt64(I64) then
          AField.AsInteger := Integer(I64)
        else if (AValue.Kind = jkString) and
                TryStrToInt64(Trim(AValue.AsString), I64) then
          AField.AsInteger := Integer(I64)
        else
          FailFmt('Field "%s": expected JSON integer, got %s.',
            [AField.FieldName, KindName(AValue.Kind)]);
      end;
    ftLargeint:
      begin
        if (AValue.Kind = jkNumber) and AValue.TryAsInt64(I64) then
          AField.AsLargeInt := I64
        else if (AValue.Kind = jkString) and
                TryStrToInt64(Trim(AValue.AsString), I64) then
          AField.AsLargeInt := I64
        else
          FailFmt('Field "%s": expected JSON integer, got %s.',
            [AField.FieldName, KindName(AValue.Kind)]);
      end;
    ftFloat, ftCurrency, ftBCD, ftFMTBcd
{$IFNDEF FPC}
    , ftSingle
{$ENDIF}
      :
      begin
        if AValue.Kind = jkNumber then
          D := AValue.AsDouble
        else if (AValue.Kind = jkString) and
                JsonTextToFloat(AValue.AsString, D) then
          { invariant: "1.5" never becomes 15 under a comma locale }
        else
          FailFmt('Field "%s": expected JSON number, got %s.',
            [AField.FieldName, KindName(AValue.Kind)]);
        AField.AsFloat := D;
      end;
    ftBoolean:
      begin
        if AValue.Kind <> jkBool then
          FailFmt('Field "%s": expected JSON boolean, got %s.',
            [AField.FieldName, KindName(AValue.Kind)]);
        AField.AsBoolean := AValue.AsBool;
      end;
    ftDate:
      begin
        if AValue.Kind <> jkString then
          FailFmt('Field "%s": expected ISO date string.', [AField.FieldName]);
        AField.AsDateTime := ParseIsoDateTime(AValue.AsString, TypeInfo(TDate));
      end;
    ftTime:
      begin
        if AValue.Kind <> jkString then
          FailFmt('Field "%s": expected ISO time string.', [AField.FieldName]);
        AField.AsDateTime := ParseIsoDateTime(AValue.AsString, TypeInfo(TTime));
      end;
    ftDateTime, ftTimeStamp:
      begin
        if AValue.Kind <> jkString then
          FailFmt('Field "%s": expected ISO datetime string.',
            [AField.FieldName]);
        AField.AsDateTime :=
          ParseIsoDateTime(AValue.AsString, TypeInfo(TDateTime));
      end;
  else
    FailFmt('Field "%s": unsupported field type for JSON conversion.',
      [AField.FieldName]);
  end;
end;

function RecordToJsonValue(ADataSet: TDataSet): TJsonValue;
var
  I: Integer;
begin
  Result := TJsonValue.CreateObject;
  try
    for I := 0 to ADataSet.FieldCount - 1 do
      Result.SetMember(ADataSet.Fields[I].FieldName,
        FieldToJson(ADataSet.Fields[I]));
  except
    Result.Free;
    raise;
  end;
end;

procedure AppendJsonObjectToDataset(AValue: TJsonValue; ADataSet: TDataSet);
var
  I: Integer;
begin
  if AValue.Kind <> jkObject then
    FailFmt('Expected a JSON object per dataset record, got %s.',
      [KindName(AValue.Kind)]);
  ADataSet.Append;
  try
    for I := 0 to ADataSet.FieldCount - 1 do
      JsonToField(AValue.Find(ADataSet.Fields[I].FieldName),
        ADataSet.Fields[I]);
    ADataSet.Post;
  except
    ADataSet.Cancel;
    raise;
  end;
end;

{ Cursor save/restore. TBookmark is a byte array in Delphi and a pointer
  in Free Pascal; both support GetBookmark/BookmarkValid/GotoBookmark. }
type
  TCursorState = record
    Bookmark: TBookmark;
    WasEmpty: Boolean;
  end;

function SaveCursor(ADataSet: TDataSet): TCursorState;
begin
  Result.WasEmpty := ADataSet.IsEmpty;
  if Result.WasEmpty then
    Result.Bookmark := nil
  else
    Result.Bookmark := ADataSet.GetBookmark;
end;

procedure RestoreCursor(ADataSet: TDataSet; const AState: TCursorState);
begin
  if AState.WasEmpty then
    Exit;
  if ADataSet.BookmarkValid(AState.Bookmark) then
    ADataSet.GotoBookmark(AState.Bookmark);
{$IFDEF FPC}
  ADataSet.FreeBookmark(AState.Bookmark);
{$ENDIF}
end;

procedure DatasetRecordToObjectCore(ADataSet: TDataSet; AObject: TObject);
var
  Props: TPropInfoList;
  I: Integer;
  AField: TField;
  AValue: TJsonValue;
begin
  AutoRegister(AObject.ClassType);
  Props := PublishedProps(AObject.ClassType);
  for I := 0 to High(Props) do
  begin
    AField := ADataSet.FindField(PropName(Props[I]));
    if not Assigned(AField) then
      Continue;
    { Route through the JSON value layer so type rules, ISO dates,
      invariant floats and null semantics are identical everywhere. }
    AValue := FieldToJson(AField);
    try
      SetPropFromJson(AObject, Props[I], AValue);
    finally
      AValue.Free;
    end;
  end;
end;

procedure ObjectToDatasetRecordCore(AObject: TObject; ADataSet: TDataSet);
var
  I: Integer;
  AProp: PPropInfo;
  AValue: TJsonValue;
begin
  AutoRegister(AObject.ClassType);
  ADataSet.Append;
  try
    for I := 0 to ADataSet.FieldCount - 1 do
    begin
      AProp := GetPropInfo(AObject, ADataSet.Fields[I].FieldName);
      if not Assigned(AProp) then
      begin
        ADataSet.Fields[I].Clear;
        Continue;
      end;
      AValue := PropToJson(AObject, AProp);
      try
        JsonToField(AValue, ADataSet.Fields[I]);
      finally
        AValue.Free;
      end;
    end;
    ADataSet.Post;
  except
    ADataSet.Cancel;
    raise;
  end;
end;

{ ------------------------------------------------------------------ }
{ TJsonConverter                                                      }
{ ------------------------------------------------------------------ }

class procedure TJsonConverter.RegisterDtoClass(AClass: TClass);
begin
  if not Assigned(AClass) then
    Fail('RegisterClass: class is nil.');
  AutoRegister(AClass);
end;

procedure TJsonConverter.RegisterClass(AClass: TClass);
begin
  RegisterDtoClass(AClass);
end;

class procedure TJsonConverter.JsonStringToObject(const AJson: string;
  AObject: TObject);
var
  Value: TJsonValue;
begin
  CheckObject(AObject, 'JsonToObject');
  Value := TJsonValue.Parse(AJson);
  try
    JsonValueToObject(Value, AObject);
  finally
    Value.Free;
  end;
end;

procedure TJsonConverter.JsonToObject(const AJson: string; AObject: TObject);
begin
  JsonStringToObject(AJson, AObject);
end;

class function TJsonConverter.ObjectToJsonString(AObject: TObject): string;
var
  Value: TJsonValue;
begin
  CheckObject(AObject, 'ObjectToJson');
  Value := ObjectToJsonValue(AObject);
  try
    Result := Value.ToJson;
  finally
    Value.Free;
  end;
end;

function TJsonConverter.ObjectToJson(AObject: TObject): string;
begin
  Result := ObjectToJsonString(AObject);
end;


{ Non-generic list cores (see the private declarations for why). }

class function TJsonConverter.ResolveListElement(AList: TObject;
  const AWhat: string): TClass;
var
  ElementName: string;
begin
  if not ObjectListElementName(AList.ClassType, ElementName) then
    Fail(AWhat + ': cannot determine element class.');
  Result := ResolveClassByName(ElementName);
  if not Assigned(Result) then
    FailFmt('%s: element class "%s" is not registered. ' +
      'Call TJsonConverter.RegisterClass(%s) once before converting.',
      [AWhat, ElementName, ElementName]);
end;

class procedure TJsonConverter.JsonToListCore(const AJson: string;
  AList: TObject; AElementClass: TClass);
var
  Value: TJsonValue;
  I: Integer;
  Item: TObject;
begin
  Value := TJsonValue.Parse(AJson);
  try
    if Value.Kind <> jkArray then
      FailFmt('Expected a JSON array at the root, got %s.',
        [KindName(Value.Kind)]);
    TObjectListOfObject(AList).Clear;
    for I := 0 to Value.Count - 1 do
    begin
      if Value.Items[I].Kind = jkNull then
      begin
        TObjectListOfObject(AList).Add(nil);
        Continue;
      end;
      Item := AElementClass.Create;
      try
        JsonValueToObject(Value.Items[I], Item);
      except
        Item.Free;
        raise;
      end;
      TObjectListOfObject(AList).Add(Item);
    end;
  finally
    Value.Free;
  end;
end;

class function TJsonConverter.ListToJsonCore(AList: TObject): string;
var
  Value: TJsonValue;
  I: Integer;
begin
  Value := TJsonValue.CreateArray;
  try
    for I := 0 to ListCount(AList) - 1 do
      if Assigned(ListItem(AList, I)) then
        Value.Add(ObjectToJsonValue(ListItem(AList, I)))
      else
        Value.Add(TJsonValue.CreateNull);
    Result := Value.ToJson;
  finally
    Value.Free;
  end;
end;

class procedure TJsonConverter.DatasetToListCore(ADataSet: TDataSet;
  AList: TObject; AElementClass: TClass);
var
  State: TCursorState;
  Item: TObject;
begin
  TObjectListOfObject(AList).Clear;
  State := SaveCursor(ADataSet);
  try
    ADataSet.First;
    while not ADataSet.Eof do
    begin
      Item := AElementClass.Create;
      try
        DatasetRecordToObjectCore(ADataSet, Item);
      except
        Item.Free;
        raise;
      end;
      TObjectListOfObject(AList).Add(Item);
      ADataSet.Next;
    end;
  finally
    RestoreCursor(ADataSet, State);
  end;
end;

class procedure TJsonConverter.ListToDatasetCore(AList: TObject;
  ADataSet: TDataSet);
var
  I: Integer;
begin
  for I := 0 to ListCount(AList) - 1 do
    ObjectToDatasetRecordCore(ListItem(AList, I), ADataSet);
end;

class procedure TListConverter<T>.JsonToList(const AJson: string;
  AList: TObjectList<T>);
begin
  if not Assigned(AList) then
    raise ENTConverterError.Create('JsonToList: list is nil.');
  TJsonConverter.JsonToListCore(AJson, AList,
    TJsonConverter.ResolveListElement(AList, 'JsonToList'));
end;

class function TListConverter<T>.ListToJson(AList: TObjectList<T>): string;
begin
  if not Assigned(AList) then
    raise ENTConverterError.Create('ListToJson: list is nil.');
  Result := TJsonConverter.ListToJsonCore(AList);
end;

class procedure TJsonConverter.JsonStringToDataset(const AJson: string;
  ADataSet: TDataSet);
var
  Value: TJsonValue;
  I: Integer;
begin
  CheckDataSet(ADataSet, 'JsonToDataset');
  Value := TJsonValue.Parse(AJson);
  try
    if Value.Kind = jkObject then
      AppendJsonObjectToDataset(Value, ADataSet)
    else if Value.Kind = jkArray then
      for I := 0 to Value.Count - 1 do
        AppendJsonObjectToDataset(Value.Items[I], ADataSet)
    else
      FailFmt('Expected a JSON object or array for a dataset, got %s.',
        [KindName(Value.Kind)]);
  finally
    Value.Free;
  end;
end;

procedure TJsonConverter.JsonToDataset(const AJson: string;
  ADataSet: TDataSet);
begin
  JsonStringToDataset(AJson, ADataSet);
end;

class function TJsonConverter.DatasetRecordToJsonString(
  ADataSet: TDataSet): string;
var
  Value: TJsonValue;
begin
  CheckDataSet(ADataSet, 'DatasetRecordToJson');
  if ADataSet.IsEmpty then
    Fail('DatasetRecordToJson: dataset is empty.');
  Value := RecordToJsonValue(ADataSet);
  try
    Result := Value.ToJson;
  finally
    Value.Free;
  end;
end;

class function TJsonConverter.DatasetToJsonString(ADataSet: TDataSet): string;
var
  Value: TJsonValue;
  State: TCursorState;
begin
  CheckDataSet(ADataSet, 'DatasetToJson');
  Value := TJsonValue.CreateArray;
  State := SaveCursor(ADataSet);
  try
    ADataSet.First;
    while not ADataSet.Eof do
    begin
      Value.Add(RecordToJsonValue(ADataSet));
      ADataSet.Next;
    end;
    Result := Value.ToJson;
  finally
    RestoreCursor(ADataSet, State);
    Value.Free;
  end;
end;

function TJsonConverter.DatasetToJson(ADataSet: TDataSet): string;
begin
  Result := DatasetToJsonString(ADataSet);
end;

class procedure TJsonConverter.DatasetRecordToObject(ADataSet: TDataSet;
  AObject: TObject);
begin
  CheckDataSet(ADataSet, 'DatasetToObject');
  CheckObject(AObject, 'DatasetToObject');
  if ADataSet.IsEmpty then
    Fail('DatasetToObject: dataset is empty.');
  DatasetRecordToObjectCore(ADataSet, AObject);
end;

procedure TJsonConverter.DatasetToObject(ADataSet: TDataSet; AObject: TObject);
begin
  DatasetRecordToObject(ADataSet, AObject);
end;

class procedure TListConverter<T>.DatasetToList(ADataSet: TDataSet;
  AList: TObjectList<T>);
begin
  if not Assigned(AList) then
    raise ENTConverterError.Create('DatasetToList: list is nil.');
  if not Assigned(ADataSet) then
    raise ENTConverterError.Create('DatasetToList: dataset is nil.');
  if not ADataSet.Active then
    raise ENTConverterError.Create('DatasetToList: dataset is not active.');
  TJsonConverter.DatasetToListCore(ADataSet, AList,
    TJsonConverter.ResolveListElement(AList, 'DatasetToList'));
end;

class procedure TListConverter<T>.DatasetToArray(ADataSet: TDataSet;
  var AArray: TArray<T>);
var
  List: TObjectList<T>;
  I: Integer;
begin
  List := TObjectList<T>.Create(False);
  try
    DatasetToList(ADataSet, List);
    SetLength(AArray, List.Count);
    for I := 0 to List.Count - 1 do
      AArray[I] := List[I];
  finally
    List.Free;
  end;
end;

class procedure TJsonConverter.ObjectToDatasetRecord(AObject: TObject;
  ADataSet: TDataSet);
begin
  CheckObject(AObject, 'ObjectToDataset');
  CheckDataSet(ADataSet, 'ObjectToDataset');
  ObjectToDatasetRecordCore(AObject, ADataSet);
end;

procedure TJsonConverter.ObjectToDataset(AObject: TObject;
  ADataSet: TDataSet);
begin
  ObjectToDatasetRecord(AObject, ADataSet);
end;

class procedure TListConverter<T>.ListToDataset(AList: TObjectList<T>;
  ADataSet: TDataSet);
begin
  if not Assigned(AList) then
    raise ENTConverterError.Create('ListToDataset: list is nil.');
  if not Assigned(ADataSet) then
    raise ENTConverterError.Create('ListToDataset: dataset is nil.');
  if not ADataSet.Active then
    raise ENTConverterError.Create('ListToDataset: dataset is not active.');
  TJsonConverter.ListToDatasetCore(AList, ADataSet);
end;

end.
