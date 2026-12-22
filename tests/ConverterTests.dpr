{ ConverterTests - one console test suite for Delphi and Free Pascal.

  Delphi:    open this file, build and run. Memory leaks are reported on
             shutdown (ReportMemoryLeaksOnShutdown).
  Free Pascal: fpc -Mdelphi -Fu../src -gh ConverterTests.dpr
             (-gh enables heaptrc leak reporting.)

  Exit code 0 means every case passed. }
program ConverterTests;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}
{$APPTYPE CONSOLE}

uses
  SysUtils, Classes, Generics.Collections,
{$IFDEF FPC}
  DB, MemDS,
{$ELSE}
  Data.DB, FireDAC.Comp.Client,
{$ENDIF}
  NTJson, NTConverter;

type
  TStatus = (stNew, stPaid, stShipped);

  TAddress = class(TPersistent)
  private
    FCity: string;
    FZip: string;
  published
    property City: string read FCity write FCity;
    property Zip: string read FZip write FZip;
  end;

  TProduct = class(TPersistent)
  private
    FId: Int64;
    FName: string;
    FPrice: Double;
  published
    property Id: Int64 read FId write FId;
    property Name: string read FName write FName;
    property Price: Double read FPrice write FPrice;
  end;

  TStore = class(TPersistent)
  private
    FName: string;
    FActive: Boolean;
    FStatus: TStatus;
    FBalance: Currency;
    FCreated: TDateTime;
    FBirth: TDate;
    FAlarm: TTime;
    FAddress: TAddress;
    FProducts: TObjectList<TProduct>;
    FTags: TArray<string>;
    FScores: TArray<Integer>;
    FBig: Int64;
  public
    destructor Destroy; override;
  published
    property Name: string read FName write FName;
    property Active: Boolean read FActive write FActive;
    property Status: TStatus read FStatus write FStatus;
    property Balance: Currency read FBalance write FBalance;
    property Created: TDateTime read FCreated write FCreated;
    property Birth: TDate read FBirth write FBirth;
    property Alarm: TTime read FAlarm write FAlarm;
    property Address: TAddress read FAddress write FAddress;
    property Products: TObjectList<TProduct> read FProducts write FProducts;
    property Tags: TArray<string> read FTags write FTags;
    property Scores: TArray<Integer> read FScores write FScores;
    property Big: Int64 read FBig write FBig;
  end;

  TPerson = class(TPersistent)
  private
    FId: Integer;
    FName: string;
    FPrice: Double;
    FBig: Int64;
    FActive: Boolean;
    FCreated: TDateTime;
  published
    property Id: Integer read FId write FId;
    property Name: string read FName write FName;
    property Price: Double read FPrice write FPrice;
    property Big: Int64 read FBig write FBig;
    property Active: Boolean read FActive write FActive;
    property Created: TDateTime read FCreated write FCreated;
  end;

destructor TStore.Destroy;
begin
  FAddress.Free;
  FProducts.Free;
  inherited Destroy;
end;

var
  Passed, Failed: Integer;

procedure Check(ACondition: Boolean; const AName: string);
begin
  if ACondition then
  begin
    Inc(Passed);
    WriteLn('PASS ', AName);
  end
  else
  begin
    Inc(Failed);
    WriteLn('FAIL ', AName);
  end;
end;

procedure CheckRaises(const AName: string; AProc: TProcedure);
begin
  try
    AProc;
    Check(False, AName + ' (no exception raised)');
  except
    on E: ENTConverterError do
      Check(True, AName);
    on E: Exception do
      Check(False, AName + ' (wrong exception: ' + E.ClassName + ': ' +
        E.Message + ')');
  end;
end;

const
  StoreJson =
    '{"Name":"Main Store","Active":true,"Status":"stPaid",' +
    '"Balance":1234.5,"Created":"2026-12-22T10:30:00.000",' +
    '"Birth":"1990-05-17","Alarm":"07:15:30.000",' +
    '"Address":{"City":"Curitiba","Zip":"80000-000"},' +
    '"Products":[{"Id":1,"Name":"Keyboard","Price":199.9},' +
    '{"Id":9007199254740993,"Name":"Monitor","Price":1299.0}],' +
    '"Tags":["tech","sale"],"Scores":[10,20,30],' +
    '"Big":9223372036854775807}';

procedure TestRoundTrip;
var
  Store, Back: TStore;
  Json: string;
begin
  Store := TStore.Create;
  Back := TStore.Create;
  try
    TJsonConverter.JsonStringToObject(StoreJson, Store);
    Check(Store.Name = 'Main Store', 'simple string property');
    Check(Store.Active, 'boolean property');
    Check(Store.Status = stPaid, 'enum from name');
    Check(Abs(Store.Balance - 1234.5) < 0.0001, 'currency property');
    Check(Assigned(Store.Address) and (Store.Address.City = 'Curitiba'),
      'nested object created at runtime');
    Check(Assigned(Store.Products) and (Store.Products.Count = 2),
      'TObjectList<T> property filled');
    Check(Store.Products[1].Id = 9007199254740993,
      'Int64 beyond Double precision inside list');
    Check((Length(Store.Tags) = 2) and (Store.Tags[1] = 'sale'),
      'TArray<string> property');
    Check((Length(Store.Scores) = 3) and (Store.Scores[2] = 30),
      'TArray<Integer> property');
    Check(Store.Big = 9223372036854775807, 'Int64 max value');

    Json := TJsonConverter.ObjectToJsonString(Store);
    Check(Pos('"Status":"stPaid"', Json) > 0, 'enum back to name');
    Check(Pos('"Created":"2026-12-22T10:30:00.000"', Json) > 0,
      'datetime as ISO 8601');
    Check(Pos('"Birth":"1990-05-17"', Json) > 0, 'date as ISO 8601');
    Check(Pos('"Alarm":"07:15:30.000"', Json) > 0, 'time as ISO 8601');
    Check(Pos('"Big":9223372036854775807', Json) > 0,
      'Int64 max survives serialization');
    Check(Pos('"Tags":["tech","sale"]', Json) > 0,
      'string array survives serialization');

    TJsonConverter.JsonStringToObject(Json, Back);
    Check((Back.Products.Count = 2) and
      (Back.Products[0].Name = 'Keyboard') and
      (Back.Address.Zip = '80000-000') and (Back.Status = stPaid),
      'full roundtrip object -> json -> object');
  finally
    Store.Free;
    Back.Free;
  end;
end;

procedure TestOverwriteAndNull;
var
  Store: TStore;
begin
  Store := TStore.Create;
  try
    TJsonConverter.JsonStringToObject(StoreJson, Store);
    { Converting again into the same DTO must free the previous nested
      objects/list instead of leaking them (heaptrc/leak report checks). }
    TJsonConverter.JsonStringToObject(
      '{"Name":"Other","Address":null,"Products":null,"Tags":null}', Store);
    Check(Store.Name = 'Other', 'overwrite scalar');
    Check(not Assigned(Store.Address), 'null nested object becomes nil');
    Check(not Assigned(Store.Products), 'null TObjectList becomes nil');
    Check(Length(Store.Tags) = 0, 'null array becomes empty');
  finally
    Store.Free;
  end;
end;

procedure RaiseInvalidJson;
var
  P: TPerson;
begin
  P := TPerson.Create;
  try
    TJsonConverter.JsonStringToObject('{not json', P);
  finally
    P.Free;
  end;
end;

procedure RaiseWrongRoot;
var
  P: TPerson;
begin
  P := TPerson.Create;
  try
    TJsonConverter.JsonStringToObject('[1,2,3]', P);
  finally
    P.Free;
  end;
end;

procedure RaiseBadEnum;
var
  S: TStore;
begin
  S := TStore.Create;
  try
    TJsonConverter.JsonStringToObject('{"Status":"stNope"}', S);
  finally
    S.Free;
  end;
end;

procedure RaiseNilObject;
begin
  TJsonConverter.JsonStringToObject('{}', nil);
end;

procedure TestRootList;
var
  List: TObjectList<TProduct>;
  Json: string;
begin
  List := TObjectList<TProduct>.Create;
  try
    TListConverter<TProduct>.JsonToList(
      '[{"Id":1,"Name":"A","Price":1.5},{"Id":2,"Name":"B","Price":2.5}]',
      List);
    Check((List.Count = 2) and (List[1].Name = 'B'), 'root object list');
    Json := TListConverter<TProduct>.ListToJson(List);
    Check(Pos('"Name":"A"', Json) > 0, 'root list back to json');
  finally
    List.Free;
  end;
end;

procedure TestInterfaceFacade;
var
  Converter: IJsonConverter;
  P: TPerson;
  Json: string;
begin
  Converter := TJsonConverter.Create;
  P := TPerson.Create;
  try
    Converter.JsonToObject(
      '{"Id":7,"Name":"Dan","Price":1.5,"Big":42,"Active":true,' +
      '"Created":"2026-01-02T03:04:05.000"}', P);
    Check((P.Id = 7) and (P.Name = 'Dan') and P.Active,
      'interface facade JsonToObject');
    Json := Converter.ObjectToJson(P);
    Check(Pos('"Name":"Dan"', Json) > 0, 'interface facade ObjectToJson');
  finally
    P.Free;
    Converter := nil;
  end;
end;

function CreatePeopleDataSet: TDataSet;
begin
{$IFDEF FPC}
  Result := TMemDataset.Create(nil);
{$ELSE}
  Result := TFDMemTable.Create(nil);
{$ENDIF}
  with Result.FieldDefs do
  begin
    Add('Id', ftInteger);
    Add('Name', ftString, 60);
    Add('Price', ftFloat);
    Add('Big', ftLargeint);
    Add('Active', ftBoolean);
    Add('Created', ftDateTime);
  end;
{$IFDEF FPC}
  TMemDataset(Result).CreateTable;
{$ELSE}
  TFDMemTable(Result).CreateDataSet;
{$ENDIF}
  Result.Open;
end;

procedure TestDataset;
var
  DS: TDataSet;
  People: TObjectList<TPerson>;
  Arr: TArray<TPerson>;
  P: TPerson;
  Json: string;
  I: Integer;
begin
  DS := CreatePeopleDataSet;
  People := TObjectList<TPerson>.Create;
  try
    { JSON -> dataset: missing field and null must not crash; the string
      "1.5" must parse invariantly even under a comma locale. }
    TJsonConverter.JsonStringToDataset(
      '[{"Id":1,"Name":"Ana","Price":"1.5","Big":9007199254740993,' +
      '"Active":true,"Created":"2026-12-22T10:30:00.000"},' +
      '{"Id":2,"Name":null,"Price":2.5,"Big":7,"Active":false,' +
      '"Created":null}]', DS);
    Check(DS.RecordCount = 2, 'json array appended to dataset');
    DS.First;
    Check(Abs(DS.FieldByName('Price').AsFloat - 1.5) < 0.0001,
      'invariant float from string "1.5"');
    Check(DS.FieldByName('Big').AsLargeInt = 9007199254740993,
      'largeint field keeps Int64 precision');
    DS.Next;
    Check(DS.FieldByName('Name').IsNull, 'json null clears field');
    DS.First;

    { Dataset -> JSON: cursor must be restored afterwards. }
    DS.Next;
    Json := TJsonConverter.DatasetToJsonString(DS);
    Check(Pos('"Name":"Ana"', Json) > 0, 'dataset to json');
    Check(Pos('"Name":null', Json) > 0, 'null field becomes json null');
    Check(DS.FieldByName('Id').AsInteger = 2,
      'cursor restored after dataset to json');

    { Dataset -> object list / array, no infinite loop. }
    TListConverter<TPerson>.DatasetToList(DS, People);
    Check((People.Count = 2) and (People[0].Name = 'Ana') and
      (People[0].Big = 9007199254740993), 'dataset to object list');
    TListConverter<TPerson>.DatasetToArray(DS, Arr);
    Check((Length(Arr) = 2) and (Arr[1].Id = 2), 'dataset to object array');
    for I := 0 to High(Arr) do
      Arr[I].Free;

    { Object -> dataset appends a record. }
    P := TPerson.Create;
    try
      P.Id := 3;
      P.Name := 'Cid';
      P.Price := 3.5;
      P.Big := 123;
      P.Active := True;
      P.Created := EncodeDate(2026, 12, 22) + EncodeTime(10, 30, 0, 0);
      TJsonConverter.ObjectToDatasetRecord(P, DS);
    finally
      P.Free;
    end;
    Check(DS.RecordCount = 3, 'object appended to dataset');
    DS.Last;
    Check((DS.FieldByName('Name').AsString = 'Cid') and
      DS.FieldByName('Active').AsBoolean, 'object fields written');
  finally
    People.Free;
    DS.Free;
  end;
end;

begin
{$IFNDEF FPC}
  ReportMemoryLeaksOnShutdown := True;
{$ENDIF}
  Passed := 0;
  Failed := 0;

  { TObjectList<TStore.Products> element class resolution by name. }
  TJsonConverter.RegisterDtoClass(TProduct);

  TestRoundTrip;
  TestOverwriteAndNull;
  CheckRaises('invalid json raises ENTConverterError', @RaiseInvalidJson);
  CheckRaises('wrong root type raises ENTConverterError', @RaiseWrongRoot);
  CheckRaises('unknown enum name raises ENTConverterError', @RaiseBadEnum);
  CheckRaises('nil object raises ENTConverterError', @RaiseNilObject);
  TestRootList;
  TestInterfaceFacade;
  TestDataset;

  WriteLn(Format('Result: %d passed, %d failed.', [Passed, Failed]));
  if Failed > 0 then
    Halt(1);
end.
