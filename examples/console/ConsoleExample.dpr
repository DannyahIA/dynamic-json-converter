{ Console example - compiles with Delphi and Free Pascal.

  Free Pascal: fpc -Mdelphi -Fu../../src ConsoleExample.dpr
  Delphi:      open this file and run (add ../../src to the search path). }
program ConsoleExample;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}
{$APPTYPE CONSOLE}

uses
  SysUtils, Classes, Generics.Collections, NTConverter;

type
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
    FProducts: TObjectList<TProduct>;
    FTags: TArray<string>;
  public
    destructor Destroy; override;
  published
    property Name: string read FName write FName;
    property Products: TObjectList<TProduct> read FProducts write FProducts;
    property Tags: TArray<string> read FTags write FTags;
  end;

destructor TStore.Destroy;
begin
  FProducts.Free;
  inherited Destroy;
end;

var
  Converter: IJsonConverter;
  Store: TStore;
begin
  { Element classes of TObjectList<T> properties are resolved by name. }
  TJsonConverter.RegisterDtoClass(TProduct);

  Converter := TJsonConverter.Create;
  Store := TStore.Create;
  try
    Converter.JsonToObject(
      '{"Name":"Main Store","Tags":["tech","sale"],"Products":[' +
      '{"Id":1,"Name":"Keyboard","Price":199.9},' +
      '{"Id":2,"Name":"Monitor","Price":1299.0}]}', Store);
    WriteLn('Store: ', Store.Name);
    WriteLn('Products: ', Store.Products.Count);
    WriteLn('First product: ', Store.Products[0].Name);
    WriteLn('Back to JSON: ', Converter.ObjectToJson(Store));
  finally
    Store.Free;
    Converter := nil;
  end;
end.
