{ Delphi-only VCL example form: paste JSON, convert to a DTO and back.
  FireDAC appears nowhere here; dataset conversion works on any TDataSet. }
unit MainForm;

interface

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Classes,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  System.Generics.Collections, NTConverter;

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
  public
    destructor Destroy; override;
  published
    property Name: string read FName write FName;
    property Products: TObjectList<TProduct> read FProducts write FProducts;
  end;

  TFormMain = class(TForm)
    MemoJson: TMemo;
    ButtonConvert: TButton;
    MemoResult: TMemo;
    procedure FormCreate(Sender: TObject);
    procedure ButtonConvertClick(Sender: TObject);
  end;

var
  FormMain: TFormMain;

implementation

{$R *.dfm}

destructor TStore.Destroy;
begin
  FProducts.Free;
  inherited Destroy;
end;

procedure TFormMain.FormCreate(Sender: TObject);
begin
  TJsonConverter.RegisterDtoClass(TProduct);
  MemoJson.Lines.Text :=
    '{"Name":"Main Store","Products":[' +
    '{"Id":1,"Name":"Keyboard","Price":199.9},' +
    '{"Id":2,"Name":"Monitor","Price":1299.0}]}';
end;

procedure TFormMain.ButtonConvertClick(Sender: TObject);
var
  Converter: IJsonConverter;
  Store: TStore;
begin
  Converter := TJsonConverter.Create;
  Store := TStore.Create;
  try
    try
      Converter.JsonToObject(MemoJson.Lines.Text, Store);
      MemoResult.Lines.Clear;
      MemoResult.Lines.Add('Store: ' + Store.Name);
      MemoResult.Lines.Add('Products: ' + IntToStr(Store.Products.Count));
      MemoResult.Lines.Add('Back to JSON:');
      MemoResult.Lines.Add(Converter.ObjectToJson(Store));
    except
      on E: ENTConverterError do
        MemoResult.Lines.Text := 'Conversion error: ' + E.Message;
    end;
  finally
    Store.Free;
    Converter := nil;
  end;
end;

end.
