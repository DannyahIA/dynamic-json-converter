# dynamic-json-converter

A dynamic JSON ↔ Object Pascal converter built from scratch with RTTI:
nested objects are created at runtime, with no hand-written field mapping
per DTO. It also converts between JSON, datasets and objects.

**One codebase, two compilers:** the library compiles unchanged with
**Delphi** and **Free Pascal**, and the test suite runs in CI on Free
Pascal.

> Status: **closed / archived.** This project was revisited, fixed,
> documented and closed. It is not under active maintenance.

## Why it exists

After 6 months to a year working with Object Pascal, the available
JSON-to-object converters all required manual, field-by-field mapping.
For DTOs with dozens of fields and objects inside objects, that does not
scale. So this converter was written by hand, running entirely at
runtime: it reads the JSON, discovers the object's published properties
through RTTI, and creates child objects dynamically. It started with
simple non-nested JSON, then the reverse direction, then multi-level
JSON with arrays of objects, dates and lists.

The code was written long before it was published on GitHub (October
2024 is the publication date, not the creation date). Years later it was
revisited and closed properly: bugs fixed, `TObjectList<T>` properties
implemented, dual-compiler support, tests and CI. See
[CHANGELOG.md](CHANGELOG.md).

## Design

- **RTTI is the engine.** Mapping uses classic `TypInfo` RTTI over
  `published` properties — the common denominator of Delphi and Free
  Pascal. DTOs descend from `TPersistent` (or use the `$M+` directive)
  and publish the mapped members. DTOs implement no interfaces.
- **The facade is an interface.** Program against `IJsonConverter`;
  `TJsonConverter` is the concrete class. Root-list operations live on
  the generic class `TListConverter<T>` (Free Pascal 3.2 cannot
  implement generic methods on a non-generic class).
- **Bundled JSON layer.** `src/NTJson.pas` is a small JSON DOM, parser
  and writer, so behaviour does not depend on Delphi's `System.JSON`
  versus Free Pascal's `fpjson`. No regular expressions anywhere.
- **Datasets are plain `TDataSet`.** JSON ↔ dataset and dataset ↔ object
  work with FireDAC, ClientDataSet, MemDataset or any other descendant.
  The library depends on none of them; FireDAC is just one possible
  dataset, not a requirement.

## Usage

Add `src/` to your project's search path and use `NTConverter`.

```pascal
uses
  Classes, Generics.Collections, NTConverter;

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

destructor TStore.Destroy;
begin
  FProducts.Free;
  inherited Destroy;
end;

// Element classes of TObjectList<T> properties are resolved by name:
TJsonConverter.RegisterDtoClass(TProduct);

var
  Converter: IJsonConverter;
  Store: TStore;
begin
  Converter := TJsonConverter.Create;
  Store := TStore.Create;
  try
    Converter.JsonToObject(
      '{"Name":"Main Store","Products":[' +
      '{"Id":1,"Name":"Keyboard","Price":199.9}]}', Store);
    WriteLn(Converter.ObjectToJson(Store));
  finally
    Store.Free;
  end;
end;
```

Root lists:

```pascal
TListConverter<TProduct>.JsonToList(JsonText, ProductList);
JsonText := TListConverter<TProduct>.ListToJson(ProductList);
TListConverter<TProduct>.DatasetToList(DataSet, ProductList);
TListConverter<TProduct>.ListToDataset(ProductList, DataSet);
```

Datasets through the facade:

```pascal
Converter.JsonToDataset(JsonArrayText, DataSet); // appends records
JsonText := Converter.DatasetToJson(DataSet);    // cursor is restored
Converter.DatasetToObject(DataSet, Person);      // current record
Converter.ObjectToDataset(Person, DataSet);      // appends one record
```

## Supported types

| JSON | Pascal property |
|---|---|
| string | `string`, `Char` |
| number (integer) | `Integer` and smaller, `Int64` (exact, beyond Double precision) |
| number | `Double`, `Single`, `Currency` |
| boolean | `Boolean` |
| string (ISO 8601) | `TDate`, `TDateTime`, `TTime` |
| string (value name) | enums, both directions |
| object | nested DTO class (created at runtime) |
| array | `TArray<T>` of primitives, enums, dates or DTOs |
| array | `TObjectList<TDto>` property |
| null | default value; `nil` for objects/lists, empty for arrays |

Dataset fields: string/wide/memo, integer sizes, `ftLargeint`, float,
currency/BCD, boolean, date/time/datetime. Missing JSON fields and JSON
`null` clear the field. Numbers are always parsed and written with `.`
as the decimal separator, regardless of locale: `"1.5"` never becomes
`15` on a comma-decimal machine. Dataset → JSON restores the original
cursor position.

## Ownership (memory)

- Whoever creates an object or list frees it.
- Nested objects, dynamic-array elements and `TObjectList<T>` items
  created by the converter are owned by the receiving DTO: its
  destructor must free them (see the examples).
- Overwriting a nested-object, array or list property frees the
  previously owned value first. Converting twice into the same DTO does
  not leak.
- List methods clear the receiving list first (freeing previous items
  when `OwnsObjects` is `True`, the default).
- `DatasetToArray` returns a new array; the caller owns and must free
  every object in it.
- Invalid JSON, wrong root types, `nil` arguments and unsupported types
  raise `ENTConverterError` with a clear message — never an Access
  Violation for bad input.

## Limitations

- Property names must match JSON keys / field names exactly (no rename
  attributes or case conversion). Unknown JSON keys are ignored.
- Only `published` properties are mapped (classic RTTI, by design, for
  dual-compiler support).
- DTO constructors do not run for converter-created nested objects
  (instances are created through the metaclass); keep DTOs plain and
  free children in the destructor.
- `TObjectList<T>` element classes must be resolvable by name: call
  `TJsonConverter.RegisterDtoClass(TMyItem)` once. Classes seen as roots
  or nested objects are registered automatically.
- Nested dynamic arrays (`TArray<TArray<...>>`), sets, records and
  interface properties are not supported and raise an explicit error.

## Tests

One console suite, both compilers, 40 cases (roundtrips, `TObjectList<T>`,
arrays, `Int64`, ISO dates, enums, `null`, invalid JSON, dataset
conversions, cursor restore, interface facade):

```bash
# Free Pascal (heaptrc leak reporting with -gh)
fpc -Mdelphi -gh -Fusrc -FUbuild -FEbuild tests/ConverterTests.dpr
./build/ConverterTests
```

Delphi: open `tests/ConverterTests.dpr`, build and run. Memory leaks are
reported on shutdown. The dataset part of the suite uses `TMemDataset`
on Free Pascal and `TFDMemTable` on Delphi — test-only choices; the
library itself needs neither.

CI (`.github/workflows/ci.yml`) installs Free Pascal on Ubuntu, builds
and runs the suite, and fails on memory leaks. There is no Delphi
compiler on hosted runners, so the Delphi side is validated manually.

## Examples

- `examples/console/` — dual-compiler console example.
- `examples/delphi-vcl/` — Delphi-only VCL form (the library is not
  VCL-bound; only the form is).

## License

MIT. See [LICENSE](LICENSE).
