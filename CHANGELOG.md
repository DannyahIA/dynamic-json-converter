# Changelog

## Closure release (2026-12-22)

The project was revisited years after it was written, fixed, documented
and closed. This release replaces the original single-unit Delphi-only
code with a dual-compiler library.

### Added

- **Free Pascal support.** The library now compiles unchanged with
  Delphi and Free Pascal: bundled JSON DOM/parser/writer (`NTJson`)
  instead of `System.JSON`/`fpjson`, classic `TypInfo` RTTI over
  published properties, and plain `TDataSet` instead of FireDAC.
- **`TObjectList<T>` DTO properties**, both directions, with defined
  ownership (previously an explicit error; before that, silent garbage).
- **Interface facade** (`IJsonConverter`) — the interface-based design
  originally attempted when the project was first written. DTOs
  implement nothing.
- **Test suite**: one console suite for both compilers, 40 cases,
  leak-checked (heaptrc on Free Pascal, leak reporting on Delphi).
- **CI**: GitHub Actions runs the suite on Free Pascal and fails on
  memory leaks.
- Console example (dual-compiler) and a clearly separated Delphi-only
  VCL example.
- MIT license.

### Fixed

- Example project did not compile (stale unit references) and the facade
  was never instantiated.
- Infinite loop in dataset-to-JSON/list conversion; cursor position is
  now restored after iterating.
- `DatasetToObjectArray` never worked; rewritten with `var` and real
  ownership transfer.
- Date roundtrip was broken (`TDate` serialized as a number); dates are
  ISO 8601 in both directions now.
- Invalid JSON caused an Access Violation; it now raises
  `ENTConverterError` with a clear message.
- `TArray<string>` elements silently disappeared when serializing;
  primitive arrays work in both directions.
- `Int64` was omitted/rejected; it roundtrips exactly, beyond Double
  precision.
- Enums converted only one way; now both, by name.
- JSON → dataset crashed on missing/`null` fields and parsed floats
  using the machine locale (`"1.5"` could become `15`); parsing is
  invariant and missing fields clear the column.
- Undefined memory ownership and leaks: overwriting properties frees
  the previous value, errors mid-array free what was created, DTO
  destructors in the examples free their children.
- Repository description claimed the converter used regex. It never
  did: it is RTTI-based, and now says so.

### Changed

- Documentation and code comments are in English. The Portuguese README
  was removed in favour of a single English README.
- Public API: `IJsonConverter`/`TJsonConverter` for objects and
  datasets, `TListConverter<T>` for root lists. The old
  `TNTConverter`/`TJSONConverter`/`TDatasetConverter`/`TObjectConverter`
  classes and the `nt_converter` unit are gone.

## Original publication (2024-10)

Code written long before publication, posted to GitHub in October 2024:
runtime RTTI JSON ↔ object conversion with dynamically created nested
objects, later expanded with dataset converters.
