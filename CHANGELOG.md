# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).


## Changelog

### v1.4.4 - File encoding and string lexing (2026-12-23)

#### Fixed
- **ANSI files no longer crash `ParseTOMLFromFile`.** Files with Windows-1252 characters such as umlauts raised `EEncodingError`, even when the character was in a comment. `ParseTOMLFile`, `ParseTOMLFromFile` and the `TTomlMapper` file methods now detect the encoding. They check the byte order mark (UTF-8, UTF-16 LE/BE) first, then strict UTF-8, then fall back to Windows-1252. The result does not depend on the system code page. Files are still written as UTF-8 without BOM.
- **Unterminated strings raise an error.** `k = "abc` without closing quote swallowed the following lines into the value and silently dropped their keys. Single-line strings now end at the line break with `ETOMLParserException`. Multi-line strings without closing delimiter fail at end of file.
- **`\b` and `\f` escapes are read.** The serializer wrote them, but the parser rejected them, so such strings could not be loaded again.
- **Line-ending backslash with trailing whitespace.** In a multi-line basic string, a backslash followed by spaces and a newline is valid TOML and is now accepted. All whitespace and newlines after the backslash are trimmed.
- **Multi-line strings may end with one or two quotes before the closing delimiter.** `"""a""""` is the string `a"`. The parser closed the string at the first `"""` and then failed. Six or more quotes in a row raise `ETOMLParserException`.
- **Table headers with quoted keys are escaped.** A key such as `a"b`, or one with a backslash or control character, was written into `[...]` and `[[...]]` headers unescaped. This produced invalid TOML or a different key on reload.
- **New `Nullable<T>` variables are null.** A local `Nullable<Integer>` could start with random stack content and report `HasValue = True`. `Nullable<T>` is now a custom managed record whose `Initialize` operator clears it. The mapper accepts it as before.

#### Changed
- Raw control characters (U+0000..U+001F except tab, and U+007F) in strings and a lone carriage return in multi-line strings raise `ETOMLParserException`, as TOML 1.0 requires. Escapes such as `\u0000` still work.
- `\uD800`..`\uDFFF` escapes (surrogates) raise `ETOMLParserException`.
- The serializer escapes DEL and lone carriage returns in basic strings and quoted keys. It writes multi-line literal strings that contain control characters as multi-line basic strings. Its output passes the stricter parser.
- **Migration:** earlier versions wrote DEL and other control characters raw into multi-line strings. Such files now raise `ETOMLParserException`. Replace the raw character in the file with an escape such as `\u007f`.
- The `\'` escape is still accepted for compatibility, although TOML 1.0 does not define it.

### v1.4.3 - Inline tables and floats (2026-12-18)

#### Fixed
- **Inline tables stay inline.** The parser created `{...}` values as normal tables. `SerializeTOML` then wrote `a = {x = 1}` as an `[a]` section and `b = [{x = 1}]` as `[[b]]` items. Parsed inline tables now have `ValueType = tvtInlineTable` and are written back inline. Code that tests `ValueType = tvtTable` on parsed `{...}` values must also accept `tvtInlineTable`, or test `is TTOMLTable` instead.
- **Whole floats keep their fraction.** `0.0` was written as `0` and `-100.0` as `-100`, so they read back as integers. The serializer now appends `.0` to floats without fraction or exponent. It also writes `inf`, `-inf` and `nan` in TOML spelling instead of `INF` and `NAN`. Negative zero keeps its sign and is written as `-0.0`.
- **Dotted keys inside inline tables are written as nested inline tables.** `{a.b = 1}` now becomes `{a = {b = 1}}`. The output was invalid TOML before.
- **Implicit parent tables get no header.** `[files.settings]` produced an extra empty `[files]` header on output. Tables the parser creates only as parents of a dotted header are marked with the new `TTOMLTable.IsImplicit` property. The serializer writes no header for them unless they hold keys or comments of their own.
- **Mixed arrays that start with a table are written.** An array such as `[{x = 1}, 2]` built through the API was dropped from the output. It is now written as a value array with inline tables.

#### Added
- **`TOML.Tests.RoundTripFormat`** covers the round trip of inline tables, floats, inf and nan, and implicit parent tables.

### v1.4.2 - Table header comments (2026-12-18)

#### Fixed
- **Inline comments after table headers are kept.** `[server] # note` and `[[item]] # note` lost the comment on parse. The comment is now stored in the table's `InlineComment` and written back after the header.

#### Added
- **Three tests in `TOML.Tests.Comments`** cover header comments on tables and arrays of tables and their round trip.

### v1.4.1 - UTF-8 file output (2026-11-13)

#### Fixed
- **`SerializeTOMLToFile` writes UTF-8 without BOM.** It previously wrote the ANSI code page. `ParseTOMLFromFile` decodes strictly as UTF-8, so a file with non-ASCII text, for example a German umlaut in a path, failed to load again with `EEncodingError`. `TTomlMapper.ObjectToTomlFile` uses the same function and is fixed as well.

#### Added
- **`TOML.Tests.FileEncoding`** covers the file round-trip with non-ASCII strings and checks the written bytes for valid UTF-8 without BOM.

### v1.4.0 - Object Mapper Public Release (2026-05-14)

#### Added
- **`TTomlMapper`** — an RTTI-driven object mapper that converts Delphi objects to TOML and back. Public class methods `ObjectToTomlString` / `ObjectToToml` / `ObjectToTomlFile` (write side) and `TomlToObject<T>` / `TomlFileToObject<T>` / `PopulateFromToml` (read side) cover the round-trip; `GetLastErrors` exposes the collector populated under `temCollect` error mode.
- **Scalar coverage:** `Integer`, `Int64`, `Double` / `Single` / `Extended`, `string`, `Boolean`, `TDateTime` (with `[TomlDateTime]` selecting between local-datetime / offset-datetime / local-date / local-time), `TBytes` (base64), `TGUID`, `TStrings`.
- **Container coverage:** nested classes, records, `TObjectList<T>`, `TArray<T>` of primitives, and `TDictionary<string, T>` with `OwnsValues` honoured during rollback.
- **`Nullable<T>` generic record** in `TOML.Mapper.Nullables` — null values are omitted from the output, and round-trip preserves the null-vs-value distinction.
- **`Variant` members** dispatched at write time on `TVarData.VType`; read time selects a TOML scalar based on the TOML kind.
- **Custom serializers:** subclass `TTomlCustomSerializer`, then register via `Config.RegisterSerializer` or annotate a member with `[TomlSerializer(TMySer)]`. The default config auto-registers `TTomlGuidSerializer`, `TTomlBytesSerializer`, `TTomlStringListSerializer`, and `TTomlTomlValueSerializer`.
- **Factories** for polymorphic class- and interface-typed members: subclass `TTomlFactory` and annotate with `[TomlFactory(...)]` or `[TomlItemFactory(...)]` for list elements.
- **Error modes** `temRaise` (default) and `temCollect`. Errors carry structured paths like `database.replicas[2].port`.
- **Casing strategies** `tmcUnchanged` / `tmcPascal` / `tmcCamel` / `tmcSnake` (default) / `tmcKebab` / `tmcScreamingSnake` / `tmcCustom`.
- **Attributes** `[TomlKey]`, `[TomlIgnore]`, `[TomlInclude]`, `[TomlInline]`, `[TomlFormat]`, `[TomlMultiline]`, `[TomlDateTime]`, `[TomlSerializer]`, `[TomlFactory]`, `[TomlItemFactory]`.
- **README Object Mapper section** documenting the public surface, supported types, attributes, configuration, and error handling.
- **`examples/MapperDemo/`** — a runnable Delphi console program that round-trips a realistic app config through `TTomlMapper`.
- **Integration test suites** `TOML.Tests.Mapper.RoundTrip`, `TOML.Tests.Mapper.RoundTrip.Nested`, and `TOML.Tests.Mapper.RoundTrip.FailureModes` covering scalars, nested objects, lists, dictionaries, `Nullable<T>`, `Variant`, and advanced shapes end-to-end.

#### Changed
- **`TOML.Mapper.Reader.pas` split.** Container readers (class / record / list / array / dictionary) moved to a new `TOML.Mapper.Reader.Containers.pas` unit so neither file exceeds the 1200-line soft cap. No behavioural change.

#### Notes
- 373 DUnitX tests passing on Delphi 12 (Win64), 0 failures, 0 leaks.
- The mapper landed across Phases 1–6 on `feature/object-mapper-phase-1`; the design spec at `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md` is the authoritative reference.
- Deferred to future versions: `[TomlCreator]` / `[TomlInject]` constructor-injection attributes, `[TomlSetter]` / `[TomlGetter]` method-based bindings, `[TomlSection]` section grouping, and JSON-schema export.

### v1.3.0 - Locale-Safe Float Serialization (2026-04-22)

#### Fixed
- **Float serialization ignored the host locale's `DecimalSeparator`.** On locales that use `','` as the decimal separator (German, French, etc.), `TTOMLSerializer` would emit invalid TOML such as `pi = 3,14`, which could not be round-tripped through the library's own parser. The serializer now routes `FloatToStr` and `FormatDateTime` through an invariant `TFormatSettings` with `DecimalSeparator := '.'` and `ThousandSeparator := #0`, so output is spec-compliant regardless of OS locale.

#### Added
- **Public `TOMLFormatSettings: TFormatSettings`** in the `TOML.Types` unit — a locale-invariant settings record that the serializer routes all numeric and date formatting through. Consumers that hand-build TOML fragments can reuse it via `uses TOML.Types` to stay spec-compliant (note: the `TOML` façade unit does not re-export variables).
- **DUnitX test** `TOML.Tests.Locale.TTOMLLocaleTests.Serialize_LocaleWithCommaDecimalSeparator_EmitsDotNotComma` and FPCUnit counterpart `Test90_SerializeLocaleWithCommaDecimalSeparator` that sabotage `DecimalSeparator := ','` during setup and verify round-trip correctness; guards against regressions.

#### Notes
- Verified on Delphi 12 (Win64) via DUnitX — 36/36 tests green under sabotaged locale. The FPCUnit mirror test (`Test90_SerializeLocaleWithCommaDecimalSeparator`) was added but not run in this release's CI environment; it should be executed on an FPC/Lazarus install as part of the next downstream verification.

### v1.2.0 - Comment Support & Multiline String Fix (2026-04-14)

#### Added
- **Full round-trip comment preservation:** Comments are now captured during parsing and reproduced during serialization
  - Standalone full-line comments (`# comment on its own line`) stored as `TTOMLComment` entries in the table body
  - Inline comments (`key = "value" # comment`) stored in the `InlineComment` property on `TTOMLValue`
- **Programmatic comment API:**
  - `TTOMLTable.AddComment(Text)` — adds a standalone comment line before the next key-value pair
  - `TTOMLValue.InlineComment` — read/write property for inline comments after a value
- **String style preservation:** `TTOMLStringStyle` enum (`tssBasic`, `tssLiteral`, `tssMultilineBasic`, `tssMultilineLiteral`) tracks the original quoting style through round-trips
- **Style-aware serialization:** Multiline strings (`"""..."""` and `'''...'''`) and literal strings (`'...'`) are now preserved in their original format instead of being flattened to basic double-quoted strings
- **Line-ending backslash:** Implemented TOML v1.0.0 line-ending backslash feature for multiline basic strings — a `\` at end of line trims the newline and leading whitespace on the next line
- `TTOMLTable.Body` property — ordered list of all entries (key-value pairs and comments) preserving insertion order
- `TOMLComment(Text)` helper function in the `TOML` facade unit
- DUnitX test suite for comments (12 tests) and multiline strings (11 tests), bringing total to 35 Delphi tests

#### Changed
- `TTOMLTable` restructured internally: uses an ordered body list (`TList<TTOMLTableEntry>`) for insertion-order iteration plus a dictionary index for fast key lookups. The `Items` property remains backward-compatible, pointing to the dictionary.
- `TTOMLString.Create` now accepts an optional `AStyle` parameter (default: `tssBasic`)
- Serializer iterates `TTOMLTable.Body` instead of the dictionary, preserving document structure and comment positions
- Lexer emits `ttComment` tokens instead of silently discarding comment text

#### Fixed
- Multiline literal strings (`'''...'''`) now correctly trim the first newline after the opening delimiter per TOML v1.0.0 spec (was only trimming for multiline basic strings)
- Literal string serialization now falls back to basic string format when the value contains single quotes or control characters

### v1.1.0 - TOML v1.0.0 Full Compliance (2026-03-20)

#### Added
- Implicit table merging in `TTOMLTable.Add`: dotted keys with shared prefixes (e.g., `physical.color` and `physical.shape`) now correctly merge into the same table hierarchy
- Parser creates nested `TTOMLTable` instances for dotted keys in key-value pairs per TOML v1.0.0 spec (was previously stored as flat string keys)
- Dotted keys inside inline tables now create nested structures (e.g., `{ x.y = 1, x.z = 2 }`)
- Serializer `BuildPath` helper for consistent full-path emission with proper key quoting
- Serializer now emits correct full paths for array-of-tables headers (e.g., `[[fruits.varieties]]` instead of `[[varieties]]`)
- Serializer tracks path context when recursing into array-of-table elements, so sub-tables and nested arrays produce correct headers (e.g., `[fruits.physical]`)
- DUnitX test project for Delphi 12 (`tests/delphi/`) with 12 tests covering nested keys, merging, serialization, and round-trip compliance
- Design spec and implementation plan in `docs/superpowers/specs/` and `docs/superpowers/plans/`

#### Changed
- Primary development and testing focus is now Delphi 12 (Win64)
- `Test68_KeyValidation` updated to assert nested table structure for dotted keys (was asserting flat key lookup)
- Free Pascal / Lazarus compatibility maintained via compiler conditionals but not actively tested

#### Fixed
- Serializer array-of-tables headers now include the full path from root (was emitting only the immediate key name)
- Serializer `FCurrentPath` is now correctly updated when recursing into array element tables
- Parser dotted keys in key-value pairs now create proper nested table hierarchy instead of concatenating into flat strings
- Duplicate dotted key detection now works correctly at all nesting levels

### v1.0.2 - Bug Fixes (2025-05-18)

- Fixed `NeedsQuoting` function to properly conform to TOML specification for bare keys
- Fixed serialization of nested tables to use correct dotted key notation (e.g., `[parent.child]`) instead of separate table declarations
- Fixed proper distinction between hierarchical nested tables and literal dotted keys
- Added dedicated tests for hierarchical nested tables (Test71) and literal dotted keys (Test72)
- Updated documentation to clarify the difference between hierarchical paths and literal dotted keys
- Added best practice recommendations from TOML spec about using bare keys when possible

### v1.0.1 - Bug Fixes (2025-03-24)

- Fixed serialization of arrays of tables to use the proper TOML format (`[[table]]`).
- Fixed parsing of arrays containing inline tables with newlines.
- Added additional test cases to verify these fixes.


## [1.1.0] - 2025-01-02

### Added
- Added Lazarus package
- Updated LICENSE.md
- Updated README.md

## [1.0.0] - 2025-01-01

### Added
- Initial release
- _Almost_ fully compliant to TOML v1.0.0 specification (covering all essential data types, structures, and edge cases.)
- Parsing and serialization functionality
- Comprehensive test suite (53 items)
- Documentation and examples