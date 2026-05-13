# TOML Object Mapper — Design Specification

**Date:** 2026-05-13
**Status:** Approved for implementation planning
**Target version:** toml-fp 1.4.0
**Author:** Bastian Teufel (with Claude)

---

## 1. Motivation

The current `toml-fp` library exposes a low-level DOM API (`TTOMLValue`/`TTOMLTable`/`TTOMLArray`) and string ↔ DOM parsing/serialization. Loading a real application configuration today requires hand-walking the table tree key by key, much like working with a `TIniFile` on steroids. For large configuration files this is verbose, error-prone, and forces every consuming application to re-invent the same mapping boilerplate.

The goal of this initiative is to add a high-level object mapper that turns Pascal classes and records into TOML and back, in the style of the [Delphi-Neon](https://github.com/paolo-rossi/delphi-neon) library for JSON. The primary user story is: **declare a configuration class, decorate it with attributes, and load an entire `config.toml` into a fully-populated object graph in a single call.**

This document specifies the architecture, public surface, type-mapping rules, extensibility model, and phased implementation plan for that mapper.

## 2. Scope

**In scope (this design):**

- Round-trip serialization and deserialization between Pascal types and TOML, with feature parity comparable to Delphi-Neon's JSON mapper
- RTTI-driven walking of classes and records (no code generation, no manual registration of fields)
- A complete TOML-native attribute set covering naming, omission, formatting, comments, inline vs. standard tables, datetime variants, enums, factories, and custom (de)serialization hooks
- Configurable casing (Pascal/camel/snake/kebab/screaming-snake/custom), visibility, members-set, include modes, error modes
- Extensibility via a `TTomlCustomSerializer` registry and `TTomlFactory` for polymorphic class construction
- Bundled custom serializers for the most common RTL types (`TStringList`/`TStrings`, `TGUID`, `TBytes`/base64)
- `Nullable<T>` record type for representing optional values without sentinel-value tricks
- Two error modes: raise-on-first-failure (default) and collect-all-errors

**Out of scope (explicitly deferred):**

- TOML schema generation (analog of `Neon.Core.Persistence.JSON.Schema`)
- Heterogeneous polymorphic arrays without an explicit discriminator-driven factory
- Non-string dictionary keys
- `TStream`, pointer, and method-pointer support without a user-provided custom serializer
- Free Pascal support for the mapper. The underlying DOM library remains dual-target (Delphi 12 + FPC 3.2.2); the mapper targets **Delphi 12 only** because it relies on generic class methods, parameterized attribute constructors, and other Delphi-specific RTTI features

## 3. Architecture

### 3.1 Layering

The mapper is a strict additive layer on top of the existing DOM library. It never re-implements TOML parsing or serialization; it only builds and walks `TTOMLTable` / `TTOMLValue` trees. Consequences:

- Existing users of the DOM API are unaffected — they simply do not `uses` the mapper units.
- Output formatting (key ordering, dotted-path headers, comment placement, multi-line string style) is delegated to the existing `TOML.Serializer`. The mapper's job is to produce a correct DOM; the serializer's job is to format it.
- Parsing errors surface from the parser as today (`ETOMLParserException`); mapping errors surface from the mapper as `ETomlMapperException`. They are distinct exception classes with distinct messages.

### 3.2 Unit layout

All new units live in `src/` alongside the existing ones (chosen over a separate `src-mapper/` folder to keep the project a single installable package):

```
src/
  TOML.pas                          (existing — DOM façade)
  TOML.Types.pas                    (existing)
  TOML.Parser.pas                   (existing)
  TOML.Serializer.pas               (existing)

  TOML.Mapper.Attributes.pas        NEW — all Toml* attribute classes
  TOML.Mapper.Types.pas             NEW — ITomlMapperConfig, ITomlContext, exceptions,
                                          enums, TTomlCustomSerializer base, registry
  TOML.Mapper.Nullables.pas         NEW — Nullable<T> record
  TOML.Mapper.RTTI.pas              NEW — case conversion, RTTI walking, attribute lookup,
                                          MRSW-protected RTTI cache
  TOML.Mapper.Config.pas            NEW — TTomlMapperConfig + presets
  TOML.Mapper.Writer.pas            NEW — object → TTOMLTable
  TOML.Mapper.Reader.pas            NEW — TTOMLTable → object
  TOML.Mapper.Serializers.RTL.pas   NEW — bundled custom serializers
  TOML.Mapper.pas                   NEW — façade with TTomlMapper class
```

### 3.3 Public entry points

The user-facing API is concentrated in a single class, modeled after `TNeon`:

```pascal
TTomlMapper = class
  // -- serialize --
  class function ObjectToToml(AObject: TObject; AConfig: ITomlMapperConfig = nil): TTOMLTable; overload;
  class function ObjectToTomlString(AObject: TObject; AConfig: ITomlMapperConfig = nil): string;
  class function ObjectToTomlFile(AObject: TObject; const AFileName: string;
                                  AConfig: ITomlMapperConfig = nil): Boolean;
  class function ValueToToml(const AValue: TValue; AConfig: ITomlMapperConfig = nil): TTOMLValue;

  // -- deserialize --
  class function TomlToObject<T: class, constructor>(ATable: TTOMLTable;
                                                     AConfig: ITomlMapperConfig = nil): T; overload;
  class function TomlToObject<T: class, constructor>(const ATomlText: string;
                                                     AConfig: ITomlMapperConfig = nil): T; overload;
  class function TomlFileToObject<T: class, constructor>(const AFileName: string;
                                                         AConfig: ITomlMapperConfig = nil): T;
  class procedure PopulateFromToml(AObject: TObject; ATable: TTOMLTable;
                                   AConfig: ITomlMapperConfig = nil);
  class procedure PopulateFromTomlFile(AObject: TObject; const AFileName: string;
                                       AConfig: ITomlMapperConfig = nil);
  class function TomlToValue(ARttiType: TRttiType; ATomlValue: TTOMLValue;
                             AConfig: ITomlMapperConfig = nil): TValue;
end;
```

`PopulateFromToml` and `PopulateFromTomlFile` exist specifically for the singleton-config use case: a caller-owned, pre-constructed configuration object gets its fields populated in place. This is the call most config-loading code will actually want.

## 4. Attributes

All attribute classes live in `TOML.Mapper.Attributes.pas`. The set is TOML-native (not Neon-compatible) by design: TOML has surface that JSON does not (four datetime variants, comments, multi-line strings, dotted-path table headers, inline-vs-standard tables), and JSON has surface that TOML does not (null, unwrapped object merging, raw-value injection).

### 4.1 Core member targeting

| Attribute | Purpose |
|---|---|
| `TomlPropertyAttribute('name')` | Rename a member in the TOML output. |
| `TomlIgnoreAttribute` | Skip this member entirely on read and write. |
| `TomlIncludeAttribute(mode)` | When to include: `timAlways`, `timNotDefault`, `timNotEmpty`. Overrides the config-wide default. |
| `TomlMembersSetAttribute(set)` | Per-class override of the global members-set: `tmsFields`, `tmsProperties`, `tmsStandardProperties`. |
| `TomlVisibilityAttribute(set)` | Per-class override of the visibility filter. |

### 4.2 Naming

| Attribute | Purpose |
|---|---|
| `TomlNamingAttribute(case)` | Per-class casing override: Pascal/Camel/Snake/Kebab/ScreamingSnake/Custom. |

### 4.3 TOML-shape control

| Attribute | Purpose |
|---|---|
| `TomlInlineAttribute` | Force a sub-table or array-of-table into inline form (`{a=1,b=2}` / `[{...},{...}]`). |
| `TomlMultilineAttribute(style)` | Force a string member to be emitted as multiline-basic (`"""..."""`) or literal (`'...'`). Useful for license text, SQL snippets, regex patterns. |
| `TomlCommentAttribute('text')` | Emit a `# text` comment line before the key (member) or before the table header (class). |
| `TomlSectionAttribute('a.b.c')` | Force a flat property into a specific dotted-table path on write and read. |

### 4.4 Datetime variants

TOML 1.0 defines four datetime forms; Pascal's `TDateTime` carries no kind information, so it is resolved by attribute or by config default:

| Attribute | TOML form |
|---|---|
| `TomlDateOnlyAttribute` | `YYYY-MM-DD` (local-date) |
| `TomlTimeOnlyAttribute` | `HH:MM:SS.fff` (local-time) |
| `TomlLocalDateTimeAttribute` | `YYYY-MM-DDTHH:MM:SS` (local-datetime, no offset) |
| `TomlOffsetDateTimeAttribute` | `YYYY-MM-DDTHH:MM:SS+HH:MM` or `...Z` (offset-datetime) |

If none is present, the config's `DefaultDateTimeKind` applies (default `tdkLocalDateTime`).

### 4.5 Enums and numbers

| Attribute | Purpose |
|---|---|
| `TomlEnumNamesAttribute('a,b,c')` | Override identifier names for enum members. |
| `TomlEnumAsIntAttribute` | Emit as integer instead of string. |
| `TomlFormatAttribute('hex'\|'oct'\|'bin'\|'underscore')` | Integer literal style. |

### 4.6 Construction and polymorphism

| Attribute | Purpose |
|---|---|
| `TomlAutoCreateAttribute(value)` | Force or forbid auto-construction of a nested-object member. |
| `TomlFactoryAttribute(TFactoryClass)` | Build the member instance via a `TTomlFactory` (used for interface or abstract-class members). |
| `TomlItemFactoryAttribute(TFactoryClass)` | Factory for items inside a `TObjectList<TBase>`. |
| `TomlCreatorAttribute` | Mark a constructor as the deserialization entry point. |
| `TomlInjectAttribute('key')` | Map a constructor parameter to a TOML key. |
| `TomlSetterAttribute` / `TomlGetterAttribute` | Bind a method as setter/getter in place of a property. |

### 4.7 Custom (de)serialization hooks

| Attribute | Purpose |
|---|---|
| `TomlSerializeAttribute(TSerializerClass)` | Use this custom serializer when writing this member. |
| `TomlDeserializeAttribute(TSerializerClass)` | Use this custom serializer when reading this member. |

### 4.8 Deliberate omissions versus Neon

- `NeonUnwrappedAttribute` — dropped. TOML's dotted-path + table-header model already addresses what unwrapping solves in JSON.
- `NeonRawValueAttribute` — dropped. TOML is strongly typed; raw-value injection has no parallel.
- `NeonValueAttribute` (single-field wrapper objects) — dropped. Unidiomatic for TOML.

## 5. Configuration

```pascal
type
  TTomlMemberCase     = (tmcUnchanged, tmcPascal, tmcCamel, tmcSnake, tmcKebab,
                         tmcScreamingSnake, tmcCustom);
  TTomlMembersSet     = (tmsFields, tmsProperties, tmsStandardProperties);
  TTomlVisibility     = set of (mvPrivate, mvProtected, mvPublic, mvPublished);
  TTomlIncludeMode    = (timAlways, timNotDefault, timNotEmpty);
  TTomlDateTimeKind   = (tdkLocalDateTime, tdkOffsetDateTime, tdkLocalDate, tdkLocalTime);
  TTomlErrorMode      = (temRaise, temCollect);
  TCaseFunc           = reference to function(const AName: string): string;

  ITomlMapperConfig = interface
    // member selection
    function SetMembersSet(AValue: TTomlMembersSet): ITomlMapperConfig;
    function SetVisibility(AValue: TTomlVisibility): ITomlMapperConfig;
    function SetIgnoreFieldPrefix(AValue: Boolean): ITomlMapperConfig;
    function SetIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
    function AddIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;

    // naming
    function SetMemberCase(AValue: TTomlMemberCase): ITomlMapperConfig;
    function SetMemberCustomCase(AValue: TCaseFunc): ITomlMapperConfig;

    // numbers / dates / enums
    function SetEnumAsInt(AValue: Boolean): ITomlMapperConfig;
    function SetDefaultDateTimeKind(AValue: TTomlDateTimeKind): ITomlMapperConfig;
    function SetUseUTCDate(AValue: Boolean): ITomlMapperConfig;
      // when emitting tdkOffsetDateTime, convert local TDateTime to UTC first; default False

    // write shape
    function SetDefaultIncludeMode(AValue: TTomlIncludeMode): ITomlMapperConfig;
    function SetInlineThreshold(AValue: Integer): ITomlMapperConfig;
    function SetEmitComments(AValue: Boolean): ITomlMapperConfig;
    function SetPrettyPrint(AValue: Boolean): ITomlMapperConfig;

    // read shape
    function SetAutoCreate(AValue: Boolean): ITomlMapperConfig;
    function SetStrictTypes(AValue: Boolean): ITomlMapperConfig;
    function SetIgnoreUnknownKeys(AValue: Boolean): ITomlMapperConfig;

    // errors
    function SetErrorMode(AValue: TTomlErrorMode): ITomlMapperConfig;
    function SetRaiseExceptions(AValue: Boolean): ITomlMapperConfig;  // legacy alias

    // extensibility
    function RegisterSerializer(AClass: TTomlCustomSerializerClass): ITomlMapperConfig;
    function RegisterFactory(AClass: TTomlFactoryClass): ITomlMapperConfig;

    // per-type overrides
    function ForClass<T: class>: ITomlMapperConfigType;
    function ForRecord<T: record>: ITomlMapperConfigType;
  end;

  TTomlMapperConfig = class(TInterfacedObject, ITomlMapperConfig)
    class function Default: ITomlMapperConfig;
    class function Strict: ITomlMapperConfig;
    class function Compact: ITomlMapperConfig;
    class function Pascal: ITomlMapperConfig;
    class function Snake: ITomlMapperConfig;
    class function Camel: ITomlMapperConfig;
    class function Kebab: ITomlMapperConfig;
    class function ScreamingSnake: ITomlMapperConfig;
  end;
```

### 5.1 Defaults (`TTomlMapperConfig.Default`)

Chosen to fit the configuration-file use case out of the box:

- `MemberCase = tmcSnake` — `MaxConnections` → `max_connections`, the dominant TOML convention.
- `IgnoreFieldPrefix = True` — `FUserName` → `user_name` for plain-fields classes.
- `MembersSet = tmsStandardProperties`, `Visibility = [mvPublic, mvPublished]`.
- `DefaultIncludeMode = timNotDefault` — values equal to their type's default are omitted, keeping generated config files small and readable.
- `IgnoreUnknownKeys = True` — schema evolution (new app version reads old config; old app reads new config with extra deprecated keys) is the common case.
- `AutoCreate = True` — nested class members are constructed when their table is present.
- `StrictTypes = False` — best-effort coercion (numeric string ↔ number, `"true"`/`"false"`/0/1 ↔ bool).
- `DefaultDateTimeKind = tdkLocalDateTime`.
- `EmitComments = True`, `PrettyPrint = True`.
- `ErrorMode = temRaise`.
- All bundled RTL custom serializers auto-registered.

The `Strict` preset flips `StrictTypes := True`, `IgnoreUnknownKeys := False`, and keeps `ErrorMode = temRaise`.

## 6. Type mapping

### 6.1 Pascal → TOML

| Pascal type | TOML form (default) | Notes / attribute overrides |
|---|---|---|
| `string`, `WideString`, `UnicodeString` | basic string `"..."` | `[TomlMultiline]` forces `"""..."""` or `'...'` |
| `AnsiString`, `UTF8String` | basic string (UTF-8 normalized) | |
| `Char`, `WideChar` | basic string (length 1) | |
| `ShortInt`…`Int64`, `UInt64` (≤ `Int64.MaxValue`) | integer | `[TomlFormat('hex'\|'oct'\|'bin')]` for `0x`/`0o`/`0b` literals |
| `Single`, `Double`, `Extended`, `Currency` | float | locale-safe via existing `TOMLFormatSettings` |
| `Boolean`, `ByteBool`, `WordBool`, `LongBool` | bool | |
| `TDateTime` | local-datetime | `[TomlOffsetDateTime]` / `[TomlLocalDate]` / `[TomlTimeOnly]` / `DefaultDateTimeKind` override |
| `TDate` | local-date | |
| `TTime` | local-time | |
| `TGUID` | basic string (RTL serializer) | |
| `TBytes`, `array of Byte` | base64 basic string (RTL serializer) | |
| enum | basic string (identifier name) | `[TomlEnumAsInt]` → integer; `[TomlEnumNames(...)]` overrides identifiers |
| `set of Enum` | array of strings | per-item rules follow enum rules |
| record (non-managed) | inline `{...}` if direct field of class, standard `[parent.child]` if nested | `[TomlInline]` forces inline at any depth |
| class | standard table `[parent.child]` | `[TomlInline]` forces inline `{...}` |
| `TArray<T>` of scalar | array of scalar | homogeneous-only (TOML 1.0) — heterogeneous raises |
| `TArray<TClass>` / `TObjectList<T>` | array-of-tables `[[items]]` | `[TomlInline]` → `items = [{...},{...}]` |
| `TArray<record>` | array of inline tables `items = [{...},{...}]` | `[TomlInline]` is the default; no override to `[[items]]` in v1 |
| `TDictionary<string,V>`, `TObjectDictionary<string,V>` | nested table whose keys are dict keys | non-string keys raise |
| `TStringList`, `TStrings` | array of strings (bundled RTL serializer) | string-only |
| `Variant` | inferred at runtime: int / float / bool / string / date | unsupported variant types raise |
| `Nullable<T>` | when null → key omitted; otherwise value of `T` | |
| interface (without factory) | error on read; on write follows underlying object | `[TomlFactory]` provides construction |
| pointer, method-pointer, `TStream`, untyped buffers | unsupported — raise | register a custom serializer to enable |

### 6.2 TOML-specific rules enforced on write

1. **Array homogeneity (TOML 1.0):** mixing types in one array raises `ETomlMapperException`.
2. **String table-keys only:** `TDictionary<Integer, T>` etc. raise. Pascal-string keys are emitted as bare-keys when matching `[A-Za-z0-9_-]+`, otherwise as quoted keys.
3. **No null:** a `nil` class member follows `IncludeMode`. Default (`timNotDefault`) → key omitted. `timAlways` → empty inline table `{}` for class members; raise for scalar fields that cannot represent absence.
4. **Header generation:** the writer builds the `TTOMLTable` tree only; dotted-path header emission and ordering are owned by the existing `TOML.Serializer`.

### 6.3 Read coercions (`StrictTypes = False`)

Numeric string ↔ number, `"true"/"false"/0/1` ↔ bool, single value ↔ one-element array when the target is an array. `StrictTypes = True` makes all of these raise.

## 7. Extensibility

### 7.1 Custom serializer contract

```pascal
type
  ITomlSerializerContext = interface
    function GetConfig: ITomlMapperConfig;
    function WriteValue(const AValue: TValue): TTOMLValue;
    procedure LogError(const AMessage: string);
  end;

  ITomlDeserializerContext = interface
    function GetConfig: ITomlMapperConfig;
    function ReadValue(AToml: TTOMLValue; ARttiType: TRttiType;
                       const AData: TValue): TValue;
    procedure LogError(const AMessage: string);
  end;

  TTomlCustomSerializer = class abstract
  public
    class function GetTargetInfo: PTypeInfo; virtual;
    class function CanHandle(AType: PTypeInfo): Boolean; virtual; abstract;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; virtual; abstract;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; virtual; abstract;
  end;
  TTomlCustomSerializerClass = class of TTomlCustomSerializer;

  TTomlFactory = class abstract
  public
    class function GetTargetInfo: PTypeInfo; virtual; abstract;
    function Build(AType: TRttiType; AToml: TTOMLValue): TObject; virtual; abstract;
  end;
  TTomlFactoryClass = class of TTomlFactory;
```

### 7.2 Resolution order

For each member visited:

1. Member-level `[TomlSerialize(...)]` / `[TomlDeserialize(...)]` (wins unconditionally)
2. Member-level `[TomlFactory(...)]` for class construction during read
3. Class-level `[TomlSerialize(...)]` / `[TomlFactory(...)]` on the declared type
4. Registry lookup by `PTypeInfo` (exact match, then class-hierarchy distance — mirrors Neon's `ClassDistance`)
5. Built-in mapping from §6.1
6. Generic RTTI walk for classes and records

### 7.3 Bundled serializers (`TOML.Mapper.Serializers.RTL`)

- `TTomlStringListSerializer` — `TStringList` / `TStrings` ↔ array of strings
- `TTomlGuidSerializer` — `TGUID` ↔ basic string
- `TTomlBytesSerializer` — `TBytes` ↔ base64 string
- `TTomlNullableSerializer<T>` — `Nullable<T>` ↔ value-or-omitted-key (registered from `TOML.Mapper.Nullables`)
- `TTomlTomlValueSerializer` — pass-through for fields typed as `TTOMLValue` (escape hatch for raw-DOM access)

All bundled serializers are auto-registered into `TTomlMapperConfig.Default`.

## 8. Error handling, lifecycle, threading

### 8.1 Error handling

Two modes via `SetErrorMode`:

- `temRaise` (default): the first issue throws `ETomlMapperException` carrying:
  - `Message` — human-readable description (e.g. `field 'port' expected integer, got string at line 17`)
  - `Path` — dotted breadcrumb (e.g. `database.replicas[2].port`)
  - `InnerException` — original exception when wrapping a custom-serializer failure

- `temCollect`: errors accumulate into `ITomlMapperErrors` (read via `TTomlMapper.GetLastErrors`), processing continues with safe defaults — the offending member is left at its type-default value on read, or omitted on write.

Error categories:

| Category | Trigger |
|---|---|
| Type mismatch | `StrictTypes=True` and incompatible TOML type |
| Unknown key | `IgnoreUnknownKeys=False` and TOML key with no matching member |
| Missing required key | Member decorated `[TomlInclude(timAlways)]` and key absent on read |
| Heterogeneous array | Mixed-type array on write |
| Non-string dict key | `TDictionary<K,V>` with `K <> string` |
| Missing factory | Interface or abstract-class member with no factory |
| Custom serializer failure | Any exception raised inside a `TTomlCustomSerializer` (wrapped with path context) |

### 8.2 Object lifecycle and ownership

**Read path:**

- `TomlToObject<T>` constructs a fresh `T` via its parameterless constructor and returns it. Caller owns it.
- `PopulateFromToml(AObject, ATable)` populates a caller-owned instance. Existing nested-object members are reused if non-`nil`; `AutoCreate` is honored when they are `nil`.
- `TObjectList<T>` is cleared before population; new items are added and owned by the list per its own `OwnsObjects`.
- `TArray<TFoo>` is replaced wholesale; the field's declared ownership decides whether prior instances are freed.
- Auto-created nested objects are tracked; if `temRaise` aborts mid-population, every instance the mapper itself constructed is rolled back (freed). The caller never observes a half-populated graph leaking.

**Write path:**

- `ObjectToToml` returns a fresh `TTOMLTable` owned by the caller (consistent with `ParseTOML`).
- `ObjectToTomlString` and `ObjectToTomlFile` free the intermediate table internally.

### 8.3 Threading

- `TTomlMapper` class methods are thread-safe as long as the `ITomlMapperConfig` passed in is not being mutated concurrently. Configs are intended to be built once at app start and frozen.
- The internal RTTI cache (`PTypeInfo` → resolved member descriptor / serializer binding) is protected by a `TLightweightMRSW`. Most accesses are reads.
- The serializer registry's lookup cache is invalidated on `RegisterSerializer` / `UnregisterSerializer`; reconfiguration at runtime is supported but discouraged.

### 8.4 RTTI cache

Cached per `PTypeInfo`: member list with computed key names (after case conversion), include mode, datetime kind, factory binding, custom serializer binding, getter/setter method bindings. Built lazily on first encounter. Invalidated when `MemberCase`, `IgnoreFieldPrefix`, visibility, members-set, or `IgnoreMembers` change on the config — those are the only inputs that change the resolved descriptor.

## 9. Testing strategy

Test units added in parallel for DUnitX (Delphi 12) and FPCUnit (Free Pascal stub — mapper tests are conditionally compiled out under FPC):

```
tests/
  TestTOML.Mapper.Primitives.pas
  TestTOML.Mapper.Containers.pas
  TestTOML.Mapper.Nested.pas
  TestTOML.Mapper.Inline.pas
  TestTOML.Mapper.Records.pas
  TestTOML.Mapper.Attributes.pas
  TestTOML.Mapper.Enums.pas
  TestTOML.Mapper.DateTime.pas
  TestTOML.Mapper.Comments.pas
  TestTOML.Mapper.Naming.pas
  TestTOML.Mapper.Nullables.pas
  TestTOML.Mapper.CustomSerializers.pas
  TestTOML.Mapper.Factories.pas
  TestTOML.Mapper.Errors.pas
  TestTOML.Mapper.Roundtrip.pas
  TestTOML.Mapper.RealWorldConfig.pas
  TestTOML.Mapper.Lifecycle.pas
```

Coverage gates (enforced by tests, not aspirational):

- Every attribute appears in at least one positive and one negative test.
- Every type-mapping row in §6.1 has a dedicated round-trip test.
- Every config setter has at least one test that proves it takes effect.
- Every distinct `ETomlMapperException` message is reached by at least one test.
- The rollback invariant: a `temRaise` failure mid-population leaks zero auto-created instances (asserted via `ReportMemoryLeaksOnShutdown` / heap-statistics deltas).

Fixtures: `tests/fixtures/mapper/` with paired `.toml` and golden `.txt` outputs. Round-trip tests parse → map → unmap → serialize → byte-compare, with comment-preservation expectations made explicit per-fixture.

## 10. Documentation

All documentation lives in the existing `README.md`. New sections:

- **Object Serialization** — 4-line elevator example (define class, decorate, call `TomlFileToObject<T>`).
- **Worked Example** — a complete application-config class with nested sections, lists, enums, and comments, showing decorated source and the resulting TOML side by side.
- **Attribute Reference** — one row per attribute with one-line semantics and a link to the worked example.
- **Configuration Cheatsheet** — Default/Snake/Camel/Strict presets and what each sets.
- **Migrating from manual `TTOMLTable` traversal** — before/after of a typical config-loading function.
- **Extending the Mapper** — writing a custom serializer or factory with a short worked example.
- **Limits** — explicit list of unsupported scenarios (heterogeneous polymorphic arrays, non-string dict keys, `TStream`/pointer/method-pointer without custom serializer, FPC).

## 11. Implementation phases

Each phase ends with a green test suite and is independently mergeable. The configuration-file deserialization use case is fully usable at the end of Phase 3.

### Phase 1 — Foundations

- `TOML.Mapper.Types` — enums, interfaces, exception class with `Path`, error collector
- `TOML.Mapper.Attributes` — every attribute class declared (no consumers yet)
- `TOML.Mapper.Config` + presets
- `TOML.Mapper.RTTI` — case conversion, member walker, attribute lookup, MRSW-protected RTTI cache
- Unit tests for case conversion, attribute discovery, config builders

### Phase 2 — Write path (scalars + flat classes)

- `TOML.Mapper.Writer` covering primitives, strings (including multiline), all four datetime kinds, enums (string/int/names), arrays of primitives, flat classes with `[TomlProperty]`/`[TomlIgnore]`/`[TomlInclude]`/`[TomlComment]`/`[TomlMultiline]`/`[TomlFormat]`
- `TTomlMapper.ObjectToToml` / `ObjectToTomlString` / `ObjectToTomlFile`
- Suites: Primitives, Naming, Enums, DateTime, Comments

### Phase 3 — Read path + lifecycle entry point

- `TOML.Mapper.Reader` mirroring Phase 2 surface
- `TomlToObject<T>`, `TomlFileToObject<T>`, `PopulateFromToml`, `PopulateFromTomlFile`
- `AutoCreate`, `IgnoreUnknownKeys`, `StrictTypes`, rollback-on-failure tracking
- **End of Phase 3: the config-loading use case is fully usable for flat schemas.**

### Phase 4 — Nesting & containers

- Writer + reader for nested classes (standard `[parent.child]` + `[TomlInline]`), records (inline + standard)
- `TArray<T>` / `TObjectList<T>` / `TArray<record>` — array-of-tables and array-of-inline-tables
- `TDictionary<string,V>` / `TObjectDictionary<string,V>`
- Suites: Nested, Inline, Containers, Records

### Phase 5 — Extensibility

- `TTomlCustomSerializer` base, registry with `ClassDistance` resolution, context interfaces
- Bundled `Serializers.RTL`: `TStringList`/`TStrings`, `TGUID`, `TBytes`/base64, pass-through `TTOMLValue`
- `TTomlFactory` + `[TomlFactory]`/`[TomlItemFactory]` + interface-field support
- `TomlCreatorAttribute` / `TomlInjectAttribute` / setter/getter method bindings
- Suites: CustomSerializers, Factories

### Phase 6 — Nullables & advanced

- `TOML.Mapper.Nullables` (`Nullable<T>` record) + auto-registered serializer
- `Variant` runtime-typed support
- Error mode `temCollect`, `ITomlMapperErrors`, structured path reporting on every failure
- Suites: Nullables, Errors, Lifecycle

### Phase 7 — Round-trip & real-world fixture

- Roundtrip and RealWorldConfig suites with a large config fixture
- Performance pass (RTTI cache hit measurement, large-file load benchmark)
- README sections (object serialization elevator, attribute reference, configuration cheatsheet, migration, extending)
- CHANGELOG entry, version bump to **1.4.0**

## 12. Open questions

None at design-approval time. Items deferred to implementation:

- Exact format of the `Path` breadcrumb for array-of-tables vs. inline arrays (will be settled during Phase 6 when error reporting solidifies).
- Whether to expose the RTTI cache statistics (hit rate, size) as a diagnostic API; deferred until the Phase 7 performance pass shows it's worth surfacing.
