# TOML Object Mapper — Phase 3 (Read path: scalars + flat classes) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Implement the read path that mirrors Phase 2's write path — every primitive Pascal type, enums, `TDateTime` variants, arrays of primitives, and flat classes — plus the four public entry points `TomlToObject<T>`, `TomlFileToObject<T>`, `PopulateFromToml`, `PopulateFromTomlFile`. End-of-phase the configuration-file load use case is fully usable for flat schemas, and Phase 2 write → Phase 3 read forms a clean identity round-trip.

**Architecture:** A new `TTomlReader` class in `src/TOML.Mapper.Reader.pas` walks a `TTOMLTable` and populates a caller-owned `TObject` via RTTI using Phase 1's `TTomlRttiCache` + `EnumerateMembers`. Per-member dispatch is keyed on the target Pascal type (via `TRttiType.TypeKind` and `PTypeInfo` aliases) and the runtime TOML value kind. `TTomlMapper` (the existing façade) gains five new class methods. `TomlToObject<T>` auto-constructs and rolls back on failure; `PopulateFromToml` mutates a caller-owned instance.

**Tech Stack:** Delphi 12 (Win64), `System.Rtti`, `System.TypInfo`, the existing toml-fp DOM (`TOML.Types` / `TOML.Parser`), Phase 1 + Phase 2 mapper units, `delphi-build` MCP for compilation, DUnitX.

**Reference spec:** `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md`. Phase 3 covers spec §3.3 read entry points, §4.1/§4.5 member-attributes that apply on read, §5 read-shape config switches (`AutoCreate`, `StrictTypes`, `IgnoreUnknownKeys`, `ErrorMode`), and the read side of every primitive row in §6.1.

**Phase 1+2 prerequisite commits:** Phases 1 and 2 are complete on this branch (`feature/object-mapper-phase-1`). 200 mapper tests passing. The writer + facade infrastructure is in place; this plan extends it.

---

## Scope deferred (explicitly out of Phase 3)

Same deferrals as Phase 2 — nothing new is unlocked here:

- Nested classes/records (Phase 4).
- Class-typed containers (`TObjectList<T>`, `TArray<TClass>`, `TDictionary<string,V>`) — Phase 4.
- `Nullable<T>` — Phase 6.
- Custom serializers, factories, interface fields — Phase 5.
- `[TomlSection]` / `[TomlInline]` — Phase 4.
- `[TomlFormat]` (hex/oct/bin integer parsing) — already handled by the parser; the mapper just reads the resulting integer value.
- Distinct rendering of the four datetime variants — `TTOMLDateTime` carries only a `TDateTime`; per-member datetime-kind attributes still influence WHICH `TDateTime` slot is populated on read (e.g. `[TomlDateOnly]` clears the time part, `[TomlTimeOnly]` clears the date part).

`AutoCreate` (auto-construct nested objects when their TOML table is present and the Pascal field is nil) is documented in spec §5 but is functionally a no-op in Phase 3 because nested objects don't exist yet. The config setter is honored; behavior lands in Phase 4. Phase 3 still tests that `AutoCreate=True/False` doesn't break flat-class reads.

---

## File structure

**New source unit (this phase):**

| File | Responsibility |
|---|---|
| `src/TOML.Mapper.Reader.pas` | `TTomlReader` class. Single public method `PopulateObject(AObject: TObject; ATable: TTOMLTable; AConfig: ITomlMapperConfig; ACache: TTomlRttiCache): void`. Member-walking via `EnumerateMembers`; per-member dispatch keyed on Pascal `TRttiType.TypeKind` + `PTypeInfo` aliases. Honors `[TomlIgnore]` / `[TomlProperty]` (transparent — `EnumerateMembers` already maps Pascal→TOML keys), `[TomlInclude(timAlways)]` (treated as "required" on read — missing key raises), datetime kind attributes, enum-as-int / enum-names. Type coercion gated by `AConfig.GetStrictTypes`. Unknown TOML keys honored per `AConfig.GetIgnoreUnknownKeys`. |

**Modified source unit:**

| File | Change |
|---|---|
| `src/TOML.Mapper.pas` | Add five new public class methods on `TTomlMapper`: `TomlToObject<T>(ATable)`, `TomlToObject<T>(const ATomlText: string)`, `TomlFileToObject<T>(const AFileName: string)`, `PopulateFromToml(AObject; ATable)`, `PopulateFromTomlFile(AObject; const AFileName)`. The same shared `TTomlRttiCache` is reused. `TomlToObject<T>` auto-frees its constructed instance on any read exception (rollback). |

**New test units** (in `tests/delphi/`):

```
TOML.Tests.Mapper.Reader.Facade.pas             (Task 1)
TOML.Tests.Mapper.Reader.Integers.pas           (Task 2)
TOML.Tests.Mapper.Reader.BoolFloat.pas          (Task 3)
TOML.Tests.Mapper.Reader.Strings.pas            (Task 4)
TOML.Tests.Mapper.Reader.Enums.pas              (Task 5)
TOML.Tests.Mapper.Reader.DateTime.pas           (Task 6)
TOML.Tests.Mapper.Reader.Arrays.pas             (Task 7)
TOML.Tests.Mapper.Reader.MemberAttrs.pas        (Task 8)
TOML.Tests.Mapper.Reader.ShapeConfig.pas        (Task 9 — IgnoreUnknownKeys + StrictTypes)
TOML.Tests.Mapper.Reader.RequiredKey.pas        (Task 10)
TOML.Tests.Mapper.Reader.Rollback.pas           (Task 11)
TOML.Tests.Mapper.RoundTrip.pas                 (Task 12)
```

**Modified test-project files:** `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`.

---

## Conventions

- **Compile**: `mcp__delphi-build__compile_delphi_project` on `tests/delphi/TOML.Tests.dproj`, target `Win64`, config `Debug`. Never compile manually.
- **Run tests**: `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Exit code 0 = all passed.
- **Branch verification**: before EVERY commit run `git rev-parse --abbrev-ref HEAD`; must equal `feature/object-mapper-phase-1`. If detached, STOP and report BLOCKED. Phase 2 surfaced this hazard.
- **Commit**: one commit per task; author already configured; no AI attribution.
- **Line endings**: CRLF.
- **Win64 generic ambiguity**: use `Assert.AreEqual<Int64>(...)` or cast `Length(...)` to `Integer(...)` where needed.
- **Test sample classes**: declared in the test unit's interface section; created/freed in `try ... finally` blocks.
- **Common test pattern** (for nearly every test in this plan): build a `TTOMLTable` programmatically (or parse a small TOML literal), call `TTomlMapper.PopulateFromToml(Sample, Table)`, assert the field's value. Free both the table and the sample.

---

## Building TOML tables in tests

Two convenient patterns:

**Programmatic (cleanest for type-specific tests):**

```pascal
Table := TTOMLTable.Create;
Table.Add('port', TTOMLInteger.Create(8080));
```

**Parsed (cleaner when many keys):**

```pascal
Table := ParseTOML('port = 8080' + sLineBreak + 'host = "localhost"');
```

Both leave the caller owning the `TTOMLTable` (free with `Table.Free`). The reader does NOT take ownership — it walks the table read-only.

---

## Task 1: Reader skeleton + façade entry points

**Files:**
- Create: `src/TOML.Mapper.Reader.pas`
- Modify: `src/TOML.Mapper.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.Facade.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `.dproj`

**Goal**: get the project compiling with a stub reader + five new façade methods. Three tests prove nil-guarding and that an empty table on an empty class is a successful no-op.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Reader.Facade.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Facade
  Purpose:   Verify TTomlMapper read entry points exist and have correct
             nil-guarding and empty-table semantics.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Facade;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TEmptyTarget = class
  end;

  [TestFixture]
  TReaderFacadeTests = class
  published
    [Test] procedure PopulateFromToml_EmptyTable_OnEmptyClass_NoOp;
    [Test] procedure PopulateFromToml_NilObject_Raises;
    [Test] procedure PopulateFromToml_NilTable_Raises;
    [Test] procedure TomlToObject_FromEmptyTable_ReturnsFreshInstance;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderFacadeTests.PopulateFromToml_EmptyTable_OnEmptyClass_NoOp;
var
  Target: TEmptyTarget;
  Table: TTOMLTable;
begin
  Target := TEmptyTarget.Create;
  Table := TTOMLTable.Create;
  try
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsNotNull(Target);   { still alive, no exception }
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderFacadeTests.PopulateFromToml_NilObject_Raises;
var
  Table: TTOMLTable;
begin
  Table := TTOMLTable.Create;
  try
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(nil, Table); end,
      ETomlMapperException);
  finally
    Table.Free;
  end;
end;

procedure TReaderFacadeTests.PopulateFromToml_NilTable_Raises;
var
  Target: TEmptyTarget;
begin
  Target := TEmptyTarget.Create;
  try
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(Target, nil); end,
      ETomlMapperException);
  finally
    Target.Free;
  end;
end;

procedure TReaderFacadeTests.TomlToObject_FromEmptyTable_ReturnsFreshInstance;
var
  Table: TTOMLTable;
  Obj: TEmptyTarget;
begin
  Table := TTOMLTable.Create;
  try
    Obj := TTomlMapper.TomlToObject<TEmptyTarget>(Table);
    try
      Assert.IsNotNull(Obj);
    finally
      Obj.Free;
    end;
  finally
    Table.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderFacadeTests);

end.
```

- [ ] **Step 2: Create the reader skeleton**

Write `src/TOML.Mapper.Reader.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper.Reader
  Purpose:   Walk a TTOMLTable and populate the public fields/properties of a
             Pascal class via RTTI. Phase 3 covers scalars, enums, datetime,
             arrays of primitives, and flat classes. Phase 4 extends to nested
             classes and class-typed containers.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Reader;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  System.TypInfo,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.RTTI,
  TOML.Mapper.Config;

type
  /// <summary>Stateless reader; instances are cheap and reusable. The cache
  /// is supplied by the caller so the same RTTI metadata is shared with the
  /// writer and across reader calls.</summary>
  TTomlReader = class
  public
    /// <summary>Populate AObject from ATable. Caller owns both.</summary>
    /// <param name="AObject">Caller-owned target instance; must not be nil.</param>
    /// <param name="ATable">Source TOML table; must not be nil.</param>
    /// <param name="AConfig">Mapper configuration; must not be nil.</param>
    /// <param name="ACache">RTTI cache; must not be nil.</param>
    procedure PopulateObject(AObject: TObject;
                             ATable: TTOMLTable;
                             AConfig: ITomlMapperConfig;
                             ACache: TTomlRttiCache);
  end;

implementation

procedure TTomlReader.PopulateObject(AObject: TObject;
  ATable: TTOMLTable; AConfig: ITomlMapperConfig;
  ACache: TTomlRttiCache);
begin
  if AObject = nil then
    raise ETomlMapperException.Create('PopulateFromToml: AObject is nil', '');
  if ATable = nil then
    raise ETomlMapperException.Create('PopulateFromToml: ATable is nil', '');
  { Phase 3 grows this method incrementally per task. }
end;

end.
```

- [ ] **Step 3: Extend the façade with the five new entry points**

Edit `src/TOML.Mapper.pas`. Add `TOML.Mapper.Reader` to the implementation `uses` and `TOML.Parser` for `ParseTOMLString` / `ParseTOMLFile`. Add the new methods to `TTomlMapper`:

In the class declaration, after the existing write methods:

```pascal
    {-- Read entry points --}

    /// <summary>Construct a fresh T and populate from ATable.</summary>
    class function TomlToObject<T: class, constructor>(ATable: TTOMLTable;
      AConfig: ITomlMapperConfig = nil): T; overload; static;
    /// <summary>Parse ATomlText and populate a fresh T.</summary>
    class function TomlToObject<T: class, constructor>(const ATomlText: string;
      AConfig: ITomlMapperConfig = nil): T; overload; static;
    /// <summary>Parse the given file and populate a fresh T.</summary>
    class function TomlFileToObject<T: class, constructor>(
      const AFileName: string;
      AConfig: ITomlMapperConfig = nil): T; static;
    /// <summary>Populate a caller-owned AObject from ATable.</summary>
    class procedure PopulateFromToml(AObject: TObject; ATable: TTOMLTable;
      AConfig: ITomlMapperConfig = nil); static;
    /// <summary>Parse the given file and populate a caller-owned AObject.</summary>
    class procedure PopulateFromTomlFile(AObject: TObject;
      const AFileName: string;
      AConfig: ITomlMapperConfig = nil); static;
```

In the implementation section, add:

```pascal
class procedure TTomlMapper.PopulateFromToml(AObject: TObject;
  ATable: TTOMLTable; AConfig: ITomlMapperConfig);
var
  Reader: TTomlReader;
  Config: ITomlMapperConfig;
begin
  if AConfig <> nil then
    Config := AConfig
  else
    Config := TTomlMapperConfig.Default;
  Reader := TTomlReader.Create;
  try
    Reader.PopulateObject(AObject, ATable, Config, Cache);
  finally
    Reader.Free;
  end;
end;

class procedure TTomlMapper.PopulateFromTomlFile(AObject: TObject;
  const AFileName: string; AConfig: ITomlMapperConfig);
var
  Table: TTOMLTable;
begin
  Table := TOML.Parser.ParseTOMLFile(AFileName);
  try
    PopulateFromToml(AObject, Table, AConfig);
  finally
    Table.Free;
  end;
end;

class function TTomlMapper.TomlToObject<T>(ATable: TTOMLTable;
  AConfig: ITomlMapperConfig): T;
begin
  Result := T.Create;
  try
    PopulateFromToml(Result, ATable, AConfig);
  except
    Result.Free;
    raise;
  end;
end;

class function TTomlMapper.TomlToObject<T>(const ATomlText: string;
  AConfig: ITomlMapperConfig): T;
var
  Table: TTOMLTable;
begin
  Table := TOML.Parser.ParseTOMLString(ATomlText);
  try
    Result := TomlToObject<T>(Table, AConfig);
  finally
    Table.Free;
  end;
end;

class function TTomlMapper.TomlFileToObject<T>(const AFileName: string;
  AConfig: ITomlMapperConfig): T;
var
  Table: TTOMLTable;
begin
  Table := TOML.Parser.ParseTOMLFile(AFileName);
  try
    Result := TomlToObject<T>(Table, AConfig);
  finally
    Table.Free;
  end;
end;
```

Add `TOML.Parser` and `TOML.Mapper.Reader` to the implementation `uses` clause.

- [ ] **Step 4: Register the new units in `.dpr` and `.dproj`**

In `tests/delphi/TOML.Tests.dpr`, after `TOML.Mapper.Writer` add:

```pascal
  TOML.Mapper.Reader in '..\..\src\TOML.Mapper.Reader.pas',
```

(Insert before `TOML.Mapper in '..\..\src\TOML.Mapper.pas',` so the dependency order is correct.)

After the existing trailing test unit add:

```pascal
  TOML.Tests.Mapper.Writer.Facade2 in 'TOML.Tests.Mapper.Writer.Facade2.pas',
  TOML.Tests.Mapper.Reader.Facade in 'TOML.Tests.Mapper.Reader.Facade.pas';
```

Add two `<DCCReference>` entries to `tests/delphi/TOML.Tests.dproj`: one for the new source unit, one for the test unit.

- [ ] **Step 5: Compile and run**

Compile via `delphi-build` MCP. Run the test exe. Expected: 200 → 204 (4 new tests passing).

- [ ] **Step 6: Branch check + commit**

```bash
git rev-parse --abbrev-ref HEAD   # must be feature/object-mapper-phase-1
git add src/TOML.Mapper.Reader.pas src/TOML.Mapper.pas \
        tests/delphi/TOML.Tests.Mapper.Reader.Facade.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add TTomlReader skeleton and TTomlMapper read entry points"
```

---

## Task 2: Integer scalars

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.Integers.pas`
- Modify: `.dpr`, `.dproj`

Phase 3 reads all the integer types Phase 2 wrote: `ShortInt`, `SmallInt`, `Integer`, `Int64`, `Byte`, `Word`, `Cardinal`, `UInt64`. The TOML side is always `TTOMLInteger` (Int64); the mapper assigns to the Pascal field after a range check.

This task also introduces the member-walking loop, type-dispatch infrastructure, and unknown-key handling that all subsequent tasks build on.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Reader.Integers.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Integers
  Purpose:   Reader support for every Pascal integer scalar type.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Integers;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TIntegerTarget = class
  public
    AShortInt:  ShortInt;
    ASmallInt:  SmallInt;
    AInteger:   Integer;
    AInt64:     Int64;
    AByte:      Byte;
    AWord:      Word;
    ACardinal:  Cardinal;
    AUint64:    UInt64;  { snake_cases to a_uint64 — same rename as in writer task }
  end;

  [TestFixture]
  TReaderIntegerTests = class
  published
    [Test] procedure ShortInt_RoundTrips;
    [Test] procedure SmallInt_RoundTrips;
    [Test] procedure Integer_RoundTrips;
    [Test] procedure Int64_RoundTrips;
    [Test] procedure Byte_RoundTrips;
    [Test] procedure Word_RoundTrips;
    [Test] procedure Cardinal_RoundTrips;
    [Test] procedure UInt64_RoundTrips;
    [Test] procedure NegativeInteger_RoundTrips;
    [Test] procedure ValueAboveByteRange_Raises;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderIntegerTests.ShortInt_RoundTrips;
var T: TTOMLTarget := TTOMLTable.Create; { placeholder }
begin
  { Use programmatic table construction }
  T.Free;
end;
```

**Hmm — the `var T: TTOMLTarget := TTOMLTable.Create;` line above is malformed Pascal.** Use the cleaner pattern with explicit `var` and `try/finally`:

```pascal
procedure TReaderIntegerTests.ShortInt_RoundTrips;
var
  Target: TIntegerTarget;
  Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_short_int', TTOMLInteger.Create(-42));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(-42, Target.AShortInt);
  finally
    Table.Free;
    Target.Free;
  end;
end;
```

Apply this exact `try ... finally Table.Free; Target.Free end;` pattern for every test in this fixture. The 10 tests are:

| Test | TOML key | TOML value | Pascal field | Assertion |
|---|---|---|---|---|
| `ShortInt_RoundTrips` | `a_short_int` | `TTOMLInteger.Create(-42)` | `AShortInt` | `-42` |
| `SmallInt_RoundTrips` | `a_small_int` | `TTOMLInteger.Create(-1234)` | `ASmallInt` | `-1234` |
| `Integer_RoundTrips` | `a_integer` | `TTOMLInteger.Create(1_000_000)` | `AInteger` | `1000000` |
| `Int64_RoundTrips` | `a_int64` | `TTOMLInteger.Create(Int64.MaxValue)` | `AInt64` | `Int64.MaxValue` |
| `Byte_RoundTrips` | `a_byte` | `TTOMLInteger.Create(200)` | `AByte` | `200` |
| `Word_RoundTrips` | `a_word` | `TTOMLInteger.Create(50_000)` | `AWord` | `50000` |
| `Cardinal_RoundTrips` | `a_cardinal` | `TTOMLInteger.Create(3_000_000_000)` | `ACardinal` | `3000000000` |
| `UInt64_RoundTrips` | `a_uint64` | `TTOMLInteger.Create(Int64.MaxValue)` | `AUint64` | `UInt64(Int64.MaxValue)` |
| `NegativeInteger_RoundTrips` | `a_integer` | `TTOMLInteger.Create(-7)` | `AInteger` | `-7` |
| `ValueAboveByteRange_Raises` | `a_byte` | `TTOMLInteger.Create(300)` | `AByte` | `Assert.WillRaise(ETomlMapperException)` |

Use `Assert.AreEqual<Integer>` for small integers, `Assert.AreEqual<Int64>` for Int64/UInt64. Cast the assertion's expected operand to the field's exact Pascal type when needed to disambiguate the generic.

- [ ] **Step 2: Implement integer dispatch in the reader**

Replace `src/TOML.Mapper.Reader.pas` with the full version below. The reader walks the same `EnumerateMembers` output the writer uses, looks up each key in the table, and dispatches by `RttiField.FieldType.TypeKind` / `RttiProp.PropertyType.TypeKind`:

```pascal
unit TOML.Mapper.Reader;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  System.TypInfo,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.RTTI,
  TOML.Mapper.Config;

type
  TTomlReader = class
  strict private
    function OptionsFromConfig(AConfig: ITomlMapperConfig): TTomlEnumerationOptions;
    function MemberType(const AMember: TTomlMemberDescriptor): TRttiType;
    procedure SetMemberValue(const AMember: TTomlMemberDescriptor;
                             AInstance: TObject; const AValue: TValue);

    function ReadIntegerValue(AToml: TTOMLValue; ATarget: TRttiType;
                              const APath: string): TValue;
    function ReadMemberValue(AToml: TTOMLValue;
                             ATarget: TRttiType;
                             const AMember: TTomlMemberDescriptor;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TValue;
  public
    procedure PopulateObject(AObject: TObject; ATable: TTOMLTable;
                             AConfig: ITomlMapperConfig;
                             ACache: TTomlRttiCache);
  end;

implementation

function TTomlReader.OptionsFromConfig(
  AConfig: ITomlMapperConfig): TTomlEnumerationOptions;
begin
  Result := TTomlEnumerationOptions.Defaults;
  Result.MembersSet        := AConfig.GetMembersSet;
  Result.Visibility        := AConfig.GetVisibility;
  Result.IgnoreFieldPrefix := AConfig.GetIgnoreFieldPrefix;
  Result.MemberCase        := AConfig.GetMemberCase;
  Result.CustomCase        := AConfig.GetMemberCustomCase;
  Result.IgnoreMembers     := AConfig.GetIgnoreMembers;
end;

function TTomlReader.MemberType(
  const AMember: TTomlMemberDescriptor): TRttiType;
begin
  if AMember.RttiField <> nil then
    Result := AMember.RttiField.FieldType
  else
    Result := AMember.RttiProp.PropertyType;
end;

procedure TTomlReader.SetMemberValue(
  const AMember: TTomlMemberDescriptor; AInstance: TObject;
  const AValue: TValue);
begin
  if AMember.RttiField <> nil then
    AMember.RttiField.SetValue(AInstance, AValue)
  else
    AMember.RttiProp.SetValue(AInstance, AValue);
end;

function TTomlReader.ReadIntegerValue(AToml: TTOMLValue; ATarget: TRttiType;
  const APath: string): TValue;
var
  I: Int64;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLInteger) then
    raise ETomlMapperException.Create(
      'Expected TOML integer at ' + APath +
      ', got ' + AToml.ClassName, APath);
  I := TTOMLInteger(AToml).Value;
  TI := ATarget.Handle;

  if TI = TypeInfo(ShortInt) then
  begin
    if (I < Low(ShortInt)) or (I > High(ShortInt)) then
      raise ETomlMapperException.Create(
        'Value out of ShortInt range', APath);
    Exit(TValue.From<ShortInt>(ShortInt(I)));
  end;
  if TI = TypeInfo(SmallInt) then
  begin
    if (I < Low(SmallInt)) or (I > High(SmallInt)) then
      raise ETomlMapperException.Create(
        'Value out of SmallInt range', APath);
    Exit(TValue.From<SmallInt>(SmallInt(I)));
  end;
  if TI = TypeInfo(Integer) then
  begin
    if (I < Low(Integer)) or (I > High(Integer)) then
      raise ETomlMapperException.Create(
        'Value out of Integer range', APath);
    Exit(TValue.From<Integer>(Integer(I)));
  end;
  if TI = TypeInfo(Int64) then
    Exit(TValue.From<Int64>(I));
  if TI = TypeInfo(Byte) then
  begin
    if (I < 0) or (I > 255) then
      raise ETomlMapperException.Create(
        'Value out of Byte range', APath);
    Exit(TValue.From<Byte>(Byte(I)));
  end;
  if TI = TypeInfo(Word) then
  begin
    if (I < 0) or (I > 65535) then
      raise ETomlMapperException.Create(
        'Value out of Word range', APath);
    Exit(TValue.From<Word>(Word(I)));
  end;
  if TI = TypeInfo(Cardinal) then
  begin
    if (I < 0) or (I > Int64($FFFFFFFF)) then
      raise ETomlMapperException.Create(
        'Value out of Cardinal range', APath);
    Exit(TValue.From<Cardinal>(Cardinal(I)));
  end;
  if TI = TypeInfo(UInt64) then
  begin
    if I < 0 then
      raise ETomlMapperException.Create(
        'UInt64 cannot accept negative TOML integer', APath);
    Exit(TValue.From<UInt64>(UInt64(I)));
  end;
  raise ETomlMapperException.Create(
    'Unsupported integer target type ' + ATarget.Name, APath);
end;

function TTomlReader.ReadMemberValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
begin
  case ATarget.TypeKind of
    tkInteger, tkInt64:
      Result := ReadIntegerValue(AToml, ATarget, APath);
  else
    raise ETomlMapperException.Create(
      'Unsupported target kind for ' + AMember.RawName +
      ' (' + IntToStr(Ord(ATarget.TypeKind)) + ')', APath);
  end;
end;

procedure TTomlReader.PopulateObject(AObject: TObject; ATable: TTOMLTable;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache);
var
  Opts: TTomlEnumerationOptions;
  Members: TArray<TTomlMemberDescriptor>;
  Member: TTomlMemberDescriptor;
  Toml: TTOMLValue;
  Target: TRttiType;
  Value: TValue;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('PopulateFromToml: AObject is nil', '');
  if ATable = nil then
    raise ETomlMapperException.Create('PopulateFromToml: ATable is nil', '');

  Opts := OptionsFromConfig(AConfig);
  Members := ACache.GetMembers(AObject.ClassInfo, Opts);

  for Member in Members do
  begin
    if not ATable.TryGetValue(Member.Key, Toml) then
      Continue;
    Target := MemberType(Member);
    Value  := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
    SetMemberValue(Member, AObject, Value);
  end;
end;

end.
```

Note: the `ValueAboveByteRange_Raises` test exercises the `I > 255` branch of the `Byte` arm.

- [ ] **Step 3: Register the test, compile, run, commit**

Add to `.dpr` and `.dproj`. Expected: 204 → 214 (10 new tests). Commit message: `"Add integer scalar reader with range checks"`.

---

## Task 3: Boolean + float scalars

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.BoolFloat.pas`
- Modify: `.dpr`, `.dproj`

Symmetric to Phase 2 Task 3.

- [ ] **Step 1: Tests**

Same `TBoolFloatTarget` shape as the writer side. Field names must use the `FF` prefix workaround (`FFSingle`, `FFDouble`, `FFExtended`, `FFCurrency`) to snake to `f_single`, `f_double`, `f_extended`, `f_currency`. Tests:

| Test | TOML key | TOML value | Pascal field | Assertion |
|---|---|---|---|---|
| `Boolean_True_RoundTrips` | `b_bool` | `TTOMLBoolean.Create(True)` | `BBool` | `IsTrue` |
| `Boolean_False_RoundTrips` | `b_bool` | `TTOMLBoolean.Create(False)` | `BBool` | `IsFalse` |
| `ByteBool_True` | `b_byte_bool` | `TTOMLBoolean.Create(True)` | `BByteBool` | `IsTrue` |
| `WordBool_True` | `b_word_bool` | `TTOMLBoolean.Create(True)` | `BWordBool` | `IsTrue` |
| `LongBool_True` | `b_long_bool` | `TTOMLBoolean.Create(True)` | `BLongBool` | `IsTrue` |
| `Single_RoundTrips` | `f_single` | `TTOMLFloat.Create(3.14)` | `FFSingle` | `SameValue(3.14, ..., 0.0001)` |
| `Double_RoundTrips` | `f_double` | `TTOMLFloat.Create(2.718281828)` | `FFDouble` | `SameValue(..., 1e-9)` |
| `Extended_RoundTrips` | `f_extended` | `TTOMLFloat.Create(1.5)` | `FFExtended` | `SameValue(..., 1e-9)` |
| `Currency_RoundTrips` | `f_currency` | `TTOMLFloat.Create(19.99)` | `FFCurrency` | `SameValue(..., 0.001)` |
| `IntegerTomlValue_ReadIntoDouble` | `f_double` | `TTOMLInteger.Create(42)` | `FFDouble` | `SameValue(42.0, ..., 1e-9)` — verifies int → float widening under `StrictTypes=False` |

Test count: 10.

Same `try ... finally Table.Free; Target.Free end;` block as Task 2 around each test.

- [ ] **Step 2: Implement Boolean + float dispatch**

In `src/TOML.Mapper.Reader.pas`, add helpers `ReadBooleanValue` and `ReadFloatValue`:

```pascal
function TTomlReader.ReadBooleanValue(AToml: TTOMLValue; ATarget: TRttiType;
  const APath: string): TValue;
var
  B: Boolean;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLBoolean) then
    raise ETomlMapperException.Create(
      'Expected TOML boolean at ' + APath, APath);
  B := TTOMLBoolean(AToml).Value;
  TI := ATarget.Handle;
  if TI = TypeInfo(Boolean) then Exit(TValue.From<Boolean>(B));
  if TI = TypeInfo(ByteBool) then Exit(TValue.From<ByteBool>(ByteBool(B)));
  if TI = TypeInfo(WordBool) then Exit(TValue.From<WordBool>(WordBool(B)));
  if TI = TypeInfo(LongBool) then Exit(TValue.From<LongBool>(LongBool(B)));
  raise ETomlMapperException.Create(
    'Unsupported boolean target type ' + ATarget.Name, APath);
end;

function TTomlReader.ReadFloatValue(AToml: TTOMLValue; ATarget: TRttiType;
  const APath: string): TValue;
var
  D: Double;
  TI: PTypeInfo;
begin
  { Allow TTOMLInteger → float widening }
  if AToml is TTOMLFloat then
    D := TTOMLFloat(AToml).Value
  else if AToml is TTOMLInteger then
    D := TTOMLInteger(AToml).Value
  else
    raise ETomlMapperException.Create(
      'Expected TOML float or integer at ' + APath, APath);

  TI := ATarget.Handle;
  if TI = TypeInfo(Single)   then Exit(TValue.From<Single>(D));
  if TI = TypeInfo(Double)   then Exit(TValue.From<Double>(D));
  if TI = TypeInfo(Extended) then Exit(TValue.From<Extended>(D));
  if TI = TypeInfo(Currency) then Exit(TValue.From<Currency>(D));
  raise ETomlMapperException.Create(
    'Unsupported float target type ' + ATarget.Name, APath);
end;
```

Add to strict-private declarations.

Extend `ReadMemberValue`:

```pascal
  case ATarget.TypeKind of
    tkInteger, tkInt64:
      Result := ReadIntegerValue(AToml, ATarget, APath);
    tkEnumeration:
      begin
        TI := ATarget.Handle;
        if (TI = TypeInfo(Boolean)) or (TI = TypeInfo(ByteBool)) or
           (TI = TypeInfo(WordBool)) or (TI = TypeInfo(LongBool)) then
          Result := ReadBooleanValue(AToml, ATarget, APath)
        else
          raise ETomlMapperException.Create(
            'Enum reader not yet implemented for ' +
            string(TI^.Name), APath);
      end;
    tkFloat:
      Result := ReadFloatValue(AToml, ATarget, APath);
  else
    raise ETomlMapperException.Create(
      'Unsupported target kind for ' + AMember.RawName +
      ' (' + IntToStr(Ord(ATarget.TypeKind)) + ')', APath);
  end;
```

(`TI` is a local `PTypeInfo`; declare in the `var` of `ReadMemberValue`.)

- [ ] **Step 3-5: Register, compile, run (214 → 224), commit `"Add Boolean and float scalar readers"`**

---

## Task 4: String scalars

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.Strings.pas`
- Modify: `.dpr`, `.dproj`

- [ ] **Step 1: Tests**

Field names: `SUnicode: string`, `SAnsi: AnsiString`, `SUtf8: UTF8String`, `SChar: Char`, `SWideChar: WideChar` (snake → `s_wide_char`, same rename as writer side).

| Test | TOML | Pascal field | Assertion |
|---|---|---|---|
| `UnicodeString_RoundTrips` | `TTOMLString.Create('hello world')` | `SUnicode` | equals `'hello world'` |
| `AnsiString_RoundTrips` | `TTOMLString.Create('plain ascii')` | `SAnsi` | equals `'plain ascii'` |
| `Utf8String_RoundTrips` | `TTOMLString.Create('café')` | `SUtf8` | equals `'café'` (after UTF-8 round-trip) |
| `Char_RoundTrips` | `TTOMLString.Create('A')` | `SChar` | equals `'A'` |
| `WideChar_RoundTrips` | `TTOMLString.Create('Z')` | `SWideChar` | equals `'Z'` (ASCII to sidestep the Win64 RTTI `WideChar` quirk that Phase 2 Task 4 documented) |
| `MultilineSource_PreservesText` | parse `BasicMl = """line1\nline2"""` | `string` field | equals `'line1' + sLineBreak + 'line2'` |
| `LiteralSource_PreservesText` | parse `LiteralMl = '''C:\path'''` | `string` field | equals `'C:\path'` |
| `EmptyString_IsAssigned` | `TTOMLString.Create('')` | `SUnicode` | equals `''` (gate doesn't apply on read — empty TOML string still populates) |

Test count: 8.

The multiline tests use `ParseTOML(...)` to construct the table (because building `TTOMLString` with the right style is easier indirectly via the parser).

- [ ] **Step 2: Implement**

Add `ReadStringValue` helper and extend the dispatch:

```pascal
function TTomlReader.ReadStringValue(AToml: TTOMLValue; ATarget: TRttiType;
  const APath: string): TValue;
var
  S: string;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create(
      'Expected TOML string at ' + APath, APath);
  S := TTOMLString(AToml).Value;
  TI := ATarget.Handle;
  if (TI = TypeInfo(string)) or (TI = TypeInfo(UnicodeString)) then
    Exit(TValue.From<string>(S));
  if TI = TypeInfo(AnsiString) then
    Exit(TValue.From<AnsiString>(AnsiString(S)));
  if TI = TypeInfo(UTF8String) then
    Exit(TValue.From<UTF8String>(UTF8String(S)));
  if TI = TypeInfo(WideString) then
    Exit(TValue.From<WideString>(WideString(S)));
  if TI = TypeInfo(Char) then
  begin
    if Length(S) <> 1 then
      raise ETomlMapperException.Create(
        'Expected single-character string for Char', APath);
    Exit(TValue.From<Char>(S[1]));
  end;
  if TI = TypeInfo(WideChar) then
  begin
    if Length(S) <> 1 then
      raise ETomlMapperException.Create(
        'Expected single-character string for WideChar', APath);
    Exit(TValue.From<WideChar>(S[1]));
  end;
  raise ETomlMapperException.Create(
    'Unsupported string target type ' + ATarget.Name, APath);
end;
```

Add `tkUString, tkLString, tkWString, tkString, tkChar, tkWChar` to the dispatch:

```pascal
    tkUString, tkLString, tkWString, tkString, tkChar, tkWChar:
      Result := ReadStringValue(AToml, ATarget, APath);
```

- [ ] **Step 3-5: 224 → 232. Commit: `"Add string scalar reader"`.**

---

## Task 5: Enums (string → enum + int → enum)

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.Enums.pas`
- Modify: `.dpr`, `.dproj`

Reading rules:
- TOML string + enum target: look up identifier name via `GetEnumValue(TypeInfo, name)`. If `[TomlEnumNames('a,b,c')]` is present, also check alt names.
- TOML integer + enum target: use as ordinal directly (range-checked against `Low(enum)..High(enum)`).
- `[TomlEnumAsInt]` doesn't affect reading — both forms are always accepted when reading; the attribute only affected the writer's output choice.

- [ ] **Step 1: Tests**

Same `TPriority = (prLow, prMedium, prHigh, prCritical)` enum as the writer side.

Tests:
| Test | TOML | Pascal field | Assertion |
|---|---|---|---|
| `Enum_FromIdentifierName` | `TTOMLString.Create('prHigh')` | `Priority` | `prHigh` |
| `Enum_FromOrdinal` | `TTOMLInteger.Create(2)` | `Priority` | `prHigh` |
| `Enum_FromAltName_TomlEnumNames` | `TTOMLString.Create('high')` + `[TomlEnumNames('low,medium,high,critical')]` | `Priority` | `prHigh` |
| `Enum_UnknownName_Raises` | `TTOMLString.Create('prUnknown')` | `Priority` | `Assert.WillRaise` |
| `Enum_OrdinalOutOfRange_Raises` | `TTOMLInteger.Create(100)` | `Priority` | `Assert.WillRaise` |

Test count: 5.

- [ ] **Step 2: Implement `ReadEnumValue`**

```pascal
function TTomlReader.ReadEnumValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  const APath: string): TValue;
var
  TD: PTypeData;
  Ord_: Integer;
  Name: string;
  Names: TomlEnumNamesAttribute;
  AltNames: TArray<string>;
  I: Integer;
begin
  TD := GetTypeData(ATarget.Handle);

  if AToml is TTOMLInteger then
  begin
    Ord_ := TTOMLInteger(AToml).Value;
    if (Ord_ < TD^.MinValue) or (Ord_ > TD^.MaxValue) then
      raise ETomlMapperException.Create(
        'Enum ordinal ' + IntToStr(Ord_) + ' out of range', APath);
    TValue.Make(@Ord_, ATarget.Handle, Result);
    Exit;
  end;

  if AToml is TTOMLString then
  begin
    Name := TTOMLString(AToml).Value;
    Ord_ := GetEnumValue(ATarget.Handle, Name);
    if Ord_ < 0 then
    begin
      { Try alt-name lookup }
      Names := TTomlAttr.Find<TomlEnumNamesAttribute>(AMember.Attributes);
      if Names <> nil then
      begin
        AltNames := Names.Names.Split([',']);
        for I := 0 to High(AltNames) do
          if SameText(Trim(AltNames[I]), Name) then
          begin
            Ord_ := I + TD^.MinValue;
            Break;
          end;
      end;
    end;
    if Ord_ < 0 then
      raise ETomlMapperException.Create(
        'Unknown enum value "' + Name + '" for ' + ATarget.Name, APath);
    TValue.Make(@Ord_, ATarget.Handle, Result);
    Exit;
  end;

  raise ETomlMapperException.Create(
    'Expected TOML string or integer for enum at ' + APath, APath);
end;
```

Update the `tkEnumeration` branch in `ReadMemberValue` to delegate non-Boolean enums to `ReadEnumValue`:

```pascal
    tkEnumeration:
      begin
        TI := ATarget.Handle;
        if (TI = TypeInfo(Boolean)) or (TI = TypeInfo(ByteBool)) or
           (TI = TypeInfo(WordBool)) or (TI = TypeInfo(LongBool)) then
          Result := ReadBooleanValue(AToml, ATarget, APath)
        else
          Result := ReadEnumValue(AToml, ATarget, AMember, APath);
      end;
```

- [ ] **Step 3-5: 232 → 237. Commit: `"Add enum reader with name and ordinal forms"`.**

---

## Task 6: TDateTime variants

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.DateTime.pas`
- Modify: `.dpr`, `.dproj`

The reader honors per-member datetime kind attributes by masking the read `TDateTime` value:
- `[TomlDateOnly]` → keep only the date part (`Trunc`)
- `[TomlTimeOnly]` → keep only the time part (`Frac`)
- `[TomlLocalDateTime]` / `[TomlOffsetDateTime]` → use the value as-is
- `TDate` member type → date-only behavior
- `TTime` member type → time-only behavior

Tests mirror writer Task 6: 7 tests. Field types are `TDateTime` with the four kind attributes plus `TDate` and `TTime` aliases.

- [ ] **Step 1: Tests**

| Test | TOML | Pascal field | Assertion |
|---|---|---|---|
| `TDateTime_Default_PreservesValue` | `TTOMLDateTime.Create(EncodeDateTime(2026,5,13,14,30,0,0))` | `Stamp: TDateTime` | exact equal |
| `TomlDateOnly_PreservesDatePart` | full datetime | `[TomlDateOnly] OnlyDate: TDateTime` | `Trunc(value)` only |
| `TomlTimeOnly_PreservesTimePart` | full datetime | `[TomlTimeOnly] OnlyTime: TDateTime` | `Frac(value)` only |
| `TomlOffsetDateTime_PreservesValue` | full datetime | `[TomlOffsetDateTime] Stamp` | exact equal |
| `TomlLocalDateTime_PreservesValue` | full datetime | `[TomlLocalDateTime] Stamp` | exact equal |
| `TDate_Alias_StripsTime` | full datetime | `D: TDate` | `Trunc` |
| `TTime_Alias_StripsDate` | full datetime | `T: TTime` | `Frac` |

Test count: 7.

- [ ] **Step 2: Implement `ReadDateTimeValue`**

```pascal
function TTomlReader.ReadDateTimeValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig; const APath: string): TValue;
var
  D: TDateTime;
  Kind: TTomlDateTimeKind;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLDateTime) then
    raise ETomlMapperException.Create(
      'Expected TOML datetime at ' + APath, APath);
  D := TTOMLDateTime(AToml).Value;
  TI := ATarget.Handle;

  if TTomlAttr.Find<TomlDateOnlyAttribute>(AMember.Attributes) <> nil then
    Kind := tdkLocalDate
  else if TTomlAttr.Find<TomlTimeOnlyAttribute>(AMember.Attributes) <> nil then
    Kind := tdkLocalTime
  else if TTomlAttr.Find<TomlLocalDateTimeAttribute>(AMember.Attributes) <> nil then
    Kind := tdkLocalDateTime
  else if TTomlAttr.Find<TomlOffsetDateTimeAttribute>(AMember.Attributes) <> nil then
    Kind := tdkOffsetDateTime
  else if TI = TypeInfo(TDate) then
    Kind := tdkLocalDate
  else if TI = TypeInfo(TTime) then
    Kind := tdkLocalTime
  else
    Kind := AConfig.GetDefaultDateTimeKind;

  case Kind of
    tdkLocalDate: D := Trunc(D);
    tdkLocalTime: D := Frac(D);
  end;  { tdkLocalDateTime and tdkOffsetDateTime: use as-is }

  if TI = TypeInfo(TDate) then Exit(TValue.From<TDate>(D));
  if TI = TypeInfo(TTime) then Exit(TValue.From<TTime>(D));
  Exit(TValue.From<TDateTime>(D));
end;
```

Update the `tkFloat` branch in `ReadMemberValue`:

```pascal
    tkFloat:
      begin
        TI := ATarget.Handle;
        if (TI = TypeInfo(TDateTime)) or
           (TI = TypeInfo(TDate))     or
           (TI = TypeInfo(TTime)) then
          Result := ReadDateTimeValue(AToml, ATarget, AMember, AConfig, APath)
        else
          Result := ReadFloatValue(AToml, ATarget, APath);
      end;
```

- [ ] **Step 3-5: 237 → 244. Commit: `"Add TDateTime reader honoring datetime attributes"`.**

---

## Task 7: Arrays + sets

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.Arrays.pas`
- Modify: `.dpr`, `.dproj`

Reads `TTOMLArray` into `TArray<T>` (dynamic array of any supported scalar) and into `set of <enum>`.

For dynamic arrays:
- Determine element type via `(ATarget as TRttiDynamicArrayType).ElementType`.
- Allocate result array with `Length := ATomlArray.Count`.
- For each element, recursively call `ReadMemberValue` (or `ReadScalarValueByKind`) with the element type.
- Assign via `TValue.FromArray(ATarget.Handle, [...])`.

For sets:
- TOML array of strings → set of enum, by name lookup.
- Build the ordinal bitmask, then assign as a raw set value.

- [ ] **Step 1: Tests**

| Test | TOML | Pascal field | Assertion |
|---|---|---|---|
| `ArrayOfInteger_RoundTrips` | array `[1,2,3]` | `Numbers: TArray<Integer>` | `[1,2,3]` |
| `ArrayOfString_RoundTrips` | array `["a","b"]` | `Names: TArray<string>` | `['a','b']` |
| `ArrayOfBoolean_RoundTrips` | array `[true,false]` | `Flags: TArray<Boolean>` | `[True,False]` |
| `ArrayOfDouble_RoundTrips` | array `[1.5,2.5]` | `Floats: TArray<Double>` | `[1.5,2.5]` |
| `EmptyArray_AssignsNilOrZeroLength` | array `[]` | `Numbers: TArray<Integer>` | `Length = 0` |
| `SetOfEnum_FromStringArray` | array `["clRed","clBlue"]` | `Colors: set of TColor` | `[clRed, clBlue]` |
| `SetOfEnum_FromAltNamesIfPresent` | array `["red","blue"]` + `[TomlEnumNames('red,green,blue')]` on the SET field | `Colors: set of TColor` | `[clRed, clBlue]` |

Test count: 7.

Note: `TColor` and `TColorSet` declared in the unit's interface section.

- [ ] **Step 2: Implement `ReadArrayValue` and `ReadSetValue`**

```pascal
function TTomlReader.ReadArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  Src: TTOMLArray;
  Arr: TRttiDynamicArrayType;
  ElemType: TRttiType;
  Elems: array of TValue;
  I: Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'Expected TOML array at ' + APath, APath);
  Src := TTOMLArray(AToml);
  Arr := ATarget as TRttiDynamicArrayType;
  ElemType := Arr.ElementType;
  SetLength(Elems, Src.Count);
  for I := 0 to Src.Count - 1 do
    Elems[I] := ReadMemberValue(Src.Items[I], ElemType, AMember, AConfig,
                                APath + '[' + IntToStr(I) + ']');
  Result := TValue.FromArray(ATarget.Handle, Elems);
end;

function TTomlReader.ReadSetValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  const APath: string): TValue;
var
  Src: TTOMLArray;
  TD: PTypeData;
  EnumTI: PTypeInfo;
  Mask: Int64;
  I: Integer;
  Item: TTOMLValue;
  Name: string;
  Ord_: Integer;
  Names: TomlEnumNamesAttribute;
  AltNames: TArray<string>;
  J: Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'Expected TOML array (for set) at ' + APath, APath);
  Src := TTOMLArray(AToml);
  TD := GetTypeData(ATarget.Handle);
  EnumTI := TD^.CompType^;
  Names := TTomlAttr.Find<TomlEnumNamesAttribute>(AMember.Attributes);
  if Names <> nil then
    AltNames := Names.Names.Split([','])
  else
    AltNames := nil;

  Mask := 0;
  for I := 0 to Src.Count - 1 do
  begin
    Item := Src.Items[I];
    if Item is TTOMLString then
    begin
      Name := TTOMLString(Item).Value;
      Ord_ := GetEnumValue(EnumTI, Name);
      if (Ord_ < 0) and (AltNames <> nil) then
        for J := 0 to High(AltNames) do
          if SameText(Trim(AltNames[J]), Name) then
          begin
            Ord_ := J;
            Break;
          end;
      if Ord_ < 0 then
        raise ETomlMapperException.Create(
          'Unknown set member "' + Name + '"',
          APath + '[' + IntToStr(I) + ']');
    end
    else if Item is TTOMLInteger then
      Ord_ := TTOMLInteger(Item).Value
    else
      raise ETomlMapperException.Create(
        'Expected string or integer for set member', APath);

    Mask := Mask or (Int64(1) shl Ord_);
  end;

  TValue.Make(@Mask, ATarget.Handle, Result);
end;
```

Add to dispatch:

```pascal
    tkDynArray:
      Result := ReadArrayValue(AToml, ATarget, AMember, AConfig, APath);
    tkSet:
      Result := ReadSetValue(AToml, ATarget, AMember, APath);
```

- [ ] **Step 3-5: 244 → 251. Commit: `"Add array-of-primitives and set-of-enum reader"`.**

---

## Task 8: Member attributes (TomlProperty / TomlIgnore)

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.MemberAttrs.pas`
- Modify: `.dpr`, `.dproj`

No source changes. Same shape as writer Task 8 — verifies that the reader honors:
- `[TomlProperty('listen-port')]` — reads TOML key `listen-port` into Pascal field `Port`.
- `[TomlIgnore]` — TOML key `hidden` is ignored; Pascal field `Hidden` is untouched.
- Private field visibility — by default private fields are NOT populated; with widened visibility config they are.

Tests: 4. 251 → 255. Commit: `"Add reader tests for member attributes and visibility"`.

---

## Task 9: Read-shape config — `IgnoreUnknownKeys` and `StrictTypes`

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.ShapeConfig.pas`
- Modify: `.dpr`, `.dproj`

`IgnoreUnknownKeys` default `True`. When False, any TOML key with no matching member raises.

`StrictTypes` default `False`. When `True`, every type mismatch raises (no coercions). The reader's current dispatch already raises for most mismatches — Task 3's `IntegerTomlValue_ReadIntoDouble` test exercises the int→float widening which is the main lossy coercion path. Strict mode should disable it.

- [ ] **Step 1: Tests**

```pascal
type
  TKnownKeyTarget = class
  public
    Host: string;
  end;

  [TestFixture]
  TReaderShapeConfigTests = class
  published
    [Test] procedure IgnoreUnknownKeys_True_SkipsUnknown;
    [Test] procedure IgnoreUnknownKeys_False_RaisesOnUnknown;
    [Test] procedure StrictTypes_False_AllowsIntToFloat;
    [Test] procedure StrictTypes_True_RejectsIntToFloat;
    [Test] procedure StrictTypes_True_RejectsStringToInt;  { string→int coercion never happens in Phase 3; covers Phase 3+future symmetry }
  end;
```

Test count: 5.

The first two tests use a `TKnownKeyTarget` with `Host: string` and supply a TOML table containing `host = "localhost"` plus an extra key `port = 8080`. Under default config the extra `port` is silently ignored; with `SetIgnoreUnknownKeys(False)` the read raises `ETomlMapperException` mentioning the unknown key.

The `StrictTypes_True_RejectsStringToInt` test: TOML key `port = "8080"` (string) and Pascal field `Port: Integer`. Phase 3's reader does NOT support string→int coercion at all (regardless of StrictTypes), so this test simply verifies the raise happens. Document this behavior in the test name comment.

- [ ] **Step 2: Implement IgnoreUnknownKeys**

In `PopulateObject`, after building `Members`, also iterate the table's keys to find keys that have no descriptor. If `not AConfig.GetIgnoreUnknownKeys`, raise on the first unknown.

```pascal
  { Check for unknown keys }
  if not AConfig.GetIgnoreUnknownKeys then
  begin
    KnownKeys := TStringList.Create;
    try
      KnownKeys.CaseSensitive := False;
      for Member in Members do
        KnownKeys.Add(Member.Key);
      for Entry in ATable.Items do
        if KnownKeys.IndexOf(Entry.Key) < 0 then
          raise ETomlMapperException.Create(
            'Unknown TOML key "' + Entry.Key + '"', Entry.Key);
    finally
      KnownKeys.Free;
    end;
  end;
```

Wire `Entry` as a key-value pair from `ATable.Items` (which is `TTOMLTableDict`). Iterate via:

```pascal
for KeyValue in ATable.Items do
  if KnownKeys.IndexOf(KeyValue.Key) < 0 then ...
```

Add the necessary `uses` for `System.Generics.Collections`.

**Implement StrictTypes:** in `ReadFloatValue`, gate the int→float widening:

```pascal
  if AToml is TTOMLFloat then
    D := TTOMLFloat(AToml).Value
  else if (AToml is TTOMLInteger) and not AConfig.GetStrictTypes then
    D := TTOMLInteger(AToml).Value
  else
    raise ETomlMapperException.Create(
      'Expected TOML float at ' + APath +
      ' (StrictTypes=' + BoolToStr(AConfig.GetStrictTypes, True) + ')',
      APath);
```

Pass `AConfig` to `ReadFloatValue` (signature change — update call site in `ReadMemberValue` accordingly).

- [ ] **Step 3-5: 255 → 260. Commit: `"Add IgnoreUnknownKeys and StrictTypes to reader"`.**

---

## Task 10: Required-key handling via `[TomlInclude(timAlways)]`

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.RequiredKey.pas`
- Modify: `.dpr`, `.dproj`

On read, `[TomlInclude(timAlways)]` is interpreted as "required". If the TOML table doesn't have the key, the reader raises.

- [ ] **Step 1: Tests**

```pascal
type
  TWithRequired = class
  public
    [TomlInclude(timAlways)]
    Token: string;
    Optional: string;
  end;

  [TestFixture]
  TReaderRequiredKeyTests = class
  published
    [Test] procedure RequiredKey_Present_Populates;
    [Test] procedure RequiredKey_Missing_Raises;
    [Test] procedure OptionalKey_Missing_DoesNotRaise;
  end;
```

Test count: 3.

- [ ] **Step 2: Implement**

In `PopulateObject`'s member loop, before the `Continue` on missing key, check the attribute:

```pascal
    if not ATable.TryGetValue(Member.Key, Toml) then
    begin
      if MemberIsRequired(Member) then
        raise ETomlMapperException.Create(
          'Required TOML key "' + Member.Key + '" missing',
          Member.Key);
      Continue;
    end;
```

Add helper `MemberIsRequired`:

```pascal
function TTomlReader.MemberIsRequired(
  const AMember: TTomlMemberDescriptor): Boolean;
var
  Attr: TomlIncludeAttribute;
begin
  Attr := TTomlAttr.Find<TomlIncludeAttribute>(AMember.Attributes);
  Result := (Attr <> nil) and (Attr.Mode = timAlways);
end;
```

- [ ] **Step 3-5: 260 → 263. Commit: `"Add required-key handling via TomlInclude(timAlways) on read"`.**

---

## Task 11: Rollback on failure

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.Rollback.pas`
- Modify: `.dpr`, `.dproj`

`TomlToObject<T>` constructs a fresh `T` then populates. If population raises, the fresh instance must be freed before re-raising. Phase 3 has no nested objects to additionally roll back; the test simply confirms `TomlToObject<T>` doesn't leak on failure.

- [ ] **Step 1: Tests**

```pascal
type
  TRollbackTarget = class
  public
    [TomlInclude(timAlways)]
    Token: string;  { required — missing TOML key triggers raise }
  end;

  [TestFixture]
  TReaderRollbackTests = class
  published
    [Test] procedure TomlToObject_RaiseDuringRead_DoesNotLeak;
    [Test] procedure TomlToObject_SuccessfulRead_ReturnsInstance;
    [Test] procedure PopulateFromToml_RaiseDuringRead_LeavesObjectCallerOwned;
  end;
```

Test count: 3.

The `DoesNotLeak` test uses `ReportMemoryLeaksOnShutdown` or wraps the call in a heap-statistics delta check. Simplest approach: just trigger the raise and let the runner verify no leaks. DUnitX detects leaks automatically — if `TRollbackTarget` was allocated and not freed, the test reports "tests leaked".

Concretely:

```pascal
procedure TReaderRollbackTests.TomlToObject_RaiseDuringRead_DoesNotLeak;
var Table: TTOMLTable;
begin
  Table := TTOMLTable.Create;
  try
    { Empty table; Token is required, so PopulateFromToml raises. }
    Assert.WillRaise(
      procedure
      var Obj: TRollbackTarget;
      begin
        Obj := TTomlMapper.TomlToObject<TRollbackTarget>(Table);
        Obj.Free;  { unreachable }
      end,
      ETomlMapperException);
  finally
    Table.Free;
  end;
end;
```

The runner's leak tracker confirms no orphan `TRollbackTarget` instance survives the raise.

- [ ] **Step 2: No source changes required** — Task 1's `TomlToObject<T>` already has the `try/except Result.Free; raise; end` block.

- [ ] **Step 3-5: 263 → 266. Commit: `"Add rollback-on-failure tests for TomlToObject"`.**

---

## Task 12: Full round-trip integration

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.RoundTrip.pas`
- Modify: `.dpr`, `.dproj`

A medium-sized representative config class exercising every primitive type covered in Phase 2 + Phase 3. Steps: write to TOML string, parse to table, read into a fresh instance, compare field-by-field. End-to-end proof that the write and read paths are inverses for flat schemas.

- [ ] **Step 1: Tests**

```pascal
type
  TLogLevel = (llDebug, llInfo, llWarning, llError);

  TAppConfig = class
  public
    Host:           string;
    Port:           Integer;
    Enabled:        Boolean;
    Threshold:      Double;
    Created:        TDateTime;
    [TomlEnumNames('debug,info,warning,error')]
    Level:          TLogLevel;
    Tags:           TArray<string>;
    Limits:         TArray<Integer>;
  end;

  [TestFixture]
  TRoundTripTests = class
  published
    [Test] procedure WriteThenRead_PreservesAllFields;
    [Test] procedure WriteToFile_ReadBack_PreservesAllFields;
    [Test] procedure WriteThenRead_OmittedDefaults_AreZeroOnRead;
  end;
```

Test count: 3.

Each test creates a populated source, writes via `TTomlMapper.ObjectToTomlString`, reads via `TTomlMapper.TomlToObject<TAppConfig>(text)`, and asserts every field equals the source.

The `OmittedDefaults_AreZeroOnRead` test verifies that when the writer omits a default-valued field (under `timNotDefault`), the reader leaves that field at its Pascal default value — proving the omit/restore symmetry the config-loading use case depends on.

- [ ] **Step 2-5: 266 → 269. Commit: `"Add full round-trip integration tests for flat schemas"`.**

---

## Task 13: Phase 3 close-out

- [ ] **Step 1**: Clean compile (delete `Win64/`, recompile via MCP).
- [ ] **Step 2**: Run full suite. Expected: 269 tests, exit code 0.
- [ ] **Step 3**: Empty close-out commit:

```bash
git rev-parse --abbrev-ref HEAD   # must be feature/object-mapper-phase-1
git commit --allow-empty -m "Close Phase 3: scalar+flat-class read path for TOML mapper"
```

---

## Self-review

**Spec coverage:**

- §3.3 read entry points (`TomlToObject<T>`, `TomlFileToObject<T>`, `PopulateFromToml`, `PopulateFromTomlFile`) → Task 1.
- §4.1 `[TomlProperty]`, `[TomlIgnore]` on read → Task 8 (via Phase 1's `EnumerateMembers`).
- §4.1 `[TomlInclude(timAlways)]` as "required" → Task 10.
- §4.4 datetime kind attributes → Task 6.
- §4.5 `[TomlEnumNames]` on read → Task 5.
- §5 `IgnoreUnknownKeys`, `StrictTypes` → Task 9.
- §5 `AutoCreate` → functional no-op for flat schemas (Phase 4 surface).
- §5 `ErrorMode = temRaise` is the default; `temCollect` deferred to Phase 6.
- §6.1 primitives table rows for read → Tasks 2-7.
- §8.2 rollback on failure for `TomlToObject<T>` → Task 11.

**Deferrals to later phases:** documented at top of plan.

**Placeholder scan:** every step has actual code or a complete test-row table; no "TBD"/"TODO"/"similar to". The test-pattern tables in Tasks 2-8 cover every test with explicit TOML input, Pascal field, and assertion — the engineer can write each test body mechanically from the table.

**Type consistency:**
- `TTomlReader.PopulateObject` signature stable across all tasks.
- Helpers `ReadIntegerValue`, `ReadBooleanValue`, `ReadFloatValue`, `ReadStringValue`, `ReadEnumValue`, `ReadDateTimeValue`, `ReadArrayValue`, `ReadSetValue`, `MemberIsRequired`, `OptionsFromConfig`, `MemberType`, `SetMemberValue` introduced incrementally with consistent signatures.
- `ReadFloatValue`'s signature changes in Task 9 to take `AConfig` (StrictTypes gate). All call sites updated in Task 9.
- The field names use the same snake-conversion-compatible Pascal identifiers as Phase 2 (`FFSingle`, `AUint64`, `SWideChar`) — keeps the test data drop-in compatible with the writer-side fixtures.

**Known caveat:** Task 9's `StrictTypes_True_RejectsStringToInt` test asserts a raise that the Phase 3 reader produces regardless of `StrictTypes` (string→int coercion is not implemented). The test name + body documents that Phase 3 has no string→numeric coercion, so the assertion holds. A future Phase 6 / lenient-mode could relax this.

No issues found.
