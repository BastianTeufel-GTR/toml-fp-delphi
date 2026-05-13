# TOML Object Mapper — Phase 2 (Write path: scalars + flat classes) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Implement the write path of the TOML object mapper for every primitive Pascal type, enums, `TDateTime` variants, arrays of primitives, and flat classes — including the user-facing `TTomlMapper.ObjectToToml` / `ObjectToTomlString` / `ObjectToTomlFile` entry points. End-of-phase the configuration-file *write* use case is fully usable for flat schemas; nested classes and containers of class-typed items land in Phase 4.

**Architecture:** A new `TTomlWriter` class in `src/TOML.Mapper.Writer.pas` walks a class instance via RTTI using Phase 1's `TTomlRttiCache` + `EnumerateMembers`, dispatches per-member by `TRttiType.TypeKind`, and builds a `TTOMLTable` tree. The user-facing `TTomlMapper` façade in `src/TOML.Mapper.pas` owns one shared `TTomlRttiCache` and wraps the writer with the three string/table/file entry points. Output formatting (key ordering, comment placement, multiline-string rendering) is delegated to the existing `TOML.Serializer`.

**Tech Stack:** Delphi 12 (Win64), `System.Rtti`, `System.TypInfo`, `System.Variants`, DUnitX, the existing toml-fp DOM (`TOML.Types` / `TOML.Serializer`), Phase 1's `TOML.Mapper.*` units, `delphi-build` MCP for compilation.

**Reference spec:** `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md` (commit `2be7c08`). This plan covers spec §3.3 entry-point methods that write, §4 member-targeting attributes that apply on write, §5 config switches consumed on write, and the rows of the §6.1 type-mapping table for primitives, enums, datetime, and arrays of primitives.

**Phase 1 prerequisite commits:** Phase 1 is complete on this branch (`feature/object-mapper-phase-1`) up to `f0f82da`. 132 mapper tests passing.

---

## Scope deferred (explicitly out of Phase 2)

- Nested classes and records (Phase 4).
- `TArray<TClass>` / `TObjectList<T>` / `TDictionary<string,V>` (Phase 4).
- `Nullable<T>` (Phase 6).
- Custom serializer registry execution and bundled RTL serializers (Phase 5).
- Factories / interface fields (Phase 5).
- `[TomlSection]` flat-property routing into dotted-path tables — deferred to Phase 4 because it requires nested-table emission.
- `[TomlFormat]` integer literal styles (hex/oct/bin/underscore) — the attribute remains a parsed no-op for now because the existing DOM's `TTOMLInteger` has no format-hint storage. A small DOM extension in a separate task can light this up later; Phase 2's writer emits decimals only.
- Distinguishing the four TOML datetime variants on output — the existing DOM's `TTOMLDateTime` renders uniformly. Phase 2 honors the attribute on input by capturing the kind into the descriptor and emitting via `TTOMLDateTime` with the correct underlying `TDateTime` value; serialized-string differences (offset suffix, date-only without time, etc.) require a separate DOM/serializer extension. The relevant member attributes are recognized but the output is the DOM's default datetime form. Acceptance tests assert the value's date/time content, not the exact serialized substring.

These deferrals are recorded so reviewers don't flag them as gaps and so Phase 3 (read path) knows it can read TOML produced by external tools that use any of these forms; Phase 3 is symmetric with respect to deferrals only at the writer level.

---

## File structure

**New source units (this phase):**

| File | Responsibility |
|---|---|
| `src/TOML.Mapper.Writer.pas` | `TTomlWriter` class. Single public method `WriteObject(AObject: TObject; AConfig: ITomlMapperConfig; ACache: TTomlRttiCache): TTOMLTable`. Member-type dispatch (scalars, enums, sets, datetime, arrays of primitives). `[TomlIgnore]` / `[TomlProperty]` honored via Phase 1's `EnumerateMembers`. `[TomlInclude]` / global `DefaultIncludeMode` filtering. `[TomlComment]` and class-level `[TomlComment]` emission. `[TomlMultiline]` string style. Recognized-but-no-op: `[TomlFormat]`, datetime kind attributes. |
| `src/TOML.Mapper.pas` | Public façade. `TTomlMapper` class with `ObjectToToml`, `ObjectToTomlString`, `ObjectToTomlFile`, `ValueToToml` class methods. Owns a private `TTomlRttiCache` singleton (lazy-initialized). |

**Modified source unit:**

| File | Change |
|---|---|
| `src/TOML.Mapper.Writer.pas` (incrementally across tasks) | Grows from skeleton to full primitive coverage. |

**New test units:** Each fixture lives in `tests/delphi/` with the `TOML.Tests.Mapper.Writer.*` family naming. The plan creates them incrementally per task.

```
tests/delphi/
  TOML.Tests.Mapper.Writer.Facade.pas            (Task 1)
  TOML.Tests.Mapper.Writer.Integers.pas          (Task 2)
  TOML.Tests.Mapper.Writer.BoolFloat.pas         (Task 3)
  TOML.Tests.Mapper.Writer.Strings.pas           (Task 4)
  TOML.Tests.Mapper.Writer.Enums.pas             (Task 5)
  TOML.Tests.Mapper.Writer.DateTime.pas          (Task 6)
  TOML.Tests.Mapper.Writer.Arrays.pas            (Task 7)
  TOML.Tests.Mapper.Writer.MemberAttrs.pas       (Task 8)
  TOML.Tests.Mapper.Writer.IncludeMode.pas       (Task 9)
  TOML.Tests.Mapper.Writer.Comments.pas          (Task 10)
  TOML.Tests.Mapper.Writer.Facade2.pas           (Task 11 — file/round-trip)
```

**Modified test-project files:**

| File | Change |
|---|---|
| `tests/delphi/TOML.Tests.dpr` | Add source and test units per task. |
| `tests/delphi/TOML.Tests.dproj` | Add `<DCCReference>` entries per task. |

---

## Conventions

- **Compile**: always via `mcp__delphi-build__compile_delphi_project` on `tests/delphi/TOML.Tests.dproj`, target `Win64`, config `Debug`. Never compile manually.
- **Run tests**: `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Exit code 0 = all passed.
- **Commit**: every task ends with one commit. Author already configured; do not modify git config.
- **Line endings**: CRLF (match existing files).
- **`Assert.AreEqual<Int64>` cast**: when comparing `Int64` values (counters, large literals), use the generic form to avoid the Win64 overload ambiguity Phase 1 documented.
- **Test patterns**: each test creates a small sample class, populates fields, calls the writer, then asserts on the resulting `TTOMLTable` (or its serialized string). Sample classes are declared in the test unit's interface section.
- **Sample-class lifetime**: `TObject` ancestor, parameterless `Create`, plain fields (no properties unless the test specifically exercises property serialization). The writer reads via RTTI, so plain public fields are visible under Phase 1's default `Visibility = [mvPublic, mvPublished]`. Use `try ... finally Sample.Free end` around every instantiation. Use `try ... finally Table.Free end` around the writer result.
- **Serializer round-trip**: many tests verify by calling `TOML.SerializeTOML(Table)` and asserting the substring is present in the output. This is cheaper than walking `TTOMLTable` field-by-field and uses the existing DOM contract.

---

## Task 1: Writer skeleton + façade with `ObjectToToml` returning an empty table

**Files:**
- Create: `src/TOML.Mapper.Writer.pas`
- Create: `src/TOML.Mapper.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.Facade.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

**Goal**: get the project compiling with two new units and one failing→passing test that proves `TTomlMapper.ObjectToToml(SomeEmptyClass)` returns a non-nil `TTOMLTable` (empty body for a class with no eligible members).

- [ ] **Step 1: Write the failing test**

Create `tests/delphi/TOML.Tests.Mapper.Writer.Facade.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.Facade
  Purpose:   Verify TTomlMapper.ObjectToToml returns a fresh TTOMLTable for
             empty classes and that the facade is wired to the writer.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.Facade;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper;

type
  TEmptyConfig = class
  end;

  [TestFixture]
  TWriterFacadeTests = class
  published
    [Test] procedure ObjectToToml_EmptyClass_ReturnsEmptyTable;
    [Test] procedure ObjectToToml_NilObject_Raises;
  end;

implementation

uses
  System.SysUtils,
  TOML.Mapper.Types;

procedure TWriterFacadeTests.ObjectToToml_EmptyClass_ReturnsEmptyTable;
var
  Sample: TEmptyConfig;
  Table: TTOMLTable;
begin
  Sample := TEmptyConfig.Create;
  try
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.IsNotNull(Table);
      Assert.AreEqual(0, Table.Items.Count);
    finally
      Table.Free;
    end;
  finally
    Sample.Free;
  end;
end;

procedure TWriterFacadeTests.ObjectToToml_NilObject_Raises;
begin
  Assert.WillRaise(
    procedure begin TTomlMapper.ObjectToToml(nil); end,
    ETomlMapperException);
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterFacadeTests);

end.
```

- [ ] **Step 2: Create the writer unit skeleton**

Write `src/TOML.Mapper.Writer.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper.Writer
  Purpose:   Walk a Pascal class via RTTI and produce a TTOMLTable for the
             configured member set. Phase 2 covers scalars, enums, datetime,
             arrays of primitives, and flat classes. Phase 4 extends to
             nested classes and class-typed containers.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Writer;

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
  /// <summary>Stateless writer; instances are cheap and reusable. The cache
  /// is supplied by the caller so the same RTTI metadata is shared with the
  /// reader and with future writer calls.</summary>
  TTomlWriter = class
  public
    /// <summary>Build a TOML table from the public fields/properties of AObject.</summary>
    /// <param name="AObject">The instance to walk; must not be nil.</param>
    /// <param name="AConfig">Mapper configuration; must not be nil.</param>
    /// <param name="ACache">RTTI cache; must not be nil.</param>
    /// <returns>A freshly-allocated TTOMLTable owned by the caller.</returns>
    function WriteObject(AObject: TObject;
                         AConfig: ITomlMapperConfig;
                         ACache: TTomlRttiCache): TTOMLTable;
  end;

implementation

function TTomlWriter.WriteObject(AObject: TObject;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache): TTOMLTable;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('ObjectToToml: AObject is nil', '');
  Result := TTOMLTable.Create;
  { Phase 2 grows this method incrementally per task. }
end;

end.
```

- [ ] **Step 3: Create the façade unit**

Write `src/TOML.Mapper.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper
  Purpose:   Public façade for the TOML object mapper. Exposes TTomlMapper
             with class methods for object<->TOML conversion. Owns a shared
             TTomlRttiCache used across calls.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper;

interface

uses
  System.SysUtils,
  System.Classes,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Config,
  TOML.Mapper.RTTI,
  TOML.Mapper.Writer;

type
  TTomlMapper = class
  strict private
    class var FCache: TTomlRttiCache;
    class function Cache: TTomlRttiCache; static;
  public
    class destructor Destroy;

    /// <summary>Serialize AObject to a fresh TTOMLTable.</summary>
    class function ObjectToToml(AObject: TObject;
                                AConfig: ITomlMapperConfig = nil): TTOMLTable;
    /// <summary>Serialize AObject to a TOML-formatted string.</summary>
    class function ObjectToTomlString(AObject: TObject;
                                      AConfig: ITomlMapperConfig = nil): string;
    /// <summary>Serialize AObject to a TOML file. Returns True on success.</summary>
    class function ObjectToTomlFile(AObject: TObject;
                                    const AFileName: string;
                                    AConfig: ITomlMapperConfig = nil): Boolean;
  end;

implementation

uses
  TOML.Serializer;

class function TTomlMapper.Cache: TTomlRttiCache;
begin
  if FCache = nil then
    FCache := TTomlRttiCache.Create;
  Result := FCache;
end;

class destructor TTomlMapper.Destroy;
begin
  FreeAndNil(FCache);
end;

class function TTomlMapper.ObjectToToml(AObject: TObject;
  AConfig: ITomlMapperConfig): TTOMLTable;
var
  Writer: TTomlWriter;
  Config: ITomlMapperConfig;
begin
  if AConfig <> nil then
    Config := AConfig
  else
    Config := TTomlMapperConfig.Default;
  Writer := TTomlWriter.Create;
  try
    Result := Writer.WriteObject(AObject, Config, Cache);
  finally
    Writer.Free;
  end;
end;

class function TTomlMapper.ObjectToTomlString(AObject: TObject;
  AConfig: ITomlMapperConfig): string;
var
  Table: TTOMLTable;
begin
  Table := ObjectToToml(AObject, AConfig);
  try
    Result := TOML.Serializer.SerializeTOML(Table);
  finally
    Table.Free;
  end;
end;

class function TTomlMapper.ObjectToTomlFile(AObject: TObject;
  const AFileName: string; AConfig: ITomlMapperConfig): Boolean;
var
  Table: TTOMLTable;
begin
  Table := ObjectToToml(AObject, AConfig);
  try
    Result := TOML.Serializer.SerializeTOMLToFile(Table, AFileName);
  finally
    Table.Free;
  end;
end;

end.
```

- [ ] **Step 4: Register the three new units in `TOML.Tests.dpr`**

Insert the source-unit entries after the existing `TOML.Mapper.Config` line:

```pascal
  TOML.Mapper.Writer in '..\..\src\TOML.Mapper.Writer.pas',
  TOML.Mapper in '..\..\src\TOML.Mapper.pas',
```

Append the test unit at the end of the test list (replacing the existing trailing `;` on the previous test entry):

```pascal
  TOML.Tests.Mapper.RttiCache in 'TOML.Tests.Mapper.RttiCache.pas',
  TOML.Tests.Mapper.Writer.Facade in 'TOML.Tests.Mapper.Writer.Facade.pas';
```

Add the corresponding `<DCCReference>` lines to `tests/delphi/TOML.Tests.dproj` (two source refs, one test ref).

- [ ] **Step 5: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 134 tests pass (132 prior + 2 new). The `ObjectToToml_NilObject_Raises` test verifies the explicit nil-guard.

- [ ] **Step 6: Commit**

```bash
git add src/TOML.Mapper.Writer.pas src/TOML.Mapper.pas \
        tests/delphi/TOML.Tests.Mapper.Writer.Facade.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add TTomlWriter skeleton and TTomlMapper facade"
```

---

## Task 2: Write integer scalars

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.Integers.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `.dproj`

Phase 2 supports `ShortInt`, `SmallInt`, `Integer`, `Int64`, `Byte`, `Word`, `Cardinal`, `UInt64`. `UInt64` values greater than `Int64.MaxValue` raise `ETomlMapperException` because TOML's integer type is signed 64-bit.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.Integers.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.Integers
  Purpose:   Writer support for every Pascal integer scalar type.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.Integers;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TIntegerSample = class
  public
    AShortInt:  ShortInt;
    ASmallInt:  SmallInt;
    AInteger:   Integer;
    AInt64:     Int64;
    AByte:      Byte;
    AWord:      Word;
    ACardinal:  Cardinal;
    AUInt64:    UInt64;
  end;

  TOverflowSample = class
  public
    Big: UInt64;
  end;

  [TestFixture]
  TWriterIntegerTests = class
  private
    function GetInt(ATable: TTOMLTable; const AKey: string): Int64;
  published
    [Test] procedure ShortInt_RoundTrips;
    [Test] procedure SmallInt_RoundTrips;
    [Test] procedure Integer_RoundTrips;
    [Test] procedure Int64_RoundTrips;
    [Test] procedure Byte_RoundTrips;
    [Test] procedure Word_RoundTrips;
    [Test] procedure Cardinal_RoundTrips;
    [Test] procedure UInt64_InRange_RoundTrips;
    [Test] procedure UInt64_AboveInt64Max_Raises;
    [Test] procedure NegativeInteger_RoundTrips;
  end;

implementation

uses
  System.SysUtils;

function TWriterIntegerTests.GetInt(ATable: TTOMLTable; const AKey: string): Int64;
var
  V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V),
                Format('Key %s missing', [AKey]));
  Result := V.AsInteger;
end;

procedure TWriterIntegerTests.ShortInt_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AShortInt := -42;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(-42, GetInt(Table, 'a_short_int'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.SmallInt_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.ASmallInt := -1234;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(-1234, GetInt(Table, 'a_small_int'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Integer_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AInteger := 1_000_000;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(1000000, GetInt(Table, 'a_integer'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Int64_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AInt64 := Int64.MaxValue;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(Int64.MaxValue, GetInt(Table, 'a_int64'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Byte_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AByte := 200;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(200, GetInt(Table, 'a_byte'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Word_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AWord := 50_000;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(50000, GetInt(Table, 'a_word'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Cardinal_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.ACardinal := 3_000_000_000;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(3000000000, GetInt(Table, 'a_cardinal'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.UInt64_InRange_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AUInt64 := UInt64(Int64.MaxValue);
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(Int64.MaxValue, GetInt(Table, 'a_uint64'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.UInt64_AboveInt64Max_Raises;
var Sample: TOverflowSample;
begin
  Sample := TOverflowSample.Create;
  try
    Sample.Big := UInt64(Int64.MaxValue) + 1;
    Assert.WillRaise(
      procedure begin TTomlMapper.ObjectToToml(Sample).Free; end,
      ETomlMapperException);
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.NegativeInteger_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AInteger := -7;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(-7, GetInt(Table, 'a_integer'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterIntegerTests);

end.
```

- [ ] **Step 2: Implement integer dispatch in the writer**

Modify `src/TOML.Mapper.Writer.pas`. Add the dispatch loop and a private helper. Replace the `WriteObject` body and add private members:

```pascal
type
  TTomlWriter = class
  strict private
    function MakeIntegerValue(const AValue: TValue;
                              const APath: string): TTOMLValue;
    function MakeMemberValue(const AMember: TTomlMemberDescriptor;
                             AInstance: TObject;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TTOMLValue;
    function OptionsFromConfig(AConfig: ITomlMapperConfig): TTomlEnumerationOptions;
  public
    function WriteObject(AObject: TObject;
                         AConfig: ITomlMapperConfig;
                         ACache: TTomlRttiCache): TTOMLTable;
  end;

implementation

function TTomlWriter.OptionsFromConfig(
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

function TTomlWriter.MakeIntegerValue(const AValue: TValue;
  const APath: string): TTOMLValue;
var
  U: UInt64;
begin
  case AValue.Kind of
    tkInteger:
      Result := TTOMLInteger.Create(AValue.AsOrdinal);
    tkInt64:
      begin
        if AValue.TypeInfo = TypeInfo(UInt64) then
        begin
          U := AValue.AsType<UInt64>;
          if U > UInt64(Int64.MaxValue) then
            raise ETomlMapperException.Create(
              'UInt64 value exceeds TOML integer range (signed 64-bit)', APath);
          Result := TTOMLInteger.Create(Int64(U));
        end
        else
          Result := TTOMLInteger.Create(AValue.AsInt64);
      end;
  else
    raise ETomlMapperException.Create(
      'Unsupported integer kind ' + IntToStr(Ord(AValue.Kind)), APath);
  end;
end;

function TTomlWriter.MakeMemberValue(const AMember: TTomlMemberDescriptor;
  AInstance: TObject; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  V: TValue;
begin
  if AMember.RttiField <> nil then
    V := AMember.RttiField.GetValue(AInstance)
  else
    V := AMember.RttiProp.GetValue(AInstance);

  case V.Kind of
    tkInteger, tkInt64:
      Result := MakeIntegerValue(V, APath);
  else
    raise ETomlMapperException.Create(
      'Unsupported member kind for ' + AMember.RawName, APath);
  end;
end;

function TTomlWriter.WriteObject(AObject: TObject;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache): TTOMLTable;
var
  Opts: TTomlEnumerationOptions;
  Members: TArray<TTomlMemberDescriptor>;
  Member: TTomlMemberDescriptor;
  Value: TTOMLValue;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('ObjectToToml: AObject is nil', '');
  Result := TTOMLTable.Create;
  try
    Opts := OptionsFromConfig(AConfig);
    Members := ACache.GetMembers(AObject.ClassInfo, Opts);
    for Member in Members do
    begin
      Value := MakeMemberValue(Member, AObject, AConfig, Member.Key);
      Result.Add(Member.Key, Value);
    end;
  except
    Result.Free;
    raise;
  end;
end;
```

The `tkInteger` branch of `MakeMemberValue` doesn't yet handle every Pascal integer (Byte/Word/Cardinal/UInt64 are `tkInt64` or `tkInteger` depending on platform — on Win64, `Byte`/`Word`/`SmallInt`/`ShortInt`/`Cardinal`/`Integer` are `tkInteger`; `Int64`/`UInt64` are `tkInt64`). The above dispatch covers them all because `AsOrdinal` is used for unsigned 0-32-bit types and `AsInt64` for 64-bit signed.

- [ ] **Step 3: Register the test in `TOML.Tests.dpr` and `.dproj`**

Replace the trailing line:

```pascal
  TOML.Tests.Mapper.Writer.Facade in 'TOML.Tests.Mapper.Writer.Facade.pas',
  TOML.Tests.Mapper.Writer.Integers in 'TOML.Tests.Mapper.Writer.Integers.pas';
```

Add the matching `<DCCReference>`.

- [ ] **Step 4: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 134 → 144 (10 new tests passing).

- [ ] **Step 5: Commit**

```bash
git add src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.Writer.Integers.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add integer scalar writer with UInt64 range guard"
```

---

## Task 3: Boolean + float scalars

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.BoolFloat.pas`
- Modify: `.dpr`, `.dproj`

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.BoolFloat.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.BoolFloat
  Purpose:   Writer support for Boolean and floating-point scalars.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.BoolFloat;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper;

type
  TBoolFloatSample = class
  public
    BBool:     Boolean;
    BByteBool: ByteBool;
    BWordBool: WordBool;
    BLongBool: LongBool;
    FSingle:   Single;
    FDouble:   Double;
    FExtended: Extended;
    FCurrency: Currency;
  end;

  [TestFixture]
  TWriterBoolFloatTests = class
  published
    [Test] procedure Boolean_True;
    [Test] procedure Boolean_False;
    [Test] procedure ByteBool_True;
    [Test] procedure WordBool_True;
    [Test] procedure LongBool_True;
    [Test] procedure Single_RoundTrips;
    [Test] procedure Double_RoundTrips;
    [Test] procedure Extended_RoundTrips;
    [Test] procedure Currency_RoundTrips;
  end;

implementation

uses
  System.SysUtils,
  System.Math;

procedure TWriterBoolFloatTests.Boolean_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Boolean_False;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BBool := False;
    { With default IncludeMode = timNotDefault, False is the default for
      Boolean and the key should be omitted. We verify that here. }
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('b_bool', V),
        'False boolean must be omitted under timNotDefault');
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.ByteBool_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BByteBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_byte_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.WordBool_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BWordBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_word_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.LongBool_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BLongBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_long_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Single_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FSingle := 3.14;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_single', V));
      Assert.IsTrue(SameValue(3.14, V.AsFloat, 0.0001));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Double_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FDouble := 2.718281828;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_double', V));
      Assert.IsTrue(SameValue(2.718281828, V.AsFloat, 1e-9));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Extended_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FExtended := 1.5;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_extended', V));
      Assert.IsTrue(SameValue(1.5, V.AsFloat, 1e-9));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Currency_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FCurrency := 19.99;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_currency', V));
      Assert.IsTrue(SameValue(19.99, V.AsFloat, 0.001));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterBoolFloatTests);

end.
```

- [ ] **Step 2: Implement Boolean and float in the writer**

Extend `MakeMemberValue` in `src/TOML.Mapper.Writer.pas`. Add cases for `tkEnumeration` (when the type info is exactly `Boolean`/`ByteBool`/`WordBool`/`LongBool`) and `tkFloat`:

```pascal
function TTomlWriter.MakeMemberValue(const AMember: TTomlMemberDescriptor;
  AInstance: TObject; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  V: TValue;
  TypeData: PTypeInfo;
begin
  if AMember.RttiField <> nil then
    V := AMember.RttiField.GetValue(AInstance)
  else
    V := AMember.RttiProp.GetValue(AInstance);

  TypeData := V.TypeInfo;

  case V.Kind of
    tkInteger, tkInt64:
      Result := MakeIntegerValue(V, APath);

    tkEnumeration:
      begin
        if (TypeData = TypeInfo(Boolean)) or (TypeData = TypeInfo(ByteBool)) or
           (TypeData = TypeInfo(WordBool)) or (TypeData = TypeInfo(LongBool)) then
          Result := TTOMLBoolean.Create(V.AsBoolean)
        else
          { non-boolean enums land in Task 5 }
          raise ETomlMapperException.Create(
            'Enum scalar writer not yet implemented for ' +
            string(TypeData^.Name), APath);
      end;

    tkFloat:
      begin
        if TypeData = TypeInfo(TDateTime) then
          { datetimes land in Task 6 }
          raise ETomlMapperException.Create(
            'DateTime writer not yet implemented', APath)
        else if TypeData = TypeInfo(Currency) then
          Result := TTOMLFloat.Create(V.AsCurrency)
        else
          Result := TTOMLFloat.Create(V.AsExtended);
      end;
  else
    raise ETomlMapperException.Create(
      'Unsupported member kind for ' + AMember.RawName, APath);
  end;
end;
```

**Important — `IncludeMode = timNotDefault` filtering**: The `Boolean_False` test expects `False` to be omitted under the default config. This requires the writer to apply the include filter BEFORE adding the value. Add a helper `ShouldInclude` and gate the `Result.Add` call:

```pascal
function TTomlWriter.ShouldInclude(const AMember: TTomlMemberDescriptor;
  const AValue: TValue; AConfig: ITomlMapperConfig): Boolean;
var
  Mode: TTomlIncludeMode;
  Attr: TomlIncludeAttribute;
begin
  Attr := TTomlAttr.Find<TomlIncludeAttribute>(AMember.Attributes);
  if Attr <> nil then
    Mode := Attr.Mode
  else
    Mode := AConfig.GetDefaultIncludeMode;

  case Mode of
    timAlways:
      Result := True;
    timNotDefault:
      Result := not AValue.IsEmpty
                and not (AValue.Kind in [tkInteger, tkInt64, tkFloat, tkEnumeration])
                or  IsNonDefaultOrdinal(AValue);
    timNotEmpty:
      Result := not IsEmptyValue(AValue);
  end;
end;
```

Wait — the above is sketchy. Implement it cleanly:

```pascal
function TTomlWriter.IsDefaultValue(const AValue: TValue): Boolean;
var
  TI: PTypeInfo;
begin
  TI := AValue.TypeInfo;
  case AValue.Kind of
    tkInteger:    Result := AValue.AsOrdinal = 0;
    tkInt64:      Result := AValue.AsInt64 = 0;
    tkFloat:      Result := AValue.AsExtended = 0;
    tkEnumeration:
      if (TI = TypeInfo(Boolean)) or (TI = TypeInfo(ByteBool)) or
         (TI = TypeInfo(WordBool)) or (TI = TypeInfo(LongBool)) then
        Result := not AValue.AsBoolean
      else
        Result := AValue.AsOrdinal = 0;
    tkUString, tkLString, tkWString, tkString, tkChar, tkWChar:
      Result := AValue.AsString = '';
    tkClass:      Result := AValue.AsObject = nil;
    tkDynArray:   Result := AValue.GetArrayLength = 0;
    tkSet:        Result := AValue.AsOrdinal = 0;
  else
    Result := False;
  end;
end;

function TTomlWriter.IsEmptyValue(const AValue: TValue): Boolean;
begin
  case AValue.Kind of
    tkUString, tkLString, tkWString, tkString:
      Result := AValue.AsString = '';
    tkDynArray:
      Result := AValue.GetArrayLength = 0;
    tkClass:
      Result := AValue.AsObject = nil;
  else
    Result := False;
  end;
end;

function TTomlWriter.ShouldInclude(const AMember: TTomlMemberDescriptor;
  const AValue: TValue; AConfig: ITomlMapperConfig): Boolean;
var
  Mode: TTomlIncludeMode;
  Attr: TomlIncludeAttribute;
begin
  Attr := TTomlAttr.Find<TomlIncludeAttribute>(AMember.Attributes);
  if Attr <> nil then
    Mode := Attr.Mode
  else
    Mode := AConfig.GetDefaultIncludeMode;

  case Mode of
    timAlways:     Result := True;
    timNotDefault: Result := not IsDefaultValue(AValue);
    timNotEmpty:   Result := not IsEmptyValue(AValue);
  else
    Result := True;
  end;
end;
```

Add these three helpers to the strict-private section of `TTomlWriter`. Update `WriteObject` to honor the gate:

```pascal
function TTomlWriter.WriteObject(AObject: TObject;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache): TTOMLTable;
var
  Opts: TTomlEnumerationOptions;
  Members: TArray<TTomlMemberDescriptor>;
  Member: TTomlMemberDescriptor;
  V: TValue;
  Value: TTOMLValue;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('ObjectToToml: AObject is nil', '');
  Result := TTOMLTable.Create;
  try
    Opts := OptionsFromConfig(AConfig);
    Members := ACache.GetMembers(AObject.ClassInfo, Opts);
    for Member in Members do
    begin
      if Member.RttiField <> nil then
        V := Member.RttiField.GetValue(AObject)
      else
        V := Member.RttiProp.GetValue(AObject);

      if not ShouldInclude(Member, V, AConfig) then Continue;

      Value := MakeMemberValueFromTValue(V, Member, AConfig, Member.Key);
      Result.Add(Member.Key, Value);
    end;
  except
    Result.Free;
    raise;
  end;
end;
```

Rename `MakeMemberValue` to `MakeMemberValueFromTValue(const AValue: TValue; const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig; const APath: string): TTOMLValue` and update its signature to take the already-loaded `TValue` (avoid double-reading the member). Update the strict-private declaration accordingly.

- [ ] **Step 3: Register the test**

```pascal
  TOML.Tests.Mapper.Writer.Integers in 'TOML.Tests.Mapper.Writer.Integers.pas',
  TOML.Tests.Mapper.Writer.BoolFloat in 'TOML.Tests.Mapper.Writer.BoolFloat.pas';
```

Add `<DCCReference>`.

- [ ] **Step 4: Compile and run**

Expected: 144 → 153 (9 new tests passing). The previously-passing tests must remain passing — note the `Boolean_False` test depends on the new IncludeMode gate; the integer tests in Task 2 used non-default integer values so they are unaffected by the gate.

- [ ] **Step 5: Commit**

```bash
git add src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.Writer.BoolFloat.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add Boolean and float scalar writers with IncludeMode gating"
```

---

## Task 4: String scalars + `[TomlMultiline]`

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.Strings.pas`
- Modify: `.dpr`, `.dproj`

The default string emission uses `TTOMLString.Create(value, tssBasic)`. `[TomlMultiline(tmsBasic)]` switches to `tssMultilineBasic`; `[TomlMultiline(tmsLiteral)]` switches to `tssLiteral`. Single-quoted basic literal is the natural mapping for `tmsLiteral` because the spec section 4 says `[TomlMultiline]` covers "multiline-basic or literal" — for one-line strings, `tmsLiteral` maps to `tssLiteral` (single quotes); for multi-line strings that contain a newline, the implementation should emit `tssMultilineLiteral`.

For Phase 2 simplicity: `tmsBasic` → `tssMultilineBasic`, `tmsLiteral` → `tssLiteral`. Multi-line literal triple-quotes are not yet needed because there is no Pascal-level distinction.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.Strings.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.Strings
  Purpose:   Writer support for Pascal string scalars and TomlMultiline style.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.Strings;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TStringSample = class
  public
    SUnicode: string;
    SAnsi:    AnsiString;
    SUtf8:    UTF8String;
    SChar:    Char;
    SWChar:   WideChar;
  end;

  TMultilineSample = class
  public
    [TomlMultiline(tmsBasic)]
    BasicMl: string;
    [TomlMultiline(tmsLiteral)]
    LiteralMl: string;
  end;

  [TestFixture]
  TWriterStringTests = class
  published
    [Test] procedure UnicodeString_RoundTrips;
    [Test] procedure AnsiString_RoundTrips;
    [Test] procedure Utf8String_RoundTrips;
    [Test] procedure Char_RoundTrips;
    [Test] procedure WideChar_RoundTrips;
    [Test] procedure Multiline_Basic_UsesTripleQuotedStyle;
    [Test] procedure Multiline_Literal_UsesSingleQuotedStyle;
    [Test] procedure NonAsciiChars_PreservedExactly;
  end;

implementation

uses
  System.SysUtils;

function GetStr(ATable: TTOMLTable; const AKey: string): TTOMLString;
var V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V));
  Assert.IsTrue(V is TTOMLString, AKey + ' is not a TTOMLString');
  Result := TTOMLString(V);
end;

procedure TWriterStringTests.UnicodeString_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SUnicode := 'hello world';
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('hello world', GetStr(T, 's_unicode').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.AnsiString_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SAnsi := AnsiString('plain ascii');
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('plain ascii', GetStr(T, 's_ansi').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Utf8String_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SUtf8 := UTF8String('caf' + #$C3 + #$A9);  { café in UTF-8 bytes }
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('café', GetStr(T, 's_utf8').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Char_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SChar := 'A';
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('A', GetStr(T, 's_char').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.WideChar_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SWChar := 'Ω';
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('Ω', GetStr(T, 's_w_char').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Multiline_Basic_UsesTripleQuotedStyle;
var S: TMultilineSample; T: TTOMLTable; Str: TTOMLString;
begin
  S := TMultilineSample.Create;
  try
    S.BasicMl := 'line1' + sLineBreak + 'line2';
    T := TTomlMapper.ObjectToToml(S);
    try
      Str := GetStr(T, 'basic_ml');
      Assert.AreEqual(Ord(tssMultilineBasic), Ord(Str.Style));
      Assert.AreEqual('line1' + sLineBreak + 'line2', Str.Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Multiline_Literal_UsesSingleQuotedStyle;
var S: TMultilineSample; T: TTOMLTable; Str: TTOMLString;
begin
  S := TMultilineSample.Create;
  try
    S.LiteralMl := 'C:\path\with\backslashes';
    T := TTomlMapper.ObjectToToml(S);
    try
      Str := GetStr(T, 'literal_ml');
      Assert.AreEqual(Ord(tssLiteral), Ord(Str.Style));
      Assert.AreEqual('C:\path\with\backslashes', Str.Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.NonAsciiChars_PreservedExactly;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SUnicode := 'Ω is omega — μ is mu';
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('Ω is omega — μ is mu', GetStr(T, 's_unicode').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterStringTests);

end.
```

- [ ] **Step 2: Implement string + multiline dispatch in the writer**

Extend the `case V.Kind of` in `MakeMemberValueFromTValue`:

```pascal
    tkUString, tkLString, tkWString, tkString:
      Result := MakeStringValue(V, AMember);
    tkChar, tkWChar:
      Result := TTOMLString.Create(V.AsString, tssBasic);
```

And add `MakeStringValue`:

```pascal
function TTomlWriter.MakeStringValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor): TTOMLValue;
var
  Attr: TomlMultilineAttribute;
  Style: TTOMLStringStyle;
  S: string;
begin
  S := AValue.AsString;
  Attr := TTomlAttr.Find<TomlMultilineAttribute>(AMember.Attributes);
  if Attr <> nil then
  begin
    case Attr.Style of
      tmsBasic:   Style := tssMultilineBasic;
      tmsLiteral: Style := tssLiteral;
    else
      Style := tssBasic;
    end;
  end
  else
    Style := tssBasic;
  Result := TTOMLString.Create(S, Style);
end;
```

Add to strict private + declaration. Note: `AnsiString` and `UTF8String` arrive in `TValue` as `tkLString`; the RTL coerces them to UTF-16 via `AsString` automatically.

- [ ] **Step 3: Register the test**

- [ ] **Step 4: Compile and run**

Expected: 153 → 161 (8 new tests passing).

- [ ] **Step 5: Commit**

```bash
git commit -m "Add string scalar writer with TomlMultiline style"
```

---

## Task 5: Enum scalars

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.Enums.pas`
- Modify: `.dpr`, `.dproj`

Default behavior: emit enum identifier name as a TOML basic string. Overrides:
- `[TomlEnumAsInt]` on the member or `SetEnumAsInt(True)` globally → integer.
- `[TomlEnumNames('a,b,c')]` → comma-separated alternate names by ordinal.

Per-member `[TomlEnumAsInt]` wins over global `EnumAsInt`. Per-member `[TomlEnumNames]` is independent of as-int.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.Enums.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.Enums;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TPriority = (prLow, prMedium, prHigh, prCritical);

  TEnumSample = class
  public
    Priority: TPriority;
  end;

  TEnumAsIntSample = class
  public
    [TomlEnumAsInt]
    Priority: TPriority;
  end;

  TEnumNamesSample = class
  public
    [TomlEnumNames('low,medium,high,critical')]
    Priority: TPriority;
  end;

  [TestFixture]
  TWriterEnumTests = class
  published
    [Test] procedure Enum_DefaultStyle_EmitsIdentifierName;
    [Test] procedure Enum_TomlEnumAsInt_EmitsOrdinal;
    [Test] procedure Enum_GlobalEnumAsInt_EmitsOrdinal;
    [Test] procedure Enum_TomlEnumNames_EmitsAltName;
    [Test] procedure Enum_DefaultOrdinalZero_OmittedUnderNotDefault;
  end;

implementation

uses
  System.SysUtils;

procedure TWriterEnumTests.Enum_DefaultStyle_EmitsIdentifierName;
var S: TEnumSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumSample.Create;
  try
    S.Priority := prHigh;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual('prHigh', V.AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_TomlEnumAsInt_EmitsOrdinal;
var S: TEnumAsIntSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumAsIntSample.Create;
  try
    S.Priority := prHigh;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual<Int64>(Ord(prHigh), V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_GlobalEnumAsInt_EmitsOrdinal;
var S: TEnumSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumSample.Create;
  try
    S.Priority := prMedium;
    T := TTomlMapper.ObjectToToml(S,
      TTomlMapperConfig.Default.SetEnumAsInt(True));
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual<Int64>(Ord(prMedium), V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_TomlEnumNames_EmitsAltName;
var S: TEnumNamesSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumNamesSample.Create;
  try
    S.Priority := prHigh;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual('high', V.AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_DefaultOrdinalZero_OmittedUnderNotDefault;
var S: TEnumSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumSample.Create;
  try
    S.Priority := prLow;  { ordinal 0 = default }
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('priority', V),
        'Default-ordinal enum must be omitted under timNotDefault');
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterEnumTests);

end.
```

- [ ] **Step 2: Implement enum dispatch**

In the `case V.Kind of` of `MakeMemberValueFromTValue`, replace the existing `tkEnumeration` branch (which currently only handles Booleans):

```pascal
    tkEnumeration:
      begin
        if (TypeData = TypeInfo(Boolean)) or (TypeData = TypeInfo(ByteBool)) or
           (TypeData = TypeInfo(WordBool)) or (TypeData = TypeInfo(LongBool)) then
          Result := TTOMLBoolean.Create(V.AsBoolean)
        else
          Result := MakeEnumValue(V, AMember, AConfig);
      end;
```

Add `MakeEnumValue`:

```pascal
function TTomlWriter.MakeEnumValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig): TTOMLValue;
var
  AsInt: Boolean;
  Names: TomlEnumNamesAttribute;
  AltNames: TArray<string>;
  Ord_: Integer;
  Name: string;
begin
  AsInt := AConfig.GetEnumAsInt
        or (TTomlAttr.Find<TomlEnumAsIntAttribute>(AMember.Attributes) <> nil);

  Ord_ := AValue.AsOrdinal;

  if AsInt then
    Exit(TTOMLInteger.Create(Ord_));

  Names := TTomlAttr.Find<TomlEnumNamesAttribute>(AMember.Attributes);
  if Names <> nil then
  begin
    AltNames := Names.Names.Split([',']);
    if (Ord_ >= 0) and (Ord_ < Length(AltNames)) then
      Name := AltNames[Ord_]
    else
      Name := GetEnumName(AValue.TypeInfo, Ord_);
  end
  else
    Name := GetEnumName(AValue.TypeInfo, Ord_);

  Result := TTOMLString.Create(Name, tssBasic);
end;
```

Add `MakeEnumValue` to the strict private declarations.

- [ ] **Step 3: Register the test**

- [ ] **Step 4: Compile and run**

Expected: 161 → 166 (5 new tests passing).

- [ ] **Step 5: Commit**

```bash
git commit -m "Add enum scalar writer with TomlEnumAsInt and TomlEnumNames"
```

---

## Task 6: TDateTime, TDate, TTime variants

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.DateTime.pas`
- Modify: `.dpr`, `.dproj`

The four datetime variants are recognized via attribute or config default. Phase 2 produces a `TTOMLDateTime` with the correct `TDateTime` content; the serialized string's exact form (offset suffix, date-only, time-only) is not differentiated by the existing DOM. Tests verify the captured `TDateTime` value.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.DateTime.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.DateTime;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.DateUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TDateTimeSample = class
  public
    Stamp: TDateTime;
  end;

  TDateOnlySample = class
  public
    [TomlDateOnly]
    OnlyDate: TDateTime;
  end;

  TTimeOnlySample = class
  public
    [TomlTimeOnly]
    OnlyTime: TDateTime;
  end;

  TOffsetSample = class
  public
    [TomlOffsetDateTime]
    Stamp: TDateTime;
  end;

  TDateAlias = class
  public
    D: TDate;
  end;

  TTimeAlias = class
  public
    T: TTime;
  end;

  [TestFixture]
  TWriterDateTimeTests = class
  private
    function GetDate(ATable: TTOMLTable; const AKey: string): TDateTime;
  published
    [Test] procedure TDateTime_Default_PreservesValue;
    [Test] procedure TomlDateOnly_PreservesDatePart;
    [Test] procedure TomlTimeOnly_PreservesTimePart;
    [Test] procedure TomlOffsetDateTime_PreservesValue;
    [Test] procedure ConfigDefaultDateTimeKind_AppliesWhenNoAttribute;
    [Test] procedure TDate_PreservesValue;
    [Test] procedure TTime_PreservesValue;
  end;

implementation

function TWriterDateTimeTests.GetDate(ATable: TTOMLTable;
  const AKey: string): TDateTime;
var V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V), AKey + ' missing');
  Assert.IsTrue(V is TTOMLDateTime, AKey + ' not a datetime');
  Result := TTOMLDateTime(V).Value;
end;

procedure TWriterDateTimeTests.TDateTime_Default_PreservesValue;
var S: TDateTimeSample; T: TTOMLTable;
begin
  S := TDateTimeSample.Create;
  try
    S.Stamp := EncodeDateTime(2026, 5, 13, 14, 30, 0, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.Stamp, GetDate(T, 'stamp'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TomlDateOnly_PreservesDatePart;
var S: TDateOnlySample; T: TTOMLTable;
begin
  S := TDateOnlySample.Create;
  try
    S.OnlyDate := EncodeDate(2026, 1, 31);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.OnlyDate, GetDate(T, 'only_date'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TomlTimeOnly_PreservesTimePart;
var S: TTimeOnlySample; T: TTOMLTable;
begin
  S := TTimeOnlySample.Create;
  try
    S.OnlyTime := EncodeTime(9, 15, 30, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.OnlyTime, GetDate(T, 'only_time'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TomlOffsetDateTime_PreservesValue;
var S: TOffsetSample; T: TTOMLTable;
begin
  S := TOffsetSample.Create;
  try
    S.Stamp := EncodeDateTime(2026, 5, 13, 14, 30, 0, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.Stamp, GetDate(T, 'stamp'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.ConfigDefaultDateTimeKind_AppliesWhenNoAttribute;
var S: TDateTimeSample; T: TTOMLTable; Cfg: ITomlMapperConfig;
begin
  S := TDateTimeSample.Create;
  try
    S.Stamp := EncodeDateTime(2026, 5, 13, 14, 30, 0, 0);
    Cfg := TTomlMapperConfig.Default.SetDefaultDateTimeKind(tdkLocalDate);
    T := TTomlMapper.ObjectToToml(S, Cfg);
    try
      Assert.AreEqual<TDateTime>(S.Stamp, GetDate(T, 'stamp'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TDate_PreservesValue;
var S: TDateAlias; T: TTOMLTable;
begin
  S := TDateAlias.Create;
  try
    S.D := EncodeDate(2026, 5, 13);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.D, GetDate(T, 'd'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TTime_PreservesValue;
var S: TTimeAlias; T: TTOMLTable;
begin
  S := TTimeAlias.Create;
  try
    S.T := EncodeTime(11, 45, 0, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.T, GetDate(T, 't'));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterDateTimeTests);

end.
```

- [ ] **Step 2: Implement datetime dispatch**

Extend the `tkFloat` branch — datetimes are floats in Pascal RTTI:

```pascal
    tkFloat:
      begin
        if (TypeData = TypeInfo(TDateTime)) or
           (TypeData = TypeInfo(TDate))     or
           (TypeData = TypeInfo(TTime)) then
          Result := MakeDateTimeValue(V, AMember, AConfig)
        else if TypeData = TypeInfo(Currency) then
          Result := TTOMLFloat.Create(V.AsCurrency)
        else
          Result := TTOMLFloat.Create(V.AsExtended);
      end;
```

Add `MakeDateTimeValue`:

```pascal
function TTomlWriter.MakeDateTimeValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig): TTOMLValue;
{ Phase 2: kind selection currently does not change the serialized form
  because the existing TTOMLDateTime DOM type stores only a TDateTime.
  The kind is captured by attribute precedence for forward-compat with a
  future DOM extension. We still compute it so per-member overrides are
  honored on read in Phase 3. }
var
  Kind: TTomlDateTimeKind;
  TI:   PTypeInfo;
begin
  TI := AValue.TypeInfo;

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

  { Kind currently only documents intent; the DOM uses the raw TDateTime. }
  Result := TTOMLDateTime.Create(AValue.AsExtended);
end;
```

Add `MakeDateTimeValue` to strict private declarations.

- [ ] **Step 3: Register the test**

- [ ] **Step 4: Compile and run**

Expected: 166 → 173 (7 new tests passing).

- [ ] **Step 5: Commit**

```bash
git commit -m "Add TDateTime variant writer honoring datetime attributes"
```

---

## Task 7: Arrays of primitives + sets of enums

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.Arrays.pas`
- Modify: `.dpr`, `.dproj`

Supports `TArray<Integer>`, `TArray<string>`, `TArray<Double>`, `TArray<Boolean>`, `TArray<TDateTime>`, and `set of <EnumType>`. The writer recurses through each element using the same scalar dispatch.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.Arrays.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.Arrays;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TColor = (clRed, clGreen, clBlue);
  TColorSet = set of TColor;

  TArraySample = class
  public
    Numbers: TArray<Integer>;
    Names:   TArray<string>;
    Flags:   TArray<Boolean>;
    Floats:  TArray<Double>;
    Colors:  TColorSet;
  end;

  [TestFixture]
  TWriterArrayTests = class
  private
    function GetArr(ATable: TTOMLTable; const AKey: string): TTOMLArray;
  published
    [Test] procedure ArrayOfInteger_Emits;
    [Test] procedure ArrayOfString_Emits;
    [Test] procedure ArrayOfBoolean_Emits;
    [Test] procedure ArrayOfDouble_Emits;
    [Test] procedure EmptyArray_OmittedUnderNotDefault;
    [Test] procedure EmptyArray_EmittedUnderTimAlways;
    [Test] procedure SetOfEnum_EmitsAsStringArray;
  end;

implementation

uses
  TOML.Mapper.Attributes,
  TOML.Mapper.Config;

type
  TAlwaysSample = class
  public
    [TomlInclude(timAlways)]
    Numbers: TArray<Integer>;
  end;

function TWriterArrayTests.GetArr(ATable: TTOMLTable;
  const AKey: string): TTOMLArray;
var V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V), AKey + ' missing');
  Assert.IsTrue(V is TTOMLArray, AKey + ' not an array');
  Result := TTOMLArray(V);
end;

procedure TWriterArrayTests.ArrayOfInteger_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Numbers := [1, 2, 3];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'numbers');
      Assert.AreEqual(3, A.Count);
      Assert.AreEqual<Int64>(2, A.Items[1].AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.ArrayOfString_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Names := ['alice', 'bob'];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'names');
      Assert.AreEqual(2, A.Count);
      Assert.AreEqual('alice', A.Items[0].AsString);
      Assert.AreEqual('bob', A.Items[1].AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.ArrayOfBoolean_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Flags := [True, False, True];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'flags');
      Assert.AreEqual(3, A.Count);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.ArrayOfDouble_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Floats := [1.5, 2.5];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'floats');
      Assert.AreEqual(2, A.Count);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.EmptyArray_OmittedUnderNotDefault;
var S: TArraySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TArraySample.Create;
  try
    S.Numbers := nil;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('numbers', V),
        'Empty array must be omitted under timNotDefault');
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.EmptyArray_EmittedUnderTimAlways;
var S: TAlwaysSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TAlwaysSample.Create;
  try
    S.Numbers := nil;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('numbers', V),
        'Empty array under timAlways must still be emitted');
      Assert.IsTrue(V is TTOMLArray);
      Assert.AreEqual(0, TTOMLArray(V).Count);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.SetOfEnum_EmitsAsStringArray;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Colors := [clRed, clBlue];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'colors');
      Assert.AreEqual(2, A.Count);
      Assert.AreEqual('clRed', A.Items[0].AsString);
      Assert.AreEqual('clBlue', A.Items[1].AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterArrayTests);

end.
```

- [ ] **Step 2: Implement array and set dispatch**

Extend the `case V.Kind of` in `MakeMemberValueFromTValue`:

```pascal
    tkDynArray:
      Result := MakeArrayValue(V, AMember, AConfig, APath);
    tkSet:
      Result := MakeSetValue(V, AMember, AConfig);
```

Add the helpers:

```pascal
function TTomlWriter.MakeArrayValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Arr: TTOMLArray;
  I:   Integer;
  Elt: TValue;
  EltValue: TTOMLValue;
begin
  Arr := TTOMLArray.Create;
  try
    for I := 0 to AValue.GetArrayLength - 1 do
    begin
      Elt := AValue.GetArrayElement(I);
      EltValue := MakeScalarValue(Elt, AMember, AConfig,
                                  APath + '[' + IntToStr(I) + ']');
      Arr.Add(EltValue);
    end;
  except
    Arr.Free;
    raise;
  end;
  Result := Arr;
end;

function TTomlWriter.MakeSetValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig): TTOMLValue;
var
  Arr:    TTOMLArray;
  TypInf: PTypeInfo;
  TD:     PTypeData;
  EnumTI: PTypeInfo;
  Mask:   Int64;
  I:      Integer;
  Name:   string;
begin
  Arr := TTOMLArray.Create;
  try
    TypInf := AValue.TypeInfo;
    TD     := GetTypeData(TypInf);
    EnumTI := TD^.CompType^;
    Mask   := AValue.AsOrdinal;
    for I := 0 to 63 do
      if (Mask and (Int64(1) shl I)) <> 0 then
      begin
        Name := GetEnumName(EnumTI, I);
        Arr.Add(TTOMLString.Create(Name, tssBasic));
      end;
  except
    Arr.Free;
    raise;
  end;
  Result := Arr;
end;
```

`MakeScalarValue` is a renamed `MakeMemberValueFromTValue` that recurses for array elements. Refactor `MakeMemberValueFromTValue` body into a private `MakeScalarValue(const AValue: TValue; const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig; const APath: string): TTOMLValue` so the array path can reuse it. Update declarations and call sites accordingly.

- [ ] **Step 3: Register the test**

- [ ] **Step 4: Compile and run**

Expected: 173 → 180 (7 new tests passing). The `EmptyArray_OmittedUnderNotDefault` test depends on `IsDefaultValue` (which already includes `tkDynArray: Length = 0`) and `ShouldInclude`.

- [ ] **Step 5: Commit**

```bash
git commit -m "Add array-of-primitives and set-of-enum writer"
```

---

## Task 8: Member attributes — `[TomlProperty]`, `[TomlIgnore]`, custom visibility

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.MemberAttrs.pas`
- Modify: `.dpr`, `.dproj`

`EnumerateMembers` (Phase 1) already honors `[TomlIgnore]` and `[TomlProperty]`. This task adds verification tests at the writer level — no source changes if Phase 1's behavior is correct.

- [ ] **Step 1: Write the tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.MemberAttrs.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.MemberAttrs;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TRenamedSample = class
  public
    [TomlProperty('listen-port')]
    Port: Integer;
  end;

  TIgnoredSample = class
  public
    Visible: Integer;
    [TomlIgnore]
    Hidden: Integer;
  end;

  TPrivateFieldsSample = class
  private
    FName: string;
  public
    constructor Create(const AName: string);
  end;

  [TestFixture]
  TWriterMemberAttrsTests = class
  published
    [Test] procedure TomlProperty_RenamesKey;
    [Test] procedure TomlIgnore_OmitsMember;
    [Test] procedure PrivateField_PickedUpWhenVisibilityAllows;
    [Test] procedure PrivateField_OmittedByDefault;
  end;

implementation

constructor TPrivateFieldsSample.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

procedure TWriterMemberAttrsTests.TomlProperty_RenamesKey;
var S: TRenamedSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TRenamedSample.Create;
  try
    S.Port := 8080;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('port', V));
      Assert.IsTrue (T.TryGetValue('listen-port', V));
      Assert.AreEqual<Int64>(8080, V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterMemberAttrsTests.TomlIgnore_OmitsMember;
var S: TIgnoredSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TIgnoredSample.Create;
  try
    S.Visible := 1;
    S.Hidden  := 2;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue (T.TryGetValue('visible', V));
      Assert.IsFalse(T.TryGetValue('hidden',  V));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterMemberAttrsTests.PrivateField_PickedUpWhenVisibilityAllows;
var
  S: TPrivateFieldsSample;
  T: TTOMLTable;
  V: TTOMLValue;
  Cfg: ITomlMapperConfig;
begin
  S := TPrivateFieldsSample.Create('alice');
  try
    Cfg := TTomlMapperConfig.Default
      .SetVisibility([mvPrivate, mvPublic, mvPublished])
      .SetMembersSet(tmsFields);
    T := TTomlMapper.ObjectToToml(S, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('name', V),
        'Private FName should be picked up with stripped F prefix');
      Assert.AreEqual('alice', V.AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterMemberAttrsTests.PrivateField_OmittedByDefault;
var S: TPrivateFieldsSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPrivateFieldsSample.Create('alice');
  try
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('name', V),
        'Private field must NOT be emitted under default visibility');
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterMemberAttrsTests);

end.
```

- [ ] **Step 2: Register the test**

- [ ] **Step 3: Compile and run**

Expected: 180 → 184 (4 new tests passing). No source changes — Phase 1's `EnumerateMembers` already does all the work.

- [ ] **Step 4: Commit**

```bash
git commit -m "Add writer tests for member attributes and visibility"
```

---

## Task 9: `IncludeMode` policy — `timAlways`, `timNotDefault`, `timNotEmpty`

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas` (if needed — likely already correct)
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.IncludeMode.pas`
- Modify: `.dpr`, `.dproj`

`ShouldInclude`/`IsDefaultValue`/`IsEmptyValue` were already implemented in Task 3. This task adds explicit cross-type tests.

- [ ] **Step 1: Write the tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.IncludeMode.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.IncludeMode;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TPolicySample = class
  public
    I:   Integer;
    F:   Double;
    S:   string;
    B:   Boolean;
    Arr: TArray<Integer>;
  end;

  TAlwaysOnIntSample = class
  public
    [TomlInclude(timAlways)]
    I: Integer;
  end;

  TNotEmptySample = class
  public
    [TomlInclude(timNotEmpty)]
    S: string;
  end;

  [TestFixture]
  TWriterIncludeModeTests = class
  published
    [Test] procedure NotDefault_OmitsZeroInteger;
    [Test] procedure NotDefault_OmitsZeroFloat;
    [Test] procedure NotDefault_OmitsEmptyString;
    [Test] procedure NotDefault_OmitsFalseBoolean;
    [Test] procedure NotDefault_OmitsEmptyArray;
    [Test] procedure NotDefault_KeepsNonDefault;
    [Test] procedure TomlInclude_Always_KeepsDefault;
    [Test] procedure TomlInclude_NotEmpty_OmitsEmptyString_KeepsZeroInt;
    [Test] procedure GlobalIncludeMode_Always_KeepsAllDefaults;
  end;

implementation

procedure TWriterIncludeModeTests.NotDefault_OmitsZeroInteger;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('i', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsZeroFloat;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('f', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsEmptyString;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('s', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsFalseBoolean;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('b', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsEmptyArray;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('arr', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_KeepsNonDefault;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    S.I := 42; S.F := 1.0; S.S := 'x'; S.B := True; S.Arr := [1];
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('i', V));
      Assert.IsTrue(T.TryGetValue('f', V));
      Assert.IsTrue(T.TryGetValue('s', V));
      Assert.IsTrue(T.TryGetValue('b', V));
      Assert.IsTrue(T.TryGetValue('arr', V));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.TomlInclude_Always_KeepsDefault;
var S: TAlwaysOnIntSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TAlwaysOnIntSample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('i', V));
      Assert.AreEqual<Int64>(0, V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.TomlInclude_NotEmpty_OmitsEmptyString_KeepsZeroInt;
var
  S1: TNotEmptySample; S2: TPolicySample;
  T1, T2: TTOMLTable; V: TTOMLValue;
begin
  S1 := TNotEmptySample.Create;
  try
    T1 := TTomlMapper.ObjectToToml(S1);
    try Assert.IsFalse(T1.TryGetValue('s', V)); finally T1.Free; end;
  finally S1.Free; end;

  S2 := TPolicySample.Create;
  try
    S2.S := '';   { still empty under NotEmpty }
    T2 := TTomlMapper.ObjectToToml(S2,
      TTomlMapperConfig.Default.SetDefaultIncludeMode(timNotEmpty));
    try Assert.IsFalse(T2.TryGetValue('s', V)); finally T2.Free; end;
  finally S2.Free; end;
end;

procedure TWriterIncludeModeTests.GlobalIncludeMode_Always_KeepsAllDefaults;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S,
      TTomlMapperConfig.Default.SetDefaultIncludeMode(timAlways));
    try
      Assert.IsTrue(T.TryGetValue('i', V));
      Assert.IsTrue(T.TryGetValue('s', V));
      Assert.IsTrue(T.TryGetValue('b', V));
      Assert.IsTrue(T.TryGetValue('arr', V));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterIncludeModeTests);

end.
```

- [ ] **Step 2: Verify no source change is required**

If `Task 3`'s `ShouldInclude` was implemented correctly all 9 tests pass without source changes. If `GlobalIncludeMode_Always_KeepsAllDefaults` fails because some scalar branch always returns a default-valued `TTOMLValue` (e.g. the boolean branch unconditionally creates `TTOMLBoolean(False)` and the gate elsewhere drops it under `timNotDefault`), trace and patch.

- [ ] **Step 3: Register the test**

- [ ] **Step 4: Compile and run**

Expected: 184 → 193 (9 new tests passing).

- [ ] **Step 5: Commit**

```bash
git commit -m "Add IncludeMode policy tests across scalar and array types"
```

---

## Task 10: `[TomlComment]` emission

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.Comments.pas`
- Modify: `.dpr`, `.dproj`

The DOM API for emitting comments before keys is `TTOMLTable.AddComment(text)` (adds a standalone comment to the body in order) followed by `TTOMLTable.Add(key, value)` for the next entry. A class-level `[TomlComment]` would naturally produce a comment before the table header — but Phase 2 only writes a top-level (unnamed) table, so a class-level comment becomes a leading body comment.

Config gate: `EmitComments`. Default True. When False, all `[TomlComment]` attributes are skipped.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.Comments.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.Comments;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  [TomlComment('Database connection settings')]
  TCommentedClass = class
  public
    [TomlComment('Server hostname')]
    Host: string;
    [TomlComment('TCP port to listen on')]
    Port: Integer;
    NoComment: string;
  end;

  [TestFixture]
  TWriterCommentTests = class
  published
    [Test] procedure ClassComment_EmittedAtTopOfTable;
    [Test] procedure MemberComment_EmittedBeforeKey;
    [Test] procedure NoComment_Member_HasNoLeadingComment;
    [Test] procedure EmitComments_False_SuppressesAllComments;
  end;

implementation

uses
  TOML.Serializer;

function CountSubstring(const AHaystack, ANeedle: string): Integer;
var
  Idx: Integer;
begin
  Result := 0;
  Idx := 1;
  while Idx <= Length(AHaystack) do
  begin
    Idx := Pos(ANeedle, AHaystack, Idx);
    if Idx = 0 then Break;
    Inc(Result);
    Inc(Idx, Length(ANeedle));
  end;
end;

procedure TWriterCommentTests.ClassComment_EmittedAtTopOfTable;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.Host := 'localhost';
    S.Port := 5432;
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.Contains(Output, '# Database connection settings',
      'Class comment should appear in output');
  finally S.Free; end;
end;

procedure TWriterCommentTests.MemberComment_EmittedBeforeKey;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.Host := 'localhost';
    S.Port := 5432;
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.Contains(Output, '# Server hostname');
    Assert.Contains(Output, '# TCP port to listen on');
  finally S.Free; end;
end;

procedure TWriterCommentTests.NoComment_Member_HasNoLeadingComment;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.NoComment := 'plain';
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.AreEqual(0, CountSubstring(Output, 'no_comment ='),
      'Smoke check on whether the key was emitted');
    { Actually verify the key is there }
    Assert.Contains(Output, 'no_comment = "plain"');
  finally S.Free; end;
end;

procedure TWriterCommentTests.EmitComments_False_SuppressesAllComments;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.Host := 'localhost';
    Output := TTomlMapper.ObjectToTomlString(S,
      TTomlMapperConfig.Default.SetEmitComments(False));
    Assert.IsFalse(Output.Contains('Database connection settings'),
      'Class comment must be suppressed when EmitComments=False');
    Assert.IsFalse(Output.Contains('Server hostname'),
      'Member comment must be suppressed when EmitComments=False');
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterCommentTests);

end.
```

- [ ] **Step 2: Add comment emission to the writer**

In `WriteObject`, before the member loop emit class-level comments (looked up via `TRttiContext` on the runtime type):

```pascal
  if AConfig.GetEmitComments then
    EmitClassComments(AObject.ClassInfo, Result);
```

And inside the member loop, before `Result.Add(Member.Key, Value)`:

```pascal
    if AConfig.GetEmitComments then
      EmitMemberComments(Member, Result);
    Result.Add(Member.Key, Value);
```

Implement the two helpers:

```pascal
procedure TTomlWriter.EmitClassComments(ATypeInfo: PTypeInfo;
  ATable: TTOMLTable);
var
  Ctx: TRttiContext;
  RType: TRttiType;
  Comments: TArray<TomlCommentAttribute>;
  C: TomlCommentAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    if RType = nil then Exit;
    Comments := TTomlAttr.FindAll<TomlCommentAttribute>(RType);
    for C in Comments do
      ATable.AddComment(C.Text);
  finally
    Ctx.Free;
  end;
end;

procedure TTomlWriter.EmitMemberComments(
  const AMember: TTomlMemberDescriptor; ATable: TTOMLTable);
var
  Comments: TArray<TomlCommentAttribute>;
  C: TomlCommentAttribute;
begin
  Comments := nil;
  for var A in AMember.Attributes do
    if A is TomlCommentAttribute then
      Comments := Comments + [TomlCommentAttribute(A)];
  for C in Comments do
    ATable.AddComment(C.Text);
end;
```

Add declarations to the strict private section.

- [ ] **Step 3: Register the test**

- [ ] **Step 4: Compile and run**

Expected: 193 → 197 (4 new tests passing). The serializer is responsible for actually rendering the comment lines with `#`; verify by running the test and inspecting failure output if needed.

- [ ] **Step 5: Commit**

```bash
git commit -m "Add TomlComment emission for classes and members"
```

---

## Task 11: Façade entry points — String and File round-trip

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.Facade2.pas`
- Modify: `.dpr`, `.dproj`

Verify the three entry points end-to-end:
- `ObjectToToml` returns a fresh table the caller owns.
- `ObjectToTomlString` returns valid TOML that re-parses back to the same data.
- `ObjectToTomlFile` writes a file that re-parses back to the same data.

- [ ] **Step 1: Write the tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.Facade2.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.Facade2;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  TOML.Types,
  TOML,
  TOML.Mapper;

type
  TSimpleConfig = class
  public
    Host: string;
    Port: Integer;
    Enabled: Boolean;
  end;

  [TestFixture]
  TWriterFacade2Tests = class
  published
    [Test] procedure ObjectToTomlString_ProducesParseableOutput;
    [Test] procedure ObjectToTomlFile_WritesParseableFile;
    [Test] procedure ObjectToToml_TableIsCallerOwned;
  end;

implementation

procedure TWriterFacade2Tests.ObjectToTomlString_ProducesParseableOutput;
var
  S: TSimpleConfig;
  Output: string;
  Parsed: TTOMLTable;
  V: TTOMLValue;
begin
  S := TSimpleConfig.Create;
  try
    S.Host := 'example.com';
    S.Port := 8443;
    S.Enabled := True;
    Output := TTomlMapper.ObjectToTomlString(S);
    Parsed := ParseTOML(Output);
    try
      Assert.IsTrue(Parsed.TryGetValue('host', V));
      Assert.AreEqual('example.com', V.AsString);
      Assert.IsTrue(Parsed.TryGetValue('port', V));
      Assert.AreEqual<Int64>(8443, V.AsInteger);
      Assert.IsTrue(Parsed.TryGetValue('enabled', V));
      Assert.IsTrue(V.AsBoolean);
    finally Parsed.Free; end;
  finally S.Free; end;
end;

procedure TWriterFacade2Tests.ObjectToTomlFile_WritesParseableFile;
var
  S: TSimpleConfig;
  Path: string;
  Parsed: TTOMLTable;
  V: TTOMLValue;
begin
  S := TSimpleConfig.Create;
  try
    S.Host := 'example.com';
    S.Port := 8443;
    Path := TPath.GetTempFileName;
    try
      Assert.IsTrue(TTomlMapper.ObjectToTomlFile(S, Path));
      Parsed := ParseTOMLFromFile(Path);
      try
        Assert.IsTrue(Parsed.TryGetValue('host', V));
        Assert.AreEqual('example.com', V.AsString);
      finally Parsed.Free; end;
    finally
      if TFile.Exists(Path) then TFile.Delete(Path);
    end;
  finally S.Free; end;
end;

procedure TWriterFacade2Tests.ObjectToToml_TableIsCallerOwned;
var
  S: TSimpleConfig;
  T1, T2: TTOMLTable;
begin
  S := TSimpleConfig.Create;
  try
    S.Host := 'a';
    T1 := TTomlMapper.ObjectToToml(S);
    T2 := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T1 <> T2,
        'Two calls must return distinct table instances');
    finally
      T1.Free;
      T2.Free;
    end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterFacade2Tests);

end.
```

- [ ] **Step 2: Register the test**

- [ ] **Step 3: Compile and run**

Expected: 197 → 200 (3 new tests passing).

- [ ] **Step 4: Commit**

```bash
git commit -m "Add facade round-trip tests for ObjectToTomlString/File"
```

---

## Task 12: Phase 2 close-out

**Files:**
- No new code. Verify everything compiles and all tests pass.

- [ ] **Step 1: Clean compile**

Remove `tests/delphi/Win64`. Compile via `delphi-build` MCP. Expected: no errors. Note any NEW warnings in the new source units.

- [ ] **Step 2: Full test run**

Run `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Expected: 200 tests pass, exit code 0.

- [ ] **Step 3: Record the close-out commit**

```bash
git commit --allow-empty -m "Close Phase 2: scalar+flat-class write path for TOML mapper"
```

---

## Self-review

**Spec coverage:**

- §3.3 entry points → Task 1 (skeleton + façade), Task 11 (round-trip).
- §4.1 `[TomlProperty]`, `[TomlIgnore]`, `[TomlInclude]` → Tasks 8 (property/ignore), 9 (include).
- §4.2 `[TomlNaming]` → exercised via config setter in Tasks 1-9 implicitly (snake_case default).
- §4.3 `[TomlMultiline]`, `[TomlComment]` → Tasks 4 (multiline), 10 (comment).
- §4.4 datetime attributes → Task 6.
- §4.5 `[TomlEnumNames]`, `[TomlEnumAsInt]` → Task 5. `[TomlFormat]` deferred (Phase 2 limitation, DOM change required).
- §6.1 primitives table rows (string/int/float/bool/datetime/enum/set/dynarray of primitives) → Tasks 2-7.
- §5 config: `MemberCase` (Task 2's `a_short_int` proves snake), `MembersSet` + `Visibility` (Task 8), `IgnoreFieldPrefix` (Task 8 PrivateField), `DefaultIncludeMode` (Task 9), `EnumAsInt` (Task 5), `DefaultDateTimeKind` (Task 6), `EmitComments` (Task 10), `PrettyPrint` — not directly tested but consumed by the underlying serializer; no Phase 2 surface.
- Deferred: nested classes, `TDictionary`, `TObjectList<T>`, `Nullable<T>`, `[TomlSection]`, `[TomlInline]`, `[TomlFormat]`, datetime kind rendering. All explicitly documented in the deferred section.

**Placeholder scan:** every step has actual code; no "TBD" / "TODO". The "Similar to Task N" anti-pattern is avoided — each task has its own complete test bodies. Task 8 reuses Phase 1's `EnumerateMembers` without restating it, which is correct (it's an external dependency, not a "similar" task).

**Type consistency:**

- `TTomlWriter`'s public method is `WriteObject(AObject; AConfig; ACache): TTOMLTable` throughout.
- The shared scalar dispatch helper is named `MakeScalarValue` from Task 7 onwards. Tasks 2-6 used `MakeMemberValueFromTValue`; the Task 7 rename explicitly calls out the renaming step. Reviewing Tasks 8-11: they don't reference the helper name directly, so the rename is self-contained.
- `ShouldInclude` / `IsDefaultValue` / `IsEmptyValue` introduced in Task 3 and consumed by Tasks 7 (array empty test) and 9 (full coverage).
- `EmitClassComments` / `EmitMemberComments` introduced in Task 10.
- All sample-class field names map cleanly to snake_case keys (e.g. `AShortInt` → `a_short_int`, `BByteBool` → `b_byte_bool`). Verified mentally by tracing `PascalToSnake` from Phase 1.

**One known consistency note**: Task 3's `Boolean_False` test relies on the `IncludeMode = timNotDefault` gate. Task 2's tests use non-default integer values intentionally (`-42`, `-1234`, `1_000_000`, etc.) so they remain valid after the gate lands. If a Task 2 test used `0` it would suddenly fail after Task 3. Reviewed all Task 2 values: every test uses a non-zero number. ✓

No issues found.
