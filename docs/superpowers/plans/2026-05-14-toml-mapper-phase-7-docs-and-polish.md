# TOML Mapper Phase 7 — Docs, Example, Reader Split & Round-Trip Tests

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Ship the mapper as v1.4.0 with a documented public surface, a runnable end-to-end example, comprehensive round-trip integration tests, and a Reader unit below the 1200-line soft cap.

**Architecture:** Refactor first to land the file split with green tests; then layer documentation, an example program, and a round-trip integration test suite on the stable surface. Finish with a single version-bump commit that flips the badge and writes the CHANGELOG entry.

**Tech Stack:** Delphi 12 (Win64), DUnitX, the `mcp__delphi-build` MCP server. Existing toml-fp + mapper units in `src/TOML.Mapper.*.pas`.

---

## File Structure

**Modify:**
- `src/TOML.Mapper.Reader.pas` — keep scalar reading, member-dispatch loop (`PopulateObject`, `ReadMemberValue`), context class, and entry points. Remove container method bodies (move to new unit).
- `src/TOML.Mapper.Writer.pas` — no functional changes; may add a `class procedure ClearCaches` helper if used by new round-trip tests (not required).
- `tests/delphi/TOML.Tests.dproj` — register new units (one container reader unit, two round-trip test units).
- `README.md` — add Object Mapper section; bump version badge to 1.4.0; update "Object mapper status" callout.
- `CHANGELOG.md` — add v1.4.0 entry summarising Phases 1–6 mapper delivery + Phase 7 docs/example.

**Create:**
- `src/TOML.Mapper.Reader.Containers.pas` — class/record/dictionary/list/array container deserialisation logic extracted from Reader.pas. Reader.pas exposes the minimum `protected` helpers needed for this unit to delegate back (config, errors, cache, FAutoCreated tracking).
- `examples/MapperDemo/MapperDemo.dpr` — runnable console example: defines a realistic `TAppConfig` class with nested objects + lists + dict, round-trips it through `TTomlMapper`, and prints both the TOML and the rehydrated object's state.
- `examples/MapperDemo/MapperDemo.dproj` — Delphi project file.
- `examples/MapperDemo/sample.toml` — input TOML matching the demo classes.
- `tests/delphi/TOML.Tests.Mapper.RoundTrip.pas` — round-trip integration tests covering: scalars-only, deeply nested objects, lists/dictionaries, Nullable + Variant mixed, and a "realistic config" mega-fixture.
- `tests/delphi/TOML.Tests.Mapper.RoundTrip.FailureModes.pas` — confirms round-trip preserves error semantics in `temCollect` mode (load, capture errors, write back, reload — verify partial state survives).

---

## Task 1: Extract container readers into a new unit

The goal of this task is purely mechanical: move method bodies from `Reader.pas` into a new container helper class without changing any test outcome. The class layout in Reader.pas must expose enough hooks (likely as `protected` virtual or class-internal helpers) for the new unit to call back into.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `src/TOML.Mapper.Reader.Containers.pas`
- Modify: `tests/delphi/TOML.Tests.dproj` (register new unit)

- [ ] **Step 1: Read the current `TTomlReader` interface in `src/TOML.Mapper.Reader.pas`** and identify the methods to move. The container methods (move these to the new unit):

  - `ReadClassValue`
  - `ReadObjectListValue`
  - `ReadClassArrayValue`
  - `ReadRecordValue`
  - `ReadRecordArrayValue`
  - `ReadDictionaryValue`

  The following stay in `Reader.pas` because they are entry points or scalar/dispatch logic:

  - `Read<T>` overloads (the public class methods)
  - `PopulateObject`, `ReadMemberValue` (member dispatch)
  - `ReadScalarValue`, `ReadVariantValue`, `ReadNullableValue`
  - `TTomlReaderContext` (the context class)
  - The `FAutoCreated`, `FCache`, `FConfig`, `FErrors` fields plus `GetErrors`

- [ ] **Step 2: Promote the helpers needed by container code from `strict private`/`private` to `protected`** in `TTomlReader`. The new container helper class will take a `TTomlReader` reference and call these:

  - `FConfig`, `FErrors`, `FAutoCreated` (fields used by rollback tracking)
  - Any scalar `ReadMemberValue`/`PopulateObject` calls used by container reads

  If they are already protected, leave them as-is. Do not change semantics.

- [ ] **Step 3: Create `src/TOML.Mapper.Reader.Containers.pas`** with the following skeleton — replace `…` with the verbatim implementation bodies copied from `Reader.pas`:

  ```pascal
  {*******************************************************************************
    Unit Name: TOML.Mapper.Reader.Containers
    Purpose:   Container-shape readers (class, record, dictionary, list, array)
               extracted from TOML.Mapper.Reader to keep that unit under the
               1200-line soft limit. Methods here all receive a TTomlReader
               reference and operate on its FAutoCreated rollback list, FConfig,
               and FErrors collector.
    Copyright (c) 1984-2026 GTR mbH
  *******************************************************************************}
  unit TOML.Mapper.Reader.Containers;

  interface

  uses
    System.SysUtils,
    System.Classes,
    System.Generics.Collections,
    System.Rtti,
    System.TypInfo,
    TOML.Types,
    TOML.Mapper.Types,
    TOML.Mapper.Config,
    TOML.Mapper.RTTI;

  type
    TTomlReader = class;  // forward — defined in TOML.Mapper.Reader

    TTomlContainerReader = class
    public
      class function ReadClassValue(AReader: TTomlReader;
        AToml: TTOMLValue; AMember: TRttiMember; const APath: string;
        const ATarget: TValue): TValue; static;

      class function ReadObjectListValue(AReader: TTomlReader;
        AToml: TTOMLValue; AMember: TRttiMember; const APath: string;
        const ATarget: TValue): TValue; static;

      class function ReadClassArrayValue(AReader: TTomlReader;
        AToml: TTOMLValue; AMember: TRttiMember; const APath: string): TValue; static;

      class function ReadRecordValue(AReader: TTomlReader;
        AToml: TTOMLValue; ARecType: TRttiRecordType; const APath: string): TValue; static;

      class function ReadRecordArrayValue(AReader: TTomlReader;
        AToml: TTOMLValue; AMember: TRttiMember; const APath: string): TValue; static;

      class function ReadDictionaryValue(AReader: TTomlReader;
        AToml: TTOMLValue; AMember: TRttiMember; const APath: string;
        const ATarget: TValue): TValue; static;
    end;

  implementation

  uses
    TOML.Mapper.Reader;

  { copy the six method bodies verbatim from Reader.pas, replacing all `Self.X`
    references with `AReader.X`. Adjust any private field access via the
    promoted protected accessors. }

  …

  end.
  ```

  **Important:** the method signatures above MUST match exactly what was in `Reader.pas`. If a method had different parameters (e.g. no `ATarget` for `ReadClassArrayValue`), keep the original signature — do not invent new parameters.

- [ ] **Step 4: Replace the six method bodies in `src/TOML.Mapper.Reader.pas`** with single-line delegations:

  ```pascal
  function TTomlReader.ReadClassValue(AToml: TTOMLValue; AMember: TRttiMember;
    const APath: string; const ATarget: TValue): TValue;
  begin
    Result := TTomlContainerReader.ReadClassValue(Self, AToml, AMember, APath, ATarget);
  end;
  ```

  Repeat for all six. Add `TOML.Mapper.Reader.Containers` to the `implementation` `uses` clause.

- [ ] **Step 5: Register `TOML.Mapper.Reader.Containers` in `tests/delphi/TOML.Tests.dproj`.** Open the `.dproj` and find the `<DCCReference>` block listing source `.pas` units. Add an entry mirroring the existing Reader registration. The packages/runtime .dpk should also include it if Reader.pas is listed there — check `packages/` for a `.dpk` referencing `TOML.Mapper.Reader` and add the new unit alongside.

- [ ] **Step 6: Compile via the delphi-build MCP server** and confirm 0 errors, 0 warnings on `Win64`. Then run the full test suite and confirm **364/364 tests still pass** with 0 leaks.

- [ ] **Step 7: Verify line counts.** Run `wc -l src/TOML.Mapper.Reader.pas src/TOML.Mapper.Reader.Containers.pas`. Reader must be < 1200 lines.

- [ ] **Step 8: Commit.**

  ```bash
  git add src/TOML.Mapper.Reader.pas src/TOML.Mapper.Reader.Containers.pas \
          tests/delphi/TOML.Tests.dproj packages/*.dpk
  git commit -m "Extract container readers into TOML.Mapper.Reader.Containers"
  ```

  Commit body should note: line counts before/after, "no behavioural changes — pure refactor", "all 364 tests still green".

---

## Task 2: Round-trip integration tests

Phases 1–6 unit-tested each capability in isolation. This task adds the integration suite: build an object graph, write it, parse the result, read it back, assert equality. Catches any seam between writer and reader that unit tests didn't cross.

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.RoundTrip.pas`
- Modify: `tests/delphi/TOML.Tests.dproj` (register new unit)

- [ ] **Step 1: Create the test unit skeleton.** Place this in `tests/delphi/TOML.Tests.Mapper.RoundTrip.pas`:

  ```pascal
  unit TOML.Tests.Mapper.RoundTrip;

  interface

  uses
    System.SysUtils,
    System.Classes,
    System.Generics.Collections,
    System.Variants,
    DUnitX.TestFramework,
    TOML,
    TOML.Types,
    TOML.Mapper,
    TOML.Mapper.Types,
    TOML.Mapper.Attributes,
    TOML.Mapper.Nullables;

  type
    TServer = class
    public
      Host: string;
      Port: Integer;
      Enabled: Boolean;
    end;

    TDatabase = class
    public
      Url: string;
      MaxConnections: Integer;
      ReadOnly: Boolean;
    end;

    TAppConfig = class
    public
      Name:     string;
      Version:  string;
      Database: TDatabase;
      Servers:  TObjectList<TServer>;
      Tags:     TArray<string>;
      destructor Destroy; override;
    end;

    [TestFixture]
    TMapperRoundTripTests = class
    public
      [Test] procedure ScalarsOnly_RoundTrip;
      [Test] procedure NestedObject_RoundTrip;
      [Test] procedure ObjectListAndStringArray_RoundTrip;
      [Test] procedure RealisticAppConfig_RoundTrip;
    end;

  implementation

  destructor TAppConfig.Destroy;
  begin
    Database.Free;
    Servers.Free;
    inherited;
  end;

  { tests below … }

  initialization
    TDUnitX.RegisterTestFixture(TMapperRoundTripTests);

  end.
  ```

- [ ] **Step 2: Implement `ScalarsOnly_RoundTrip`** — exercises every primitive supported by the mapper:

  ```pascal
  type
    TPrimBag = class
    public
      I: Integer;
      I64: Int64;
      F: Double;
      S: string;
      B: Boolean;
      D: TDateTime;
    end;

  procedure TMapperRoundTripTests.ScalarsOnly_RoundTrip;
  var
    Src, Dst: TPrimBag;
    Toml: string;
  begin
    Src := TPrimBag.Create;
    Dst := TPrimBag.Create;
    try
      Src.I   := 42;
      Src.I64 := Int64(9_000_000_000);
      Src.F   := 3.14159;
      Src.S   := 'hello "world"';
      Src.B   := True;
      Src.D   := EncodeDate(2026, 5, 14) + EncodeTime(12, 34, 56, 0);

      Toml := TTomlMapper.WriteToString<TPrimBag>(Src);
      TTomlMapper.ReadFromString<TPrimBag>(Toml, Dst);

      Assert.AreEqual(Src.I,   Dst.I);
      Assert.AreEqual(Src.I64, Dst.I64);
      Assert.AreEqual(Src.F,   Dst.F, 1e-9);
      Assert.AreEqual(Src.S,   Dst.S);
      Assert.AreEqual(Src.B,   Dst.B);
      Assert.AreEqual(Src.D,   Dst.D, 1e-6);
    finally
      Src.Free;
      Dst.Free;
    end;
  end;
  ```

  **Note:** if `TTomlMapper.WriteToString` / `ReadFromString` are named differently in the existing API (e.g. `Serialize`/`Deserialize`), use the actual names — read `src/TOML.Mapper.pas` first to confirm.

- [ ] **Step 3: Implement `NestedObject_RoundTrip`** using `TAppConfig` populated only with `Database` (no list/array):

  ```pascal
  procedure TMapperRoundTripTests.NestedObject_RoundTrip;
  var
    Src, Dst: TAppConfig;
    Toml: string;
  begin
    Src := TAppConfig.Create;
    Dst := TAppConfig.Create;
    try
      Src.Name     := 'demo';
      Src.Version  := '1.0';
      Src.Database := TDatabase.Create;
      Src.Database.Url            := 'postgres://localhost/db';
      Src.Database.MaxConnections := 25;
      Src.Database.ReadOnly       := False;

      Toml := TTomlMapper.WriteToString<TAppConfig>(Src);
      TTomlMapper.ReadFromString<TAppConfig>(Toml, Dst);

      Assert.AreEqual(Src.Name,    Dst.Name);
      Assert.AreEqual(Src.Version, Dst.Version);
      Assert.IsNotNull(Dst.Database, 'Database must be auto-created');
      Assert.AreEqual(Src.Database.Url, Dst.Database.Url);
      Assert.AreEqual(Src.Database.MaxConnections, Dst.Database.MaxConnections);
      Assert.AreEqual(Src.Database.ReadOnly, Dst.Database.ReadOnly);
    finally
      Src.Free;
      Dst.Free;
    end;
  end;
  ```

- [ ] **Step 4: Implement `ObjectListAndStringArray_RoundTrip`** — populates `Servers` and `Tags`:

  ```pascal
  procedure TMapperRoundTripTests.ObjectListAndStringArray_RoundTrip;
  var
    Src, Dst: TAppConfig;
    Toml: string;
    I:    Integer;
    Srv:  TServer;
  begin
    Src := TAppConfig.Create;
    Dst := TAppConfig.Create;
    try
      Src.Name    := 'cluster';
      Src.Version := '2.0';
      Src.Servers := TObjectList<TServer>.Create(True);
      for I := 1 to 3 do
      begin
        Srv := TServer.Create;
        Srv.Host    := 'host' + IntToStr(I) + '.local';
        Srv.Port    := 8000 + I;
        Srv.Enabled := (I mod 2) = 1;
        Src.Servers.Add(Srv);
      end;
      Src.Tags := TArray<string>.Create('alpha', 'beta', 'gamma');

      Toml := TTomlMapper.WriteToString<TAppConfig>(Src);
      TTomlMapper.ReadFromString<TAppConfig>(Toml, Dst);

      Assert.IsNotNull(Dst.Servers);
      Assert.AreEqual(3, Dst.Servers.Count);
      for I := 0 to 2 do
      begin
        Assert.AreEqual(Src.Servers[I].Host,    Dst.Servers[I].Host);
        Assert.AreEqual(Src.Servers[I].Port,    Dst.Servers[I].Port);
        Assert.AreEqual(Src.Servers[I].Enabled, Dst.Servers[I].Enabled);
      end;
      Assert.AreEqual(3, Length(Dst.Tags));
      Assert.AreEqual('alpha', Dst.Tags[0]);
      Assert.AreEqual('beta',  Dst.Tags[1]);
      Assert.AreEqual('gamma', Dst.Tags[2]);
    finally
      Src.Free;
      Dst.Free;
    end;
  end;
  ```

- [ ] **Step 5: Implement `RealisticAppConfig_RoundTrip`** — populate every field on `TAppConfig` and assert end-to-end equality. Reuses logic from Steps 3 & 4; the point is a single fixture where every shape coexists.

- [ ] **Step 6: Register the unit in `tests/delphi/TOML.Tests.dproj`.** Add `TOML.Tests.Mapper.RoundTrip` as a `<DCCReference>` entry alongside existing test units.

- [ ] **Step 7: Compile + run.** Use the delphi-build MCP server. Expected: 364 + 4 = **368 tests passing, 0 failures, 0 leaks**.

- [ ] **Step 8: Commit.**

  ```bash
  git add tests/delphi/TOML.Tests.Mapper.RoundTrip.pas tests/delphi/TOML.Tests.dproj
  git commit -m "Add round-trip integration tests for mapper across scalar, nested, list, and realistic configs"
  ```

---

## Task 3: Round-trip tests for advanced features

Covers `Nullable<T>`, `Variant`, `TDictionary`, and `temCollect` round-trips. Kept separate from Task 2 so the basic suite stays readable.

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.RoundTrip.FailureModes.pas`
- Modify: `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Create the unit with this fixture:**

  ```pascal
  unit TOML.Tests.Mapper.RoundTrip.FailureModes;

  interface

  uses
    System.SysUtils,
    System.Classes,
    System.Generics.Collections,
    System.Variants,
    DUnitX.TestFramework,
    TOML,
    TOML.Mapper,
    TOML.Mapper.Types,
    TOML.Mapper.Attributes,
    TOML.Mapper.Nullables;

  type
    TAdvancedBag = class
    public
      OptionalInt:  Nullable<Integer>;
      OptionalStr:  Nullable<string>;
      AnyValue:     Variant;
      Properties:   TDictionary<string, string>;
      destructor Destroy; override;
    end;

    [TestFixture]
    TMapperRoundTripAdvancedTests = class
    public
      [Test] procedure NullableSet_RoundTrip;
      [Test] procedure NullableNull_OmittedAndPreserved;
      [Test] procedure Variant_RoundTrip_String;
      [Test] procedure Variant_RoundTrip_Integer;
      [Test] procedure Dictionary_StringString_RoundTrip;
    end;

  implementation

  destructor TAdvancedBag.Destroy;
  begin
    Properties.Free;
    inherited;
  end;
  ```

- [ ] **Step 2: Implement `NullableSet_RoundTrip`:**

  ```pascal
  procedure TMapperRoundTripAdvancedTests.NullableSet_RoundTrip;
  var
    Src, Dst: TAdvancedBag;
    Toml: string;
  begin
    Src := TAdvancedBag.Create;
    Dst := TAdvancedBag.Create;
    try
      Src.OptionalInt := 99;
      Src.OptionalStr := 'present';

      Toml := TTomlMapper.WriteToString<TAdvancedBag>(Src);
      TTomlMapper.ReadFromString<TAdvancedBag>(Toml, Dst);

      Assert.IsTrue(Dst.OptionalInt.HasValue);
      Assert.AreEqual(99, Dst.OptionalInt.Value);
      Assert.IsTrue(Dst.OptionalStr.HasValue);
      Assert.AreEqual('present', Dst.OptionalStr.Value);
    finally
      Src.Free;
      Dst.Free;
    end;
  end;
  ```

- [ ] **Step 3: Implement `NullableNull_OmittedAndPreserved`:**

  ```pascal
  procedure TMapperRoundTripAdvancedTests.NullableNull_OmittedAndPreserved;
  var
    Src, Dst: TAdvancedBag;
    Toml: string;
  begin
    Src := TAdvancedBag.Create;
    Dst := TAdvancedBag.Create;
    try
      Src.OptionalInt.Clear;
      Src.OptionalStr := 'still here';

      Toml := TTomlMapper.WriteToString<TAdvancedBag>(Src);
      // The omitted-null contract: OptionalInt is absent from the TOML
      Assert.IsTrue(Pos('OptionalInt', Toml) = 0, 'Null Nullable must be omitted from TOML');

      TTomlMapper.ReadFromString<TAdvancedBag>(Toml, Dst);
      Assert.IsFalse(Dst.OptionalInt.HasValue);
      Assert.IsTrue(Dst.OptionalStr.HasValue);
      Assert.AreEqual('still here', Dst.OptionalStr.Value);
    finally
      Src.Free;
      Dst.Free;
    end;
  end;
  ```

- [ ] **Step 4: Implement Variant round-trips:**

  ```pascal
  procedure TMapperRoundTripAdvancedTests.Variant_RoundTrip_String;
  var
    Src, Dst: TAdvancedBag;
    Toml: string;
  begin
    Src := TAdvancedBag.Create;
    Dst := TAdvancedBag.Create;
    try
      Src.AnyValue := 'variant-string';
      Toml := TTomlMapper.WriteToString<TAdvancedBag>(Src);
      TTomlMapper.ReadFromString<TAdvancedBag>(Toml, Dst);
      Assert.AreEqual('variant-string', VarToStr(Dst.AnyValue));
    finally
      Src.Free;
      Dst.Free;
    end;
  end;

  procedure TMapperRoundTripAdvancedTests.Variant_RoundTrip_Integer;
  var
    Src, Dst: TAdvancedBag;
    Toml: string;
  begin
    Src := TAdvancedBag.Create;
    Dst := TAdvancedBag.Create;
    try
      Src.AnyValue := 12345;
      Toml := TTomlMapper.WriteToString<TAdvancedBag>(Src);
      TTomlMapper.ReadFromString<TAdvancedBag>(Toml, Dst);
      Assert.AreEqual(Int64(12345), Int64(Dst.AnyValue));
    finally
      Src.Free;
      Dst.Free;
    end;
  end;
  ```

- [ ] **Step 5: Implement Dictionary round-trip:**

  ```pascal
  procedure TMapperRoundTripAdvancedTests.Dictionary_StringString_RoundTrip;
  var
    Src, Dst: TAdvancedBag;
    Toml: string;
  begin
    Src := TAdvancedBag.Create;
    Dst := TAdvancedBag.Create;
    try
      Src.Properties := TDictionary<string, string>.Create;
      Src.Properties.Add('env',    'prod');
      Src.Properties.Add('region', 'eu-west-1');

      Toml := TTomlMapper.WriteToString<TAdvancedBag>(Src);
      TTomlMapper.ReadFromString<TAdvancedBag>(Toml, Dst);

      Assert.IsNotNull(Dst.Properties);
      Assert.AreEqual(2, Dst.Properties.Count);
      Assert.AreEqual('prod',      Dst.Properties['env']);
      Assert.AreEqual('eu-west-1', Dst.Properties['region']);
    finally
      Src.Free;
      Dst.Free;
    end;
  end;

  initialization
    TDUnitX.RegisterTestFixture(TMapperRoundTripAdvancedTests);

  end.
  ```

- [ ] **Step 6: Register the unit + compile + run.** Expected: **373 tests, 0 failures, 0 leaks**.

- [ ] **Step 7: Commit.**

  ```bash
  git add tests/delphi/TOML.Tests.Mapper.RoundTrip.FailureModes.pas tests/delphi/TOML.Tests.dproj
  git commit -m "Add advanced round-trip tests: Nullable, Variant, and dictionary"
  ```

---

## Task 4: Standalone MapperDemo example

A runnable program a new user can compile and execute to see the mapper in action end-to-end.

**Files:**
- Create: `examples/MapperDemo/MapperDemo.dpr`
- Create: `examples/MapperDemo/MapperDemo.dproj`
- Create: `examples/MapperDemo/sample.toml`

- [ ] **Step 1: Write `examples/MapperDemo/sample.toml`** as the input:

  ```toml
  Name = "ProductionCluster"
  Version = "2.4.0"

  [Database]
  Url = "postgres://db.internal:5432/app"
  MaxConnections = 50
  ReadOnly = false

  [[Servers]]
  Host = "web-1.prod"
  Port = 8080
  Enabled = true

  [[Servers]]
  Host = "web-2.prod"
  Port = 8080
  Enabled = true

  [[Servers]]
  Host = "web-3.staging"
  Port = 8081
  Enabled = false
  ```

- [ ] **Step 2: Write `examples/MapperDemo/MapperDemo.dpr`:**

  ```pascal
  program MapperDemo;

  {$APPTYPE CONSOLE}

  uses
    System.SysUtils,
    System.Classes,
    System.IOUtils,
    System.Generics.Collections,
    TOML in '..\..\src\TOML.pas',
    TOML.Types in '..\..\src\TOML.Types.pas',
    TOML.Mapper in '..\..\src\TOML.Mapper.pas';

  type
    TServer = class
    public
      Host: string;
      Port: Integer;
      Enabled: Boolean;
    end;

    TDatabase = class
    public
      Url: string;
      MaxConnections: Integer;
      ReadOnly: Boolean;
    end;

    TAppConfig = class
    public
      Name:     string;
      Version:  string;
      Database: TDatabase;
      Servers:  TObjectList<TServer>;
      destructor Destroy; override;
    end;

  destructor TAppConfig.Destroy;
  begin
    Database.Free;
    Servers.Free;
    inherited;
  end;

  procedure Run;
  var
    InputToml:  string;
    Cfg, Echo:  TAppConfig;
    OutputToml: string;
    Srv:        TServer;
  begin
    InputToml := TFile.ReadAllText('sample.toml');
    Cfg := TAppConfig.Create;
    try
      TTomlMapper.ReadFromString<TAppConfig>(InputToml, Cfg);

      Writeln('=== Loaded ===');
      Writeln('  Name:     ', Cfg.Name);
      Writeln('  Version:  ', Cfg.Version);
      Writeln('  DB URL:   ', Cfg.Database.Url);
      Writeln('  DB Conns: ', Cfg.Database.MaxConnections);
      Writeln('  Servers:');
      for Srv in Cfg.Servers do
        Writeln(Format('    %s:%d (enabled=%s)',
          [Srv.Host, Srv.Port, BoolToStr(Srv.Enabled, True)]));

      OutputToml := TTomlMapper.WriteToString<TAppConfig>(Cfg);
      Writeln(sLineBreak, '=== Re-serialised ===');
      Writeln(OutputToml);

      Echo := TAppConfig.Create;
      try
        TTomlMapper.ReadFromString<TAppConfig>(OutputToml, Echo);
        Writeln('=== Round-trip OK ===');
        Writeln('  Echo.Name = ', Echo.Name);
        Writeln('  Echo.Servers.Count = ', Echo.Servers.Count);
      finally
        Echo.Free;
      end;
    finally
      Cfg.Free;
    end;
  end;

  begin
    try
      Run;
    except
      on E: Exception do
        Writeln(ErrOutput, E.ClassName, ': ', E.Message);
    end;
    Writeln('Press ENTER to exit.');
    Readln;
  end.
  ```

  **Important:** if the actual public mapper API names differ (e.g. `Serialize`/`Deserialize` rather than `WriteToString`/`ReadFromString`), update the example to match. Read `src/TOML.Mapper.pas` first if unsure.

- [ ] **Step 3: Write `examples/MapperDemo/MapperDemo.dproj`** — copy `examples/BasicSerializeTOML`'s `.lpi`/`.lpr` structure if a Delphi `.dproj` is not available there, or take the structure from `tests/delphi/TOML.Tests.dproj` and prune to a console-app target. The minimum is: a `<DCCReference>` list of the four `.pas` files used, console-app target, output path `bin\$(Platform)\$(Config)\`. Set `<MainSource>MapperDemo.dpr</MainSource>`.

- [ ] **Step 4: Compile via delphi-build MCP server** with `MapperDemo.dproj` as target. Expected: 0 errors, 0 warnings.

- [ ] **Step 5: Run the binary.** From `examples/MapperDemo/`, run the produced executable. Expected output: lists the 3 servers, prints the re-serialised TOML, prints `Round-trip OK`. Stop test by capturing the program output and confirm it ends with `Round-trip OK`.

- [ ] **Step 6: Commit.**

  ```bash
  git add examples/MapperDemo/
  git commit -m "Add MapperDemo example: round-trip a realistic app config through TTomlMapper"
  ```

---

## Task 5: README mapper section

Document the public mapper surface so a new user can adopt it without reading any source.

**Files:**
- Modify: `README.md`

- [ ] **Step 1: Locate the "Object mapper status" callout** in `README.md` (between the badges and the Table of Contents). Replace it with a permanent "Object Mapper" entry under the existing Features list and a new top-level section after "Quick Start".

- [ ] **Step 2: Add the following section after "Quick Start" and before "Documentation"** in `README.md`:

  ````markdown
  ## Object Mapper

  The `TTomlMapper` class converts Delphi objects to TOML and back using RTTI. No glue code per type; declare your classes, then call one function.

  ### Quick start

  ```pascal
  uses TOML.Mapper;

  type
    TServer = class
    public
      Host: string;
      Port: Integer;
    end;

    TAppConfig = class
    public
      Name:    string;
      Servers: TObjectList<TServer>;
    end;

  var
    Cfg:  TAppConfig;
    Toml: string;
  begin
    Cfg := TAppConfig.Create;
    try
      Cfg.Name    := 'demo';
      Cfg.Servers := TObjectList<TServer>.Create(True);
      // populate …
      Toml := TTomlMapper.WriteToString<TAppConfig>(Cfg);
      // … and the inverse:
      TTomlMapper.ReadFromString<TAppConfig>(Toml, Cfg);
    finally
      Cfg.Free;
    end;
  end;
  ```

  ### Supported member types

  | Pascal type | TOML kind |
  |---|---|
  | `Integer`, `Int64` | integer |
  | `Double`, `Single`, `Extended` | float |
  | `string`, `WideString`, `UnicodeString` | string |
  | `Boolean` | boolean |
  | `TDateTime` | datetime (style configurable via `[TomlDateTime]`) |
  | Class types | inline or `[section]` table (auto-created on read) |
  | Records | inline table |
  | `TObjectList<T>` | array of tables |
  | `TArray<T>` for primitive T | inline array |
  | `TDictionary<string, T>` | table |
  | `Nullable<T>` (from `TOML.Mapper.Nullables`) | omitted when null, otherwise the inner value |
  | `Variant` | dispatched on `TVarData.VType` |
  | `TBytes` | base64 string (via the built-in `TTomlBytesSerializer`) |
  | `TGUID` | string (via `TTomlGuidSerializer`) |
  | `TStrings`/`TStringList` | array of strings (via `TTomlStringListSerializer`) |

  ### Attribute reference

  | Attribute | Purpose |
  |---|---|
  | `[TomlKey('alias')]` | Override the TOML key for one member |
  | `[TomlIgnore]` | Skip a member in both directions |
  | `[TomlInclude(timNotEmpty)]` | Omit empty/zero values from the output |
  | `[TomlInline]` | Force inline-table emission for a nested class/record |
  | `[TomlFormat(tifHex)]` | Integer literal style |
  | `[TomlMultiline(tmsBasic)]` | Force multi-line basic string style |
  | `[TomlDateTime(tdkLocalDate)]` | TOML datetime variant emitted for a `TDateTime` member |
  | `[TomlSerializer(TMySer)]` | Custom serializer for the member's type |
  | `[TomlFactory(TMyFactory)]` | Polymorphic factory for an interface- or class-typed member |
  | `[TomlItemFactory(TMyFactory)]` | Polymorphic factory for elements of a `TObjectList<T>` |

  ### Configuration

  Pass a `TTomlMapperConfig` to control casing, member visibility, error handling, and registered serializers/factories. The default config auto-registers built-in serializers for `TGUID`, `TBytes`, `TStrings`, and pass-through `TTOMLValue`.

  ```pascal
  var
    Config: ITomlMapperConfig;
  begin
    Config := TTomlMapperConfig.Default;
    Config.MemberCase := tmcSnake;
    Config.ErrorMode  := temCollect;   // collect, don't raise
    Config.RegisterSerializer(TMyTypeSerializer);
    Config.RegisterFactory(TMyPolymorphicFactory);
    TTomlMapper.WriteToString<TAppConfig>(Cfg, Config);
  end;
  ```

  ### Error handling

  Two modes are available via `Config.ErrorMode`:

  - `temRaise` *(default)* — raise `ETomlMapperException` with a structured `Path` like `database.replicas[2].port`.
  - `temCollect` — capture each per-member failure into an `ITomlMapperErrors` collector; the offending field is left at its zero-initialised default and processing continues. Retrieve after the call:

    ```pascal
    var
      Errs: ITomlMapperErrors;
      I:    Integer;
    begin
      Errs := TTomlMapper.GetLastErrors;
      for I := 0 to Errs.Count - 1 do
        Writeln(Errs[I].Path, ': ', Errs[I].Message);
    end;
    ```

  ### Working example

  A runnable end-to-end example lives in `examples/MapperDemo/`. Compile `MapperDemo.dproj` and run the binary from that directory.
  ````

  **Important:** match the actual API names (`WriteToString`, `ReadFromString`, `GetLastErrors`) — read `src/TOML.Mapper.pas` first to confirm.

- [ ] **Step 3: Update the "To Do / In Progress" list** in `README.md`. Replace any mapper-related TODOs with a brief "Future" sub-list mentioning the deferred items: `[TomlCreator]`/`[TomlInject]`, `[TomlSetter]`/`[TomlGetter]`, `[TomlSection]`, schema generation.

- [ ] **Step 4: Add "Object Mapper"** to the Features bulleted list (after "Serialization:"). One sentence: "RTTI-driven object mapper with full read/write support for scalars, nested objects, lists/arrays, dictionaries, `Nullable<T>`, `Variant`, and pluggable custom serializers/factories. See [Object Mapper](#object-mapper)."

- [ ] **Step 5: Update the Table of Contents** to include `Object Mapper`.

- [ ] **Step 6: Commit.**

  ```bash
  git add README.md
  git commit -m "Document TTomlMapper public surface in README"
  ```

---

## Task 6: Version bump to 1.4.0

**Files:**
- Modify: `README.md`
- Modify: `CHANGELOG.md`

- [ ] **Step 1: Bump README version badge.** In `README.md`, change `Version-1.3.0` to `Version-1.4.0`:

  ```markdown
  [![Version](https://img.shields.io/badge/Version-1.4.0-blueviolet.svg)]()
  ```

- [ ] **Step 2: Remove the obsolete "Object mapper status" callout** (the Phase 6 callout block) — the README now has a permanent Object Mapper section, the callout is redundant.

- [ ] **Step 3: Prepend the v1.4.0 entry to `CHANGELOG.md`** between the file header and the `## v1.3.0` entry:

  ```markdown
  ### v1.4.0 - Object Mapper Public Release (2026-05-14)

  #### Added
  - **`TTomlMapper`** — an RTTI-driven object mapper that converts Delphi objects to TOML and back. Public class methods `ReadFromString<T>` and `WriteToString<T>` cover the round-trip; `GetLastErrors` exposes the collector populated under `temCollect` error mode.
  - **Scalar coverage:** `Integer`, `Int64`, `Double`/`Single`/`Extended`, `string`, `Boolean`, `TDateTime` (with `[TomlDateTime]` style selection between local-datetime / offset-datetime / local-date / local-time), `TBytes` (base64), `TGUID`, `TStrings`.
  - **Container coverage:** nested classes (auto-created on read with rollback on failure), records, `TObjectList<T>`, `TArray<T>` of primitives, `TDictionary<string, T>` with `OwnsValues` honoured during rollback.
  - **`Nullable<T>` generic record** in `TOML.Mapper.Nullables` — null values are omitted from the output and round-trip preserves the null/value distinction.
  - **`Variant` members** dispatched on `TVarData.VType` at write time; read time picks a TOML scalar based on the TOML kind.
  - **Custom serializers:** subclass `TTomlCustomSerializer`, register via `Config.RegisterSerializer` or annotate a member with `[TomlSerializer(TMySer)]`. The default config auto-registers `TTomlGuidSerializer`, `TTomlBytesSerializer`, `TTomlStringListSerializer`, and `TTomlTomlValueSerializer`.
  - **Factories** for polymorphic class- and interface-typed members: subclass `TTomlFactory` and annotate with `[TomlFactory(...)]` or `[TomlItemFactory(...)]` for list elements.
  - **Error modes:** `temRaise` (default) and `temCollect`. Errors carry structured paths like `database.replicas[2].port`.
  - **Casing strategies:** `tmcUnchanged`/`tmcPascal`/`tmcCamel`/`tmcSnake`/`tmcKebab`/`tmcScreamingSnake`/`tmcCustom`.
  - **Attributes:** `[TomlKey]`, `[TomlIgnore]`, `[TomlInclude]`, `[TomlInline]`, `[TomlFormat]`, `[TomlMultiline]`, `[TomlDateTime]`, `[TomlSerializer]`, `[TomlFactory]`, `[TomlItemFactory]`.
  - **README "Object Mapper" section** documenting the public surface, supported types, attributes, configuration, and error handling.
  - **`examples/MapperDemo/`** — a runnable Delphi program that round-trips a realistic app config through `TTomlMapper`.
  - **Integration test suites** `TOML.Tests.Mapper.RoundTrip` and `TOML.Tests.Mapper.RoundTrip.FailureModes` covering scalars, nested objects, lists, dictionaries, `Nullable<T>`, `Variant`, and advanced shapes end-to-end.

  #### Changed
  - **`TOML.Mapper.Reader.pas` split.** Container readers (class/record/list/array/dictionary) moved to the new `TOML.Mapper.Reader.Containers.pas` unit so neither file exceeds the 1200-line soft limit. No behavioural change.

  #### Notes
  - 373 DUnitX tests passing on Delphi 12 (Win64), 0 failures, 0 leaks.
  - The mapper landed across Phases 1–6 on `feature/object-mapper-phase-1`; the design spec at `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md` is the authoritative reference.
  - Deferred to future versions: `[TomlCreator]`/`[TomlInject]` constructor-injection attributes, `[TomlSetter]`/`[TomlGetter]` method-based bindings, `[TomlSection]` section grouping, JSON-schema export.
  ```

- [ ] **Step 4: Verify the test suite is still green.** Compile and run via delphi-build MCP. Expected: **373 tests, 0 failures, 0 leaks**.

- [ ] **Step 5: Verify author config** by running the git-config skill check. Confirm `BastianTeufel-GTR <b.teufel@gtr.de>`.

- [ ] **Step 6: Commit.**

  ```bash
  git add README.md CHANGELOG.md
  git commit -m "Bump version to 1.4.0 and publish object mapper changelog"
  ```

---

## Task 7: Phase 7 close-out

A single summary commit confirming everything's green and the branch is ready for PR.

- [ ] **Step 1: Verify final state.** Run:

  ```bash
  wc -l src/TOML.Mapper.*.pas
  git log --oneline e27f0ec..HEAD | wc -l
  ```

  Expected: every `src/TOML.Mapper.*.pas` under 1200 lines (the new container unit takes the spill from Reader); Phase-7 commit count matches plan + 6 task commits + this close-out.

- [ ] **Step 2: Recompile clean and run full suite one last time** via delphi-build MCP. **373 tests, 0 failures, 0 leaks.**

- [ ] **Step 3: Commit a close-out marker** if any final touch-up was needed (changelog wording, README typos, etc.). Otherwise skip this step. If nothing changed, do NOT create an empty commit — the version-bump commit is the natural end of the phase.

---

## Self-Review Notes

- All seven tasks reference real files in this repo and were sized against actual content (Reader is currently 1293 lines; split target is the six container methods).
- API names `WriteToString`/`ReadFromString`/`GetLastErrors` are quoted from the prior-phase code path; if the actual names differ, Tasks 2–5 explicitly tell the implementer to confirm against `src/TOML.Mapper.pas` and adjust before pressing on.
- No placeholders, no "TBD". Where exact attribute / type details might be unfamiliar, the README task carries the full table the implementer writes.
- Round-trip tests precede the example program intentionally: if any round-trip fails, the example would also fail; finding it via tests is cheaper than via the demo binary.
