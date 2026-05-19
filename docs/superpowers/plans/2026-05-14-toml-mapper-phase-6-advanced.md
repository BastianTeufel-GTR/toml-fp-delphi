# TOML Object Mapper — Phase 6 (Nullable + Variant + temCollect) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Land the three remaining "advanced" features in the Phase 6 scope from spec §11: `Nullable<T>` record + auto-handling, `Variant` member support, and the `temCollect` error mode with structured path reporting (`ITomlMapperErrors` already exists from Phase 1; this phase wires it into writer/reader).

**Architecture:** A new `src/TOML.Mapper.Nullables.pas` declares `Nullable<T>` as a generic record. Writer/reader detect `Nullable<T>` by RTTI name prefix (mirroring how `TObjectList<T>` is detected in Phase 4) and dispatch to dedicated `MakeNullableValue` / `ReadNullableValue` helpers that introspect `FHasValue`/`FValue` fields. `Variant` support adds `tkVariant` branches to the dispatch switches and uses `TVarData.VType` to pick the right `TTOMLValue` subclass. `temCollect` mode is implemented as a try/except wrapper inside each member-loop iteration in `PopulateObject`; failures are pushed to an `ITomlMapperErrors` collector reachable via a new `TTomlMapper.GetLastErrors` class method.

**Tech Stack:** Delphi 12 (Win64), `System.Rtti`, `System.TypInfo`, `System.Variants`, all Phase 1–5 mapper units, `delphi-build` MCP, DUnitX.

**Reference spec:** `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md` — §3.3 `Nullable<T>` row, §6.1 `Nullable<T>` and `Variant` mapping rules, §7.3 `TTomlNullableSerializer<T>` (mentioned but implemented as built-in detection in v1), §8.1 `temCollect` mode and error categories.

**Branch:** continue on `feature/object-mapper-phase-1`. End-of-Phase-5 state: 338 tests passing.

---

## Scope deferred (explicitly NOT in Phase 6)

These are spec items punted to later — Phase 6 is the last "core" phase before the documentation pass:

- `TomlCreatorAttribute` + `TomlInjectAttribute` — constructor-driven deserialization. The Phase 5 `[TomlFactory]` covers the same use cases with a different shape and is sufficient for v1.
- `TomlSetterAttribute` / `TomlGetterAttribute` — method-as-property bindings. Requires extending `EnumerateMembers` to surface methods. YAGNI for the configuration-loading use case.
- `[TomlSection]` (dotted-path placement of a flat property). Workable with nested-class fields; defer if any user actually requests it.
- TOML schema generation (`Neon.Core.Persistence.JSON.Schema` analog) — out of all Phase 1–7 scope.

If users surface a need for any of these, a Phase 6+ follow-up can land them.

---

## File structure

**New source unit:**

| File | Responsibility |
|---|---|
| `src/TOML.Mapper.Nullables.pas` | The `Nullable<T>` generic record (HasValue + Value + the From/Null/Default helpers). Pure data type; no mapper-specific behaviour. |

**Modified source units:**

| File | Change |
|---|---|
| `src/TOML.Mapper.Writer.pas` | (a) Detect `Nullable<T>` by record-name prefix in `MakeScalarValue`'s `tkRecord` branch, dispatch to new `MakeNullableValue` helper; (b) Add `tkVariant` branch dispatching to new `MakeVariantValue` helper; (c) `temCollect` integration in `WriteObject`'s loop wrapping each member with try/except that pushes errors to the collector when `AConfig.GetErrorMode = temCollect`. |
| `src/TOML.Mapper.Reader.pas` | Symmetric: `Nullable<T>` detection in `ReadMemberValue` and `PopulateObject`; `tkVariant` branch with `ReadVariantValue`; `temCollect` wrapper inside `PopulateObject`'s per-member loop. |
| `src/TOML.Mapper.pas` | Two new class methods: `TTomlMapper.GetLastErrors: ITomlMapperErrors` (returns the collector from the last `TomlToObject`/`PopulateFromToml` call) and a thread-local field to back it. |
| `src/TOML.Mapper.Config.pas` | (Optional) verify `GetErrorMode: TTomlErrorMode` accessor on `ITomlMapperConfig` is exposed (it already is from Phase 1 — verify). |

**New test units** (in `tests/delphi/`):

```
TOML.Tests.Mapper.NullableScalars.pas       (Tasks 1 + 2)
TOML.Tests.Mapper.NullableRoundTrip.pas     (Task 3)
TOML.Tests.Mapper.Variant.pas               (Tasks 4 + 5)
TOML.Tests.Mapper.CollectMode.pas           (Tasks 6 + 7)
TOML.Tests.Mapper.ErrorPaths.pas            (Task 8)
```

**Modified test-project files:** `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`.

---

## Conventions

- **Compile**: `mcp__delphi-build__compile_delphi_project` on `tests/delphi/TOML.Tests.dproj`, Win64/Debug. NEVER compile manually.
- **Run**: `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Exit 0 = pass.
- **Branch verify** before EVERY commit: `git rev-parse --abbrev-ref HEAD` = `feature/object-mapper-phase-1`. Detached → STOP / BLOCKED.
- **Commit**: ONE per task. Author already set. NEVER mention AI/Claude. NEVER use `--no-verify`.
- **Line endings**: CRLF.
- **Test-class prefixes**: `TS6N_*` (nullable), `TS6V_*` (variant), `TS6C_*` (collect mode), `TS6E_*` (error paths).
- **Win64 generic ambiguity**: use `Assert.AreEqual<Int64>(...)` or `Integer(Length(...))` casts where needed.

---

## Task 1: `Nullable<T>` generic record

Goal: a self-contained generic record with `HasValue`, `Value` (reading raises when null), `IsNull`, plus constructors. Pure additive — no integration yet.

**Files:**
- Create: `src/TOML.Mapper.Nullables.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.NullableScalars.pas` (only the record-shape tests for this task; integration tests in Tasks 2/3)
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Create `src/TOML.Mapper.Nullables.pas`**

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper.Nullables
  Purpose:   Generic Nullable<T> record for representing optional values
             without sentinel-value tricks. Used by the TOML mapper to omit
             keys when a value is "not set".

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Nullables;

interface

uses
  System.SysUtils;

type
  ENullableValueIsNull = class(Exception);

  /// <summary>Holds either a value of type T or no value at all.</summary>
  Nullable<T> = record
  strict private
    FHasValue: Boolean;
    FValue:    T;
    function GetValue: T;
  public
    /// <summary>Construct a Nullable wrapping AValue.</summary>
    constructor Create(const AValue: T);
    /// <summary>True when the Nullable holds a value, False when null.</summary>
    property HasValue: Boolean read FHasValue;
    /// <summary>True when the Nullable is null (inverse of HasValue).</summary>
    function IsNull: Boolean;
    /// <summary>The wrapped value; raises ENullableValueIsNull when null.</summary>
    property Value: T read GetValue;
    /// <summary>Set the Nullable to null.</summary>
    procedure Clear;
    /// <summary>Set the Nullable to a value.</summary>
    procedure SetValue(const AValue: T);
    /// <summary>Class operator: implicit conversion from T to Nullable<T>.</summary>
    class operator Implicit(const AValue: T): Nullable<T>;
    /// <summary>Class operator: explicit conversion from Nullable<T> to T (raises on null).</summary>
    class operator Explicit(const ANullable: Nullable<T>): T;
  end;

implementation

constructor Nullable<T>.Create(const AValue: T);
begin
  FValue    := AValue;
  FHasValue := True;
end;

function Nullable<T>.GetValue: T;
begin
  if not FHasValue then
    raise ENullableValueIsNull.Create('Nullable<T> has no value');
  Result := FValue;
end;

function Nullable<T>.IsNull: Boolean;
begin
  Result := not FHasValue;
end;

procedure Nullable<T>.Clear;
begin
  FHasValue := False;
  FValue    := Default(T);
end;

procedure Nullable<T>.SetValue(const AValue: T);
begin
  FValue    := AValue;
  FHasValue := True;
end;

class operator Nullable<T>.Implicit(const AValue: T): Nullable<T>;
begin
  Result.FValue    := AValue;
  Result.FHasValue := True;
end;

class operator Nullable<T>.Explicit(const ANullable: Nullable<T>): T;
begin
  Result := ANullable.GetValue;
end;

end.
```

- [ ] **Step 2: Test the record shape**

Create `tests/delphi/TOML.Tests.Mapper.NullableScalars.pas`:

```pascal
unit TOML.Tests.Mapper.NullableScalars;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Mapper.Nullables;

type
  [TestFixture]
  TNullableScalarTests = class
  public
    [Test] procedure Default_IsNull;
    [Test] procedure CreateWithValue_HasValueIsTrue;
    [Test] procedure Clear_RestoresNullState;
    [Test] procedure ValueOnNull_Raises;
    [Test] procedure ImplicitFromT_SetsValue;
    [Test] procedure ExplicitToT_ReturnsValue;
  end;

implementation

procedure TNullableScalarTests.Default_IsNull;
var N: Nullable<Integer>;
begin
  Assert.IsTrue(N.IsNull);
  Assert.IsFalse(N.HasValue);
end;

procedure TNullableScalarTests.CreateWithValue_HasValueIsTrue;
var N: Nullable<Integer>;
begin
  N := Nullable<Integer>.Create(42);
  Assert.IsTrue(N.HasValue);
  Assert.AreEqual<Integer>(42, N.Value);
end;

procedure TNullableScalarTests.Clear_RestoresNullState;
var N: Nullable<string>;
begin
  N := Nullable<string>.Create('hi');
  Assert.IsTrue(N.HasValue);
  N.Clear;
  Assert.IsTrue(N.IsNull);
end;

procedure TNullableScalarTests.ValueOnNull_Raises;
var N: Nullable<Integer>;
begin
  Assert.WillRaise(
    procedure begin N.Value; end,
    ENullableValueIsNull);
end;

procedure TNullableScalarTests.ImplicitFromT_SetsValue;
var N: Nullable<Integer>;
begin
  N := 7;   // implicit
  Assert.IsTrue(N.HasValue);
  Assert.AreEqual<Integer>(7, N.Value);
end;

procedure TNullableScalarTests.ExplicitToT_ReturnsValue;
var
  N: Nullable<Integer>;
  V: Integer;
begin
  N := Nullable<Integer>.Create(9);
  V := Integer(N);   // explicit
  Assert.AreEqual<Integer>(9, V);
end;

initialization
  TDUnitX.RegisterTestFixture(TNullableScalarTests);

end.
```

- [ ] **Step 3: Register**

Add `TOML.Mapper.Nullables` to `tests/delphi/TOML.Tests.dpr` as `..\..\src\TOML.Mapper.Nullables.pas` (mirror how other src units are registered). Add the test unit to both `.dpr` and `.dproj`.

- [ ] **Step 4: Compile + run**

Expect 338 + 6 = 344 passing.

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Nullables.pas \
        tests/delphi/TOML.Tests.Mapper.NullableScalars.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add Nullable<T> generic record with HasValue/Value/Clear"
```

---

## Task 2: Writer support for `Nullable<T>` members

Goal: detect a member typed `Nullable<T>` by record-name prefix (`Nullable<`). When `HasValue` is false, the member is omitted (regardless of `IncludeMode`). When `HasValue` is true, emit the inner value via the regular `MakeScalarValue` dispatch on the underlying `T`.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Modify: `tests/delphi/TOML.Tests.Mapper.NullableScalars.pas`

- [ ] **Step 1: Add `IsNullableType` and `MakeNullableValue` helpers**

In `src/TOML.Mapper.Writer.pas`, add to the strict-private section of `TTomlWriter`:

```pascal
    function MakeNullableValue(const AValue: TValue;
                               const AMember: TTomlMemberDescriptor;
                               AConfig: ITomlMapperConfig;
                               const APath: string;
                               out AEmitted: Boolean): TTOMLValue;
```

Also add a unit-level helper near the top of `implementation`:

```pascal
function IsNullableType(ATypeInfo: PTypeInfo): Boolean;
var
  Ctx:   TRttiContext;
  RType: TRttiType;
begin
  if (ATypeInfo = nil) or (ATypeInfo^.Kind <> tkRecord) then Exit(False);
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    Result := (RType <> nil) and RType.Name.StartsWith('Nullable<');
  finally
    Ctx.Free;
  end;
end;
```

Implementation of `MakeNullableValue`:

```pascal
function TTomlWriter.MakeNullableValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string; out AEmitted: Boolean): TTOMLValue;
var
  Ctx:        TRttiContext;
  RType:      TRttiType;
  HasField:   TRttiField;
  ValField:   TRttiField;
  HasValue:   Boolean;
  InnerVal:   TValue;
begin
  AEmitted := False;
  Result   := nil;
  Ctx := TRttiContext.Create;
  try
    RType    := Ctx.GetType(AValue.TypeInfo);
    HasField := RType.GetField('FHasValue');
    ValField := RType.GetField('FValue');
    if (HasField = nil) or (ValField = nil) then
      raise ETomlMapperException.Create(
        'Nullable<T> introspection failed for ' + AMember.RawName, APath);
    HasValue := HasField.GetValue(AValue.GetReferenceToRawData).AsBoolean;
    if not HasValue then Exit;   // null → omit; AEmitted stays False
    InnerVal := ValField.GetValue(AValue.GetReferenceToRawData);
    Result   := MakeScalarValue(InnerVal, AMember, AConfig, APath);
    AEmitted := True;
  finally
    Ctx.Free;
  end;
end;
```

- [ ] **Step 2: Hook the dispatch in `MakeScalarValue`'s `tkRecord` branch**

Currently the `tkRecord` arm calls `MakeRecordValue(AValue, AConfig, APath)`. Insert the nullable detection FIRST:

```pascal
    tkRecord:
      begin
        if IsNullableType(AValue.TypeInfo) then
        begin
          Result := MakeNullableValue(AValue, AMember, AConfig, APath, NullableEmitted);
          if not NullableEmitted then
          begin
            FreeAndNil(Result);
            // Signal omission to the caller. WriteObject's loop checks for
            // a sentinel below.
            Result := nil;
          end;
        end
        else
          Result := MakeRecordValue(AValue, AConfig, APath);
      end;
```

Add `NullableEmitted: Boolean` to `MakeScalarValue`'s `var` block.

Wait — `MakeScalarValue` returns a TTOMLValue; if it returns `nil`, the caller (`WriteObject`'s loop) currently does `Result.Add(Member.Key, Value)` which would call `Add(Key, nil)` and produce a stray nil entry. We need to teach the loop to skip nil.

In `WriteObject`'s loop:

```pascal
      Value := MakeScalarValue(V, Member, AConfig, Member.Key);
      if Value = nil then Continue;
      Result.Add(Member.Key, Value);
```

Add this guard. This is a one-line change but affects every existing member emission. The current dispatch never returns nil — verify by reading `MakeScalarValue`. All current branches either return a `TTOMLValue` or raise. The guard is safe.

- [ ] **Step 3: Tests — append to `TOML.Tests.Mapper.NullableScalars.pas`**

```pascal
type
  TS6N_Settings = class
  public
    Name:     string;
    MaxConn:  Nullable<Integer>;
    LogLevel: Nullable<string>;
  end;

  [TestFixture]
  TNullableWriteTests = class
  public
    [Test] procedure NullField_Omitted;
    [Test] procedure NonNullField_EmittedWithInnerValue;
    [Test] procedure MixedFields_EmitsOnlyHasValue;
  end;

implementation
...

procedure TNullableWriteTests.NullField_Omitted;
var
  S: TS6N_Settings;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  S := TS6N_Settings.Create;
  try
    S.Name := 'n';
    // MaxConn / LogLevel stay null
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('name', V));
      Assert.IsFalse(T.TryGetValue('max_conn', V));
      Assert.IsFalse(T.TryGetValue('log_level', V));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TNullableWriteTests.NonNullField_EmittedWithInnerValue;
var
  S: TS6N_Settings;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  S := TS6N_Settings.Create;
  try
    S.MaxConn := Nullable<Integer>.Create(50);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('max_conn', V));
      Assert.IsTrue(V is TTOMLInteger);
      Assert.AreEqual<Int64>(50, TTOMLInteger(V).Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TNullableWriteTests.MixedFields_EmitsOnlyHasValue;
var
  S: TS6N_Settings;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  S := TS6N_Settings.Create;
  try
    S.Name     := 'm';
    S.LogLevel := Nullable<string>.Create('info');
    // MaxConn stays null
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('log_level', V));
      Assert.AreEqual('info', TTOMLString(V).Value);
      Assert.IsFalse(T.TryGetValue('max_conn', V));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TNullableScalarTests);
  TDUnitX.RegisterTestFixture(TNullableWriteTests);
```

Add `TOML.Mapper.Nullables, TOML.Types, TOML.Mapper` to the unit's `uses`.

- [ ] **Step 4: Compile + run**

Expect 344 + 3 = 347 passing.

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas tests/delphi/TOML.Tests.Mapper.NullableScalars.pas
git commit -m "Write Nullable<T> members: omit null, emit inner value otherwise"
```

---

## Task 3: Reader support for `Nullable<T>` + round-trip

Goal: read a `Nullable<T>` field from a TOML key (set `FHasValue=True`, `FValue=<read T>`), or leave it null when the key is absent.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.NullableRoundTrip.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add `IsNullableType` to the reader (or move it to `TOML.Mapper.RTTI` so both writer and reader share it)**

Cleanest: move `IsNullableType` from `TOML.Mapper.Writer` to `TOML.Mapper.RTTI`'s interface section (one declaration, one implementation). Update the writer's `MakeNullableValue` to call the shared one.

Add to `src/TOML.Mapper.RTTI.pas` interface (near `ClassContainerKind`):

```pascal
/// <summary>True when ATypeInfo is a Nullable<T> generic record.</summary>
function IsNullableType(ATypeInfo: PTypeInfo): Boolean;
```

Move the implementation from the writer to the RTTI unit. Remove the writer's local copy.

- [ ] **Step 2: Add `ReadNullableValue` to `TTomlReader`**

Strict-private declaration:

```pascal
    function ReadNullableValue(AToml: TTOMLValue; ATarget: TRttiType;
                               const AMember: TTomlMemberDescriptor;
                               AConfig: ITomlMapperConfig;
                               const APath: string): TValue;
```

Implementation:

```pascal
function TTomlReader.ReadNullableValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  HasField: TRttiField;
  ValField: TRttiField;
  Inner:    TValue;
  RecVal:   TValue;
  Buf:      Pointer;
  True_:    Boolean;
begin
  TValue.Make(nil, ATarget.Handle, RecVal);
  Buf      := RecVal.GetReferenceToRawData;
  HasField := ATarget.GetField('FHasValue');
  ValField := ATarget.GetField('FValue');
  if (HasField = nil) or (ValField = nil) then
    raise ETomlMapperException.Create(
      'Nullable<T> introspection failed for ' + AMember.RawName, APath);

  if AToml = nil then
  begin
    // Should not happen via PopulateObject's TryGetValue, but be defensive.
    Result := RecVal;
    Exit;
  end;

  Inner := ReadMemberValue(AToml, ValField.FieldType, AMember, AConfig, APath);
  ValField.SetValue(Buf, Inner);
  True_ := True;
  HasField.SetValue(Buf, TValue.From<Boolean>(True_));
  Result := RecVal;
end;
```

- [ ] **Step 3: Dispatch in `ReadMemberValue` and `PopulateObject`**

In `ReadMemberValue`'s `tkRecord` case (which currently routes to `ReadRecordValue`), add:

```pascal
    tkRecord:
      begin
        if IsNullableType(ATarget.Handle) then
          Result := ReadNullableValue(AToml, ATarget, AMember, AConfig, APath)
        else
          Result := ReadRecordValue(AToml, ATarget, AConfig, APath);
      end;
```

`PopulateObject`'s per-member loop does NOT directly handle `tkRecord` — records fall through to `ReadMemberValue`. The change above is sufficient.

BUT: when a `Nullable<T>` field's TOML key is absent, `PopulateObject`'s loop currently does:

```pascal
      if not ATable.TryGetValue(Member.Key, Toml) then
      begin
        if MemberIsRequired(Member) then raise ...;
        Continue;
      end;
```

`Continue` leaves the field at its zero-initialised value, which for `Nullable<T>` is null. That's correct — no extra plumbing needed.

- [ ] **Step 4: Round-trip tests**

Create `tests/delphi/TOML.Tests.Mapper.NullableRoundTrip.pas`:

```pascal
unit TOML.Tests.Mapper.NullableRoundTrip;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Nullables;

type
  TS6N_Cfg = class
  public
    Name:     string;
    MaxConn:  Nullable<Integer>;
    LogLevel: Nullable<string>;
  end;

  [TestFixture]
  TNullableRoundTripTests = class
  public
    [Test] procedure AbsentKey_LeavesFieldNull;
    [Test] procedure PresentKey_PopulatesNullable;
    [Test] procedure WriteThenRead_NullPreserved;
    [Test] procedure WriteThenRead_ValuePreserved;
  end;

implementation

procedure TNullableRoundTripTests.AbsentKey_LeavesFieldNull;
const SRC = 'name = "n"' + sLineBreak;
var Cfg: TS6N_Cfg;
begin
  Cfg := TTomlMapper.TomlToObject<TS6N_Cfg>(SRC);
  try
    Assert.AreEqual('n', Cfg.Name);
    Assert.IsTrue(Cfg.MaxConn.IsNull);
    Assert.IsTrue(Cfg.LogLevel.IsNull);
  finally Cfg.Free; end;
end;

procedure TNullableRoundTripTests.PresentKey_PopulatesNullable;
const SRC = 'name = "n"' + sLineBreak +
            'max_conn = 100' + sLineBreak +
            'log_level = "warn"' + sLineBreak;
var Cfg: TS6N_Cfg;
begin
  Cfg := TTomlMapper.TomlToObject<TS6N_Cfg>(SRC);
  try
    Assert.IsTrue(Cfg.MaxConn.HasValue);
    Assert.AreEqual<Integer>(100, Cfg.MaxConn.Value);
    Assert.AreEqual('warn', Cfg.LogLevel.Value);
  finally Cfg.Free; end;
end;

procedure TNullableRoundTripTests.WriteThenRead_NullPreserved;
var Src, Dst: TS6N_Cfg; Toml: string;
begin
  Src := TS6N_Cfg.Create;
  try
    Src.Name := 'k';
    // both nullables stay null
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6N_Cfg>(Toml);
    try
      Assert.IsTrue(Dst.MaxConn.IsNull);
      Assert.IsTrue(Dst.LogLevel.IsNull);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

procedure TNullableRoundTripTests.WriteThenRead_ValuePreserved;
var Src, Dst: TS6N_Cfg; Toml: string;
begin
  Src := TS6N_Cfg.Create;
  try
    Src.Name     := 'v';
    Src.MaxConn  := Nullable<Integer>.Create(7);
    Src.LogLevel := Nullable<string>.Create('debug');
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6N_Cfg>(Toml);
    try
      Assert.AreEqual<Integer>(7, Dst.MaxConn.Value);
      Assert.AreEqual('debug',     Dst.LogLevel.Value);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TNullableRoundTripTests);

end.
```

- [ ] **Step 5: Register, compile, run**

Add to `.dpr` and `.dproj`. Expect 347 + 4 = 351 passing.

- [ ] **Step 6: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.RTTI.pas src/TOML.Mapper.Writer.pas \
        src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.NullableRoundTrip.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Read Nullable<T> members and share IsNullableType helper"
```

---

## Task 4: Writer support for `Variant` members

Goal: a `Variant` field's runtime type (`TVarData.VType`) decides which `TTOMLValue` to emit. Supported variants: integer, float, string, boolean, datetime, null/empty. Unsupported (record-array variants, dispatch interfaces, etc.) raise.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Variant.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add `MakeVariantValue`**

Strict-private declaration:

```pascal
    function MakeVariantValue(const AValue: TValue;
                              const AMember: TTomlMemberDescriptor;
                              const APath: string): TTOMLValue;
```

Add `System.Variants` to the implementation `uses`.

Implementation:

```pascal
function TTomlWriter.MakeVariantValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; const APath: string): TTOMLValue;
var
  V:  Variant;
  VT: TVarType;
begin
  V  := AValue.AsVariant;
  VT := VarType(V) and varTypeMask;

  if VarIsNull(V) or VarIsEmpty(V) then
    Exit(nil);   // omit null variants regardless of IncludeMode

  case VT of
    varSmallInt, varInteger, varShortInt, varByte, varWord, varLongWord,
    varInt64, varUInt64:
      Result := TTOMLInteger.Create(V);
    varSingle, varDouble, varCurrency:
      Result := TTOMLFloat.Create(Double(V));
    varBoolean:
      Result := TTOMLBoolean.Create(Boolean(V));
    varOleStr, varString, varUString:
      Result := TTOMLString.Create(VarToStr(V), tssBasic);
    varDate:
      Result := TTOMLDateTime.Create(TDateTime(V));
  else
    raise ETomlMapperException.Create(
      'Unsupported Variant type ' + IntToStr(VT) + ' for ' + AMember.RawName,
      APath);
  end;
end;
```

- [ ] **Step 2: Dispatch `tkVariant` in `MakeScalarValue`**

Add a new case branch:

```pascal
    tkVariant:
      Result := MakeVariantValue(AValue, AMember, APath);
```

Place it near the other scalar branches. The result `nil` (for empty/null variants) is now handled by the `if Value = nil then Continue` guard added in Task 2.

- [ ] **Step 3: Tests**

`tests/delphi/TOML.Tests.Mapper.Variant.pas` (writer-only here; reader tests in Task 5):

```pascal
unit TOML.Tests.Mapper.Variant;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Variants,
  TOML, TOML.Types, TOML.Mapper;

type
  TS6V_Box = class
  public
    Name: string;
    Any:  Variant;
  end;

  [TestFixture]
  TVariantWriteTests = class
  public
    [Test] procedure VariantInteger_EmitsAsInteger;
    [Test] procedure VariantFloat_EmitsAsFloat;
    [Test] procedure VariantString_EmitsAsString;
    [Test] procedure VariantBoolean_EmitsAsBoolean;
    [Test] procedure VariantNull_Omitted;
  end;

  [TestFixture]
  TVariantRoundTripTests = class      // populated in Task 5
  public
    [Test] procedure RoundTrips_Integer;
    [Test] procedure RoundTrips_String;
  end;

implementation

procedure TVariantWriteTests.VariantInteger_EmitsAsInteger;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Name := 'b'; B.Any := 42;
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.IsTrue(V is TTOMLInteger);
      Assert.AreEqual<Int64>(42, TTOMLInteger(V).Value);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantFloat_EmitsAsFloat;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Any := Double(3.14);
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.IsTrue(V is TTOMLFloat);
      Assert.AreEqual(3.14, TTOMLFloat(V).Value, 0.0001);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantString_EmitsAsString;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Any := 'hello';
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.AreEqual('hello', TTOMLString(V).Value);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantBoolean_EmitsAsBoolean;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Any := True;
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.IsTrue(V is TTOMLBoolean);
      Assert.IsTrue(TTOMLBoolean(V).Value);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantNull_Omitted;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Name := 'n'; B.Any := Null;
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsFalse(T.TryGetValue('any', V));
    finally T.Free; end;
  finally B.Free; end;
end;

// The round-trip tests are stubbed to pass after Task 5 lands.
procedure TVariantRoundTripTests.RoundTrips_Integer; begin Assert.Pass('Task 5'); end;
procedure TVariantRoundTripTests.RoundTrips_String;  begin Assert.Pass('Task 5'); end;

initialization
  TDUnitX.RegisterTestFixture(TVariantWriteTests);
  TDUnitX.RegisterTestFixture(TVariantRoundTripTests);

end.
```

Note: Use `Assert.Pass(...)` for the deferred tests rather than `[Ignore]` to keep the assertion count consistent. They'll be replaced with real bodies in Task 5.

- [ ] **Step 4: Register, compile, run**

Add to `.dpr` and `.dproj`. Expect 351 + 7 = 358 passing (5 active write tests + 2 trivial-pass round-trip stubs).

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.Variant.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Write Variant members based on runtime TVarData.VType"
```

---

## Task 5: Reader support for `Variant` + round-trip

Goal: read a TOML value into a `Variant` member, picking the variant type from the TOML kind. Replace the round-trip stubs from Task 4 with real bodies.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Modify: `tests/delphi/TOML.Tests.Mapper.Variant.pas`

- [ ] **Step 1: Add `ReadVariantValue`**

Strict-private declaration:

```pascal
    function ReadVariantValue(AToml: TTOMLValue; const APath: string): TValue;
```

Add `System.Variants` to the implementation uses.

Implementation:

```pascal
function TTomlReader.ReadVariantValue(AToml: TTOMLValue;
  const APath: string): TValue;
var
  V: Variant;
begin
  if AToml = nil then
  begin
    V := Null;
    Exit(TValue.FromVariant(V));
  end;
  if AToml is TTOMLInteger then
    V := TTOMLInteger(AToml).Value
  else if AToml is TTOMLFloat then
    V := TTOMLFloat(AToml).Value
  else if AToml is TTOMLBoolean then
    V := TTOMLBoolean(AToml).Value
  else if AToml is TTOMLString then
    V := TTOMLString(AToml).Value
  else if AToml is TTOMLDateTime then
    V := TTOMLDateTime(AToml).Value
  else
    raise ETomlMapperException.Create(
      'Cannot convert ' + AToml.ClassName + ' to Variant', APath);
  Result := TValue.FromVariant(V);
end;
```

- [ ] **Step 2: Dispatch in `ReadMemberValue`**

```pascal
    tkVariant:
      Result := ReadVariantValue(AToml, APath);
```

- [ ] **Step 3: Replace the stubs in `TVariantRoundTripTests`**

```pascal
procedure TVariantRoundTripTests.RoundTrips_Integer;
var Src, Dst: TS6V_Box; Toml: string;
begin
  Src := TS6V_Box.Create;
  try
    Src.Name := 'r'; Src.Any := 99;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6V_Box>(Toml);
    try
      Assert.AreEqual<Int64>(99, Integer(Dst.Any));
    finally Dst.Free; end;
  finally Src.Free; end;
end;

procedure TVariantRoundTripTests.RoundTrips_String;
var Src, Dst: TS6V_Box; Toml: string;
begin
  Src := TS6V_Box.Create;
  try
    Src.Name := 'r'; Src.Any := 'world';
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6V_Box>(Toml);
    try
      Assert.AreEqual('world', string(Dst.Any));
    finally Dst.Free; end;
  finally Src.Free; end;
end;
```

- [ ] **Step 4: Compile + run**

Expect 358 passing (no count change — the stubs become real tests; trivially-passing `Assert.Pass(...)` becomes a real assertion).

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas tests/delphi/TOML.Tests.Mapper.Variant.pas
git commit -m "Read Variant members from any TOML scalar kind"
```

---

## Task 6: `temCollect` mode — error collector plumbing on the reader

Goal: when `AConfig.GetErrorMode = temCollect`, the reader wraps each per-member operation in a try/except. On exception, the error is pushed into an `ITomlMapperErrors` collector with `Path` + `Message`. The offending field is left at its zero-initialised default and processing continues to the next member.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Modify: `src/TOML.Mapper.pas` (façade — `GetLastErrors` accessor)
- Create: `tests/delphi/TOML.Tests.Mapper.CollectMode.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Pass an error-collector down through `PopulateObject`'s loop**

Add a strict-private field to `TTomlReader`:

```pascal
    FErrors: ITomlMapperErrors;
```

In `PopulateObject`'s prologue, when the top-level call owns the auto-created list (`OwnsList`), also create the error collector:

```pascal
  OwnsList := FAutoCreated = nil;
  if OwnsList then
  begin
    FAutoCreated := TList<TObject>.Create;
    FErrors      := TTomlMapperErrors.Create;
  end;
  ...
```

On the success path AND the exception path, the collector is released only if the top-level call owns it AND we're transitioning back to "no active populate" state. But the caller (`TTomlMapper.TomlToObject<T>`) needs to retrieve it BEFORE the reader instance forgets it. The simplest contract: after the top-level `PopulateObject` completes (success or exception), the reader copies its `FErrors` into a thread-local-ish field on `TTomlMapper` that `GetLastErrors` exposes.

For Phase 6 simplicity, store the last-errors as a `class var` on `TTomlMapper` (single-threaded use; document that multi-threaded callers must serialize):

```pascal
type
  TTomlMapper = class
  strict private
    class var FLastErrors: ITomlMapperErrors;
  public
    class function GetLastErrors: ITomlMapperErrors;
    ...
```

Implementation:

```pascal
class function TTomlMapper.GetLastErrors: ITomlMapperErrors;
begin
  Result := FLastErrors;
end;
```

In `TTomlMapper.TomlToObject<T>` (and the other top-level entry points), capture `FLastErrors := Reader.GetErrors;` after the populate call returns. Reader exposes `GetErrors: ITomlMapperErrors` as a public method.

Add to `TTomlReader` public:

```pascal
    function GetErrors: ITomlMapperErrors;
```

Implementation:

```pascal
function TTomlReader.GetErrors: ITomlMapperErrors;
begin
  Result := FErrors;
end;
```

- [ ] **Step 2: Wrap each per-member iteration with try/except when `temCollect`**

In `PopulateObject`'s loop, wrap the per-member body:

```pascal
  for Member in Members do
  begin
    try
      if not ATable.TryGetValue(Member.Key, Toml) then
      begin
        if MemberIsRequired(Member) then
          raise ETomlMapperException.Create(
            'Required TOML key "' + Member.Key + '" missing',
            Member.Key);
        Continue;
      end;
      Target := MemberType(Member);
      ... existing dispatch chain ...
      SetMemberValue(Member, AObject, Value);
    except
      on E: Exception do
      begin
        if AConfig.GetErrorMode = temCollect then
        begin
          if FErrors <> nil then
            FErrors.Add(Member.Key, E.Message);
          Continue;
        end
        else
          raise;
      end;
    end;
  end;
```

Now an error in one member doesn't abort the whole read; subsequent members continue. The field of the failing member is left at its previous (zero-initialised) value because `SetMemberValue` was never reached.

- [ ] **Step 3: Surface collector via the façade**

In `src/TOML.Mapper.pas`, after each top-level entry point's populate call:

```pascal
  Reader.PopulateObject(...);
  TTomlMapper.FLastErrors := Reader.GetErrors;
```

Wrap in `try/except` so the collector is captured even on a raise (when `temRaise` mode).

- [ ] **Step 4: Tests — `tests/delphi/TOML.Tests.Mapper.CollectMode.pas`**

```pascal
unit TOML.Tests.Mapper.CollectMode;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config;

type
  TS6C_Cfg = class
  public
    Name: string;
    Port: Integer;
    Host: string;
  end;

  [TestFixture]
  TCollectModeTests = class
  public
    [Test] procedure StrictTypeMismatch_CollectedNotRaised;
    [Test] procedure GoodFieldsStillPopulated;
    [Test] procedure ErrorPathReported;
  end;

implementation

procedure TCollectModeTests.StrictTypeMismatch_CollectedNotRaised;
const SRC = 'name = "n"' + sLineBreak +
            'port = "not_a_number"' + sLineBreak +
            'host = "localhost"' + sLineBreak;
var
  CfgInt: ITomlMapperConfig;
  C: TS6C_Cfg;
  Errs: ITomlMapperErrors;
begin
  CfgInt := TTomlMapperConfig.Default
              .SetStrictTypes(True)
              .SetErrorMode(temCollect);
  // Must NOT raise:
  C := TTomlMapper.TomlToObject<TS6C_Cfg>(SRC, CfgInt);
  try
    Errs := TTomlMapper.GetLastErrors;
    Assert.IsNotNull(Errs);
    Assert.IsTrue(Errs.Count >= 1, 'Expected at least one collected error');
  finally C.Free; end;
end;

procedure TCollectModeTests.GoodFieldsStillPopulated;
const SRC = 'name = "n"' + sLineBreak +
            'port = "bad"' + sLineBreak +
            'host = "h"' + sLineBreak;
var
  CfgInt: ITomlMapperConfig;
  C: TS6C_Cfg;
begin
  CfgInt := TTomlMapperConfig.Default
              .SetStrictTypes(True)
              .SetErrorMode(temCollect);
  C := TTomlMapper.TomlToObject<TS6C_Cfg>(SRC, CfgInt);
  try
    Assert.AreEqual('n', C.Name);
    Assert.AreEqual('h', C.Host);
    Assert.AreEqual<Int64>(0, C.Port);   // failing field left at default
  finally C.Free; end;
end;

procedure TCollectModeTests.ErrorPathReported;
const SRC = 'name = "n"' + sLineBreak +
            'port = "x"' + sLineBreak;
var
  CfgInt: ITomlMapperConfig;
  C: TS6C_Cfg;
  Errs: ITomlMapperErrors;
begin
  CfgInt := TTomlMapperConfig.Default
              .SetStrictTypes(True)
              .SetErrorMode(temCollect);
  C := TTomlMapper.TomlToObject<TS6C_Cfg>(SRC, CfgInt);
  try
    Errs := TTomlMapper.GetLastErrors;
    Assert.IsTrue(Errs.Count >= 1);
    Assert.AreEqual('port', Errs[0].Path);
  finally C.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TCollectModeTests);

end.
```

- [ ] **Step 5: Register, compile, run**

Add to `.dpr` and `.dproj`. Expect 358 + 3 = 361 passing.

- [ ] **Step 6: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas src/TOML.Mapper.pas \
        tests/delphi/TOML.Tests.Mapper.CollectMode.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add temCollect error mode and TTomlMapper.GetLastErrors"
```

---

## Task 7: `temCollect` mode on the writer

Goal: writer can also collect errors (per-member emit can fail when a serializer raises). Same shape as Task 6 but on `TTomlWriter`.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Append to: `tests/delphi/TOML.Tests.Mapper.CollectMode.pas`

- [ ] **Step 1: Mirror the reader's error-collector plumbing on the writer**

Same field/getter pattern. In `WriteObject`'s loop, wrap each member emission:

```pascal
  for Member in Members do
  begin
    try
      ... existing emit logic ...
    except
      on E: Exception do
      begin
        if AConfig.GetErrorMode = temCollect then
        begin
          if FErrors <> nil then
            FErrors.Add(Member.Key, E.Message);
          Continue;
        end
        else
          raise;
      end;
    end;
  end;
```

The writer's top-level entry points (`ObjectToToml*`) similarly stash `FLastErrors` on `TTomlMapper` after the call.

- [ ] **Step 2: Test**

Append to `tests/delphi/TOML.Tests.Mapper.CollectMode.pas`:

```pascal
type
  TS6C_Bad = class
  public
    Name: string;
    // Bad: dynamic array of records with no fields — actually let's force
    // a real failure: use a TArray<some-class> that fails to serialize
    // because the element class lacks something. Simpler: use a custom
    // serializer that raises.
    Trigger: string;
  end;

[...]

  [TestFixture]
  TCollectModeWriterTests = class
  public
    [Test] procedure WriterErrorCollected_WhenSerializerRaises;
  end;

[...]

// Build a user serializer that raises unconditionally
type
  TS6C_AlwaysRaiseSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS6C_HostWithBad = class
  public
    Name: string;
    [TomlSerialize(TS6C_AlwaysRaiseSerializer)]
    Trigger: string;
  end;

[...]

class function TS6C_AlwaysRaiseSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(string);
end;

function TS6C_AlwaysRaiseSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
begin
  raise Exception.Create('intentional');
end;

function TS6C_AlwaysRaiseSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
begin
  Result := TValue.Empty;
end;

procedure TCollectModeWriterTests.WriterErrorCollected_WhenSerializerRaises;
var
  CfgInt: ITomlMapperConfig;
  H: TS6C_HostWithBad;
  T: TTOMLTable;
  Errs: ITomlMapperErrors;
begin
  CfgInt := TTomlMapperConfig.Default.SetErrorMode(temCollect);
  H := TS6C_HostWithBad.Create;
  try
    H.Name := 'n'; H.Trigger := 'x';
    T := TTomlMapper.ObjectToToml(H, CfgInt);
    try
      Errs := TTomlMapper.GetLastErrors;
      Assert.IsTrue(Errs.Count >= 1);
      Assert.AreEqual('trigger', Errs[0].Path);
    finally T.Free; end;
  finally H.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TCollectModeTests);
  TDUnitX.RegisterTestFixture(TCollectModeWriterTests);
```

Add `TOML.Mapper.Attributes` (for `TomlSerializeAttribute`) and `System.Rtti` / `System.TypInfo` to the unit's `uses` if not already present.

- [ ] **Step 3: Compile, run, commit**

Expect 361 + 1 = 362 passing.

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas src/TOML.Mapper.pas \
        tests/delphi/TOML.Tests.Mapper.CollectMode.pas
git commit -m "Add temCollect error mode to writer with serializer-failure capture"
```

---

## Task 8: Path breadcrumbs on every error

Goal: verify that errors raised during nested population include a structured dotted-path breadcrumb (`database.replicas[2].port`) in the `Path` field. Phase 1's `ETomlMapperException.Create(Message, Path)` already takes a path; this task ensures every raise site uses a meaningful path and adds a regression suite.

**Files:**
- Possible touches: `src/TOML.Mapper.Reader.pas`, `src/TOML.Mapper.Writer.pas` (only where existing raises pass an empty `''` path)
- Create: `tests/delphi/TOML.Tests.Mapper.ErrorPaths.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Audit existing raise sites**

```bash
grep -nE "ETomlMapperException.Create\([^,]+, *''\)" src/TOML.Mapper.*.pas
```

Any site passing an empty `''` path when it has access to a path string (`APath` parameter, `Member.Key`, etc.) should be updated to pass the meaningful path.

Common locations to inspect:
- `MakeIntegerValue` and other primitive helpers in Writer.
- `ReadIntegerValue`, `ReadFloatValue`, etc. in Reader.
- `MakeNullableValue` and `ReadNullableValue` (Tasks 2, 3).

Fix any found by replacing `''` with the local `APath`/`Member.Key`/etc.

- [ ] **Step 2: Verify nested array path format**

`ReadObjectListValue` and similar already produce `APath + '[' + IntToStr(I) + ']'` for nested-array element errors (Phase 4 Task 7). Confirm this is consistent.

`ReadRecordArrayValue` calls `ReadRecordValue(..., APath + '[' + IntToStr(I) + ']')` — confirmed.

For dict values: `APath + '.' + KV.Key`. Confirmed in `ReadDictionaryValue`.

For nested classes: the path passed into recursive `PopulateObject` is `Member.Key`. Inside the nested populate, errors get a path like `'replicas'`, not `'database.replicas'`. To get the dotted-path full breadcrumb, `PopulateObject` would need to maintain a path stack. That's a bigger refactor — defer.

For Phase 6, document the limitation: error paths are RELATIVE to the immediate containing object, not absolute from the root. Each error's `Path` identifies which member of WHICH object failed; the calling context can stack them if needed.

- [ ] **Step 3: Tests**

Create `tests/delphi/TOML.Tests.Mapper.ErrorPaths.pas`:

```pascal
unit TOML.Tests.Mapper.ErrorPaths;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config;

type
  TS6E_Cfg = class
  public
    Port: Integer;
  end;

  [TestFixture]
  TErrorPathTests = class
  public
    [Test] procedure TopLevelMember_PathIsMemberKey;
    [Test] procedure ArrayElement_PathIncludesIndex;
  end;

implementation

procedure TErrorPathTests.TopLevelMember_PathIsMemberKey;
const SRC = 'port = "bad"' + sLineBreak;
var
  CfgInt: ITomlMapperConfig;
  Exc:    ETomlMapperException;
begin
  CfgInt := TTomlMapperConfig.Default.SetStrictTypes(True);
  try
    TTomlMapper.TomlToObject<TS6E_Cfg>(SRC, CfgInt).Free;
    Assert.Fail('expected exception');
  except
    on E: ETomlMapperException do
    begin
      Exc := E;
      Assert.AreEqual('port', Exc.Path);
    end;
  end;
end;

procedure TErrorPathTests.ArrayElement_PathIncludesIndex;
const SRC = 'ports = [1, "bad", 3]' + sLineBreak;
type
  TS6E_Arr = class
  public
    Ports: TArray<Integer>;
  end;
var
  CfgInt: ITomlMapperConfig;
begin
  CfgInt := TTomlMapperConfig.Default.SetStrictTypes(True);
  try
    TTomlMapper.TomlToObject<TS6E_Arr>(SRC, CfgInt).Free;
    Assert.Fail('expected exception');
  except
    on E: ETomlMapperException do
      Assert.IsTrue(E.Path.Contains('['),
        Format('Path "%s" should contain "[" for array element error', [E.Path]));
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TErrorPathTests);

end.
```

- [ ] **Step 4: Register, compile, run, commit**

Expect 362 + 2 = 364 passing.

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.ErrorPaths.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Verify structured path reporting in nested error scenarios"
```

(Source files in the `git add` only if Step 1 found and fixed any empty-path raises.)

---

## Task 9: Close-out

Goal: file-size pulse, full sweep, README bump, summary commit.

- [ ] **Step 1: File-size pulse**

```bash
wc -l src/TOML.Mapper.*.pas
```

Flag anything > 1200 lines in the close-out commit body.

- [ ] **Step 2: Full sweep**

```bash
mcp__delphi-build__compile_delphi_project   # 0 errors required
tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue
echo "exit=$?"
```

Expect 364 tests, 0 failures, 0 leaks.

- [ ] **Step 3: README status bump**

Update the `**Object mapper status:**` block to mention Phase 6:

> "Phase 6 complete on `feature/object-mapper-phase-1` — advanced features now wired. Adds `Nullable<T>` generic record with auto-handling, `Variant` runtime-typed member support, and the `temCollect` error mode with `TTomlMapper.GetLastErrors` collector. Structured per-member error paths verified across nested scenarios."

- [ ] **Step 4: Close-out commit**

```bash
git rev-parse --abbrev-ref HEAD
git add README.md
git commit -m "$(cat <<'EOF'
Close Phase 6: Nullable, Variant, and temCollect mode in TOML mapper

Phase 6 of the toml-fp object mapper is complete on this branch.
Advanced features now in place:

- Nullable<T> generic record (HasValue / Value / Clear / IsNull plus
  implicit and explicit operators); writer omits null members, reader
  populates only when the key is present, round-trip preserves null vs.
  value distinction
- Variant member support driven by runtime TVarData.VType; supported
  variants: integer, float, string, boolean, date; null/empty omitted
- temCollect error mode wraps each per-member operation in try/except,
  pushes failures into ITomlMapperErrors with Path + Message, leaves the
  offending field at its zero-initialised default
- TTomlMapper.GetLastErrors public accessor for the collector
- Structured path reporting verified for top-level and nested-array
  scenarios

Deferred to v1.5+ follow-ups: TomlCreator/TomlInject, TomlSetter/TomlGetter,
[TomlSection], schema generation.

Test count: 364 passing on Win64/Debug, 0 failures, 0 leaks.
EOF
)"
```

---

## Self-review checklist

1. **Spec coverage** (§11 Phase 6):
   - Nullable<T> + auto-registered serializer — Tasks 1–3 ✓ (built-in dispatch instead of registered serializer; equivalent behaviour with simpler wiring)
   - Variant runtime-typed support — Tasks 4–5 ✓
   - temCollect + ITomlMapperErrors + path reporting — Tasks 6–8 ✓
   - Suites Nullables / Errors / Lifecycle — covered by NullableScalars / NullableRoundTrip / CollectMode / ErrorPaths fixtures ✓

2. **Placeholder scan**: no TBD / TODO; every step has real code.

3. **Type consistency**: `Nullable<T>` field names (`FHasValue`, `FValue`) consistent between writer/reader; `IsNullableType` shared in RTTI unit; `ITomlMapperErrors` API (`Count`, `[i]`, `Path`, `Message`) consistent across writer/reader plumbing.

4. **Test-count progression**: 338 → 344 → 347 → 351 → 358 → 358 → 361 → 362 → 364. Coherent.

5. **Test-class prefixes**: `TS6N_*` / `TS6V_*` / `TS6C_*` / `TS6E_*` avoid cross-unit collisions.

6. **Branch verification**: every commit step calls `git rev-parse --abbrev-ref HEAD`.
