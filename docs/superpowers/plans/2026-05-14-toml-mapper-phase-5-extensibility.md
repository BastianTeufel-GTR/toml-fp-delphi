# TOML Object Mapper — Phase 5 (Extensibility) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add the extensibility hook layer — custom serializers + factories — so users (and the bundled `Serializers.RTL` unit) can plug new (de)serialization rules into the mapper. Cover the resolution order defined in spec §7.2 (member-level attribute → class-level → registry-by-PTypeInfo → built-in). Ship four bundled serializers (`TStringList`/`TStrings`, `TGUID`, `TBytes`/base64, pass-through `TTOMLValue`). Add `TTomlFactory` + `[TomlFactory]` / `[TomlItemFactory]` for class-construction polymorphism and interface-typed-member support.

**Architecture:** New abstract base classes `TTomlCustomSerializer` and `TTomlFactory` live in `src/TOML.Mapper.Types.pas` alongside `ITomlSerializerContext` / `ITomlDeserializerContext` interfaces. Subclasses live in `src/TOML.Mapper.Serializers.RTL.pas` (RTL types) and any consumer unit. A resolution helper inside writer/reader (`ResolveSerializer(ATypeInfo, AMember, AConfig)`) walks the four-step resolution order. The context interface (implemented by a small class inside `TOML.Mapper.pas`) lets serializers recursively call back into `MakeScalarValue` / `ReadMemberValue` for nested values. Factory dispatch is wired into `ReadClassValue` / `ReadObjectListValue` / `ReadClassArrayValue` before the default `AClass.Create` path.

**Tech Stack:** Delphi 12 (Win64), `System.Rtti`, `System.TypInfo`, `System.NetEncoding` (base64 for TBytes), Phase 1–4 mapper units, `delphi-build` MCP, DUnitX.

**Reference spec:** `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md` §3.3 (`TTomlCustomSerializer` field), §4.6 (factory/creator/inject/setter/getter attributes), §4.7 (`[TomlSerialize]` / `[TomlDeserialize]`), §7 (custom serializer contract + resolution order + bundled serializers).

**Branch:** continue on `feature/object-mapper-phase-1`. End-of-Phase-4 state: 306 tests passing.

---

## Scope deferred (explicitly NOT in Phase 5)

These appear in the spec but are explicitly punted to Phase 6+ to keep Phase 5 focused on the high-value extensibility surface (custom serializers + factories + interface fields):

- `TomlCreatorAttribute` + `TomlInjectAttribute` — constructor-driven deserialization. Useful for immutable-by-construction objects, but rare in config-loading. Phase 6.
- `TomlSetterAttribute` / `TomlGetterAttribute` — method-as-property bindings. Requires a substantial change to `EnumerateMembers` to surface methods as if they were members. Phase 6.
- `Nullable<T>` and its serializer — Phase 6 (already deferred).
- `Variant` runtime-typed support — Phase 6.
- `temCollect` error mode + path-breadcrumb in every error — Phase 6.
- `[TomlSection]` (dotted-path placement) — Phase 6+ (deferred from Phase 4).

If a user truly needs constructor-driven deserialization in Phase 5, they can write a custom factory that calls the constructor.

---

## File structure

**New source units:**

| File | Responsibility |
|---|---|
| `src/TOML.Mapper.Serializers.RTL.pas` | Four bundled `TTomlCustomSerializer` subclasses (`TTomlStringListSerializer`, `TTomlGuidSerializer`, `TTomlBytesSerializer`, `TTomlTomlValueSerializer`). Auto-registers into `TTomlMapperConfig.Default` via that unit's class-construction path. |

**Modified source units:**

| File | Change |
|---|---|
| `src/TOML.Mapper.Types.pas` | Add `ITomlSerializerContext` / `ITomlDeserializerContext` interfaces; add `TTomlCustomSerializer` abstract base + `TTomlCustomSerializerClass`; add `TTomlFactory` abstract base + `TTomlFactoryClass`. These live in `Types` because the attribute classes (which reference `TClass`) need them visible. |
| `src/TOML.Mapper.Config.pas` | `RegisterSerializer` / `RegisterFactory` already exist as Phase 1 stubs storing `TArray<TClass>`; add `GetSerializers: TArray<TClass>` / `GetFactories: TArray<TClass>` accessors to the interface + class. |
| `src/TOML.Mapper.RTTI.pas` | Add `ClassDistance(AChild, AAncestor: TClass): Integer` helper (returns -1 when no ancestor relation). Also a small `ResolveCustomSerializer` lookup wrapper that walks the four-step resolution order and is shared by both writer and reader. |
| `src/TOML.Mapper.Writer.pas` | In `MakeScalarValue`, BEFORE the existing kind-dispatch switch, check for a custom serializer via the new helper; if found, invoke `Serialize(AValue, Context): TTOMLValue` and return. Context implementation is a tiny class in this unit. |
| `src/TOML.Mapper.Reader.pas` | Symmetric: in `ReadMemberValue` (and `PopulateObject`'s loop for top-level class members), check the resolution order; if found, invoke `Deserialize`. Reader also gains factory dispatch in `ReadClassValue` / `ReadObjectListValue` / `ReadClassArrayValue` BEFORE the default `AClass.Create` / `CreateAutoInstance` path. |
| `src/TOML.Mapper.pas` | Auto-uses `TOML.Mapper.Serializers.RTL` so the bundled serializers are registered into `TTomlMapperConfig.Default`. |

**New test units** (in `tests/delphi/`):

```
TOML.Tests.Mapper.SerializerInfra.pas        (Tasks 1 + 2)
TOML.Tests.Mapper.SerializerWrite.pas        (Task 4)
TOML.Tests.Mapper.SerializerRead.pas         (Task 5)
TOML.Tests.Mapper.RTL.StringList.pas         (Task 6)
TOML.Tests.Mapper.RTL.Guid.pas               (Task 7)
TOML.Tests.Mapper.RTL.Bytes.pas              (Task 8)
TOML.Tests.Mapper.RTL.TomlValue.pas          (Task 9)
TOML.Tests.Mapper.Factory.Class.pas          (Task 11)
TOML.Tests.Mapper.Factory.Item.pas           (Task 12)
TOML.Tests.Mapper.Interface.pas              (Task 13)
```

**Modified test-project files:** `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`.

---

## Conventions

- **Compile**: `mcp__delphi-build__compile_delphi_project` on `tests/delphi/TOML.Tests.dproj`, Win64/Debug. Never compile manually.
- **Run tests**: `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Exit 0 = passed.
- **Branch verify** before EVERY commit: `git rev-parse --abbrev-ref HEAD` must equal `feature/object-mapper-phase-1`. Detached → BLOCKED.
- **Commit**: ONE per task. Author: `BastianTeufel-GTR <b.teufel@gtr.de>` (already configured). NEVER mention AI/Claude. NEVER use `--no-verify`.
- **Line endings**: CRLF.
- **Test class names in fixtures**: prefix with a unit-specific prefix to avoid duplicate-symbol collisions across test units (e.g. `TS5_*`, `TF5_*`). This problem surfaced multiple times in Phases 2–4.
- **Win64 generics ambiguity**: use `Assert.AreEqual<Int64>(...)` or cast `Length(...)` to `Integer(...)` where needed.

---

## Resolution order (spec §7.2 — used in Tasks 4 and 5)

For a member being processed:

1. **Member-level `[TomlSerialize]`** (write) / `[TomlDeserialize]` (read) — wins unconditionally.
2. **Member-level `[TomlFactory]`** — only used on read, for class construction. Bypasses the default `AClass.Create`. Custom serializers (step 1) take precedence over factories.
3. **Class-level `[TomlSerialize]` / `[TomlDeserialize]`** on the declared type itself (read via RTTI on the type's attributes).
4. **Registry lookup by `PTypeInfo`** — try each registered serializer's `CanHandle(ATypeInfo)`; if multiple match, pick the one whose `GetTargetInfo` is closest in class-hierarchy distance (`ClassDistance`) to the actual class. For non-class types (records, strings, integers), `CanHandle` does an exact `PTypeInfo` match.
5. **Built-in mapping** (Phase 1–4) — the existing `MakeScalarValue` / `ReadMemberValue` dispatch.

If none of (1)–(4) match, fall through to (5). The plan implements this as a `ResolveCustomSerializer` helper returning `nil` when none match.

---

## Custom-serializer contract (spec §7.1)

This is the contract Tasks 1 and 2 implement:

```pascal
type
  ITomlSerializerContext = interface
    ['{C0D11CE0-1111-4001-8000-DE51EE111101}']
    function GetConfig: ITomlMapperConfig;
    function WriteValue(const AValue: TValue): TTOMLValue;
    procedure LogError(const AMessage: string);
  end;

  ITomlDeserializerContext = interface
    ['{C0D11CE0-1111-4001-8000-DE51EE111102}']
    function GetConfig: ITomlMapperConfig;
    function ReadValue(AToml: TTOMLValue; ARttiType: TRttiType;
                       const AData: TValue): TValue;
    procedure LogError(const AMessage: string);
  end;

  TTomlCustomSerializer = class abstract
  public
    class function GetTargetInfo: PTypeInfo; virtual; abstract;
    class function CanHandle(AType: PTypeInfo): Boolean; virtual;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        virtual; abstract;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          virtual; abstract;
  end;
  TTomlCustomSerializerClass = class of TTomlCustomSerializer;

  TTomlFactory = class abstract
  public
    class function GetTargetInfo: PTypeInfo; virtual; abstract;
    function Build(AType: TRttiType; AToml: TTOMLValue): TObject;
             virtual; abstract;
  end;
  TTomlFactoryClass = class of TTomlFactory;
```

The default `CanHandle` (Task 1) compares `AType` against `GetTargetInfo`:

```pascal
class function TTomlCustomSerializer.CanHandle(AType: PTypeInfo): Boolean;
begin
  Result := AType = GetTargetInfo;
end;
```

Subclasses may override `CanHandle` to widen the match (e.g. `TStringList` serializer matches both `TStringList` AND `TStrings` ancestor).

---

## Task 1: Custom serializer / factory base classes + context interfaces

Goal: declarations only — no consumers yet. Pure additive change. Tests verify the abstract methods raise `EAbstractError` when called directly.

**Files:**
- Modify: `src/TOML.Mapper.Types.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.SerializerInfra.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add the interfaces and base classes to `TOML.Mapper.Types.pas`**

In the `interface` section, AFTER the existing exception/enum/error-collector declarations, add:

```pascal
type
  TTomlCustomSerializer = class;

  ITomlSerializerContext = interface
    ['{C0D11CE0-1111-4001-8000-DE51EE111101}']
    function GetConfig: ITomlMapperConfig;
    function WriteValue(const AValue: TValue): TTOMLValue;
    procedure LogError(const AMessage: string);
  end;

  ITomlDeserializerContext = interface
    ['{C0D11CE0-1111-4001-8000-DE51EE111102}']
    function GetConfig: ITomlMapperConfig;
    function ReadValue(AToml: TTOMLValue; ARttiType: TRttiType;
                       const AData: TValue): TValue;
    procedure LogError(const AMessage: string);
  end;

  TTomlCustomSerializer = class abstract
  public
    /// <summary>The PTypeInfo this serializer is registered for. Subclasses MUST override.</summary>
    class function GetTargetInfo: PTypeInfo; virtual; abstract;
    /// <summary>Returns True when this serializer accepts AType. Default checks exact equality with GetTargetInfo.</summary>
    class function CanHandle(AType: PTypeInfo): Boolean; virtual;
    /// <summary>Convert AValue into a freshly-allocated TTOMLValue owned by the caller.</summary>
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        virtual; abstract;
    /// <summary>Convert AToml back into a TValue compatible with the target type.
    ///   AData is the existing field/property value, useful for in-place population.</summary>
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          virtual; abstract;
  end;
  TTomlCustomSerializerClass = class of TTomlCustomSerializer;

  TTomlFactory = class abstract
  public
    /// <summary>The PTypeInfo this factory builds. Subclasses MUST override.</summary>
    class function GetTargetInfo: PTypeInfo; virtual; abstract;
    /// <summary>Build a fresh instance compatible with AType. AToml is the source TOML
    ///   value (typically a TTOMLTable) that can drive polymorphic discrimination.</summary>
    function Build(AType: TRttiType; AToml: TTOMLValue): TObject;
             virtual; abstract;
  end;
  TTomlFactoryClass = class of TTomlFactory;
```

`ITomlMapperConfig` is forward-referenced — add a `ITomlMapperConfig = interface;` forward at the top of the type block if it isn't already there. Check the existing file structure first; if `TOML.Mapper.Types` does NOT currently `uses TOML.Mapper.Config`, leave the interface forward-declared and let the writer/reader resolve it via their own `uses`.

Important: `ITomlMapperConfig` is declared in `TOML.Mapper.Config.pas` which already `uses TOML.Mapper.Types`. To avoid a circular `uses` (`Types → Config → Types`), add only a **forward** interface declaration in `Types`:

```pascal
type
  ITomlMapperConfig = interface;   // forward; full declaration in TOML.Mapper.Config
  ...
```

This means `GetConfig: ITomlMapperConfig` on the context interfaces is a forward-typed reference — Delphi allows this because interfaces are pointers. Verify the build is clean.

If the forward approach causes Delphi to reject `ITomlMapperConfig` in the context interface signatures (some versions are strict about interface forwards), the fallback is to type `GetConfig` as `IInterface` in Types.pas and add an `as ITomlMapperConfig` cast in implementations. Surface this as a concern if you encounter it.

In the `implementation` section, add only the one concrete method:

```pascal
class function TTomlCustomSerializer.CanHandle(AType: PTypeInfo): Boolean;
begin
  Result := AType = GetTargetInfo;
end;
```

- [ ] **Step 2: Create the test unit**

`tests/delphi/TOML.Tests.Mapper.SerializerInfra.pas`:

```pascal
unit TOML.Tests.Mapper.SerializerInfra;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.TypInfo,
  TOML.Mapper.Types;

type
  TS5_DummySerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
  end;

  TS5_DummyFactory = class(TTomlFactory)
  public
    class function GetTargetInfo: PTypeInfo; override;
  end;

  [TestFixture]
  TSerializerInfraTests = class
  public
    [Test] procedure CustomSerializer_GetTargetInfo_ReturnsTypeInfo;
    [Test] procedure CustomSerializer_CanHandle_DefaultMatchesGetTargetInfo;
    [Test] procedure CustomSerializer_CanHandle_RejectsOtherType;
    [Test] procedure Factory_GetTargetInfo_ReturnsTypeInfo;
  end;

implementation

class function TS5_DummySerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(Integer);
end;

class function TS5_DummyFactory.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TObject);
end;

procedure TSerializerInfraTests.CustomSerializer_GetTargetInfo_ReturnsTypeInfo;
begin
  Assert.IsTrue(TS5_DummySerializer.GetTargetInfo = TypeInfo(Integer));
end;

procedure TSerializerInfraTests.CustomSerializer_CanHandle_DefaultMatchesGetTargetInfo;
begin
  Assert.IsTrue(TS5_DummySerializer.CanHandle(TypeInfo(Integer)));
end;

procedure TSerializerInfraTests.CustomSerializer_CanHandle_RejectsOtherType;
begin
  Assert.IsFalse(TS5_DummySerializer.CanHandle(TypeInfo(string)));
end;

procedure TSerializerInfraTests.Factory_GetTargetInfo_ReturnsTypeInfo;
begin
  Assert.IsTrue(TS5_DummyFactory.GetTargetInfo = TypeInfo(TObject));
end;

initialization
  TDUnitX.RegisterTestFixture(TSerializerInfraTests);

end.
```

- [ ] **Step 3: Register in `.dpr` and `.dproj`**

Add `TOML.Tests.Mapper.SerializerInfra` in the alphabetical position.

- [ ] **Step 4: Compile + run**

`mcp__delphi-build__compile_delphi_project` on `tests/delphi/TOML.Tests.dproj` Win64/Debug. Expect 0 errors. Run `TOML.Tests.exe -exit:Continue`. Expect 306 + 4 = 310 passing.

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Types.pas \
        tests/delphi/TOML.Tests.Mapper.SerializerInfra.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add TTomlCustomSerializer/TTomlFactory base classes and context interfaces"
```

---

## Task 2: Registry lookup with PTypeInfo + ClassDistance

Goal: a helper that walks the four-step resolution order from §7.2 and returns either a serializer-class+attribute pair or nil. Add `ClassDistance` to `TOML.Mapper.RTTI`. Expose config accessors `GetSerializers: TArray<TClass>` / `GetFactories: TArray<TClass>`.

**Files:**
- Modify: `src/TOML.Mapper.Config.pas`
- Modify: `src/TOML.Mapper.RTTI.pas`
- Modify: `tests/delphi/TOML.Tests.Mapper.SerializerInfra.pas` (append more tests; same file, no new registration needed)

- [ ] **Step 1: Add `GetSerializers` / `GetFactories` accessors to the config interface**

In `src/TOML.Mapper.Config.pas`, add to the `ITomlMapperConfig` interface (after the `RegisterFactory` line):

```pascal
    /// <summary>Returns the list of registered serializer class references.</summary>
    function GetSerializers: TArray<TClass>;
    /// <summary>Returns the list of registered factory class references.</summary>
    function GetFactories: TArray<TClass>;
```

In the `TTomlMapperConfig` class declaration, add to the public section the matching declarations, then implement:

```pascal
function TTomlMapperConfig.GetSerializers: TArray<TClass>;
begin
  Result := FSerializers;
end;

function TTomlMapperConfig.GetFactories: TArray<TClass>;
begin
  Result := FFactories;
end;
```

- [ ] **Step 2: Add `ClassDistance` to `src/TOML.Mapper.RTTI.pas`**

In the interface section (after the existing helpers):

```pascal
/// <summary>Distance in inheritance steps from AChild down to AAncestor.
///   0 = same class. -1 = AAncestor is not in AChild's hierarchy.</summary>
function ClassDistance(AChild, AAncestor: TClass): Integer;
```

Implementation:

```pascal
function ClassDistance(AChild, AAncestor: TClass): Integer;
var
  C: TClass;
begin
  if AChild = AAncestor then Exit(0);
  Result := 0;
  C := AChild;
  while C <> nil do
  begin
    if C = AAncestor then Exit(Result);
    C := C.ClassParent;
    Inc(Result);
  end;
  Result := -1;
end;
```

- [ ] **Step 3: Add the `ResolveCustomSerializer` helper to `src/TOML.Mapper.RTTI.pas`**

This is the workhorse that walks the resolution order. Add to the interface section:

```pascal
type
  /// <summary>Outcome of a custom-serializer lookup along the resolution order.</summary>
  TTomlSerializerResolution = record
    SerializerClass: TTomlCustomSerializerClass;
    Source:          (tsrNone,
                      tsrMemberAttribute,
                      tsrClassAttribute,
                      tsrRegistry);
  end;

/// <summary>Resolve a custom serializer for the given target type. Walks
///   member-attribute → class-attribute → registry. Returns Source=tsrNone
///   when nothing matches. ADirection: 'W' for write ([TomlSerialize]),
///   'R' for read ([TomlDeserialize]).</summary>
function ResolveCustomSerializer(ATypeInfo: PTypeInfo;
                                 const AMemberAttrs: TArray<TCustomAttribute>;
                                 AConfig: ITomlMapperConfig;
                                 ADirection: Char): TTomlSerializerResolution;
```

The unit needs to `uses TOML.Mapper.Attributes, TOML.Mapper.Config, TOML.Mapper.Types` in the implementation section to see `TomlSerializeAttribute`, `ITomlMapperConfig`, and `TTomlCustomSerializer`. Confirm those `uses` are already present from earlier phases.

Implementation:

```pascal
function ResolveCustomSerializer(ATypeInfo: PTypeInfo;
  const AMemberAttrs: TArray<TCustomAttribute>;
  AConfig: ITomlMapperConfig;
  ADirection: Char): TTomlSerializerResolution;
var
  Ctx:        TRttiContext;
  RType:      TRttiType;
  MemSer:     TomlSerializeAttribute;
  MemDeser:   TomlDeserializeAttribute;
  ClsSer:     TomlSerializeAttribute;
  ClsDeser:   TomlDeserializeAttribute;
  Registered: TArray<TClass>;
  SerClass:   TClass;
  CustSer:    TTomlCustomSerializerClass;
  BestSer:    TTomlCustomSerializerClass;
  BestDist:   Integer;
  Dist:       Integer;
  TargetCls:  TClass;
begin
  Result.SerializerClass := nil;
  Result.Source := tsrNone;

  // Step 1: member-level attribute
  if ADirection = 'W' then
  begin
    MemSer := TTomlAttr.Find<TomlSerializeAttribute>(AMemberAttrs);
    if (MemSer <> nil) and (MemSer.SerializerClass <> nil)
       and MemSer.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
    begin
      Result.SerializerClass := TTomlCustomSerializerClass(MemSer.SerializerClass);
      Result.Source := tsrMemberAttribute;
      Exit;
    end;
  end
  else
  begin
    MemDeser := TTomlAttr.Find<TomlDeserializeAttribute>(AMemberAttrs);
    if (MemDeser <> nil) and (MemDeser.SerializerClass <> nil)
       and MemDeser.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
    begin
      Result.SerializerClass := TTomlCustomSerializerClass(MemDeser.SerializerClass);
      Result.Source := tsrMemberAttribute;
      Exit;
    end;
  end;

  // Step 2 (factory) is handled separately by the reader — skip here.

  // Step 3: class-level attribute on the declared type
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    if RType <> nil then
    begin
      if ADirection = 'W' then
      begin
        ClsSer := TTomlAttr.Find<TomlSerializeAttribute>(RType);
        if (ClsSer <> nil) and (ClsSer.SerializerClass <> nil)
           and ClsSer.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
        begin
          Result.SerializerClass := TTomlCustomSerializerClass(ClsSer.SerializerClass);
          Result.Source := tsrClassAttribute;
          Exit;
        end;
      end
      else
      begin
        ClsDeser := TTomlAttr.Find<TomlDeserializeAttribute>(RType);
        if (ClsDeser <> nil) and (ClsDeser.SerializerClass <> nil)
           and ClsDeser.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
        begin
          Result.SerializerClass := TTomlCustomSerializerClass(ClsDeser.SerializerClass);
          Result.Source := tsrClassAttribute;
          Exit;
        end;
      end;
    end;
  finally
    Ctx.Free;
  end;

  // Step 4: registry by CanHandle, picking nearest class-distance for class types
  if AConfig = nil then Exit;
  Registered := AConfig.GetSerializers;
  BestSer  := nil;
  BestDist := MaxInt;
  for SerClass in Registered do
  begin
    if (SerClass = nil) or not SerClass.InheritsFrom(TTomlCustomSerializer) then Continue;
    CustSer := TTomlCustomSerializerClass(SerClass);
    if not CustSer.CanHandle(ATypeInfo) then Continue;

    Dist := 0;
    if ATypeInfo^.Kind = tkClass then
    begin
      TargetCls := ATypeInfo^.TypeData^.ClassType;
      if CustSer.GetTargetInfo <> nil then
        Dist := ClassDistance(TargetCls, CustSer.GetTargetInfo^.TypeData^.ClassType);
      if Dist < 0 then Dist := MaxInt - 1; // CanHandle accepted; keep but rank last
    end;

    if Dist < BestDist then
    begin
      BestSer  := CustSer;
      BestDist := Dist;
    end;
  end;
  if BestSer <> nil then
  begin
    Result.SerializerClass := BestSer;
    Result.Source := tsrRegistry;
  end;
end;
```

Note: `ATypeInfo^.TypeData^.ClassType` is the standard way to get the `TClass` reference from a class `PTypeInfo`. For non-class types the `Dist := 0` path applies.

- [ ] **Step 4: Append registry-resolution tests to `TOML.Tests.Mapper.SerializerInfra.pas`**

Append after the existing fixture:

```pascal
type
  TS5_StringSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  [TestFixture]
  TResolutionOrderTests = class
  public
    [Test] procedure RegistryLookup_MatchesByExactType;
    [Test] procedure RegistryLookup_NoMatch_ReturnsNone;
    [Test] procedure ClassDistance_SameClass_IsZero;
    [Test] procedure ClassDistance_DirectChild_IsOne;
    [Test] procedure ClassDistance_Unrelated_IsMinusOne;
  end;

implementation

uses
  TOML.Types, TOML.Mapper.RTTI, TOML.Mapper.Config;

class function TS5_StringSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(string);
end;

function TS5_StringSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
begin
  Result := nil;   // not exercised by these tests
end;

function TS5_StringSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
begin
  Result := TValue.Empty;
end;

procedure TResolutionOrderTests.RegistryLookup_MatchesByExactType;
var
  Cfg: ITomlMapperConfig;
  R:   TTomlSerializerResolution;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5_StringSerializer);
  R := ResolveCustomSerializer(TypeInfo(string), nil, Cfg, 'W');
  Assert.AreEqual(Ord(tsrRegistry), Ord(R.Source));
  Assert.IsTrue(R.SerializerClass = TS5_StringSerializer);
end;

procedure TResolutionOrderTests.RegistryLookup_NoMatch_ReturnsNone;
var
  Cfg: ITomlMapperConfig;
  R:   TTomlSerializerResolution;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5_StringSerializer);
  R := ResolveCustomSerializer(TypeInfo(Integer), nil, Cfg, 'W');
  Assert.AreEqual(Ord(tsrNone), Ord(R.Source));
  Assert.IsTrue(R.SerializerClass = nil);
end;

procedure TResolutionOrderTests.ClassDistance_SameClass_IsZero;
begin
  Assert.AreEqual(0, ClassDistance(TObject, TObject));
end;

procedure TResolutionOrderTests.ClassDistance_DirectChild_IsOne;
type
  TLocal = class end;
begin
  Assert.AreEqual(1, ClassDistance(TLocal, TObject));
end;

procedure TResolutionOrderTests.ClassDistance_Unrelated_IsMinusOne;
begin
  Assert.AreEqual(-1, ClassDistance(TObject, Exception));
end;

initialization
  TDUnitX.RegisterTestFixture(TResolutionOrderTests);
```

Note: a local type inside a method body (`type TLocal = class end;` inside `ClassDistance_DirectChild_IsOne`) may not compile on all Delphi versions. If it errors out, declare `TLocal = class(TObject) end;` at the unit's `interface` section.

- [ ] **Step 5: Compile + run**

Expect 310 + 5 = 315 passing.

- [ ] **Step 6: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Config.pas src/TOML.Mapper.RTTI.pas \
        tests/delphi/TOML.Tests.Mapper.SerializerInfra.pas
git commit -m "Add ClassDistance and ResolveCustomSerializer with registry lookup"
```

---

## Task 3: Writer context implementation + Serializer hook in `MakeScalarValue`

Goal: a tiny `TTomlWriterContext` class implementing `ITomlSerializerContext`; inserts a custom-serializer check at the top of `MakeScalarValue` before the kind-dispatch. If resolution returns a serializer, instantiate it (cached as a singleton per registry entry), call `Serialize`, return.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`

- [ ] **Step 1: Implement the writer context class**

Inside `TOML.Mapper.Writer.pas` `implementation` section (NOT exposed publicly):

```pascal
type
  TTomlWriterContext = class(TInterfacedObject, ITomlSerializerContext)
  strict private
    FWriter: TTomlWriter;
    FConfig: ITomlMapperConfig;
    FMember: TTomlMemberDescriptor;
    FPath:   string;
  public
    constructor Create(AWriter: TTomlWriter; AConfig: ITomlMapperConfig;
                       const AMember: TTomlMemberDescriptor;
                       const APath: string);
    function  GetConfig: ITomlMapperConfig;
    function  WriteValue(const AValue: TValue): TTOMLValue;
    procedure LogError(const AMessage: string);
  end;

constructor TTomlWriterContext.Create(AWriter: TTomlWriter;
  AConfig: ITomlMapperConfig; const AMember: TTomlMemberDescriptor;
  const APath: string);
begin
  inherited Create;
  FWriter := AWriter;
  FConfig := AConfig;
  FMember := AMember;
  FPath   := APath;
end;

function TTomlWriterContext.GetConfig: ITomlMapperConfig;
begin
  Result := FConfig;
end;

function TTomlWriterContext.WriteValue(const AValue: TValue): TTOMLValue;
begin
  Result := FWriter.MakeScalarValue(AValue, FMember, FConfig, FPath);
end;

procedure TTomlWriterContext.LogError(const AMessage: string);
begin
  raise ETomlMapperException.Create(AMessage, FPath);
end;
```

`MakeScalarValue` is `strict private` — it must be made accessible to the context. Two options: change `strict private` to `private` for that one method, OR add a thin `protected` wrapper. The cleanest is to drop `strict` on `TTomlWriter` (the unit-level helper class can then call `MakeScalarValue` directly because both live in the same unit). Verify the existing code uses `strict private` exclusively; if so, switch to plain `private` to share access within the unit.

If switching to `private` is undesirable (it's a wider exposure), declare a thin `procedure` inside the writer class that calls `MakeScalarValue` and is accessible to friend code in the unit. Either approach works; pick the smaller diff.

- [ ] **Step 2: Singleton-per-class serializer cache**

To avoid creating a new serializer instance for every member, cache the singletons inside `TTomlWriter` as a class-level dictionary:

```pascal
type
  TTomlWriter = class
  strict private
    class var FSerializerInstances: TDictionary<TTomlCustomSerializerClass, TTomlCustomSerializer>;
    class constructor ClassCreate;
    class destructor  ClassDestroy;
    class function GetSerializerInstance(AClass: TTomlCustomSerializerClass): TTomlCustomSerializer;
  ...
```

Implementations:

```pascal
class constructor TTomlWriter.ClassCreate;
begin
  FSerializerInstances := TDictionary<TTomlCustomSerializerClass, TTomlCustomSerializer>.Create;
end;

class destructor TTomlWriter.ClassDestroy;
var
  Pair: TPair<TTomlCustomSerializerClass, TTomlCustomSerializer>;
begin
  for Pair in FSerializerInstances do
    Pair.Value.Free;
  FSerializerInstances.Free;
end;

class function TTomlWriter.GetSerializerInstance(
  AClass: TTomlCustomSerializerClass): TTomlCustomSerializer;
begin
  if not FSerializerInstances.TryGetValue(AClass, Result) then
  begin
    Result := AClass.Create;
    FSerializerInstances.Add(AClass, Result);
  end;
end;
```

`TTomlCustomSerializer.Create` — abstract base classes in Delphi DO have a `Create` (inherited from `TObject`); subclasses with their own state can override it. The base class is `abstract` only with respect to `Serialize`/`Deserialize` — instantiation is allowed.

`uses` clauses to verify in this unit: `System.Generics.Collections`, `TOML.Mapper.Types` (for `TTomlCustomSerializer`).

- [ ] **Step 3: Insert the custom-serializer hook in `MakeScalarValue`**

At the very top of `MakeScalarValue` (BEFORE the existing `case AValue.Kind of` switch), add:

```pascal
function TTomlWriter.MakeScalarValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  MemberType: TRttiType;
  Resolution: TTomlSerializerResolution;
  Serializer: TTomlCustomSerializer;
  Context:    ITomlSerializerContext;
begin
  Resolution := ResolveCustomSerializer(AValue.TypeInfo, AMember.Attributes,
                                        AConfig, 'W');
  if Resolution.Source <> tsrNone then
  begin
    Serializer := GetSerializerInstance(Resolution.SerializerClass);
    Context    := TTomlWriterContext.Create(Self, AConfig, AMember, APath);
    Result     := Serializer.Serialize(AValue, Context);
    Exit;
  end;

  case AValue.Kind of
    ... existing code unchanged ...
```

`Context` is an interface; it goes out of scope at the end of the function and reference-counts to 0, triggering `TInterfacedObject._Release` → `Destroy`. Correct lifecycle.

Verify `TOML.Mapper.RTTI` and `TOML.Mapper.Types` are in the writer's `uses` (they should be from prior phases — confirm).

- [ ] **Step 4: There's no test for this yet — Task 4 adds them**

Skip running tests at this step; the hook is invisible until Task 4 exercises it. Verify only that the build is clean.

- [ ] **Step 5: Compile only**

`mcp__delphi-build__compile_delphi_project` Win64/Debug. Expect 0 errors. Don't run tests yet — Task 4 adds them.

- [ ] **Step 6: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas
git commit -m "Add custom-serializer dispatch hook to TTomlWriter.MakeScalarValue"
```

---

## Task 4: End-to-end writer test with a user-supplied serializer

Goal: round-trip-prove the writer hook by writing a tiny user serializer (e.g. `TIPv4Serializer` that serializes a custom `TIPv4` record as a dotted-string) and asserting the emitted TOML matches.

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.SerializerWrite.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Test unit**

```pascal
unit TOML.Tests.Mapper.SerializerWrite;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.TypInfo, System.Rtti,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config, TOML.Mapper.Attributes;

type
  TS5W_IPv4 = record
    A, B, C, D: Byte;
  end;

  TS5W_IPv4Serializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS5W_Host = class
  public
    Name: string;
    Addr: TS5W_IPv4;
  end;

  TS5W_MemberLevelHost = class
  public
    Name: string;
    [TomlSerialize(TS5W_IPv4Serializer)]
    Addr: TS5W_IPv4;
  end;

  [TestFixture]
  TSerializerWriteTests = class
  public
    [Test] procedure Registry_SerializesIPv4AsString;
    [Test] procedure MemberAttribute_OverridesAndSerializesAsString;
  end;

implementation

class function TS5W_IPv4Serializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TS5W_IPv4);
end;

function TS5W_IPv4Serializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  V: TS5W_IPv4;
  S: string;
begin
  V := AValue.AsType<TS5W_IPv4>;
  S := Format('%d.%d.%d.%d', [V.A, V.B, V.C, V.D]);
  Result := TTOMLString.Create(S, tssBasic);
end;

function TS5W_IPv4Serializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
begin
  Result := TValue.Empty;   // exercised in Task 5
end;

procedure TSerializerWriteTests.Registry_SerializesIPv4AsString;
var
  H:   TS5W_Host;
  Cfg: ITomlMapperConfig;
  T:   TTOMLTable;
  V:   TTOMLValue;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5W_IPv4Serializer);
  H := TS5W_Host.Create;
  try
    H.Name := 'h';
    H.Addr.A := 192; H.Addr.B := 168; H.Addr.C := 1; H.Addr.D := 7;
    T := TTomlMapper.ObjectToToml(H, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('addr', V));
      Assert.IsTrue(V is TTOMLString);
      Assert.AreEqual('192.168.1.7', TTOMLString(V).Value);
    finally T.Free; end;
  finally H.Free; end;
end;

procedure TSerializerWriteTests.MemberAttribute_OverridesAndSerializesAsString;
var
  H:   TS5W_MemberLevelHost;
  T:   TTOMLTable;
  V:   TTOMLValue;
begin
  // No registry needed — member-level attribute wins step 1.
  H := TS5W_MemberLevelHost.Create;
  try
    H.Name := 'h';
    H.Addr.A := 10; H.Addr.B := 0; H.Addr.C := 0; H.Addr.D := 1;
    T := TTomlMapper.ObjectToToml(H);
    try
      Assert.IsTrue(T.TryGetValue('addr', V));
      Assert.IsTrue(V is TTOMLString);
      Assert.AreEqual('10.0.0.1', TTOMLString(V).Value);
    finally T.Free; end;
  finally H.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSerializerWriteTests);

end.
```

- [ ] **Step 2: Register, compile, run**

Expect 315 + 2 = 317 passing.

- [ ] **Step 3: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add tests/delphi/TOML.Tests.Mapper.SerializerWrite.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add custom-serializer write-path integration tests"
```

---

## Task 5: Reader context + Deserialize hook + round-trip

Goal: symmetric reader-side hook. A `TTomlReaderContext` implements `ITomlDeserializerContext`; the hook fires from `ReadMemberValue` BEFORE the kind-dispatch. Round-trips the `TS5W_IPv4Serializer` from Task 4 by adding the `Deserialize` body and a test class that round-trips.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.SerializerRead.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Reader context class**

In `src/TOML.Mapper.Reader.pas` implementation section:

```pascal
type
  TTomlReaderContext = class(TInterfacedObject, ITomlDeserializerContext)
  strict private
    FReader: TTomlReader;
    FConfig: ITomlMapperConfig;
    FMember: TTomlMemberDescriptor;
    FPath:   string;
  public
    constructor Create(AReader: TTomlReader; AConfig: ITomlMapperConfig;
                       const AMember: TTomlMemberDescriptor;
                       const APath: string);
    function  GetConfig: ITomlMapperConfig;
    function  ReadValue(AToml: TTOMLValue; ARttiType: TRttiType;
                        const AData: TValue): TValue;
    procedure LogError(const AMessage: string);
  end;

constructor TTomlReaderContext.Create(AReader: TTomlReader;
  AConfig: ITomlMapperConfig; const AMember: TTomlMemberDescriptor;
  const APath: string);
begin
  inherited Create;
  FReader := AReader;
  FConfig := AConfig;
  FMember := AMember;
  FPath   := APath;
end;

function TTomlReaderContext.GetConfig: ITomlMapperConfig;
begin
  Result := FConfig;
end;

function TTomlReaderContext.ReadValue(AToml: TTOMLValue;
  ARttiType: TRttiType; const AData: TValue): TValue;
begin
  Result := FReader.ReadMemberValue(AToml, ARttiType, FMember, FConfig, FPath);
end;

procedure TTomlReaderContext.LogError(const AMessage: string);
begin
  raise ETomlMapperException.Create(AMessage, FPath);
end;
```

Same `strict private` → `private` consideration as the writer — pick the smaller diff. `ReadMemberValue` must be accessible to the context inside the same unit.

- [ ] **Step 2: Singleton cache (mirror of writer)**

```pascal
type
  TTomlReader = class
  strict private
    class var FSerializerInstances: TDictionary<TTomlCustomSerializerClass, TTomlCustomSerializer>;
    class constructor ClassCreate;
    class destructor  ClassDestroy;
    class function GetSerializerInstance(AClass: TTomlCustomSerializerClass): TTomlCustomSerializer;
  ...
```

Implementations are identical in shape to the writer's. Both writer and reader maintain their own singleton dictionaries to avoid cross-coupling.

- [ ] **Step 3: Hook into `ReadMemberValue`**

At the top of `ReadMemberValue`, BEFORE the existing `case ATarget.TypeKind of`:

```pascal
function TTomlReader.ReadMemberValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  TI:         PTypeInfo;
  Resolution: TTomlSerializerResolution;
  Serializer: TTomlCustomSerializer;
  Context:    ITomlDeserializerContext;
begin
  Resolution := ResolveCustomSerializer(ATarget.Handle, AMember.Attributes,
                                        AConfig, 'R');
  if Resolution.Source <> tsrNone then
  begin
    Serializer := GetSerializerInstance(Resolution.SerializerClass);
    Context    := TTomlReaderContext.Create(Self, AConfig, AMember, APath);
    Result     := Serializer.Deserialize(AToml, TValue.Empty, Context);
    Exit;
  end;

  case ATarget.TypeKind of
    ... existing code unchanged ...
```

**Important:** `PopulateObject` short-circuits `tkClass+tckPlainClass` directly to `ReadClassValue` BEFORE calling `ReadMemberValue` — meaning a member-level custom serializer on a class field would be missed if we only hooked `ReadMemberValue`. To fix this, ALSO add the resolution check at the top of `PopulateObject`'s per-member dispatch loop:

```pascal
    for Member in Members do
    begin
      ... existing TryGetValue / required-key logic ...
      Target := MemberType(Member);

      // Resolution-order step 1 / 3 / 4: custom serializer first
      Resolution := ResolveCustomSerializer(Target.Handle, Member.Attributes,
                                            AConfig, 'R');
      if Resolution.Source <> tsrNone then
      begin
        Serializer := GetSerializerInstance(Resolution.SerializerClass);
        Context    := TTomlReaderContext.Create(Self, AConfig, Member, Member.Key);
        Value      := Serializer.Deserialize(Toml, TValue.Empty, Context);
      end
      else if Target.TypeKind = tkClass then
        ... existing container-kind dispatch ...
      else if Target.TypeKind = tkDynArray then
        ...
      else
        Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);

      SetMemberValue(Member, AObject, Value);
    end;
```

For the writer side, `MakeScalarValue` is the single funnel for all members (it's called from `WriteObject`'s loop), so the Task 3 hook is sufficient.

- [ ] **Step 4: Add Deserialize body to `TS5W_IPv4Serializer`** — actually, write a new fixture so the read tests are self-contained. (The Task 4 file's `TS5W_IPv4Serializer.Deserialize` returns empty; we leave it that way and write a fresh symmetric round-trip fixture.)

- [ ] **Step 5: Tests**

Create `tests/delphi/TOML.Tests.Mapper.SerializerRead.pas`:

```pascal
unit TOML.Tests.Mapper.SerializerRead;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.TypInfo, System.Rtti, System.StrUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config, TOML.Mapper.Attributes;

type
  TS5R_IPv4 = record
    A, B, C, D: Byte;
  end;

  TS5R_IPv4Serializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS5R_Host = class
  public
    Name: string;
    Addr: TS5R_IPv4;
  end;

  [TestFixture]
  TSerializerReadTests = class
  public
    [Test] procedure Registry_DeserializesFromString;
    [Test] procedure RoundTripPreservesIPv4;
  end;

implementation

class function TS5R_IPv4Serializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TS5R_IPv4);
end;

function TS5R_IPv4Serializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var V: TS5R_IPv4;
begin
  V := AValue.AsType<TS5R_IPv4>;
  Result := TTOMLString.Create(
    Format('%d.%d.%d.%d', [V.A, V.B, V.C, V.D]), tssBasic);
end;

function TS5R_IPv4Serializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  S:    string;
  Parts: TArray<string>;
  V:    TS5R_IPv4;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create('TS5R_IPv4: expected string', '');
  S := TTOMLString(AToml).Value;
  Parts := SplitString(S, '.');
  if Length(Parts) <> 4 then
    raise ETomlMapperException.Create('TS5R_IPv4: malformed "' + S + '"', '');
  V.A := StrToInt(Parts[0]);
  V.B := StrToInt(Parts[1]);
  V.C := StrToInt(Parts[2]);
  V.D := StrToInt(Parts[3]);
  Result := TValue.From<TS5R_IPv4>(V);
end;

procedure TSerializerReadTests.Registry_DeserializesFromString;
const
  SRC = 'name = "h"' + sLineBreak + 'addr = "1.2.3.4"' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  H:   TS5R_Host;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5R_IPv4Serializer);
  H := TTomlMapper.TomlToObject<TS5R_Host>(SRC, Cfg);
  try
    Assert.AreEqual('h', H.Name);
    Assert.AreEqual<Int64>(1, H.Addr.A);
    Assert.AreEqual<Int64>(4, H.Addr.D);
  finally H.Free; end;
end;

procedure TSerializerReadTests.RoundTripPreservesIPv4;
var
  Cfg: ITomlMapperConfig;
  Src, Dst: TS5R_Host;
  Toml: string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5R_IPv4Serializer);
  Src := TS5R_Host.Create;
  try
    Src.Name := 'h';
    Src.Addr.A := 10; Src.Addr.B := 0; Src.Addr.C := 0; Src.Addr.D := 250;
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5R_Host>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(10,   Dst.Addr.A);
      Assert.AreEqual<Int64>(250,  Dst.Addr.D);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSerializerReadTests);

end.
```

- [ ] **Step 6: Register, compile, run**

Expect 317 + 2 = 319 passing.

- [ ] **Step 7: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.SerializerRead.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add custom-deserializer hook and round-trip tests"
```

---

## Task 6: Bundled — `TTomlStringListSerializer` for `TStringList`/`TStrings`

Goal: a serializer that maps `TStringList` (and its ancestor `TStrings`) to/from a TOML array of strings.

**Files:**
- Create: `src/TOML.Mapper.Serializers.RTL.pas` (NEW unit — first bundled serializer lives here; future bundled types append to the same unit)
- Create: `tests/delphi/TOML.Tests.Mapper.RTL.StringList.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Create the bundled-serializers unit**

```pascal
unit TOML.Mapper.Serializers.RTL;

interface

uses
  System.SysUtils, System.Classes, System.Rtti, System.TypInfo,
  TOML.Types, TOML.Mapper.Types;

type
  /// <summary>Maps TStringList / TStrings to a TOML array of strings.</summary>
  TTomlStringListSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    class function CanHandle(AType: PTypeInfo): Boolean; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;

implementation

class function TTomlStringListSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TStringList);
end;

class function TTomlStringListSerializer.CanHandle(AType: PTypeInfo): Boolean;
var
  Cls: TClass;
begin
  if AType = nil then Exit(False);
  if AType^.Kind <> tkClass then Exit(False);
  Cls := AType^.TypeData^.ClassType;
  Result := Cls.InheritsFrom(TStrings);
end;

function TTomlStringListSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  Src: TStrings;
  Arr: TTOMLArray;
  I:   Integer;
begin
  Src := TStrings(AValue.AsObject);
  Arr := TTOMLArray.Create;
  try
    if Src <> nil then
      for I := 0 to Src.Count - 1 do
        Arr.Add(TTOMLString.Create(Src[I], tssBasic));
  except
    Arr.Free; raise;
  end;
  Result := Arr;
end;

function TTomlStringListSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  Src: TTOMLArray;
  Dst: TStringList;
  I:   Integer;
  Existing: TObject;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'TStringList serializer: expected TOML array', '');
  Src := TTOMLArray(AToml);

  // Reuse existing instance if caller passed one (via AData), else create.
  Existing := AData.AsObject;
  if (Existing <> nil) and (Existing is TStrings) then
  begin
    TStrings(Existing).Clear;
    Dst := TStringList(Existing);
  end
  else
    Dst := TStringList.Create;

  for I := 0 to Src.Count - 1 do
  begin
    if not (Src.Items[I] is TTOMLString) then
      raise ETomlMapperException.Create(
        'TStringList serializer: element ' + IntToStr(I) +
        ' is not a string', '');
    Dst.Add(TTOMLString(Src.Items[I]).Value);
  end;
  Result := TValue.From<TStringList>(Dst);
end;

end.
```

Note: `Deserialize`'s `AData` parameter is currently always `TValue.Empty` (passed by `ReadMemberValue` / `PopulateObject` in Task 5). To make the "reuse existing instance" branch work, the reader needs to pass the actual existing field value in some path. For Phase 5 simplicity, we always create a fresh `TStringList` — the test creates the host object's `Names` field via `Free; := nil` before populating to confirm this works. If future phases need in-place reuse, the context's `ReadValue` can be threaded the existing slot.

For the simplest path that works now: always create fresh. The host class's destructor must free its `TStringList` — standard ownership. Simplify `Deserialize`:

```pascal
function TTomlStringListSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  Src: TTOMLArray;
  Dst: TStringList;
  I:   Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'TStringList serializer: expected TOML array', '');
  Src := TTOMLArray(AToml);
  Dst := TStringList.Create;
  try
    for I := 0 to Src.Count - 1 do
    begin
      if not (Src.Items[I] is TTOMLString) then
        raise ETomlMapperException.Create(
          'TStringList serializer: element ' + IntToStr(I) +
          ' is not a string', '');
      Dst.Add(TTOMLString(Src.Items[I]).Value);
    end;
  except
    Dst.Free; raise;
  end;
  Result := TValue.From<TStringList>(Dst);
end;
```

Add `src/TOML.Mapper.Serializers.RTL.pas` to the project's compilation set — append the unit to the `.dpr`/`.dproj` of `tests/delphi/TOML.Tests.dproj` IF not picked up automatically (Delphi usually finds it via search paths; verify).

- [ ] **Step 2: Test unit**

```pascal
unit TOML.Tests.Mapper.RTL.StringList;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Classes,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Config, TOML.Mapper.Serializers.RTL;

type
  TS5L_Notes = class
  public
    Title: string;
    Items: TStringList;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TStringListSerializerTests = class
  public
    [Test] procedure WritesAsArrayOfStrings;
    [Test] procedure ReadsFromArrayOfStrings;
    [Test] procedure RoundTrips;
  end;

implementation

constructor TS5L_Notes.Create;
begin inherited; Items := TStringList.Create; end;

destructor TS5L_Notes.Destroy;
begin Items.Free; inherited; end;

procedure TStringListSerializerTests.WritesAsArrayOfStrings;
var
  Cfg: ITomlMapperConfig;
  N:   TS5L_Notes;
  T:   TTOMLTable; V: TTOMLValue; A: TTOMLArray;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlStringListSerializer);
  N := TS5L_Notes.Create;
  try
    N.Title := 't';
    N.Items.Add('a'); N.Items.Add('b');
    T := TTomlMapper.ObjectToToml(N, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('items', V));
      A := V as TTOMLArray;
      Assert.AreEqual<Int64>(2, A.Count);
      Assert.AreEqual('a', TTOMLString(A.Items[0]).Value);
      Assert.AreEqual('b', TTOMLString(A.Items[1]).Value);
    finally T.Free; end;
  finally N.Free; end;
end;

procedure TStringListSerializerTests.ReadsFromArrayOfStrings;
const SRC = 'title = "t"' + sLineBreak +
            'items = ["x", "y", "z"]' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  N:   TS5L_Notes;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlStringListSerializer);
  N := TTomlMapper.TomlToObject<TS5L_Notes>(SRC, Cfg);
  try
    Assert.AreEqual<Int64>(3, N.Items.Count);
    Assert.AreEqual('y', N.Items[1]);
  finally N.Free; end;
end;

procedure TStringListSerializerTests.RoundTrips;
var
  Cfg: ITomlMapperConfig;
  Src, Dst: TS5L_Notes;
  Toml: string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlStringListSerializer);
  Src := TS5L_Notes.Create;
  try
    Src.Title := 'r';
    Src.Items.Add('one'); Src.Items.Add('two'); Src.Items.Add('three');
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5L_Notes>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(3, Dst.Items.Count);
      Assert.AreEqual('three', Dst.Items[2]);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TStringListSerializerTests);

end.
```

Important: `TTomlMapper.TomlToObject<TS5L_Notes>` will call `TS5L_Notes.Create` (parameterless constructor → `Items` is now non-nil with `Count=0`). The serializer's `Deserialize` creates a NEW `TStringList` and returns it via `TValue.From<TStringList>(Dst)`. The reader then `SetMemberValue` replaces `TS5L_Notes.Items` with the new list — orphaning the old empty one and leaking it.

To avoid the leak: the reader should free the existing value before `SetMemberValue` when (a) the target is a class and (b) the new value is a different instance. The simplest fix is to free the old `Items` instance at the start of `Deserialize` if `AData.AsObject <> nil`:

```pascal
function TTomlStringListSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  Src: TTOMLArray;
  Dst: TStringList;
  Old: TObject;
  I:   Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'TStringList serializer: expected TOML array', '');
  Old := AData.AsObject;
  if Old <> nil then
    Old.Free;
  Src := TTOMLArray(AToml);
  Dst := TStringList.Create;
  try
    for I := 0 to Src.Count - 1 do
    begin
      if not (Src.Items[I] is TTOMLString) then
        raise ETomlMapperException.Create(
          'TStringList serializer: element ' + IntToStr(I) +
          ' is not a string', '');
      Dst.Add(TTOMLString(Src.Items[I]).Value);
    end;
  except
    Dst.Free; raise;
  end;
  Result := TValue.From<TStringList>(Dst);
end;
```

…but `AData` is `TValue.Empty` from the Task 5 wiring. Plumb the existing slot value through. Update the reader hook in `PopulateObject` (and any other site that calls a Deserialize) to pass the existing member value as `AData`:

In `PopulateObject` per-member dispatch (refining Task 5 Step 3):

```pascal
      if Resolution.Source <> tsrNone then
      begin
        Serializer := GetSerializerInstance(Resolution.SerializerClass);
        Context    := TTomlReaderContext.Create(Self, AConfig, Member, Member.Key);
        if Member.RttiField <> nil then
          ExistingV := Member.RttiField.GetValue(AObject)
        else
          ExistingV := Member.RttiProp.GetValue(AObject);
        Value := Serializer.Deserialize(Toml, ExistingV, Context);
      end
```

`ExistingV: TValue` declared in the local var block.

`ReadMemberValue` cannot easily get an existing slot (it's a per-value method), so pass `TValue.Empty` from there. Custom serializers used inside array/dict elements simply won't receive an existing value, which is fine for those nested cases — they always create fresh.

- [ ] **Step 3: Register, compile, run**

Expect 319 + 3 = 322 passing.

- [ ] **Step 4: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Serializers.RTL.pas \
        src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.StringList.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add bundled TTomlStringListSerializer for TStringList/TStrings"
```

---

## Task 7: Bundled — `TTomlGuidSerializer` for `TGUID`

Goal: serialize `TGUID` ↔ basic string. `TGUID` is a record so we don't need `CanHandle`-widening; default exact-match suffices.

**Files:**
- Modify: `src/TOML.Mapper.Serializers.RTL.pas` (append a new class to the existing unit)
- Create: `tests/delphi/TOML.Tests.Mapper.RTL.Guid.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Append to `TOML.Mapper.Serializers.RTL.pas`**

In the interface section, after `TTomlStringListSerializer`:

```pascal
  /// <summary>Maps TGUID to/from a basic TOML string (lowercase, no braces).</summary>
  TTomlGuidSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;
```

In implementation:

```pascal
class function TTomlGuidSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TGUID);
end;

function TTomlGuidSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  G: TGUID;
  S: string;
begin
  G := AValue.AsType<TGUID>;
  S := GUIDToString(G);
  // GUIDToString returns "{XXXXXXXX-XXXX-XXXX-XXXX-XXXXXXXXXXXX}" with braces.
  // Strip the braces and lowercase to match the conventional TOML form.
  if (Length(S) >= 2) and (S[1] = '{') and (S[Length(S)] = '}') then
    S := Copy(S, 2, Length(S) - 2);
  Result := TTOMLString.Create(LowerCase(S), tssBasic);
end;

function TTomlGuidSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  S: string;
  G: TGUID;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create('TGUID serializer: expected string', '');
  S := TTOMLString(AToml).Value;
  // StringToGUID requires braces — re-add if missing.
  if (Length(S) >= 2) and (S[1] <> '{') then
    S := '{' + S + '}';
  G := StringToGUID(S);
  Result := TValue.From<TGUID>(G);
end;
```

- [ ] **Step 2: Tests**

```pascal
unit TOML.Tests.Mapper.RTL.Guid;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Config, TOML.Mapper.Serializers.RTL;

type
  TS5G_Tag = class
  public
    Name: string;
    Id:   TGUID;
  end;

  [TestFixture]
  TGuidSerializerTests = class
  public
    [Test] procedure WritesAsLowercaseString;
    [Test] procedure ReadsFromString;
    [Test] procedure RoundTrips;
  end;

implementation

procedure TGuidSerializerTests.WritesAsLowercaseString;
var
  Cfg: ITomlMapperConfig;
  Tag: TS5G_Tag;
  T:   TTOMLTable;
  V:   TTOMLValue;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlGuidSerializer);
  Tag := TS5G_Tag.Create;
  try
    Tag.Name := 'main';
    Tag.Id   := StringToGUID('{11111111-2222-3333-4444-555555555555}');
    T := TTomlMapper.ObjectToToml(Tag, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('id', V));
      Assert.IsTrue(V is TTOMLString);
      Assert.AreEqual('11111111-2222-3333-4444-555555555555',
                      TTOMLString(V).Value);
    finally T.Free; end;
  finally Tag.Free; end;
end;

procedure TGuidSerializerTests.ReadsFromString;
const SRC = 'name = "n"' + sLineBreak +
            'id = "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  Tag: TS5G_Tag;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlGuidSerializer);
  Tag := TTomlMapper.TomlToObject<TS5G_Tag>(SRC, Cfg);
  try
    Assert.IsTrue(IsEqualGUID(Tag.Id,
      StringToGUID('{aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee}')));
  finally Tag.Free; end;
end;

procedure TGuidSerializerTests.RoundTrips;
var
  Cfg: ITomlMapperConfig;
  Src, Dst: TS5G_Tag;
  Toml: string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlGuidSerializer);
  Src := TS5G_Tag.Create;
  try
    Src.Name := 'r';
    Src.Id   := StringToGUID('{0F00BA12-1234-5678-9ABC-DEF012345678}');
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5G_Tag>(Toml, Cfg);
    try
      Assert.IsTrue(IsEqualGUID(Src.Id, Dst.Id));
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TGuidSerializerTests);

end.
```

- [ ] **Step 3: Register, compile, run**

Expect 322 + 3 = 325 passing.

- [ ] **Step 4: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Serializers.RTL.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.Guid.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add bundled TTomlGuidSerializer for TGUID"
```

---

## Task 8: Bundled — `TTomlBytesSerializer` for `TBytes` (base64)

Goal: serialize `TBytes` ↔ base64 string. Use `System.NetEncoding.TNetEncoding.Base64`.

**Files:**
- Modify: `src/TOML.Mapper.Serializers.RTL.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.RTL.Bytes.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Append to the RTL serializers unit**

Add `System.NetEncoding` to the `uses`.

Interface:

```pascal
  /// <summary>Maps TBytes to/from a base64 TOML string.</summary>
  TTomlBytesSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;
```

Implementation:

```pascal
class function TTomlBytesSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TBytes);
end;

function TTomlBytesSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  Bytes: TBytes;
  S:     string;
begin
  Bytes := AValue.AsType<TBytes>;
  S := TNetEncoding.Base64.EncodeBytesToString(Bytes);
  // EncodeBytesToString may insert line breaks; strip them for compact TOML.
  S := S.Replace(sLineBreak, '', [rfReplaceAll]);
  S := S.Replace(#13, '', [rfReplaceAll]).Replace(#10, '', [rfReplaceAll]);
  Result := TTOMLString.Create(S, tssBasic);
end;

function TTomlBytesSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  S:     string;
  Bytes: TBytes;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create('TBytes serializer: expected string', '');
  S := TTOMLString(AToml).Value;
  Bytes := TNetEncoding.Base64.DecodeStringToBytes(S);
  Result := TValue.From<TBytes>(Bytes);
end;
```

- [ ] **Step 2: Tests**

```pascal
unit TOML.Tests.Mapper.RTL.Bytes;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.NetEncoding,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Config, TOML.Mapper.Serializers.RTL;

type
  TS5B_Payload = class
  public
    Name: string;
    Data: TBytes;
  end;

  [TestFixture]
  TBytesSerializerTests = class
  public
    [Test] procedure WritesAsBase64String;
    [Test] procedure ReadsFromBase64String;
    [Test] procedure RoundTripPreservesAllBytes;
    [Test] procedure EmptyBytes_RoundTrips;
  end;

implementation

procedure TBytesSerializerTests.WritesAsBase64String;
var
  Cfg: ITomlMapperConfig;
  P:   TS5B_Payload;
  T:   TTOMLTable; V: TTOMLValue;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer);
  P := TS5B_Payload.Create;
  try
    P.Name := 'p';
    P.Data := TBytes.Create($48, $69);   // 'Hi'
    T := TTomlMapper.ObjectToToml(P, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('data', V));
      Assert.AreEqual('SGk=', TTOMLString(V).Value);
    finally T.Free; end;
  finally P.Free; end;
end;

procedure TBytesSerializerTests.ReadsFromBase64String;
const SRC = 'name = "p"' + sLineBreak +
            'data = "SGVsbG8="' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  P:   TS5B_Payload;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer);
  P := TTomlMapper.TomlToObject<TS5B_Payload>(SRC, Cfg);
  try
    Assert.AreEqual<Int64>(5, Length(P.Data));
    Assert.AreEqual<Int64>(Ord('H'), P.Data[0]);
    Assert.AreEqual<Int64>(Ord('o'), P.Data[4]);
  finally P.Free; end;
end;

procedure TBytesSerializerTests.RoundTripPreservesAllBytes;
var
  Cfg: ITomlMapperConfig;
  Src, Dst: TS5B_Payload;
  Toml: string;
  I: Integer;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer);
  Src := TS5B_Payload.Create;
  try
    SetLength(Src.Data, 256);
    for I := 0 to 255 do Src.Data[I] := I;
    Src.Name := 'all';
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5B_Payload>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(256, Length(Dst.Data));
      for I := 0 to 255 do
        Assert.AreEqual<Int64>(I, Dst.Data[I]);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

procedure TBytesSerializerTests.EmptyBytes_RoundTrips;
var
  Cfg: ITomlMapperConfig;
  Src, Dst: TS5B_Payload;
  Toml: string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer);
  Src := TS5B_Payload.Create;
  try
    Src.Name := 'e';
    SetLength(Src.Data, 0);
    // Default IncludeMode = timNotDefault: empty TBytes might be omitted.
    // Use timAlways at the member level by switching IncludeMode globally.
    Toml := TTomlMapper.ObjectToTomlString(Src,
      Cfg.SetDefaultIncludeMode(timAlways));
    Dst := TTomlMapper.TomlToObject<TS5B_Payload>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(0, Length(Dst.Data));
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TBytesSerializerTests);

end.
```

- [ ] **Step 3: Register, compile, run**

Expect 325 + 4 = 329 passing.

- [ ] **Step 4: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Serializers.RTL.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.Bytes.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add bundled TTomlBytesSerializer with base64 encoding"
```

---

## Task 9: Bundled — `TTomlTomlValueSerializer` pass-through for `TTOMLValue` members

Goal: a member declared as `TTOMLValue` (the raw DOM root type) round-trips with no transformation. This is the escape hatch for callers who want raw access.

**Files:**
- Modify: `src/TOML.Mapper.Serializers.RTL.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.RTL.TomlValue.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Append to the RTL unit**

Interface:

```pascal
  /// <summary>Pass-through serializer for fields typed as TTOMLValue.
  ///   Write: returns a CLONE of the TTOMLValue (the host class owns the original).
  ///   Read: clones the parser-produced TTOMLValue into a fresh instance
  ///         the host class will own.</summary>
  TTomlTomlValueSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    class function CanHandle(AType: PTypeInfo): Boolean; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;
```

Implementation:

```pascal
class function TTomlTomlValueSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TTOMLValue);
end;

class function TTomlTomlValueSerializer.CanHandle(AType: PTypeInfo): Boolean;
var Cls: TClass;
begin
  if (AType = nil) or (AType^.Kind <> tkClass) then Exit(False);
  Cls := AType^.TypeData^.ClassType;
  Result := Cls.InheritsFrom(TTOMLValue);
end;

// Pass-through cloning: we serialize TTOMLValue *back into* a TTOMLValue.
// The simplest correct behavior is to round-trip via the existing
// TOML.Serializer/parser pair, but that's heavy. For Phase 5 v1 we punt:
// shallow-clone only for the leaf types (string, integer, float, boolean,
// datetime). Tables and arrays are unsupported as pass-through targets in
// v1 — raise with a clear message. Documented limitation.

function TTomlTomlValueSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  Src: TTOMLValue;
begin
  Src := TTOMLValue(AValue.AsObject);
  if Src = nil then
    Exit(TTOMLString.Create('', tssBasic));
  if Src is TTOMLString then
    Result := TTOMLString.Create(TTOMLString(Src).Value, TTOMLString(Src).Style)
  else if Src is TTOMLInteger then
    Result := TTOMLInteger.Create(TTOMLInteger(Src).Value)
  else if Src is TTOMLFloat then
    Result := TTOMLFloat.Create(TTOMLFloat(Src).Value)
  else if Src is TTOMLBoolean then
    Result := TTOMLBoolean.Create(TTOMLBoolean(Src).Value)
  else if Src is TTOMLDateTime then
    Result := TTOMLDateTime.Create(TTOMLDateTime(Src).Value)
  else
    raise ETomlMapperException.Create(
      'TTOMLValue pass-through serializer only supports leaf scalars in v1; got '
      + Src.ClassName, '');
end;

function TTomlTomlValueSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  Clone: TTOMLValue;
  Old:   TObject;
begin
  Old := AData.AsObject;
  if Old <> nil then Old.Free;

  if AToml = nil then
    Exit(TValue.From<TTOMLValue>(nil));

  if AToml is TTOMLString then
    Clone := TTOMLString.Create(TTOMLString(AToml).Value, TTOMLString(AToml).Style)
  else if AToml is TTOMLInteger then
    Clone := TTOMLInteger.Create(TTOMLInteger(AToml).Value)
  else if AToml is TTOMLFloat then
    Clone := TTOMLFloat.Create(TTOMLFloat(AToml).Value)
  else if AToml is TTOMLBoolean then
    Clone := TTOMLBoolean.Create(TTOMLBoolean(AToml).Value)
  else if AToml is TTOMLDateTime then
    Clone := TTOMLDateTime.Create(TTOMLDateTime(AToml).Value)
  else
    raise ETomlMapperException.Create(
      'TTOMLValue pass-through deserializer only supports leaf scalars in v1; got '
      + AToml.ClassName, '');

  Result := TValue.From<TTOMLValue>(Clone);
end;
```

- [ ] **Step 2: Tests**

```pascal
unit TOML.Tests.Mapper.RTL.TomlValue;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Config, TOML.Mapper.Serializers.RTL;

type
  TS5V_Wrap = class
  public
    Name: string;
    Raw:  TTOMLValue;
    destructor Destroy; override;
  end;

  [TestFixture]
  TTomlValuePassThroughTests = class
  public
    [Test] procedure ReadsScalarStringIntoTTOMLValue;
    [Test] procedure ReadsScalarIntegerIntoTTOMLValue;
    [Test] procedure RoundTripsStringMember;
  end;

implementation

destructor TS5V_Wrap.Destroy;
begin
  Raw.Free;
  inherited;
end;

procedure TTomlValuePassThroughTests.ReadsScalarStringIntoTTOMLValue;
const SRC = 'name = "n"' + sLineBreak + 'raw = "hello"' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  W:   TS5V_Wrap;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlTomlValueSerializer);
  W := TTomlMapper.TomlToObject<TS5V_Wrap>(SRC, Cfg);
  try
    Assert.IsNotNull(W.Raw);
    Assert.IsTrue(W.Raw is TTOMLString);
    Assert.AreEqual('hello', TTOMLString(W.Raw).Value);
  finally W.Free; end;
end;

procedure TTomlValuePassThroughTests.ReadsScalarIntegerIntoTTOMLValue;
const SRC = 'name = "n"' + sLineBreak + 'raw = 42' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  W:   TS5V_Wrap;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlTomlValueSerializer);
  W := TTomlMapper.TomlToObject<TS5V_Wrap>(SRC, Cfg);
  try
    Assert.IsTrue(W.Raw is TTOMLInteger);
    Assert.AreEqual<Int64>(42, TTOMLInteger(W.Raw).Value);
  finally W.Free; end;
end;

procedure TTomlValuePassThroughTests.RoundTripsStringMember;
var
  Cfg: ITomlMapperConfig;
  Src, Dst: TS5V_Wrap;
  Toml: string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlTomlValueSerializer);
  Src := TS5V_Wrap.Create;
  try
    Src.Name := 'r';
    Src.Raw  := TTOMLString.Create('inside', tssBasic);
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5V_Wrap>(Toml, Cfg);
    try
      Assert.IsTrue(Dst.Raw is TTOMLString);
      Assert.AreEqual('inside', TTOMLString(Dst.Raw).Value);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlValuePassThroughTests);

end.
```

- [ ] **Step 3: Register, compile, run**

Expect 329 + 3 = 332 passing.

- [ ] **Step 4: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Serializers.RTL.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.TomlValue.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add bundled TTomlTomlValueSerializer pass-through for leaf scalars"
```

---

## Task 10: Auto-register bundled serializers in `TTomlMapperConfig.Default`

Goal: callers should not have to manually `RegisterSerializer` each bundled type. The four serializers from Tasks 6–9 register automatically when `TOML.Mapper.Serializers.RTL` is in scope.

**Files:**
- Modify: `src/TOML.Mapper.Config.pas` (or `src/TOML.Mapper.Serializers.RTL.pas`)
- Modify: `src/TOML.Mapper.pas` (façade) — ensure the bundled unit is `uses`d
- Modify: `tests/delphi/TOML.Tests.Mapper.RTL.*` (remove the explicit `RegisterSerializer` calls; tests should work with `Default`)

- [ ] **Step 1: Choose registration approach**

Two viable approaches:

**A. Default config method registers them by class reference.** Modify `TTomlMapperConfig.Default` to append the four classes to `FSerializers` after initialization:

```pascal
class function TTomlMapperConfig.Default: ITomlMapperConfig;
var
  Cfg: TTomlMapperConfig;
begin
  Cfg := TTomlMapperConfig.Create;
  ... existing setter calls ...
  Cfg.RegisterSerializer(TTomlStringListSerializer);
  Cfg.RegisterSerializer(TTomlGuidSerializer);
  Cfg.RegisterSerializer(TTomlBytesSerializer);
  Cfg.RegisterSerializer(TTomlTomlValueSerializer);
  Result := Cfg;
end;
```

Requires adding `TOML.Mapper.Serializers.RTL` to the `uses` of `TOML.Mapper.Config.pas` — which creates a cycle if `Serializers.RTL` `uses TOML.Mapper.Config`. Check the latter: it currently doesn't, since `Serializers.RTL.pas` only uses `TOML.Types, TOML.Mapper.Types`. Safe.

**B. Unit initialization registers via a global "post-Default hook"**. More flexible but more machinery. Skip — choose A.

- [ ] **Step 2: Update `TOML.Mapper.Config.pas`**

Add `TOML.Mapper.Serializers.RTL` to the `uses` of the implementation section.

Append the four `RegisterSerializer` calls at the bottom of `TTomlMapperConfig.Default` (just before `Result := Cfg`).

- [ ] **Step 3: Clean up the test files**

In tests `RTL.StringList`, `RTL.Guid`, `RTL.Bytes`, `RTL.TomlValue`, remove the `.RegisterSerializer(...)` call and just use `TTomlMapperConfig.Default` (or omit the cfg parameter entirely — the public façade defaults to `Default` when no config is passed):

```pascal
// Before:
Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlGuidSerializer);
T := TTomlMapper.ObjectToToml(Tag, Cfg);

// After:
T := TTomlMapper.ObjectToToml(Tag);
```

Check whether `TTomlMapper.ObjectToToml` has the no-config overload; if it does, drop the cfg variable entirely from the tests. If it requires a cfg, pass `TTomlMapperConfig.Default`.

- [ ] **Step 4: Compile + run**

Expect 332 tests (same count — only test internals changed).

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Config.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.StringList.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.Guid.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.Bytes.pas \
        tests/delphi/TOML.Tests.Mapper.RTL.TomlValue.pas
git commit -m "Auto-register bundled RTL serializers in TTomlMapperConfig.Default"
```

---

## Task 11: Factory base + `[TomlFactory]` on class members

Goal: a member-level `[TomlFactory(TUserFactory)]` provides the object instance instead of letting the reader call `AClass.Create`. Useful for polymorphic class members (e.g. `Animal` field holding a `Dog` or `Cat` based on a TOML discriminator).

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Factory.Class.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add factory dispatch into `ReadClassValue`**

Currently `ReadClassValue` (from Phase 4 Task 3) does:

```pascal
  if ChildObj = nil then
  begin
    if not AConfig.GetAutoCreate then
      raise ETomlMapperException.Create(
        'Nested class member "' + AMember.RawName +
        '" is nil and AutoCreate is False', APath);
    InstClass := TRttiInstanceType(ATarget).MetaclassType;
    ChildObj := CreateAutoInstance(InstClass);
  end;
```

Insert a factory check BEFORE the `CreateAutoInstance`:

```pascal
  if ChildObj = nil then
  begin
    FactoryAttr := TTomlAttr.Find<TomlFactoryAttribute>(AMember.Attributes);
    if (FactoryAttr <> nil) and (FactoryAttr.FactoryClass <> nil)
       and FactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
    begin
      Factory := GetFactoryInstance(TTomlFactoryClass(FactoryAttr.FactoryClass));
      ChildObj := Factory.Build(ATarget, AToml);
      if ChildObj = nil then
        raise ETomlMapperException.Create(
          'Factory ' + FactoryAttr.FactoryClass.ClassName +
          ' returned nil for "' + AMember.RawName + '"', APath);
      if FAutoCreated <> nil then
        FAutoCreated.Add(ChildObj);   // track for rollback
    end
    else if not AConfig.GetAutoCreate then
      raise ETomlMapperException.Create(
        'Nested class member "' + AMember.RawName +
        '" is nil and AutoCreate is False', APath);
    if ChildObj = nil then
    begin
      InstClass := TRttiInstanceType(ATarget).MetaclassType;
      ChildObj := CreateAutoInstance(InstClass);
    end;
  end;
```

`FactoryAttr: TomlFactoryAttribute` and `Factory: TTomlFactory` need to be added to `ReadClassValue`'s `var` block. `GetFactoryInstance` mirrors `GetSerializerInstance` from Task 5 (singleton cache per factory class).

- [ ] **Step 2: Factory singleton cache**

Add to `TTomlReader`:

```pascal
    class var FFactoryInstances: TDictionary<TTomlFactoryClass, TTomlFactory>;
    class function GetFactoryInstance(AClass: TTomlFactoryClass): TTomlFactory;
```

In `ClassCreate` initialize it; in `ClassDestroy` free entries + dictionary.

```pascal
class function TTomlReader.GetFactoryInstance(
  AClass: TTomlFactoryClass): TTomlFactory;
begin
  if not FFactoryInstances.TryGetValue(AClass, Result) then
  begin
    Result := AClass.Create;
    FFactoryInstances.Add(AClass, Result);
  end;
end;
```

- [ ] **Step 3: Tests**

```pascal
unit TOML.Tests.Mapper.Factory.Class;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Rtti,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Attributes;

type
  TS5F_Animal = class
  public
    Kind: string;
    Name: string;
  end;

  TS5F_Dog = class(TS5F_Animal)
  public
    Tricks: Integer;
  end;

  TS5F_Cat = class(TS5F_Animal)
  public
    Whiskers: Integer;
  end;

  TS5F_AnimalFactory = class(TTomlFactory)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Build(AType: TRttiType; AToml: TTOMLValue): TObject; override;
  end;

  TS5F_Owner = class
  public
    Name: string;
    [TomlFactory(TS5F_AnimalFactory)]
    Pet: TS5F_Animal;
    destructor Destroy; override;
  end;

  [TestFixture]
  TFactoryClassTests = class
  public
    [Test] procedure Factory_BuildsDogVariant;
    [Test] procedure Factory_BuildsCatVariant;
  end;

implementation

class function TS5F_AnimalFactory.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TS5F_Animal);
end;

function TS5F_AnimalFactory.Build(AType: TRttiType;
  AToml: TTOMLValue): TObject;
var
  Tab: TTOMLTable;
  KindVal: TTOMLValue;
  Kind: string;
begin
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create('Factory expects table', '');
  Tab := TTOMLTable(AToml);
  if not Tab.TryGetValue('kind', KindVal) or not (KindVal is TTOMLString) then
    raise ETomlMapperException.Create('Factory missing kind discriminator', '');
  Kind := TTOMLString(KindVal).Value;
  if SameText(Kind, 'dog') then Exit(TS5F_Dog.Create);
  if SameText(Kind, 'cat') then Exit(TS5F_Cat.Create);
  raise ETomlMapperException.Create('Unknown animal kind: ' + Kind, '');
end;

destructor TS5F_Owner.Destroy;
begin
  Pet.Free;
  inherited;
end;

procedure TFactoryClassTests.Factory_BuildsDogVariant;
const
  SRC = 'name = "alice"' + sLineBreak +
        '[pet]' + sLineBreak +
        'kind = "dog"' + sLineBreak +
        'name = "rex"' + sLineBreak +
        'tricks = 7' + sLineBreak;
var O: TS5F_Owner;
begin
  O := TTomlMapper.TomlToObject<TS5F_Owner>(SRC);
  try
    Assert.IsTrue(O.Pet is TS5F_Dog);
    Assert.AreEqual('rex', O.Pet.Name);
    Assert.AreEqual<Int64>(7, TS5F_Dog(O.Pet).Tricks);
  finally O.Free; end;
end;

procedure TFactoryClassTests.Factory_BuildsCatVariant;
const
  SRC = 'name = "bob"' + sLineBreak +
        '[pet]' + sLineBreak +
        'kind = "cat"' + sLineBreak +
        'name = "whiskerson"' + sLineBreak +
        'whiskers = 24' + sLineBreak;
var O: TS5F_Owner;
begin
  O := TTomlMapper.TomlToObject<TS5F_Owner>(SRC);
  try
    Assert.IsTrue(O.Pet is TS5F_Cat);
    Assert.AreEqual<Int64>(24, TS5F_Cat(O.Pet).Whiskers);
  finally O.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TFactoryClassTests);

end.
```

Note: `TS5F_Owner` declares `Pet` without pre-constructing it (no `Create` constructor with `Pet := TS5F_Animal.Create`). The factory path triggers because `ReadClassValue` sees `Pet = nil`. The destructor frees whichever subclass instance the factory built.

- [ ] **Step 4: Register, compile, run**

Expect 332 + 2 = 334 passing.

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.Factory.Class.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add TTomlFactory support for nested class members"
```

---

## Task 12: `[TomlItemFactory]` for `TObjectList<TBase>` polymorphism

Goal: a member-level `[TomlItemFactory(TPetFactory)]` on a `TObjectList<TS5F_Animal>` causes each item to be constructed via the factory based on its TOML table content.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Factory.Item.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Extend `ReadObjectListValue` with item-factory dispatch**

Currently each item is created via `CreateAutoInstance(ItemKind)`. Refactor:

```pascal
    for I := 0 to Src.Count - 1 do
    begin
      ItemTab := Src.Items[I];
      if not (ItemTab is TTOMLTable) then
        raise ETomlMapperException.Create(...);
      ItemFactoryAttr := TTomlAttr.Find<TomlItemFactoryAttribute>(AMember.Attributes);
      if (ItemFactoryAttr <> nil) and (ItemFactoryAttr.FactoryClass <> nil)
         and ItemFactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
      begin
        Factory := GetFactoryInstance(TTomlFactoryClass(ItemFactoryAttr.FactoryClass));
        Obj := Factory.Build(ItemRT, ItemTab);
        if Obj = nil then
          raise ETomlMapperException.Create(
            'ItemFactory returned nil for ' + AMember.RawName +
            '[' + IntToStr(I) + ']', APath);
        if FAutoCreated <> nil then
          FAutoCreated.Add(Obj);
      end
      else
        Obj := CreateAutoInstance(ItemKind);
      PopulateObject(Obj, TTOMLTable(ItemTab), AConfig, FCache);
      AddM.Invoke(ListObj, [Obj]);
      ... existing OwnsObjects cleanup ...
    end;
```

`ItemFactoryAttr: TomlItemFactoryAttribute` and `Factory: TTomlFactory` added to var block.

Apply the same change to `ReadClassArrayValue` for `TArray<TBase>` symmetry.

- [ ] **Step 2: Tests**

```pascal
unit TOML.Tests.Mapper.Factory.Item;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Rtti, System.Generics.Collections,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Attributes,
  TOML.Tests.Mapper.Factory.Class;   // reuses TS5F_Animal/Dog/Cat/Factory

type
  TS5I_Zoo = class
  public
    Name: string;
    [TomlItemFactory(TS5F_AnimalFactory)]
    Animals: TObjectList<TS5F_Animal>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TItemFactoryTests = class
  public
    [Test] procedure ItemFactory_BuildsMixedSubclasses;
  end;

implementation

constructor TS5I_Zoo.Create;
begin inherited; Animals := TObjectList<TS5F_Animal>.Create(True); end;
destructor TS5I_Zoo.Destroy;
begin Animals.Free; inherited; end;

procedure TItemFactoryTests.ItemFactory_BuildsMixedSubclasses;
const
  SRC =
    'name = "central"' + sLineBreak +
    '[[animals]]' + sLineBreak +
    'kind = "dog"' + sLineBreak + 'name = "rex"' + sLineBreak + 'tricks = 3' + sLineBreak +
    '[[animals]]' + sLineBreak +
    'kind = "cat"' + sLineBreak + 'name = "felix"' + sLineBreak + 'whiskers = 16' + sLineBreak;
var Z: TS5I_Zoo;
begin
  Z := TTomlMapper.TomlToObject<TS5I_Zoo>(SRC);
  try
    Assert.AreEqual<Int64>(2, Z.Animals.Count);
    Assert.IsTrue(Z.Animals[0] is TS5F_Dog);
    Assert.IsTrue(Z.Animals[1] is TS5F_Cat);
    Assert.AreEqual<Int64>(3, TS5F_Dog(Z.Animals[0]).Tricks);
    Assert.AreEqual<Int64>(16, TS5F_Cat(Z.Animals[1]).Whiskers);
  finally Z.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TItemFactoryTests);

end.
```

- [ ] **Step 3: Register, compile, run**

Expect 334 + 1 = 335 passing.

- [ ] **Step 4: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.Factory.Item.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add [TomlItemFactory] for polymorphic list elements"
```

---

## Task 13: Interface-typed class members (requires factory)

Goal: a member typed as `IAnimal` (interface) cannot be auto-constructed. The reader requires a `[TomlFactory]` providing the concrete instance. Without one, raise an informative error.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Interface.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add `tkInterface` dispatch in `PopulateObject` (and `ReadMemberValue`)**

In `PopulateObject`'s per-member dispatch, BEFORE the existing `tkClass` branch, add:

```pascal
      if Target.TypeKind = tkInterface then
      begin
        FactoryAttr := TTomlAttr.Find<TomlFactoryAttribute>(Member.Attributes);
        if (FactoryAttr = nil) or (FactoryAttr.FactoryClass = nil) or
           not FactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
          raise ETomlMapperException.Create(
            'Interface member "' + Member.RawName +
            '" requires [TomlFactory(...)] for construction',
            Member.Key);
        Factory := GetFactoryInstance(TTomlFactoryClass(FactoryAttr.FactoryClass));
        if not (Toml is TTOMLTable) then
          raise ETomlMapperException.Create(
            'Interface member "' + Member.RawName +
            '" expects TOML table', Member.Key);
        Obj := Factory.Build(Target, Toml);
        if Obj = nil then
          raise ETomlMapperException.Create(
            'Factory returned nil for "' + Member.RawName + '"',
            Member.Key);
        PopulateObject(Obj, TTOMLTable(Toml), AConfig, FCache);
        // The factory-returned object's lifetime is tied to the interface
        // reference held by the host class. We do not push it into
        // FAutoCreated because the host's ref-counted reference owns it.
        Value := TValue.From<IInterface>(Obj as IInterface);
        SetMemberValue(Member, AObject, Value);
        Continue;   // skip the unified SetMemberValue at loop bottom
      end
      else if Target.TypeKind = tkClass then
        ... existing code ...
```

The `Obj as IInterface` cast requires the factory to return a `TInterfacedObject` descendant that implements the target interface. If the cast fails the runtime raises an `EInvalidCast` which we let propagate.

- [ ] **Step 2: Tests**

```pascal
unit TOML.Tests.Mapper.Interface;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Rtti,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Attributes;

type
  IS5If_Greeter = interface
    ['{C0D11CE0-2222-4001-8000-DE51EE111201}']
    function Greet: string;
  end;

  TS5If_HelloGreeter = class(TInterfacedObject, IS5If_Greeter)
  public
    Message_: string;   // populated by mapper
    function Greet: string;
  end;

  TS5If_GreeterFactory = class(TTomlFactory)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Build(AType: TRttiType; AToml: TTOMLValue): TObject; override;
  end;

  TS5If_Page = class
  public
    Title: string;
    [TomlFactory(TS5If_GreeterFactory)]
    Greeter: IS5If_Greeter;
  end;

  TS5If_NoFactoryPage = class
  public
    Title:   string;
    Greeter: IS5If_Greeter;   // no factory — must raise
  end;

  [TestFixture]
  TInterfaceTests = class
  public
    [Test] procedure InterfaceMember_WithFactory_Builds;
    [Test] procedure InterfaceMember_WithoutFactory_Raises;
  end;

implementation

function TS5If_HelloGreeter.Greet: string;
begin
  Result := Message_;
end;

class function TS5If_GreeterFactory.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(IS5If_Greeter);
end;

function TS5If_GreeterFactory.Build(AType: TRttiType;
  AToml: TTOMLValue): TObject;
begin
  Result := TS5If_HelloGreeter.Create;
end;

procedure TInterfaceTests.InterfaceMember_WithFactory_Builds;
const
  SRC = 'title = "p"' + sLineBreak +
        '[greeter]' + sLineBreak +
        'message_ = "hello"' + sLineBreak;
var P: TS5If_Page;
begin
  P := TTomlMapper.TomlToObject<TS5If_Page>(SRC);
  try
    Assert.IsNotNull(P.Greeter);
    Assert.AreEqual('hello', P.Greeter.Greet);
  finally P.Free; end;
end;

procedure TInterfaceTests.InterfaceMember_WithoutFactory_Raises;
const SRC = 'title = "p"' + sLineBreak +
            '[greeter]' + sLineBreak +
            'message_ = "hi"' + sLineBreak;
begin
  Assert.WillRaise(
    procedure
    var P: TS5If_NoFactoryPage;
    begin
      P := TTomlMapper.TomlToObject<TS5If_NoFactoryPage>(SRC);
      P.Free;
    end,
    ETomlMapperException);
end;

initialization
  TDUnitX.RegisterTestFixture(TInterfaceTests);

end.
```

Note: the `Greeter` member uses `Message_: string` (trailing underscore to avoid the reserved keyword `Message`). The field will receive the TOML `message_` key. Adjust the SRC accordingly.

- [ ] **Step 3: Register, compile, run**

Expect 335 + 2 = 337 passing.

- [ ] **Step 4: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.Interface.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add interface-typed member support requiring [TomlFactory]"
```

---

## Task 14: Close-out

Goal: full sweep, file-size pulse-check, README bump.

- [ ] **Step 1: File-size pulse-check**

```bash
wc -l src/TOML.Mapper.Writer.pas src/TOML.Mapper.Reader.pas \
      src/TOML.Mapper.Serializers.RTL.pas src/TOML.Mapper.RTTI.pas
```

If any source file exceeds 1200 lines, note in the close-out commit. Do not split — defer to a follow-up phase.

- [ ] **Step 2: Full sweep**

```bash
mcp__delphi-build__compile_delphi_project   # Win64/Debug
tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue
echo "exit=$?"   # must be 0
```

Expect 337 tests, 0 failures, 0 leaks. If anything other than 337 passing, STOP and report.

- [ ] **Step 3: README status update**

Find the `**Object mapper status:**` block added in Phase 4's close-out. Update from:

> "Phase 4 complete on `feature/object-mapper-phase-1` — supports flat scalars, nested classes (standard + inline), records, `TArray<TClass>` / `TObjectList<T>`, `TArray<record>`, and `TDictionary<string,V>` / `TObjectDictionary<string,V>` round-trips."

to:

> "Phase 5 complete on `feature/object-mapper-phase-1` — extensibility hooks now wired. Adds `TTomlCustomSerializer` + `TTomlFactory` infrastructure, bundled serializers for `TStringList`, `TGUID`, `TBytes` (base64), and pass-through `TTOMLValue`, plus `[TomlFactory]` / `[TomlItemFactory]` for polymorphic class construction and interface-typed members."

- [ ] **Step 4: Branch verify + close-out commit**

```bash
git rev-parse --abbrev-ref HEAD
git add README.md
git commit -m "$(cat <<'EOF'
Close Phase 5: custom serializers and factories for TOML mapper

Phase 5 of the toml-fp object mapper is complete on this branch.
Extensibility hooks now in place:

- TTomlCustomSerializer abstract base with ITomlSerializerContext /
  ITomlDeserializerContext context interfaces
- Registry lookup with PTypeInfo match + class-hierarchy distance ranking
- Four-step resolution order: member [TomlSerialize] -> class [TomlSerialize]
  -> registry -> built-in mapping
- Bundled RTL serializers (auto-registered in Default config):
  - TTomlStringListSerializer (TStringList / TStrings <-> array of strings)
  - TTomlGuidSerializer (TGUID <-> string)
  - TTomlBytesSerializer (TBytes <-> base64 string)
  - TTomlTomlValueSerializer (raw TTOMLValue pass-through for leaf scalars)
- TTomlFactory abstract base + [TomlFactory] / [TomlItemFactory] attributes
  for polymorphic class construction in nested members and TObjectList items
- Interface-typed members (require [TomlFactory])

Deferred to Phase 6: Nullable<T>, Variant, temCollect error mode,
TomlCreator/TomlInject, TomlSetter/TomlGetter, [TomlSection].

Test count: 337 passing on Win64/Debug, 0 failures, 0 leaks.
EOF
)"
```

If a file-size flag was raised in Step 1, add a `Notes:` paragraph before the EOF citing the file and line count.

---

## Self-review checklist (run after writing this plan)

1. **Spec coverage:**
   - §7.1 custom serializer contract — Tasks 1, 2 ✓
   - §7.2 resolution order — Tasks 2, 3, 4, 5 ✓
   - §7.3 bundled RTL serializers — Tasks 6, 7, 8, 9 ✓
   - §3.3 `TTomlMapper.ValueToToml` / `TomlToValue` public methods — DEFERRED. Not strictly required for Phase 5's extensibility goal; the context interfaces already provide the recursive callback. Will land if Phase 6+ needs them.
   - §4.6 `[TomlFactory]` / `[TomlItemFactory]` — Tasks 11, 12 ✓
   - §4.6 interface fields — Task 13 ✓
   - §4.6 `TomlCreator` / `TomlInject` / `TomlSetter` / `TomlGetter` — explicitly DEFERRED to Phase 6
   - §4.7 `[TomlSerialize]` / `[TomlDeserialize]` member attribute — Tasks 4, 5 ✓
   - §11 Phase 5 suite list (CustomSerializers, Factories) — 10 new test files cover both ✓

2. **Placeholder scan:** no TBD / TODO / "handle edge cases" phrases; every code-modifying step has actual code; the few "Choose A vs B" branches in Task 10 explicitly resolve to A.

3. **Type consistency:**
   - `TTomlCustomSerializer` / `TTomlCustomSerializerClass` consistent across Tasks 1, 2, 3, 5, 11.
   - `TTomlFactory` / `TTomlFactoryClass` consistent across Tasks 1, 11, 12, 13.
   - `ITomlSerializerContext.WriteValue` / `ITomlDeserializerContext.ReadValue` consistent.
   - `ResolveCustomSerializer` signature `(ATypeInfo, AMemberAttrs, AConfig, ADirection)` consistent in Tasks 2, 3, 5.
   - `GetSerializerInstance` / `GetFactoryInstance` per-class-singleton caches consistent in Tasks 3, 5, 11.

4. **Test-count progression:** 306 → 310 → 315 → 317 → 319 → 322 → 325 → 329 → 332 → 332 → 334 → 335 → 337 → 337. Coherent.

5. **Branch verification:** every commit step includes `git rev-parse --abbrev-ref HEAD` check.

6. **Test-class prefixes** (`TS5*`, `TS5W_*`, `TS5R_*`, `TS5L_*`, `TS5G_*`, `TS5B_*`, `TS5V_*`, `TS5F_*`, `TS5I_*`, `TS5If_*`) prevent cross-unit name collisions surfaced in earlier phases.
