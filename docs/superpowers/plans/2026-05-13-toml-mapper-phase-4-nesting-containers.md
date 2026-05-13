# TOML Object Mapper — Phase 4 (Nesting & Containers) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Extend writer + reader to handle nested classes (standard sub-table + `[TomlInline]`), records (inline), class-typed dynamic containers (`TArray<TClass>`, `TObjectList<T>`), record-typed dynamic arrays (`TArray<TRecord>`), and `TDictionary<string,V>` / `TObjectDictionary<string,V>`. End-of-phase, a real-world hierarchical configuration class loads and saves cleanly via a single mapper call.

**Architecture:** Both `TTomlWriter.MakeScalarValue` and `TTomlReader.ReadMemberValue` currently raise on `tkClass` and `tkRecord`. Phase 4 replaces those raises with new dispatch branches into helpers that build/walk nested `TTOMLTable`s. Class-typed containers and dictionaries are detected by RTTI class-name prefix matching (`TObjectList<`, `TList<`, `TDictionary<`, `TObjectDictionary<`) and walked via the standard `Count`/`Items[]` and `GetEnumerator` RTTI invocations. Rollback-on-failure is extended to cover auto-created nested instances.

**Tech Stack:** Delphi 12 (Win64), `System.Rtti`, `System.TypInfo`, `System.Generics.Collections`, the existing toml-fp DOM (`TOML.Types` / `TOML.Parser`), all Phase 1–3 mapper units, `delphi-build` MCP for compilation, DUnitX.

**Reference spec:** `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md`. Phase 4 covers spec §6.1 rows for record / class / `TArray<TClass>` / `TObjectList<T>` / `TArray<record>` / `TDictionary<string,V>`, the `[TomlInline]` attribute (§4.3), and the `AutoCreate` config switch on the read path (§5).

**Branch:** continue on `feature/object-mapper-phase-1` (Phases 1–3 already merged here; Phase 4 commits stack on top). 270 mapper tests currently passing.

---

## Scope deferred (explicitly out of Phase 4)

- `[TomlSection]` (force a flat field into a dotted-table path) — Phase 5.
- `[TomlFactory]` / `[TomlItemFactory]` / `TomlCreatorAttribute` / `TomlInjectAttribute` / setter/getter method bindings — Phase 5.
- Custom serializers (`TTomlCustomSerializer`) and the bundled RTL serializers — Phase 5.
- Interface-typed members — Phase 5 (require factory).
- `Nullable<T>` — Phase 6.
- `Variant` member support — Phase 6.
- `temCollect` error mode and per-failure path breadcrumbs — Phase 6.
- `TList<T>` of scalars (not classes) — DEFERRED. `TArray<T>` already covers the scalar dyn-array case; `TList<T>` is rarely used for scalars in config code. If a consumer needs it, they can swap to `TArray<T>`.
- `TDictionary<K,V>` where `K <> string` — RAISES `ETomlMapperException`.
- Non-`Items[]` indexed accessors — only standard `Items` (RTTI default-array property) is honored on containers.
- Records nested deeper than one level — spec §6.1 mentions "standard `[parent.child]` if nested" for records, but in v1 of the mapper records always emit as inline tables regardless of depth. Documented; round-trip works either way (parser accepts both forms).
- `ValueToToml` / `TomlToValue` public class methods on `TTomlMapper` — public surface is documented but not implemented in Phase 4. Phase 5 (where custom serializers need them).

---

## File structure

**Modified source units (this phase):**

| File | Change |
|---|---|
| `src/TOML.Mapper.Writer.pas` | Add `MakeClassValue`, `MakeRecordValue`, `MakeObjectListValue`, `MakeClassArrayValue`, `MakeRecordArrayValue`, `MakeDictionaryValue`. Replace the `Unsupported member kind` raise paths in `MakeScalarValue` with dispatch into these helpers. New helper `IsInlineRequested(AMember): Boolean` checks for `[TomlInline]`. New helper `ClassCategory(AType: TRttiType)` decides between plain class, `TObjectList`, `TList`, `TDictionary`, `TObjectDictionary`. |
| `src/TOML.Mapper.Reader.pas` | Symmetric additions: `ReadClassValue`, `ReadRecordValue`, `ReadObjectListValue`, `ReadClassArrayValue`, `ReadRecordArrayValue`, `ReadDictionaryValue`. Replace the `Unsupported target kind` raise paths. Honor `AConfig.GetAutoCreate` for nested class members; track every instance the reader itself constructs so it can be freed when the populate fails (rollback). |
| `src/TOML.Mapper.pas` | No new public methods. `PopulateObject` is invoked recursively; `TomlToObject<T>`'s existing rollback already covers the root. Nested-instance rollback lives entirely inside `TTomlReader`. |

No new source units are created in Phase 4 — the existing reader/writer files grow. Each is currently ~520 lines; Phase 4 adds ~300 lines each. If a file passes ~1000 lines at the end of this phase, flag for a follow-up split.

**New test units** (in `tests/delphi/`):

```
TOML.Tests.Mapper.Writer.NestedClass.pas        (Task 1)
TOML.Tests.Mapper.Reader.NestedClass.pas        (Task 2)
TOML.Tests.Mapper.Inline.pas                    (Task 3)
TOML.Tests.Mapper.Records.pas                   (Tasks 4 + 5)
TOML.Tests.Mapper.ClassLists.pas                (Tasks 6 + 7)
TOML.Tests.Mapper.RecordArrays.pas              (Task 8)
TOML.Tests.Mapper.Dictionaries.pas              (Tasks 9 + 10)
TOML.Tests.Mapper.NestedRollback.pas            (Task 11)
TOML.Tests.Mapper.RealWorldConfig.pas           (Task 12)
```

**Modified test-project files:** `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`.

---

## Conventions

- **Compile**: `mcp__delphi-build__compile_delphi_project` on `tests/delphi/TOML.Tests.dproj`, target `Win64`, config `Debug`. Never compile manually.
- **Run tests**: `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Exit code 0 = all passed.
- **Branch verification**: before EVERY commit run `git rev-parse --abbrev-ref HEAD`; must equal `feature/object-mapper-phase-1`. If detached, STOP and report BLOCKED.
- **Commit**: one commit per task; author already configured for this repo (`BastianTeufel-GTR <b.teufel@gtr.de>`); no AI attribution; no `--no-verify`.
- **Line endings**: CRLF.
- **Win64 generic ambiguity**: use `Assert.AreEqual<Int64>(...)` or cast `Length(...)` to `Integer(...)` where needed.
- **Test sample classes**: declared in the test unit's interface section; created/freed in `try ... finally` blocks. Free the `TTOMLTable` returned from `ObjectToToml` after every test.
- **Field naming gotchas surfaced in earlier phases:** `FSingle` snake-cases to `single`; `AUInt64` snake-cases to `au_int64`. Prefer field names like `FFSingle`, `AUint64` when you want predictable conversion. Already documented in Phase 2/3 plans.

---

## Helper utilities used across tasks

Both writer and reader need a few new helpers. Define them once (at the top of `implementation` in the file that uses them) rather than repeating.

### Container categorization

```pascal
type
  TTomlContainerKind = (
    tckPlainClass,        // any class not matching the patterns below
    tckObjectList,        // TObjectList<T>
    tckList,              // TList<T> (treated as TObjectList without OwnsObjects on read)
    tckDictionary,        // TDictionary<string, V>
    tckObjectDictionary   // TObjectDictionary<string, V>
  );

function ClassContainerKind(AType: TRttiType): TTomlContainerKind;
var
  N: string;
begin
  if AType = nil then Exit(tckPlainClass);
  N := AType.Name;
  if N.StartsWith('TObjectList<')       then Exit(tckObjectList);
  if N.StartsWith('TList<')             then Exit(tckList);
  if N.StartsWith('TObjectDictionary<') then Exit(tckObjectDictionary);
  if N.StartsWith('TDictionary<')       then Exit(tckDictionary);
  Result := tckPlainClass;
end;
```

This helper lives in `TOML.Mapper.Writer.pas` and is duplicated verbatim in `TOML.Mapper.Reader.pas` (or moved to `TOML.Mapper.RTTI.pas` — see Task 1). Both files use it.

### `[TomlInline]` check

```pascal
function IsInlineRequested(const AMember: TTomlMemberDescriptor): Boolean;
begin
  Result := TTomlAttr.Find<TomlInlineAttribute>(AMember.Attributes) <> nil;
end;
```

---

## Task 1: Move container helpers into TOML.Mapper.RTTI; add `[TomlInline]` query

Goal: stage the shared utilities both reader and writer need, before any nesting logic lands. Pure refactor + new helper; no behavior change.

**Files:**
- Modify: `src/TOML.Mapper.RTTI.pas` — append `TTomlContainerKind` type and `ClassContainerKind` / `IsTomlInlineRequested` functions
- Create: `tests/delphi/TOML.Tests.Mapper.ContainerKind.pas`
- Modify: `tests/delphi/TOML.Tests.dpr` and `TOML.Tests.dproj`

- [ ] **Step 1: Append the new declarations to `src/TOML.Mapper.RTTI.pas` interface section**

In the existing `interface` section of `TOML.Mapper.RTTI.pas`, just before `implementation`, add:

```pascal
type
  TTomlContainerKind = (
    tckPlainClass,
    tckObjectList,
    tckList,
    tckDictionary,
    tckObjectDictionary
  );

function ClassContainerKind(AType: TRttiType): TTomlContainerKind;
function IsTomlInlineRequested(const AMember: TTomlMemberDescriptor): Boolean;
```

The `AMember` parameter type comes from the same unit.

- [ ] **Step 2: Add the implementations to the `implementation` section**

```pascal
function ClassContainerKind(AType: TRttiType): TTomlContainerKind;
var
  N: string;
begin
  if AType = nil then Exit(tckPlainClass);
  N := AType.Name;
  if N.StartsWith('TObjectList<')       then Exit(tckObjectList);
  if N.StartsWith('TList<')             then Exit(tckList);
  if N.StartsWith('TObjectDictionary<') then Exit(tckObjectDictionary);
  if N.StartsWith('TDictionary<')       then Exit(tckDictionary);
  Result := tckPlainClass;
end;

function IsTomlInlineRequested(const AMember: TTomlMemberDescriptor): Boolean;
begin
  Result := TTomlAttr.Find<TomlInlineAttribute>(AMember.Attributes) <> nil;
end;
```

You will need to add `TOML.Mapper.Attributes` to the `uses` clause of the `implementation` section if it isn't already there. Check the existing `uses` lists before adding.

- [ ] **Step 3: Create the test unit `tests/delphi/TOML.Tests.Mapper.ContainerKind.pas`**

```pascal
unit TOML.Tests.Mapper.ContainerKind;

interface

uses
  DUnitX.TestFramework,
  System.Generics.Collections,
  System.Rtti,
  TOML.Mapper.RTTI;

type
  TFooItem = class
  end;

  [TestFixture]
  TContainerKindTests = class
  public
    [Test] procedure PlainClass_IsPlainClass;
    [Test] procedure TObjectListT_IsObjectList;
    [Test] procedure TListT_IsList;
    [Test] procedure TDictionaryStringInt_IsDictionary;
    [Test] procedure TObjectDictionaryStringObj_IsObjectDictionary;
    [Test] procedure Nil_IsPlainClass;
  end;

implementation

function TypeOf<T>: TRttiType;
var
  Ctx: TRttiContext;
begin
  Ctx := TRttiContext.Create;
  try
    Result := Ctx.GetType(TypeInfo(T));
  finally
    Ctx.Free;
  end;
end;

procedure TContainerKindTests.PlainClass_IsPlainClass;
begin
  Assert.AreEqual(Ord(tckPlainClass), Ord(ClassContainerKind(TypeOf<TFooItem>)));
end;

procedure TContainerKindTests.TObjectListT_IsObjectList;
begin
  Assert.AreEqual(Ord(tckObjectList),
    Ord(ClassContainerKind(TypeOf<TObjectList<TFooItem>>)));
end;

procedure TContainerKindTests.TListT_IsList;
begin
  Assert.AreEqual(Ord(tckList),
    Ord(ClassContainerKind(TypeOf<TList<Integer>>)));
end;

procedure TContainerKindTests.TDictionaryStringInt_IsDictionary;
begin
  Assert.AreEqual(Ord(tckDictionary),
    Ord(ClassContainerKind(TypeOf<TDictionary<string, Integer>>)));
end;

procedure TContainerKindTests.TObjectDictionaryStringObj_IsObjectDictionary;
begin
  Assert.AreEqual(Ord(tckObjectDictionary),
    Ord(ClassContainerKind(TypeOf<TObjectDictionary<string, TFooItem>>)));
end;

procedure TContainerKindTests.Nil_IsPlainClass;
begin
  Assert.AreEqual(Ord(tckPlainClass), Ord(ClassContainerKind(nil)));
end;

initialization
  TDUnitX.RegisterTestFixture(TContainerKindTests);

end.
```

- [ ] **Step 4: Register the unit in the test project**

In `tests/delphi/TOML.Tests.dpr`, add to the `uses` list (preserve the alphabetical block ordering already used):

```pascal
  TOML.Tests.Mapper.ContainerKind in 'TOML.Tests.Mapper.ContainerKind.pas',
```

In `tests/delphi/TOML.Tests.dproj`, add the corresponding `<DCCReference Include="TOML.Tests.Mapper.ContainerKind.pas"/>` line in the project items section.

- [ ] **Step 5: Compile and run tests**

Compile via `mcp__delphi-build__compile_delphi_project` on `tests/delphi/TOML.Tests.dproj`, Win64/Debug. Run `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Expect 270 + 6 = 276 tests passing.

- [ ] **Step 6: Verify branch and commit**

```bash
git rev-parse --abbrev-ref HEAD   # must print: feature/object-mapper-phase-1
git add src/TOML.Mapper.RTTI.pas \
        tests/delphi/TOML.Tests.Mapper.ContainerKind.pas \
        tests/delphi/TOML.Tests.dpr \
        tests/delphi/TOML.Tests.dproj
git commit -m "Add container-kind detection and inline-attribute query helpers"
```

---

## Task 2: Writer — nested plain class as standard sub-table

Goal: a class field whose type is a non-container class should serialize as a sub-table whose key is the member's TOML key and whose body is the recursive `WriteObject` result.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Writer.NestedClass.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add `MakeClassValue` to `TTomlWriter` (private section + implementation)**

Strict-private declaration (in the existing `strict private` block of `TTomlWriter`):

```pascal
    function MakeClassValue(AObject: TObject;
                            const AMember: TTomlMemberDescriptor;
                            AConfig: ITomlMapperConfig;
                            const APath: string): TTOMLValue;
```

Implementation (in `implementation` section, after `MakeSetValue`):

```pascal
function TTomlWriter.MakeClassValue(AObject: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Sub: TTOMLTable;
begin
  if AObject = nil then
  begin
    // include-mode policy is enforced by ShouldInclude before reaching here;
    // a nil that survives ShouldInclude (timAlways) is emitted as empty inline.
    Sub := TTOMLTable.Create;
    Exit(Sub);
  end;
  // Recurse into a fresh table; WriteObject itself owns the result on success.
  Sub := WriteObject(AObject, AConfig, FCache);
  Result := Sub;
  if APath = '' then ;   // suppress unused-parameter hint
  if AMember.RawName = '' then ;  // suppress unused-parameter hint
end;
```

Note: `FCache` is a new strict-private field — see Step 2.

- [ ] **Step 2: Promote `ACache` to a strict-private field so helpers can recurse**

Currently `WriteObject(AObject, AConfig, ACache)` receives the cache as a parameter. The new helper `MakeClassValue` needs the same cache. Two options: pass `ACache` down through every helper signature (intrusive change to all `Make*` methods), or stash it in a transient field for the duration of the top-level call.

Use the second approach:

Add to `strict private` section of `TTomlWriter`:

```pascal
    FCache: TTomlRttiCache;
```

At the top of `WriteObject`, assign it; on exit (including exception) restore to `nil`:

```pascal
function TTomlWriter.WriteObject(AObject: TObject;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache): TTOMLTable;
var
  Opts:    TTomlEnumerationOptions;
  Members: TArray<TTomlMemberDescriptor>;
  Member:  TTomlMemberDescriptor;
  V:       TValue;
  Value:   TTOMLValue;
  PrevCache: TTomlRttiCache;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('ObjectToToml: AObject is nil', '');

  PrevCache := FCache;
  FCache    := ACache;
  Result    := TTOMLTable.Create;
  try
    Opts    := OptionsFromConfig(AConfig);
    Members := ACache.GetMembers(AObject.ClassInfo, Opts);

    if AConfig.GetEmitComments then
      EmitClassComments(AObject.ClassInfo, Result);

    for Member in Members do
    begin
      if Member.RttiField <> nil then
        V := Member.RttiField.GetValue(AObject)
      else
        V := Member.RttiProp.GetValue(AObject);

      if not ShouldInclude(Member, V, AConfig) then Continue;

      if AConfig.GetEmitComments then
        EmitMemberComments(Member, Result);

      Value := MakeScalarValue(V, Member, AConfig, Member.Key);
      Result.Add(Member.Key, Value);
    end;
  except
    FCache := PrevCache;
    Result.Free;
    raise;
  end;
  FCache := PrevCache;
end;
```

`PrevCache` makes the field nest-safe across recursive `WriteObject` calls.

- [ ] **Step 3: Extend `MakeScalarValue` to dispatch `tkClass` to `MakeClassValue` (only for non-container classes)**

Find the `else raise ETomlMapperException.Create('Unsupported member kind ...')` block at the end of `MakeScalarValue`. Replace the bare `else` with explicit `tkClass` dispatch that, for now, only handles plain classes — containers are added in later tasks:

```pascal
    tkClass:
      begin
        case ClassContainerKind(AMember.RttiField <> nil ?
                                AMember.RttiField.FieldType :
                                AMember.RttiProp.PropertyType) of
          tckPlainClass:
            Result := MakeClassValue(AValue.AsObject, AMember, AConfig, APath);
        else
          raise ETomlMapperException.Create(
            'Container class kind not yet supported (Task 2): ' +
            AMember.RawName, APath);
        end;
      end;
```

Delphi does not have a `?:` ternary; expand it:

```pascal
    tkClass:
      begin
        if AMember.RttiField <> nil then
          MemberType := AMember.RttiField.FieldType
        else
          MemberType := AMember.RttiProp.PropertyType;
        case ClassContainerKind(MemberType) of
          tckPlainClass:
            Result := MakeClassValue(AValue.AsObject, AMember, AConfig, APath);
        else
          raise ETomlMapperException.Create(
            'Container class kind not yet supported (Task 2): ' +
            AMember.RawName, APath);
        end;
      end;
```

Declare `MemberType: TRttiType` in `MakeScalarValue`'s `var` block. Add `TOML.Mapper.RTTI` to the `uses` (it's likely already there — verify) so `ClassContainerKind` resolves.

- [ ] **Step 4: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Writer.NestedClass.pas`:

```pascal
unit TOML.Tests.Mapper.Writer.NestedClass;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper;

type
  TDbSettings = class
  public
    Host: string;
    Port: Integer;
  end;

  TAppCfg = class
  public
    AppName:  string;
    Database: TDbSettings;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TWriterNestedClassTests = class
  public
    [Test] procedure NestedClass_EmittedAsSubTable;
    [Test] procedure NestedNil_OmittedByDefaultIncludeMode;
  end;

implementation

constructor TAppCfg.Create;
begin
  inherited Create;
  Database := TDbSettings.Create;
end;

destructor TAppCfg.Destroy;
begin
  Database.Free;
  inherited;
end;

procedure TWriterNestedClassTests.NestedClass_EmittedAsSubTable;
var
  Cfg: TAppCfg;
  Tbl: TTOMLTable;
  Sub: TTOMLValue;
  HostVal, PortVal: TTOMLValue;
begin
  Cfg := TAppCfg.Create;
  try
    Cfg.AppName       := 'demo';
    Cfg.Database.Host := 'localhost';
    Cfg.Database.Port := 5432;
    Tbl := TTomlMapper.ObjectToToml(Cfg);
    try
      Assert.IsTrue(Tbl.TryGetValue('database', Sub));
      Assert.IsTrue(Sub is TTOMLTable);
      Assert.IsTrue(TTOMLTable(Sub).TryGetValue('host', HostVal));
      Assert.AreEqual('localhost', TTOMLString(HostVal).Value);
      Assert.IsTrue(TTOMLTable(Sub).TryGetValue('port', PortVal));
      Assert.AreEqual<Int64>(5432, TTOMLInteger(PortVal).Value);
    finally
      Tbl.Free;
    end;
  finally
    Cfg.Free;
  end;
end;

procedure TWriterNestedClassTests.NestedNil_OmittedByDefaultIncludeMode;
var
  Cfg: TAppCfg;
  Tbl: TTOMLTable;
  Sub: TTOMLValue;
begin
  Cfg := TAppCfg.Create;
  try
    Cfg.AppName := 'demo';
    Cfg.Database.Free;
    Cfg.Database := nil;
    Tbl := TTomlMapper.ObjectToToml(Cfg);
    try
      // Default IncludeMode is timNotDefault -> nil class member is omitted.
      Assert.IsFalse(Tbl.TryGetValue('database', Sub));
    finally
      Tbl.Free;
    end;
  finally
    Cfg.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterNestedClassTests);

end.
```

- [ ] **Step 5: Register the test unit in `TOML.Tests.dpr` and `TOML.Tests.dproj`**

Append the new unit to the `uses` block and `<DCCReference>` items, mirroring Task 1 step 4.

- [ ] **Step 6: Compile and run**

`mcp__delphi-build__compile_delphi_project` on `TOML.Tests.dproj`, Win64/Debug. Expect 0 compile errors. Then `TOML.Tests.exe -exit:Continue`. Expect 278 tests passing.

- [ ] **Step 7: Commit**

```bash
git rev-parse --abbrev-ref HEAD   # feature/object-mapper-phase-1
git add src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.Writer.NestedClass.pas \
        tests/delphi/TOML.Tests.dpr \
        tests/delphi/TOML.Tests.dproj
git commit -m "Add nested-class writer emitting standard sub-tables"
```

---

## Task 3: Reader — nested plain class with AutoCreate + rollback registration

Goal: a TOML sub-table named after a class-typed member should populate that member's instance, auto-creating it if `nil` and `AConfig.GetAutoCreate = True`. Track every auto-created instance so they can be freed on failure.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Reader.NestedClass.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add a per-call rollback tracker to `TTomlReader`**

In `strict private`:

```pascal
    FAutoCreated: TList<TObject>;  // borrowed; do not own
    function CreateAutoInstance(AClass: TClass): TObject;
    procedure DiscardAutoCreated;
```

Add `System.Generics.Collections` to the `interface` `uses` if not already present.

Initialize and clean up in `PopulateObject`'s prologue — but **only at the top-level call**. Nested recursive `PopulateObject` calls must share the same list. Use a sentinel field:

```pascal
procedure TTomlReader.PopulateObject(AObject: TObject; ATable: TTOMLTable;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache);
var
  ...
  OwnsList: Boolean;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('PopulateFromToml: AObject is nil', '');
  if ATable = nil then
    raise ETomlMapperException.Create('PopulateFromToml: ATable is nil', '');

  OwnsList := FAutoCreated = nil;
  if OwnsList then
    FAutoCreated := TList<TObject>.Create;
  try
    Opts := OptionsFromConfig(AConfig);
    ... (existing logic) ...
  except
    if OwnsList then
      DiscardAutoCreated;
    raise;
  end;
  if OwnsList then
  begin
    FAutoCreated.Free;
    FAutoCreated := nil;
  end;
end;

function TTomlReader.CreateAutoInstance(AClass: TClass): TObject;
begin
  Result := AClass.Create;
  if FAutoCreated <> nil then
    FAutoCreated.Add(Result);
end;

procedure TTomlReader.DiscardAutoCreated;
var
  I: Integer;
begin
  if FAutoCreated = nil then Exit;
  for I := FAutoCreated.Count - 1 downto 0 do
    FAutoCreated[I].Free;
  FAutoCreated.Free;
  FAutoCreated := nil;
end;
```

Also need a `ACache` field for recursion, mirroring the writer's trick:

```pascal
    FCache: TTomlRttiCache;
```

Save/restore at the entry of `PopulateObject` (just like the writer in Task 2 Step 2).

- [ ] **Step 2: Add `ReadClassValue` helper**

```pascal
function TTomlReader.ReadClassValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig; AInstance: TObject;
  const APath: string): TValue;
var
  ChildTable: TTOMLTable;
  Existing:   TValue;
  ChildObj:   TObject;
  InstClass:  TClass;
begin
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create(
      'Expected TOML table at ' + APath +
      ', got ' + AToml.ClassName, APath);
  ChildTable := TTOMLTable(AToml);

  // Read the current member value to see whether the instance already exists.
  if AMember.RttiField <> nil then
    Existing := AMember.RttiField.GetValue(AInstance)
  else
    Existing := AMember.RttiProp.GetValue(AInstance);

  ChildObj := Existing.AsObject;
  if ChildObj = nil then
  begin
    if not AConfig.GetAutoCreate then
      raise ETomlMapperException.Create(
        'Nested class member "' + AMember.RawName +
        '" is nil and AutoCreate is False', APath);
    InstClass := TRttiInstanceType(ATarget).MetaclassType;
    ChildObj := CreateAutoInstance(InstClass);
  end;

  PopulateObject(ChildObj, ChildTable, AConfig, FCache);
  Result := TValue.From<TObject>(ChildObj);
end;
```

Note: `TRttiInstanceType` is in `System.Rtti`. `MetaclassType` returns the `TClass` reference to call `.Create` on.

- [ ] **Step 3: Dispatch `tkClass` to `ReadClassValue` for plain classes only**

Replace the `tkClass` branch absence in `ReadMemberValue`. Currently `tkClass` falls into the `else raise` block. Add:

```pascal
    tkClass:
      begin
        case ClassContainerKind(ATarget) of
          tckPlainClass:
            Result := ReadClassValue(AToml, ATarget, AMember, AConfig,
                                     {AInstance=}nil, APath);
        else
          raise ETomlMapperException.Create(
            'Container class kind not yet supported (Task 3): ' +
            AMember.RawName, APath);
        end;
      end;
```

But `ReadClassValue` needs the parent instance to mutate the existing slot. `ReadMemberValue` doesn't carry it. Solution: only call `ReadClassValue` from `PopulateObject` directly (not from `ReadMemberValue`), and bypass `ReadMemberValue` for `tkClass` members.

Refactor the `PopulateObject` member-loop:

```pascal
  for Member in Members do
  begin
    if not ATable.TryGetValue(Member.Key, Toml) then
    begin
      if MemberIsRequired(Member) then
        raise ETomlMapperException.Create(
          'Required TOML key "' + Member.Key + '" missing',
          Member.Key);
      Continue;
    end;
    Target := MemberType(Member);
    if (Target.TypeKind = tkClass) and
       (ClassContainerKind(Target) = tckPlainClass) then
    begin
      Value := ReadClassValue(Toml, Target, Member, AConfig,
                              AObject, Member.Key);
      // For nested plain classes we already mutated the existing slot
      // in-place via PopulateObject, but if AutoCreate created a fresh
      // instance we still need to assign it to the member.
      SetMemberValue(Member, AObject, Value);
    end
    else
      Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
    SetMemberValue(Member, AObject, Value);
  end;
```

(The `SetMemberValue` call is duplicated — the first one inside the tkClass branch is enough. Replace the loop body with a single SetMemberValue at the end after the branch picks the value. Cleaner:)

```pascal
  for Member in Members do
  begin
    if not ATable.TryGetValue(Member.Key, Toml) then
    begin
      if MemberIsRequired(Member) then
        raise ETomlMapperException.Create(
          'Required TOML key "' + Member.Key + '" missing',
          Member.Key);
      Continue;
    end;
    Target := MemberType(Member);
    if (Target.TypeKind = tkClass) and
       (ClassContainerKind(Target) = tckPlainClass) then
      Value := ReadClassValue(Toml, Target, Member, AConfig,
                              AObject, Member.Key)
    else
      Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
    SetMemberValue(Member, AObject, Value);
  end;
```

- [ ] **Step 4: Write the tests**

`tests/delphi/TOML.Tests.Mapper.Reader.NestedClass.pas`:

```pascal
unit TOML.Tests.Mapper.Reader.NestedClass;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Config;

type
  TDbSettings = class
  public
    Host: string;
    Port: Integer;
  end;

  TAppCfg = class
  public
    AppName:  string;
    Database: TDbSettings;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TReaderNestedClassTests = class
  public
    [Test] procedure NestedSubTable_PopulatesExistingInstance;
    [Test] procedure NestedSubTable_AutoCreatesWhenNil;
    [Test] procedure NestedSubTable_NilWithoutAutoCreate_Raises;
    [Test] procedure ReadingInlineFormSameAsStandard;
  end;

implementation

constructor TAppCfg.Create;
begin
  inherited;
  Database := TDbSettings.Create;
end;

destructor TAppCfg.Destroy;
begin
  Database.Free;
  inherited;
end;

procedure TReaderNestedClassTests.NestedSubTable_PopulatesExistingInstance;
const
  SRC =
    'app_name = "demo"' + sLineBreak +
    '[database]' + sLineBreak +
    'host = "localhost"' + sLineBreak +
    'port = 5432' + sLineBreak;
var
  Cfg: TAppCfg;
begin
  Cfg := TTomlMapper.TomlToObject<TAppCfg>(SRC);
  try
    Assert.AreEqual('demo', Cfg.AppName);
    Assert.IsNotNull(Cfg.Database);
    Assert.AreEqual('localhost', Cfg.Database.Host);
    Assert.AreEqual<Int64>(5432, Cfg.Database.Port);
  finally
    Cfg.Free;
  end;
end;

procedure TReaderNestedClassTests.NestedSubTable_AutoCreatesWhenNil;
var
  Cfg: TAppCfg;
  Tbl: TTOMLTable;
begin
  Cfg := TAppCfg.Create;
  try
    Cfg.Database.Free;
    Cfg.Database := nil;
    Tbl := ParseTOML('[database]' + sLineBreak +
                     'host = "h"' + sLineBreak +
                     'port = 1' + sLineBreak);
    try
      TTomlMapper.PopulateFromToml(Cfg, Tbl);
      Assert.IsNotNull(Cfg.Database);
      Assert.AreEqual('h', Cfg.Database.Host);
    finally
      Tbl.Free;
    end;
  finally
    Cfg.Free;
  end;
end;

procedure TReaderNestedClassTests.NestedSubTable_NilWithoutAutoCreate_Raises;
var
  Cfg: TAppCfg;
  Tbl: TTOMLTable;
  Cfg2: TTomlMapperConfig;
  CfgInt: ITomlMapperConfig;
begin
  Cfg := TAppCfg.Create;
  try
    Cfg.Database.Free;
    Cfg.Database := nil;
    Tbl := ParseTOML('[database]' + sLineBreak + 'host = "h"' + sLineBreak);
    try
      CfgInt := TTomlMapperConfig.Default.SetAutoCreate(False);
      Assert.WillRaise(
        procedure begin
          TTomlMapper.PopulateFromToml(Cfg, Tbl, CfgInt);
        end,
        ETomlMapperException);
    finally
      Tbl.Free;
    end;
  finally
    Cfg.Free;
  end;
end;

procedure TReaderNestedClassTests.ReadingInlineFormSameAsStandard;
const
  SRC =
    'app_name = "demo"' + sLineBreak +
    'database = { host = "h", port = 7 }' + sLineBreak;
var
  Cfg: TAppCfg;
begin
  Cfg := TTomlMapper.TomlToObject<TAppCfg>(SRC);
  try
    Assert.AreEqual('h',          Cfg.Database.Host);
    Assert.AreEqual<Int64>(7,     Cfg.Database.Port);
  finally
    Cfg.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderNestedClassTests);

end.
```

- [ ] **Step 5: Register, compile, run**

Add to `TOML.Tests.dpr` / `.dproj`. Compile via MCP. Run, expecting 282 tests passing.

- [ ] **Step 6: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.Reader.NestedClass.pas \
        tests/delphi/TOML.Tests.dpr \
        tests/delphi/TOML.Tests.dproj
git commit -m "Add nested-class reader with AutoCreate and rollback tracking"
```

---

## Task 4: Writer — `[TomlInline]` forces a class member into an inline table

Goal: when a class-typed member carries `[TomlInline]`, the emitted sub-table is marked as `tvtInlineTable`. The existing `TOML.Serializer` already renders that form as `{key=value,...}`.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Inline.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Mark the produced `TTOMLTable` as inline when requested**

`TTOMLTable.Create` constructs with `FValueType := tvtTable` (check `TOML.Types.pas`). The `tvtInlineTable` constant is what the serializer dispatches on (line 463 of `TOML.Serializer.pas`). The cleanest way to flip it is to set the protected field via a subclass… but `FValueType` is declared private in `TTOMLValue`, with a public read-only property.

Approach: extend `TTOMLTable` with an overload that takes an `AIsInline: Boolean` parameter, or expose a setter. Adding a constructor with a flag is the smaller change. Check if `TTOMLTable` already has such an overload — search before adding.

Run `grep -n "constructor.*TTOMLTable\|constructor Create" src/TOML.Types.pas`. If no overload exists, add to `src/TOML.Types.pas`:

```pascal
    constructor Create; overload;
    constructor Create(AInline: Boolean); overload;
```

Implementation:

```pascal
constructor TTOMLTable.Create(AInline: Boolean);
begin
  if AInline then
    inherited Create(tvtInlineTable)
  else
    inherited Create(tvtTable);
  FBody  := TTOMLTableEntryList.Create;
  FIndex := TTOMLTableDict.Create;
end;
```

Then modify the existing parameter-less `Create` to call `Create(False)`:

```pascal
constructor TTOMLTable.Create;
begin
  Create(False);
end;
```

Re-run existing TOML library tests after this DOM change to ensure nothing regressed — there are 36 DOM tests under the non-mapper fixtures.

- [ ] **Step 2: Use the inline form when `[TomlInline]` is present**

In `TTomlWriter.MakeClassValue`, change the result construction to consult the member's attributes:

```pascal
function TTomlWriter.MakeClassValue(AObject: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Sub: TTOMLTable;
  Inline_: Boolean;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  if AObject = nil then
  begin
    Sub := TTOMLTable.Create(Inline_);
    Exit(Sub);
  end;
  Sub := WriteObject(AObject, AConfig, FCache);
  if Inline_ then
  begin
    // Re-wrap: WriteObject built a tvtTable; we need an inline table with
    // the same body. Easiest is to construct a new inline table and move
    // entries over.
    Result := ReassignTableAsInline(Sub);
    Exit;
  end;
  Result := Sub;
  if APath = '' then ;
end;
```

The "re-wrap" path is awkward. Simpler: extend `WriteObject` itself to accept an `AInline: Boolean` parameter:

```pascal
function WriteObject(AObject: TObject;
                     AConfig: ITomlMapperConfig;
                     ACache: TTomlRttiCache;
                     AInline: Boolean = False): TTOMLTable;
```

Modify the constructor call at the top: `Result := TTOMLTable.Create(AInline);`. The public façade `TTomlMapper.ObjectToToml` continues to call the default form (always standard), so existing callers are unaffected.

Then `MakeClassValue` becomes:

```pascal
function TTomlWriter.MakeClassValue(AObject: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Inline_: Boolean;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  if AObject = nil then
    Exit(TTOMLTable.Create(Inline_));
  Result := WriteObject(AObject, AConfig, FCache, Inline_);
  if APath = '' then ;
end;
```

- [ ] **Step 3: Write tests verifying inline output**

`tests/delphi/TOML.Tests.Mapper.Inline.pas`:

```pascal
unit TOML.Tests.Mapper.Inline;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Attributes;

type
  TPoint = class
  public
    X, Y: Integer;
  end;

  TShape = class
  public
    Name: string;
    [TomlInline]
    Origin: TPoint;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TInlineTests = class
  public
    [Test] procedure InlineAttribute_ProducesInlineTable;
    [Test] procedure InlineAttribute_SerializesAsBraces;
    [Test] procedure InlineAttribute_RoundTrips;
  end;

implementation

uses
  TOML;

constructor TShape.Create;
begin
  inherited;
  Origin := TPoint.Create;
end;

destructor TShape.Destroy;
begin
  Origin.Free;
  inherited;
end;

procedure TInlineTests.InlineAttribute_ProducesInlineTable;
var
  S: TShape;
  T: TTOMLTable;
  Sub: TTOMLValue;
begin
  S := TShape.Create;
  try
    S.Name := 'sq';
    S.Origin.X := 1; S.Origin.Y := 2;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('origin', Sub));
      Assert.IsTrue(Sub is TTOMLTable);
      Assert.AreEqual(Ord(tvtInlineTable), Ord(Sub.ValueType));
    finally
      T.Free;
    end;
  finally
    S.Free;
  end;
end;

procedure TInlineTests.InlineAttribute_SerializesAsBraces;
var
  S: TShape;
  Output: string;
begin
  S := TShape.Create;
  try
    S.Name := 'sq';
    S.Origin.X := 1; S.Origin.Y := 2;
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.Contains(Output, 'origin = {');
    Assert.Contains(Output, 'x = 1');
    Assert.Contains(Output, 'y = 2');
  finally
    S.Free;
  end;
end;

procedure TInlineTests.InlineAttribute_RoundTrips;
var
  Src, Dst: TShape;
  Toml: string;
begin
  Src := TShape.Create;
  try
    Src.Name := 'sq';
    Src.Origin.X := 7; Src.Origin.Y := 9;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst := TTomlMapper.TomlToObject<TShape>(Toml);
    try
      Assert.AreEqual('sq',         Dst.Name);
      Assert.AreEqual<Int64>(7,     Dst.Origin.X);
      Assert.AreEqual<Int64>(9,     Dst.Origin.Y);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TInlineTests);

end.
```

- [ ] **Step 4: Register, compile, run**

Expect 285 tests passing.

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Types.pas src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.Inline.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Emit inline tables when class member carries [TomlInline]"
```

---

## Task 5: Writer + reader — record-typed members (inline)

Goal: a Pascal `record` field (e.g. `TRectangle = record W, H: Integer; end;`) serializes as an inline table and deserializes from one. Records always emit inline in v1 (regardless of nesting depth). `[TomlInline]` is a no-op on record members.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`, `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Records.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add `MakeRecordValue` to the writer**

Strict-private declaration:

```pascal
    function MakeRecordValue(const AValue: TValue;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TTOMLValue;
```

Implementation:

```pascal
function TTomlWriter.MakeRecordValue(const AValue: TValue;
  AConfig: ITomlMapperConfig; const APath: string): TTOMLValue;
var
  Ctx:     TRttiContext;
  RType:   TRttiType;
  Field:   TRttiField;
  Sub:     TTOMLTable;
  FldVal:  TValue;
  Desc:    TTomlMemberDescriptor;
  Opts:    TTomlEnumerationOptions;
  Key:     string;
begin
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(AValue.TypeInfo);
    Sub   := TTOMLTable.Create({AInline=}True);
    try
      Opts := OptionsFromConfig(AConfig);
      for Field in RType.GetFields do
      begin
        FldVal := Field.GetValue(AValue.GetReferenceToRawData);
        Key    := ApplyMemberCase(Field.Name, Opts);  // see Step 2
        // Build a transient descriptor so MakeScalarValue's attribute
        // helpers work; record fields rarely carry attributes but we
        // surface them anyway.
        Desc.RawName    := Field.Name;
        Desc.Key        := Key;
        Desc.RttiField  := Field;
        Desc.RttiProp   := nil;
        Desc.Attributes := Field.GetAttributes;
        Sub.Add(Key,
          MakeScalarValue(FldVal, Desc, AConfig,
                          APath + '.' + Key));
      end;
    except
      Sub.Free; raise;
    end;
    Result := Sub;
  finally
    Ctx.Free;
  end;
end;
```

- [ ] **Step 2: Surface `ApplyMemberCase` from `TOML.Mapper.RTTI`**

`TTomlEnumerationOptions` already drives case conversion inside `EnumerateMembers`. The conversion routine itself is currently file-private. Promote it to the interface section:

In `src/TOML.Mapper.RTTI.pas` add to the interface:

```pascal
function ApplyMemberCase(const ARaw: string;
                         const AOptions: TTomlEnumerationOptions): string;
```

If a private routine `ConvertCase` (or similarly named) already does this, expose a thin public wrapper that strips `F` / `A` prefixes if requested and applies the case function — matching what `EnumerateMembers` already does internally. Read the existing implementation first to ensure the wrapper produces identical output.

- [ ] **Step 3: Dispatch `tkRecord` to `MakeRecordValue` in `MakeScalarValue`**

Add a new case branch:

```pascal
    tkRecord:
      Result := MakeRecordValue(AValue, AConfig, APath);
```

- [ ] **Step 4: Add `ReadRecordValue` to the reader**

Strict-private declaration + implementation:

```pascal
function TTomlReader.ReadRecordValue(AToml: TTOMLValue; ATarget: TRttiType;
  AConfig: ITomlMapperConfig; const APath: string): TValue;
var
  ChildTable: TTOMLTable;
  Field:      TRttiField;
  Sub:        TTOMLValue;
  Key:        string;
  Opts:       TTomlEnumerationOptions;
  Buf:        Pointer;
  RecVal:     TValue;
  FldVal:     TValue;
  Desc:       TTomlMemberDescriptor;
begin
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create(
      'Expected TOML table for record at ' + APath, APath);
  ChildTable := TTOMLTable(AToml);
  TValue.Make(nil, ATarget.Handle, RecVal);   // zero-initialised record
  Buf  := RecVal.GetReferenceToRawData;
  Opts := OptionsFromConfig(AConfig);

  for Field in ATarget.GetFields do
  begin
    Key := ApplyMemberCase(Field.Name, Opts);
    if not ChildTable.TryGetValue(Key, Sub) then Continue;
    Desc.RawName    := Field.Name;
    Desc.Key        := Key;
    Desc.RttiField  := Field;
    Desc.RttiProp   := nil;
    Desc.Attributes := Field.GetAttributes;
    FldVal := ReadMemberValue(Sub, Field.FieldType, Desc, AConfig,
                              APath + '.' + Key);
    Field.SetValue(Buf, FldVal);
  end;
  Result := RecVal;
end;
```

- [ ] **Step 5: Dispatch `tkRecord` in `ReadMemberValue`**

```pascal
    tkRecord:
      Result := ReadRecordValue(AToml, ATarget, AConfig, APath);
```

- [ ] **Step 6: Write tests**

`tests/delphi/TOML.Tests.Mapper.Records.pas`:

```pascal
unit TOML.Tests.Mapper.Records;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types, TOML.Mapper;

type
  TSize = record
    W, H: Integer;
  end;

  TImg = class
  public
    Name: string;
    Size: TSize;
  end;

  [TestFixture]
  TRecordTests = class
  public
    [Test] procedure Record_WritesAsInlineTable;
    [Test] procedure Record_ReadsFromInlineTable;
    [Test] procedure Record_ReadsFromStandardTable;
    [Test] procedure Record_RoundTrips;
  end;

implementation

procedure TRecordTests.Record_WritesAsInlineTable;
var I: TImg; T: TTOMLTable; V: TTOMLValue;
begin
  I := TImg.Create;
  try
    I.Name := 'a'; I.Size.W := 10; I.Size.H := 20;
    T := TTomlMapper.ObjectToToml(I);
    try
      Assert.IsTrue(T.TryGetValue('size', V));
      Assert.AreEqual(Ord(tvtInlineTable), Ord(V.ValueType));
    finally T.Free; end;
  finally I.Free; end;
end;

procedure TRecordTests.Record_ReadsFromInlineTable;
const SRC = 'name = "x"' + sLineBreak +
            'size = { w = 3, h = 4 }' + sLineBreak;
var I: TImg;
begin
  I := TTomlMapper.TomlToObject<TImg>(SRC);
  try
    Assert.AreEqual('x', I.Name);
    Assert.AreEqual<Int64>(3, I.Size.W);
    Assert.AreEqual<Int64>(4, I.Size.H);
  finally I.Free; end;
end;

procedure TRecordTests.Record_ReadsFromStandardTable;
const SRC = 'name = "x"' + sLineBreak +
            '[size]' + sLineBreak +
            'w = 5' + sLineBreak + 'h = 6' + sLineBreak;
var I: TImg;
begin
  I := TTomlMapper.TomlToObject<TImg>(SRC);
  try
    Assert.AreEqual<Int64>(5, I.Size.W);
    Assert.AreEqual<Int64>(6, I.Size.H);
  finally I.Free; end;
end;

procedure TRecordTests.Record_RoundTrips;
var Src, Dst: TImg; Toml: string;
begin
  Src := TImg.Create;
  try
    Src.Name := 'r'; Src.Size.W := 7; Src.Size.H := 8;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TImg>(Toml);
    try
      Assert.AreEqual('r',       Dst.Name);
      Assert.AreEqual<Int64>(7,  Dst.Size.W);
      Assert.AreEqual<Int64>(8,  Dst.Size.H);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRecordTests);

end.
```

- [ ] **Step 7: Register, compile, run, commit**

Expect 289 tests passing.

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas src/TOML.Mapper.Reader.pas \
        src/TOML.Mapper.RTTI.pas \
        tests/delphi/TOML.Tests.Mapper.Records.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add record member support (inline tables)"
```

---

## Task 6: Writer — TObjectList<T> and TArray<TClass> as array-of-tables

Goal: a member of type `TObjectList<TFoo>` or `TArray<TFoo>` (where `TFoo` is a class) emits as `[[items]]` (array-of-tables) by default, or `items = [{...},{...}]` when `[TomlInline]` is on the member.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.ClassLists.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add `MakeObjectListValue` and `MakeClassArrayValue`**

```pascal
    function MakeClassArrayValue(const AValue: TValue;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 const APath: string): TTOMLValue;
    function MakeObjectListValue(AList: TObject;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 const APath: string): TTOMLValue;
```

Implementations:

```pascal
function TTomlWriter.MakeClassArrayValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Arr:    TTOMLArray;
  I:      Integer;
  Item:   TObject;
  Inline_: Boolean;
  Sub:    TTOMLTable;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  Arr := TTOMLArray.Create;
  try
    for I := 0 to AValue.GetArrayLength - 1 do
    begin
      Item := AValue.GetArrayElement(I).AsObject;
      if Item = nil then
        Sub := TTOMLTable.Create(Inline_)
      else
        Sub := WriteObject(Item, AConfig, FCache, Inline_);
      Arr.Add(Sub);
    end;
  except
    Arr.Free; raise;
  end;
  Result := Arr;
  if APath = '' then ;
end;

function TTomlWriter.MakeObjectListValue(AList: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Ctx:    TRttiContext;
  RType:  TRttiType;
  CountP: TRttiProperty;
  Items:  TRttiIndexedProperty;
  Count_: Integer;
  I:      Integer;
  Item:   TObject;
  Inline_: Boolean;
  Arr:    TTOMLArray;
  Sub:    TTOMLTable;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  Ctx := TRttiContext.Create;
  try
    RType  := Ctx.GetType(AList.ClassInfo);
    CountP := RType.GetProperty('Count');
    Items  := RType.GetIndexedProperty('Items');
    Count_ := CountP.GetValue(AList).AsInteger;
    Arr := TTOMLArray.Create;
    try
      for I := 0 to Count_ - 1 do
      begin
        Item := Items.GetValue(AList, [I]).AsObject;
        if Item = nil then
          Sub := TTOMLTable.Create(Inline_)
        else
          Sub := WriteObject(Item, AConfig, FCache, Inline_);
        Arr.Add(Sub);
      end;
    except
      Arr.Free; raise;
    end;
    Result := Arr;
  finally
    Ctx.Free;
  end;
  if APath = '' then ;
end;
```

- [ ] **Step 2: Wire dispatch in `MakeScalarValue`**

Refine the `tkClass` dispatch to route container kinds:

```pascal
    tkClass:
      begin
        if AMember.RttiField <> nil then
          MemberType := AMember.RttiField.FieldType
        else
          MemberType := AMember.RttiProp.PropertyType;
        case ClassContainerKind(MemberType) of
          tckPlainClass:
            Result := MakeClassValue(AValue.AsObject, AMember, AConfig, APath);
          tckObjectList, tckList:
            Result := MakeObjectListValue(AValue.AsObject, AMember, AConfig, APath);
        else
          raise ETomlMapperException.Create(
            'Container kind not yet supported (Task 6): ' + AMember.RawName, APath);
        end;
      end;
```

Refine `tkDynArray`: existing dispatch goes to `MakeArrayValue` which calls `MakeScalarValue` per element. When the element type is a class, that path raises (Phase 2's array path only handles scalars). Detect this:

```pascal
    tkDynArray:
      begin
        if AMember.RttiField <> nil then
          MemberType := AMember.RttiField.FieldType
        else
          MemberType := AMember.RttiProp.PropertyType;
        if (MemberType is TRttiDynamicArrayType) and
           (TRttiDynamicArrayType(MemberType).ElementType.TypeKind = tkClass) then
          Result := MakeClassArrayValue(AValue, AMember, AConfig, APath)
        else
          Result := MakeArrayValue(AValue, AMember, AConfig, APath);
      end;
```

- [ ] **Step 3: Tests for the writer side (reader is Task 7)**

`tests/delphi/TOML.Tests.Mapper.ClassLists.pas` (writer-only section):

```pascal
unit TOML.Tests.Mapper.ClassLists;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Generics.Collections,
  TOML, TOML.Types, TOML.Mapper, TOML.Mapper.Attributes;

type
  TServer = class
  public
    Host: string;
    Port: Integer;
  end;

  TCluster = class
  public
    Name:    string;
    Servers: TObjectList<TServer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  TInlineCluster = class
  public
    Name:    string;
    [TomlInline]
    Servers: TObjectList<TServer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  TArrayHost = class
  public
    Servers: TArray<TServer>;
    destructor Destroy; override;
  end;

  [TestFixture]
  TClassListsTests = class
  public
    [Test] procedure ObjectList_EmittedAsArrayOfTables;
    [Test] procedure ObjectList_Inline_EmittedAsInlineArray;
    [Test] procedure TArrayOfClass_EmittedAsArrayOfTables;
    [Test] procedure ObjectList_RoundTrips;          // depends on Task 7
    [Test] procedure TArrayOfClass_RoundTrips;       // depends on Task 7
  end;

implementation

constructor TCluster.Create;
begin inherited; Servers := TObjectList<TServer>.Create(True); end;
destructor TCluster.Destroy;
begin Servers.Free; inherited; end;

constructor TInlineCluster.Create;
begin inherited; Servers := TObjectList<TServer>.Create(True); end;
destructor TInlineCluster.Destroy;
begin Servers.Free; inherited; end;

destructor TArrayHost.Destroy;
var S: TServer;
begin
  for S in Servers do S.Free;
  inherited;
end;

procedure TClassListsTests.ObjectList_EmittedAsArrayOfTables;
var C: TCluster; T: TTOMLTable; V: TTOMLValue; A: TTOMLArray;
begin
  C := TCluster.Create;
  try
    C.Name := 'k';
    C.Servers.Add(TServer.Create);
    C.Servers[0].Host := 'h1'; C.Servers[0].Port := 1;
    C.Servers.Add(TServer.Create);
    C.Servers[1].Host := 'h2'; C.Servers[1].Port := 2;
    T := TTomlMapper.ObjectToToml(C);
    try
      Assert.IsTrue(T.TryGetValue('servers', V));
      Assert.IsTrue(V is TTOMLArray);
      A := TTOMLArray(V);
      Assert.AreEqual<Int64>(2, A.Count);
      Assert.AreEqual(Ord(tvtTable), Ord(A.Items[0].ValueType));
      Assert.AreEqual('h1',
        TTOMLString(TTOMLTable(A.Items[0]).Items['host']).Value);
    finally T.Free; end;
  finally C.Free; end;
end;

procedure TClassListsTests.ObjectList_Inline_EmittedAsInlineArray;
var C: TInlineCluster; T: TTOMLTable; A: TTOMLArray; V: TTOMLValue;
begin
  C := TInlineCluster.Create;
  try
    C.Servers.Add(TServer.Create);
    C.Servers[0].Host := 'h'; C.Servers[0].Port := 9;
    T := TTomlMapper.ObjectToToml(C);
    try
      Assert.IsTrue(T.TryGetValue('servers', V));
      A := V as TTOMLArray;
      Assert.AreEqual(Ord(tvtInlineTable), Ord(A.Items[0].ValueType));
    finally T.Free; end;
  finally C.Free; end;
end;

procedure TClassListsTests.TArrayOfClass_EmittedAsArrayOfTables;
var H: TArrayHost; T: TTOMLTable; V: TTOMLValue;
begin
  H := TArrayHost.Create;
  try
    SetLength(H.Servers, 1);
    H.Servers[0] := TServer.Create;
    H.Servers[0].Host := 'h'; H.Servers[0].Port := 1;
    T := TTomlMapper.ObjectToToml(H);
    try
      Assert.IsTrue(T.TryGetValue('servers', V));
      Assert.IsTrue(V is TTOMLArray);
      Assert.AreEqual<Int64>(1, TTOMLArray(V).Count);
    finally T.Free; end;
  finally H.Free; end;
end;

// Round-trip tests defined here but left failing until Task 7.
procedure TClassListsTests.ObjectList_RoundTrips;
var Src, Dst: TCluster; Toml: string;
begin
  Src := TCluster.Create;
  try
    Src.Name := 'k';
    Src.Servers.Add(TServer.Create);
    Src.Servers[0].Host := 'a'; Src.Servers[0].Port := 1;
    Src.Servers.Add(TServer.Create);
    Src.Servers[1].Host := 'b'; Src.Servers[1].Port := 2;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TCluster>(Toml);
    try
      Assert.AreEqual<Int64>(2, Dst.Servers.Count);
      Assert.AreEqual('a', Dst.Servers[0].Host);
      Assert.AreEqual('b', Dst.Servers[1].Host);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

procedure TClassListsTests.TArrayOfClass_RoundTrips;
var Src, Dst: TArrayHost; Toml: string;
begin
  Src := TArrayHost.Create;
  try
    SetLength(Src.Servers, 2);
    Src.Servers[0] := TServer.Create;
    Src.Servers[0].Host := 'a'; Src.Servers[0].Port := 1;
    Src.Servers[1] := TServer.Create;
    Src.Servers[1].Host := 'b'; Src.Servers[1].Port := 2;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TArrayHost>(Toml);
    try
      Assert.AreEqual<Int64>(2, Length(Dst.Servers));
      Assert.AreEqual('b', Dst.Servers[1].Host);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TClassListsTests);

end.
```

The two round-trip tests will FAIL after Task 6 (the reader path is missing) and PASS after Task 7. That is intentional — Task 7 closes them. If the subagent driver prefers per-task green tests, gate the round-trip tests with `[Ignore]` for Task 6 and unignore them in Task 7. The Ignore attribute lives in DUnitX:

```pascal
    [Test] [Ignore('Read path added in Task 7')]
    procedure ObjectList_RoundTrips;
```

- [ ] **Step 4: Register, compile, run**

Expect 292 tests (3 new test methods that pass; 2 marked Ignore).

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.ClassLists.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Write TObjectList<T> and TArray<TClass> as arrays-of-tables"
```

---

## Task 7: Reader — TObjectList<T> and TArray<TClass>

Goal: parse `[[items]]` (and inline-array equivalents) back into a `TObjectList<T>` (cleared and refilled) or a `TArray<T>` (replaced wholesale). Auto-create item instances; track them for rollback.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Modify: `tests/delphi/TOML.Tests.Mapper.ClassLists.pas` (un-ignore round-trip tests)

- [ ] **Step 1: Add `ReadObjectListValue` and `ReadClassArrayValue`**

```pascal
function TTomlReader.ReadClassArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  Src:       TTOMLArray;
  ElemRT:    TRttiType;
  ElemClass: TClass;
  Elems:     array of TValue;
  I:         Integer;
  Obj:       TObject;
  ItemTab:   TTOMLValue;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create('Expected array at ' + APath, APath);
  Src    := TTOMLArray(AToml);
  ElemRT := TRttiDynamicArrayType(ATarget).ElementType;
  ElemClass := TRttiInstanceType(ElemRT).MetaclassType;
  SetLength(Elems, Src.Count);
  for I := 0 to Src.Count - 1 do
  begin
    ItemTab := Src.Items[I];
    if not (ItemTab is TTOMLTable) then
      raise ETomlMapperException.Create(
        'Expected table in class array at ' +
        APath + '[' + IntToStr(I) + ']',
        APath + '[' + IntToStr(I) + ']');
    Obj := CreateAutoInstance(ElemClass);
    PopulateObject(Obj, TTOMLTable(ItemTab), AConfig, FCache);
    Elems[I] := TValue.From<TObject>(Obj);
  end;
  Result := TValue.FromArray(ATarget.Handle, Elems);
  if AMember.RawName = '' then ;
end;

function TTomlReader.ReadObjectListValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  AInstance: TObject; const APath: string): TValue;
var
  Src:        TTOMLArray;
  Ctx:        TRttiContext;
  RType:      TRttiType;
  ListObj:    TObject;
  ItemKind:   TClass;
  ClearM:     TRttiMethod;
  AddM:       TRttiMethod;
  ItemRT:     TRttiType;
  I:          Integer;
  Obj:        TObject;
  ItemTab:    TTOMLValue;
  ExistingV:  TValue;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create('Expected array at ' + APath, APath);
  Src := TTOMLArray(AToml);

  // Get or auto-create the list instance.
  if AMember.RttiField <> nil then
    ExistingV := AMember.RttiField.GetValue(AInstance)
  else
    ExistingV := AMember.RttiProp.GetValue(AInstance);
  ListObj := ExistingV.AsObject;
  if ListObj = nil then
  begin
    if not AConfig.GetAutoCreate then
      raise ETomlMapperException.Create(
        'List "' + AMember.RawName + '" is nil and AutoCreate is False', APath);
    // Reflect-construct TObjectList<T> with OwnsObjects=True via a
    // parameterless constructor proxy. Easier: require the user to
    // pre-construct the list. We document that here and raise.
    raise ETomlMapperException.Create(
      'Auto-creating TObjectList<T> is unsupported; ' +
      'pre-construct the list before populating', APath);
  end;

  Ctx := TRttiContext.Create;
  try
    RType  := Ctx.GetType(ListObj.ClassInfo);
    ClearM := RType.GetMethod('Clear');
    AddM   := RType.GetMethod('Add');
    if (ClearM = nil) or (AddM = nil) then
      raise ETomlMapperException.Create(
        'List type ' + RType.Name + ' lacks Clear/Add', APath);
    ClearM.Invoke(ListObj, []);

    // Element class is the parameter type of Add: AddM.GetParameters[0].ParamType
    ItemRT   := AddM.GetParameters[0].ParamType;
    ItemKind := TRttiInstanceType(ItemRT).MetaclassType;

    for I := 0 to Src.Count - 1 do
    begin
      ItemTab := Src.Items[I];
      if not (ItemTab is TTOMLTable) then
        raise ETomlMapperException.Create(
          'Expected table at ' + APath + '[' + IntToStr(I) + ']',
          APath + '[' + IntToStr(I) + ']');
      Obj := CreateAutoInstance(ItemKind);
      PopulateObject(Obj, TTOMLTable(ItemTab), AConfig, FCache);
      AddM.Invoke(ListObj, [Obj]);
    end;
  finally
    Ctx.Free;
  end;
  Result := TValue.From<TObject>(ListObj);
end;
```

- [ ] **Step 2: Dispatch container kinds in `PopulateObject`'s member loop**

Extend the existing per-member branch:

```pascal
    if Target.TypeKind = tkClass then
    begin
      case ClassContainerKind(Target) of
        tckPlainClass:
          Value := ReadClassValue(Toml, Target, Member, AConfig,
                                  AObject, Member.Key);
        tckObjectList, tckList:
          Value := ReadObjectListValue(Toml, Target, Member, AConfig,
                                       AObject, Member.Key);
      else
        raise ETomlMapperException.Create(
          'Container kind not yet supported (Task 7): ' + Member.RawName,
          Member.Key);
      end;
    end
    else if (Target.TypeKind = tkDynArray) and
            (TRttiDynamicArrayType(Target).ElementType.TypeKind = tkClass) then
      Value := ReadClassArrayValue(Toml, Target, Member, AConfig, Member.Key)
    else
      Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
```

- [ ] **Step 3: Un-ignore the round-trip tests in `TOML.Tests.Mapper.ClassLists.pas`**

Remove the `[Ignore('Read path added in Task 7')]` decorators on `ObjectList_RoundTrips` and `TArrayOfClass_RoundTrips`.

- [ ] **Step 4: Compile, run**

Expect 294 tests passing (the 2 Ignored from Task 6 now run, both green).

- [ ] **Step 5: Commit**

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas tests/delphi/TOML.Tests.Mapper.ClassLists.pas
git commit -m "Read TObjectList<T> and TArray<TClass> from arrays-of-tables"
```

---

## Task 8: Writer + reader — TArray<record>

Goal: a member of type `TArray<TPoint>` (where `TPoint` is a `record`) round-trips as an inline-table array: `points = [{x=1,y=2},{x=3,y=4}]`. Spec §6.1 mandates inline form; standard `[[points]]` is NOT supported for record arrays in v1.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`, `src/TOML.Mapper.Reader.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.RecordArrays.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Writer — recurse for record-element arrays**

Extend `MakeScalarValue`'s `tkDynArray` branch:

```pascal
    tkDynArray:
      begin
        if AMember.RttiField <> nil then
          MemberType := AMember.RttiField.FieldType
        else
          MemberType := AMember.RttiProp.PropertyType;
        case TRttiDynamicArrayType(MemberType).ElementType.TypeKind of
          tkClass:
            Result := MakeClassArrayValue(AValue, AMember, AConfig, APath);
          tkRecord:
            Result := MakeRecordArrayValue(AValue, AMember, AConfig, APath);
        else
          Result := MakeArrayValue(AValue, AMember, AConfig, APath);
        end;
      end;
```

Implementation:

```pascal
function TTomlWriter.MakeRecordArrayValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Arr: TTOMLArray;
  I:   Integer;
begin
  Arr := TTOMLArray.Create;
  try
    for I := 0 to AValue.GetArrayLength - 1 do
      Arr.Add(MakeRecordValue(AValue.GetArrayElement(I), AConfig,
                              APath + '[' + IntToStr(I) + ']'));
  except
    Arr.Free; raise;
  end;
  Result := Arr;
  if AMember.RawName = '' then ;
end;
```

- [ ] **Step 2: Reader — symmetric**

```pascal
function TTomlReader.ReadRecordArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
  AConfig: ITomlMapperConfig; const APath: string): TValue;
var
  Src:    TTOMLArray;
  ElemRT: TRttiType;
  Elems:  array of TValue;
  I:      Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create('Expected array at ' + APath, APath);
  Src    := TTOMLArray(AToml);
  ElemRT := TRttiDynamicArrayType(ATarget).ElementType;
  SetLength(Elems, Src.Count);
  for I := 0 to Src.Count - 1 do
    Elems[I] := ReadRecordValue(Src.Items[I], ElemRT, AConfig,
                                APath + '[' + IntToStr(I) + ']');
  Result := TValue.FromArray(ATarget.Handle, Elems);
end;
```

Extend `PopulateObject`'s `tkDynArray` branch (the one introduced in Task 7):

```pascal
    else if Target.TypeKind = tkDynArray then
    begin
      case TRttiDynamicArrayType(Target).ElementType.TypeKind of
        tkClass:
          Value := ReadClassArrayValue(Toml, Target, Member, AConfig, Member.Key);
        tkRecord:
          Value := ReadRecordArrayValue(Toml, Target, AConfig, Member.Key);
      else
        Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
      end;
    end
    else
      Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
```

- [ ] **Step 3: Tests**

`tests/delphi/TOML.Tests.Mapper.RecordArrays.pas`:

```pascal
unit TOML.Tests.Mapper.RecordArrays;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, TOML, TOML.Types, TOML.Mapper;

type
  TPt = record X, Y: Integer; end;

  TPath = class
  public
    Name:   string;
    Points: TArray<TPt>;
  end;

  [TestFixture]
  TRecordArrayTests = class
  public
    [Test] procedure WritesAsArrayOfInlineTables;
    [Test] procedure RoundTrips;
  end;

implementation

procedure TRecordArrayTests.WritesAsArrayOfInlineTables;
var
  P: TPath; T: TTOMLTable; V: TTOMLValue; A: TTOMLArray;
begin
  P := TPath.Create;
  try
    P.Name := 'p';
    SetLength(P.Points, 2);
    P.Points[0].X := 1; P.Points[0].Y := 2;
    P.Points[1].X := 3; P.Points[1].Y := 4;
    T := TTomlMapper.ObjectToToml(P);
    try
      Assert.IsTrue(T.TryGetValue('points', V));
      A := V as TTOMLArray;
      Assert.AreEqual<Int64>(2, A.Count);
      Assert.AreEqual(Ord(tvtInlineTable), Ord(A.Items[0].ValueType));
    finally T.Free; end;
  finally P.Free; end;
end;

procedure TRecordArrayTests.RoundTrips;
var Src, Dst: TPath; Toml: string;
begin
  Src := TPath.Create;
  try
    Src.Name := 'r';
    SetLength(Src.Points, 2);
    Src.Points[0].X := 1; Src.Points[0].Y := 2;
    Src.Points[1].X := 3; Src.Points[1].Y := 4;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TPath>(Toml);
    try
      Assert.AreEqual<Int64>(2, Length(Dst.Points));
      Assert.AreEqual<Int64>(3, Dst.Points[1].X);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRecordArrayTests);

end.
```

- [ ] **Step 4: Register, compile, run, commit**

Expect 296 tests passing.

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.RecordArrays.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add TArray<record> round-trip via inline-table arrays"
```

---

## Task 9: Writer — TDictionary<string,V> as sub-table

Goal: a member of type `TDictionary<string, V>` or `TObjectDictionary<string, V>` emits as a nested `[member.<key>]` group, with one sub-table per dict entry when V is a class/record, or one `key = scalar` line when V is a primitive. Non-string K raises.

**Files:**
- Modify: `src/TOML.Mapper.Writer.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.Dictionaries.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Add `MakeDictionaryValue`**

```pascal
function TTomlWriter.MakeDictionaryValue(ADict: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Ctx:       TRttiContext;
  RType:     TRttiType;
  GetEnumM:  TRttiMethod;
  Enum:      TObject;
  MoveNextM: TRttiMethod;
  CurrentP:  TRttiProperty;
  Pair:      TValue;
  PairRT:    TRttiType;
  KeyFld:    TRttiField;
  ValFld:    TRttiField;
  KeyVal:    TValue;
  ValVal:    TValue;
  Sub:       TTOMLTable;
  Inline_:   Boolean;
  KStr:      string;
  PseudoMember: TTomlMemberDescriptor;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  Sub := TTOMLTable.Create(Inline_);
  try
    Ctx := TRttiContext.Create;
    try
      RType    := Ctx.GetType(ADict.ClassInfo);
      GetEnumM := RType.GetMethod('GetEnumerator');
      if GetEnumM = nil then
        raise ETomlMapperException.Create(
          'Dictionary lacks GetEnumerator', APath);
      Enum := GetEnumM.Invoke(ADict, []).AsObject;
      try
        MoveNextM := Ctx.GetType(Enum.ClassInfo).GetMethod('MoveNext');
        CurrentP  := Ctx.GetType(Enum.ClassInfo).GetProperty('Current');
        while MoveNextM.Invoke(Enum, []).AsBoolean do
        begin
          Pair   := CurrentP.GetValue(Enum);
          PairRT := Ctx.GetType(Pair.TypeInfo);
          KeyFld := PairRT.GetField('Key');
          ValFld := PairRT.GetField('Value');
          KeyVal := KeyFld.GetValue(Pair.GetReferenceToRawData);
          ValVal := ValFld.GetValue(Pair.GetReferenceToRawData);
          if KeyVal.Kind <> tkUString then
            raise ETomlMapperException.Create(
              'Dictionary key must be string', APath);
          KStr := KeyVal.AsString;
          // Reuse the member's attributes for each value (so multiline,
          // include-mode, format flags carry through if present).
          PseudoMember := AMember;
          PseudoMember.RawName := KStr;
          PseudoMember.Key     := KStr;
          PseudoMember.RttiField := ValFld;
          PseudoMember.RttiProp  := nil;
          Sub.Add(KStr, MakeScalarValue(ValVal, PseudoMember, AConfig,
                                        APath + '.' + KStr));
        end;
      finally
        Enum.Free;
      end;
    finally
      Ctx.Free;
    end;
  except
    Sub.Free; raise;
  end;
  Result := Sub;
end;
```

- [ ] **Step 2: Wire dispatch in `MakeScalarValue`**

In the `tkClass` switch, add the dict cases:

```pascal
          tckDictionary, tckObjectDictionary:
            Result := MakeDictionaryValue(AValue.AsObject, AMember, AConfig, APath);
```

- [ ] **Step 3: Writer-only tests in `TOML.Tests.Mapper.Dictionaries.pas`**

```pascal
unit TOML.Tests.Mapper.Dictionaries;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Generics.Collections,
  TOML.Types, TOML.Mapper;

type
  TLimits = class
  public
    Maxes: TDictionary<string, Integer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TDictionaryWriterTests = class
  public
    [Test] procedure StringIntDict_EmittedAsSubTable;
    [Test] procedure NonStringKey_Raises;
    [Test] procedure StringIntDict_RoundTrips;  // Ignored until Task 10
  end;

implementation

uses TOML.Mapper.Types;

constructor TLimits.Create;
begin inherited; Maxes := TDictionary<string, Integer>.Create; end;
destructor TLimits.Destroy;
begin Maxes.Free; inherited; end;

procedure TDictionaryWriterTests.StringIntDict_EmittedAsSubTable;
var L: TLimits; T: TTOMLTable; V: TTOMLValue; Sub: TTOMLTable;
begin
  L := TLimits.Create;
  try
    L.Maxes.Add('cpu', 4);
    L.Maxes.Add('mem', 8);
    T := TTomlMapper.ObjectToToml(L);
    try
      Assert.IsTrue(T.TryGetValue('maxes', V));
      Sub := V as TTOMLTable;
      Assert.AreEqual<Int64>(4, TTOMLInteger(Sub.Items['cpu']).Value);
      Assert.AreEqual<Int64>(8, TTOMLInteger(Sub.Items['mem']).Value);
    finally T.Free; end;
  finally L.Free; end;
end;

type
  TBadKey = class
  public
    Bad: TDictionary<Integer, string>;
    constructor Create;
    destructor  Destroy; override;
  end;

constructor TBadKey.Create;
begin inherited; Bad := TDictionary<Integer, string>.Create; end;
destructor TBadKey.Destroy;
begin Bad.Free; inherited; end;

procedure TDictionaryWriterTests.NonStringKey_Raises;
var B: TBadKey;
begin
  B := TBadKey.Create;
  try
    B.Bad.Add(1, 'x');
    Assert.WillRaise(
      procedure begin
        TTomlMapper.ObjectToToml(B).Free;
      end,
      ETomlMapperException);
  finally B.Free; end;
end;

procedure TDictionaryWriterTests.StringIntDict_RoundTrips;
var Src, Dst: TLimits; Toml: string;
begin
  Src := TLimits.Create;
  try
    Src.Maxes.Add('a', 1);
    Src.Maxes.Add('b', 2);
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TLimits>(Toml);
    try
      Assert.AreEqual<Int64>(1, Dst.Maxes['a']);
      Assert.AreEqual<Int64>(2, Dst.Maxes['b']);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TDictionaryWriterTests);

end.
```

Mark `StringIntDict_RoundTrips` with `[Ignore('Read path added in Task 10')]`.

- [ ] **Step 4: Register, compile, run, commit**

Expect 298 tests passing (2 new tests passing; 1 ignored).

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Writer.pas \
        tests/delphi/TOML.Tests.Mapper.Dictionaries.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Write TDictionary<string,V> as nested sub-table"
```

---

## Task 10: Reader — TDictionary<string,V>

Goal: parse a nested table into a dict (clear and refill). Pre-construction required (same constraint as the list path).

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas`
- Modify: `tests/delphi/TOML.Tests.Mapper.Dictionaries.pas` (un-ignore round-trip)

- [ ] **Step 1: Add `ReadDictionaryValue`**

```pascal
function TTomlReader.ReadDictionaryValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  AInstance: TObject; const APath: string): TValue;
var
  Src:        TTOMLTable;
  Ctx:        TRttiContext;
  RType:      TRttiType;
  ClearM:     TRttiMethod;
  AddM:       TRttiMethod;
  ValueRT:    TRttiType;
  DictObj:    TObject;
  ExistingV:  TValue;
  KV:         TPair<string, TTOMLValue>;
  ValTValue:  TValue;
  Desc:       TTomlMemberDescriptor;
begin
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create(
      'Expected TOML table for dictionary at ' + APath, APath);
  Src := TTOMLTable(AToml);

  if AMember.RttiField <> nil then
    ExistingV := AMember.RttiField.GetValue(AInstance)
  else
    ExistingV := AMember.RttiProp.GetValue(AInstance);
  DictObj := ExistingV.AsObject;
  if DictObj = nil then
    raise ETomlMapperException.Create(
      'Dictionary "' + AMember.RawName +
      '" must be pre-constructed', APath);

  Ctx := TRttiContext.Create;
  try
    RType  := Ctx.GetType(DictObj.ClassInfo);
    ClearM := RType.GetMethod('Clear');
    AddM   := RType.GetMethod('Add');
    if (ClearM = nil) or (AddM = nil) then
      raise ETomlMapperException.Create(
        'Dictionary lacks Clear/Add', APath);
    // V is the second parameter of Add(Key, Value).
    ValueRT := AddM.GetParameters[1].ParamType;
    ClearM.Invoke(DictObj, []);

    for KV in Src.Items do
    begin
      // Build pseudo-descriptor; reuse the parent member's attributes.
      Desc := AMember;
      Desc.RawName := KV.Key;
      Desc.Key     := KV.Key;
      ValTValue := ReadMemberValue(KV.Value, ValueRT, Desc, AConfig,
                                   APath + '.' + KV.Key);
      AddM.Invoke(DictObj, [KV.Key, ValTValue]);
    end;
  finally
    Ctx.Free;
  end;
  Result := TValue.From<TObject>(DictObj);
end;
```

- [ ] **Step 2: Dispatch in `PopulateObject`**

Extend the `tkClass` switch added in Task 7:

```pascal
        tckDictionary, tckObjectDictionary:
          Value := ReadDictionaryValue(Toml, Target, Member, AConfig,
                                       AObject, Member.Key);
```

- [ ] **Step 3: Un-ignore the round-trip test**

Remove `[Ignore]` from `StringIntDict_RoundTrips`.

- [ ] **Step 4: Add a class-valued dict test**

Append to `TOML.Tests.Mapper.Dictionaries.pas`:

```pascal
type
  TUser = class
  public
    Email: string;
    Role:  string;
  end;

  TUserMap = class
  public
    Users: TObjectDictionary<string, TUser>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TDictionaryClassValueTests = class
  public
    [Test] procedure ClassValueDict_RoundTrips;
  end;

constructor TUserMap.Create;
begin inherited;
  Users := TObjectDictionary<string, TUser>.Create([doOwnsValues]);
end;
destructor TUserMap.Destroy;
begin Users.Free; inherited; end;

procedure TDictionaryClassValueTests.ClassValueDict_RoundTrips;
var Src, Dst: TUserMap; Toml: string; U: TUser;
begin
  Src := TUserMap.Create;
  try
    U := TUser.Create; U.Email := 'a@x'; U.Role := 'admin';
    Src.Users.Add('alice', U);
    U := TUser.Create; U.Email := 'b@x'; U.Role := 'user';
    Src.Users.Add('bob', U);
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TUserMap>(Toml);
    try
      Assert.AreEqual('a@x', Dst.Users['alice'].Email);
      Assert.AreEqual('user', Dst.Users['bob'].Role);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TDictionaryClassValueTests);
```

- [ ] **Step 5: Compile, run, commit**

Expect 300 tests passing.

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas tests/delphi/TOML.Tests.Mapper.Dictionaries.pas
git commit -m "Read TDictionary<string,V> from nested sub-table"
```

---

## Task 11: Rollback for nested instance population

Goal: verify the rollback list set up in Task 3 actually frees auto-created nested instances (including list items) when population fails mid-way. The behavior is wired; this task adds explicit regression tests and any plumbing fixes uncovered.

**Files:**
- Modify: `src/TOML.Mapper.Reader.pas` (only if a test surfaces a leak)
- Create: `tests/delphi/TOML.Tests.Mapper.NestedRollback.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Tests**

```pascal
unit TOML.Tests.Mapper.NestedRollback;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Generics.Collections,
  TOML, TOML.Types, TOML.Mapper, TOML.Mapper.Types;

type
  TLeaf = class
  public
    Value: Integer;
  end;

  TBranch = class
  public
    Name: string;
    Leaf: TLeaf;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TNestedRollbackTests = class
  public
    [Test] procedure FailureDuringNested_DoesNotLeakAutoCreated;
    [Test] procedure FailureInsideList_DoesNotLeakItems;
  end;

implementation

constructor TBranch.Create;
begin
  inherited;
  Leaf := nil;   // intentionally nil to trigger AutoCreate
end;

destructor TBranch.Destroy;
begin
  Leaf.Free;
  inherited;
end;

procedure TNestedRollbackTests.FailureDuringNested_DoesNotLeakAutoCreated;
const
  // 'value' is a number but the TOML provides a string -> Strict mode raises.
  SRC =
    'name = "b"' + sLineBreak +
    '[leaf]' + sLineBreak +
    'value = "nope"' + sLineBreak;
var
  Mem0, Mem1: NativeInt;
  CfgInt: ITomlMapperConfig;
begin
  CfgInt := TTomlMapperConfig.Default.SetStrictTypes(True);
  // Snapshot before
  Mem0 := AllocMemSize;
  Assert.WillRaise(
    procedure
    var Obj: TBranch;
    begin
      Obj := TTomlMapper.TomlToObject<TBranch>(SRC, CfgInt);
      Obj.Free;
    end,
    ETomlMapperException);
  // Snapshot after; deltas <= 64 bytes are RTL noise
  Mem1 := AllocMemSize;
  Assert.IsTrue(Mem1 - Mem0 < 256,
    Format('Possible leak: alloc delta %d bytes', [Mem1 - Mem0]));
end;

// AllocMemSize lives in System; on Win64 it returns the FastMM totals.
```

`AllocMemSize` returns the total bytes allocated by the memory manager. Compare snapshots before/after the failing call. Tolerance is 256 bytes to absorb noise from string interning and exception bookkeeping.

For `FailureInsideList_DoesNotLeakItems`: build a `TCluster` with `TObjectList<TServer>` (reuse types from `TOML.Tests.Mapper.ClassLists`), feed TOML where the 2nd server has a type error, assert no leak.

```pascal
procedure TNestedRollbackTests.FailureInsideList_DoesNotLeakItems;
const
  SRC =
    'name = "k"' + sLineBreak +
    '[[servers]]' + sLineBreak +
    'host = "ok"' + sLineBreak + 'port = 1' + sLineBreak +
    '[[servers]]' + sLineBreak +
    'host = "fail"' + sLineBreak + 'port = "notnum"' + sLineBreak;
var
  Mem0, Mem1: NativeInt;
  CfgInt: ITomlMapperConfig;
begin
  CfgInt := TTomlMapperConfig.Default.SetStrictTypes(True);
  Mem0 := AllocMemSize;
  Assert.WillRaise(
    procedure
    var C: TCluster;
    begin
      C := TTomlMapper.TomlToObject<TCluster>(SRC, CfgInt);
      C.Free;
    end,
    ETomlMapperException);
  Mem1 := AllocMemSize;
  Assert.IsTrue(Mem1 - Mem0 < 512,
    Format('List rollback leaked %d bytes', [Mem1 - Mem0]));
end;
```

You'll need to add `TOML.Tests.Mapper.ClassLists` to the `uses` clause to import `TCluster`/`TServer`.

- [ ] **Step 2: Run**

If a test fails because of an actual leak: revisit `DiscardAutoCreated` in `TTomlReader` — verify it frees instances pushed by `ReadObjectListValue`. If items were Added to a `TObjectList<T>` whose `OwnsObjects = True` BEFORE the failure, that list will free them on its own; but if they were Added AFTER `Clear` and then a sibling property failed, `FAutoCreated` still holds them — freeing again is a double-free. To avoid that: when `TObjectList<T>.Add` succeeds and `OwnsObjects = True`, remove the item from `FAutoCreated`. Detect `OwnsObjects` via RTTI on the list:

```pascal
function TTomlReader.ListOwnsObjects(AList: TObject): Boolean;
var Ctx: TRttiContext; P: TRttiProperty;
begin
  Ctx := TRttiContext.Create;
  try
    P := Ctx.GetType(AList.ClassInfo).GetProperty('OwnsObjects');
    Result := (P <> nil) and P.GetValue(AList).AsBoolean;
  finally Ctx.Free; end;
end;
```

In `ReadObjectListValue` immediately after `AddM.Invoke(ListObj, [Obj])`, if `ListOwnsObjects(ListObj)`, remove `Obj` from `FAutoCreated` so rollback won't double-free it.

- [ ] **Step 3: Compile, run, commit**

Expect 302 tests passing.

```bash
git rev-parse --abbrev-ref HEAD
git add src/TOML.Mapper.Reader.pas \
        tests/delphi/TOML.Tests.Mapper.NestedRollback.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add rollback regression tests for nested instances and list items"
```

---

## Task 12: End-to-end real-world configuration round-trip

Goal: one large integration test that uses every Phase-4 feature in combination: nested classes, lists of classes, dicts, records, primitives, comments. Acts as the canonical example for the docs in Phase 7.

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.RealWorldConfig.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`, `tests/delphi/TOML.Tests.dproj`

- [ ] **Step 1: Define the configuration types**

```pascal
unit TOML.Tests.Mapper.RealWorldConfig;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Generics.Collections,
  TOML.Types, TOML.Mapper, TOML.Mapper.Attributes;

type
  TLogLevel = (llDebug, llInfo, llWarn, llError);

  TPoint = record X, Y: Integer; end;

  TServerCfg = class
  public
    Host: string;
    Port: Integer;
  end;

  TDatabaseCfg = class
  public
    Driver: string;
    Dsn:    string;
    [TomlComment('Connection pool size at boot')]
    PoolSize: Integer;
  end;

  TAppConfig = class
  public
    [TomlComment('Real-world demo configuration')]
    AppName:   string;
    LogLevel:  TLogLevel;
    Database:  TDatabaseCfg;
    Servers:   TObjectList<TServerCfg>;
    Origin:    TPoint;
    Limits:    TDictionary<string, Integer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TRealWorldConfigTests = class
  public
    [Test] procedure RoundTripsAllPhase4Features;
  end;

implementation

constructor TAppConfig.Create;
begin
  inherited;
  Database := TDatabaseCfg.Create;
  Servers  := TObjectList<TServerCfg>.Create(True);
  Limits   := TDictionary<string, Integer>.Create;
end;

destructor TAppConfig.Destroy;
begin
  Database.Free;
  Servers.Free;
  Limits.Free;
  inherited;
end;

procedure TRealWorldConfigTests.RoundTripsAllPhase4Features;
var
  Src, Dst: TAppConfig;
  Toml: string;
  S: TServerCfg;
begin
  Src := TAppConfig.Create;
  try
    Src.AppName   := 'real-world';
    Src.LogLevel  := llInfo;
    Src.Database.Driver := 'pg';
    Src.Database.Dsn    := 'host=db';
    Src.Database.PoolSize := 10;
    S := TServerCfg.Create; S.Host := 'a'; S.Port := 1; Src.Servers.Add(S);
    S := TServerCfg.Create; S.Host := 'b'; S.Port := 2; Src.Servers.Add(S);
    Src.Origin.X := 100; Src.Origin.Y := 200;
    Src.Limits.Add('cpu', 4);
    Src.Limits.Add('mem', 16);

    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAppConfig>(Toml);
    try
      Assert.AreEqual('real-world',          Dst.AppName);
      Assert.AreEqual('Info',                GetEnumName(TypeInfo(TLogLevel), Ord(Dst.LogLevel)));
      Assert.AreEqual('pg',                  Dst.Database.Driver);
      Assert.AreEqual<Int64>(10,             Dst.Database.PoolSize);
      Assert.AreEqual<Int64>(2,              Dst.Servers.Count);
      Assert.AreEqual('b',                   Dst.Servers[1].Host);
      Assert.AreEqual<Int64>(100,            Dst.Origin.X);
      Assert.AreEqual<Int64>(4,              Dst.Limits['cpu']);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRealWorldConfigTests);

end.
```

`GetEnumName` requires `System.TypInfo` in the `uses`. Add it.

- [ ] **Step 2: Register, compile, run, commit**

Expect 303 tests passing.

```bash
git rev-parse --abbrev-ref HEAD
git add tests/delphi/TOML.Tests.Mapper.RealWorldConfig.pas \
        tests/delphi/TOML.Tests.dpr tests/delphi/TOML.Tests.dproj
git commit -m "Add real-world configuration round-trip integration test"
```

---

## Task 13: Close-out — file-size check, branch verify, summary commit

Goal: verify the writer/reader files haven't grown into monsters, run the full suite one last time, and produce a single close-out commit that summarizes Phase 4.

- [ ] **Step 1: File-size pulse-check**

Run:

```bash
wc -l src/TOML.Mapper.Writer.pas src/TOML.Mapper.Reader.pas
```

If either passes ~1200 lines, flag in the close-out commit message that a follow-up split is warranted (e.g. extract a `TOML.Mapper.Writer.Containers.pas`). Don't actually split now — that's a Phase 5+ refactor decision.

- [ ] **Step 2: Full test sweep**

```bash
mcp__delphi-build__compile_delphi_project   # Win64/Debug, must be 0 errors
tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue
echo "exit=$?"   # must be 0
```

Expect 303 tests, 0 failures, 0 leaks.

- [ ] **Step 3: Update README "Status" note**

In the existing `README.md`, find the "Object mapper" section if present (added in Phase 3 close-out) or the top-level status block. Update the one line that says "flat schemas supported" to "flat and nested schemas supported, with class lists, record arrays, and string-keyed dictionaries". Do NOT add a worked example here — that lives in the Phase 7 README pass.

- [ ] **Step 4: Branch verify and close-out commit**

```bash
git rev-parse --abbrev-ref HEAD   # feature/object-mapper-phase-1
git add README.md
git commit -m "Close Phase 4: nested classes, records, lists, dicts in TOML mapper"
```

If `wc -l` above flagged a large file, add a one-line `Notes:` paragraph to the commit body:

```
Notes: TOML.Mapper.Writer.pas now at NNN lines; split out container
helpers in Phase 5 if it crosses 1200.
```

---

## Self-review checklist (run after writing this plan)

1. **Spec coverage:**
   - §6.1 record (non-managed) — Task 5 ✓
   - §6.1 class — Tasks 2, 3 ✓
   - §6.1 TArray<T> of scalar — already Phase 2 ✓
   - §6.1 TArray<TClass> / TObjectList<T> — Tasks 6, 7 ✓
   - §6.1 TArray<record> — Task 8 ✓
   - §6.1 TDictionary<string,V> / TObjectDictionary<string,V> — Tasks 9, 10 ✓
   - §4.3 `[TomlInline]` — Task 4 (classes), Tasks 6/7 (lists), Task 9 (dicts) ✓
   - §5 `AutoCreate` — Task 3 ✓
   - §8.2 rollback for auto-created — Tasks 3, 7 plumbing, Task 11 verification ✓
   - §4.3 `[TomlSection]` — explicitly deferred ✓
   - §6.1 Variant / Nullable<T> / interface / pointer — explicitly deferred ✓

2. **Placeholder scan:** no TBD / TODO / "handle edge cases" verbiage; every code-touching step has actual code.

3. **Type consistency:** `MakeClassValue` / `ReadClassValue` / `MakeObjectListValue` / `ReadObjectListValue` / `MakeRecordValue` / `ReadRecordValue` / `MakeDictionaryValue` / `ReadDictionaryValue` / `MakeClassArrayValue` / `ReadClassArrayValue` / `MakeRecordArrayValue` / `ReadRecordArrayValue` — all paired, same signatures referenced in the integration step are the ones declared.

4. **Test count progression:** 270 → 276 → 278 → 282 → 285 → 289 → 292 → 294 → 296 → 298 → 300 → 302 → 303. Coherent; each task adds the claimed number of new tests.

5. **Branch verification:** every commit step starts with `git rev-parse --abbrev-ref HEAD`, mirroring Phase 2/3 hygiene. Detached-HEAD escape rule documented in the Conventions block.
