# TOML Object Mapper — Phase 1 (Foundations) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Land the foundation units of the TOML object mapper — types, exceptions, attributes, configuration, and RTTI helpers — with full unit-test coverage and no consumers yet. End-of-phase the new units compile, all foundation tests pass, and Phases 2/3 (write/read paths) can build on top with zero rework.

**Architecture:** Strict additive layer in `src/` alongside the existing DOM. Five new units. No changes to existing DOM source. Tests added as DUnitX test fixtures in `tests/delphi/`, registered in `TOML.Tests.dpr`. No FPCUnit suite for the mapper (mapper is Delphi-only per spec §2).

**Tech Stack:** Delphi 12 (Win64), `System.Rtti`, `System.Generics.Collections`, `System.SyncObjs.TLightweightMREW`, DUnitX, `delphi-build` MCP for compilation.

**Reference spec:** `docs/superpowers/specs/2026-05-13-toml-object-mapper-design.md` (commit `2be7c08`). Phase boundaries match the spec's §11.

---

## File Structure

**New files (this phase):**

| File | Responsibility |
|---|---|
| `src/TOML.Mapper.Types.pas` | Enums (`TTomlMemberCase`, `TTomlMembersSet`, `TTomlVisibility`, `TTomlIncludeMode`, `TTomlDateTimeKind`, `TTomlErrorMode`, `TTomlMultilineStyle`, `TTomlIntFormat`), `TCaseFunc` reference type, `ETomlMapperException` (with `Path` property), `ITomlMapperErrors` interface + `TTomlMapperErrors` impl, exception path-building helpers. **No dependencies on other mapper units.** |
| `src/TOML.Mapper.Attributes.pas` | Every `Toml*Attribute` class declared per spec §4. Pure declarations, no logic. Depends only on `TOML.Mapper.Types`. |
| `src/TOML.Mapper.RTTI.pas` | Case conversion functions (`PascalToSnake`, `SnakeToPascal`, `PascalToCamel`, `CamelToPascal`, `PascalToKebab`, `KebabToPascal`, `PascalToScreamingSnake`, `ApplyCase`), member enumeration (`EnumerateMembers` returning a filtered list of `TRttiMember` with computed key names), attribute lookup helpers (`FindAttribute<T>`, `FindAttributes<T>`), MRSW-protected RTTI cache (`TTomlRttiCache`) keyed by `PTypeInfo`. Depends on `TOML.Mapper.Types` and `TOML.Mapper.Attributes`. |
| `src/TOML.Mapper.Config.pas` | `ITomlMapperConfig` interface, `TTomlMapperConfig` class with all setters and the eight presets (`Default`, `Strict`, `Compact`, `Pascal`, `Snake`, `Camel`, `Kebab`, `ScreamingSnake`). Depends on `TOML.Mapper.Types`. |
| `tests/delphi/TOML.Tests.Mapper.Exceptions.pas` | Tests for `ETomlMapperException.Path` building. |
| `tests/delphi/TOML.Tests.Mapper.Errors.pas` | Tests for `TTomlMapperErrors` collector. |
| `tests/delphi/TOML.Tests.Mapper.Attributes.pas` | Tests verifying every attribute class is declared, constructible, and discoverable via RTTI on a sample decorated class. |
| `tests/delphi/TOML.Tests.Mapper.CaseConversion.pas` | Tests for every case-conversion function. |
| `tests/delphi/TOML.Tests.Mapper.MemberEnumeration.pas` | Tests for `EnumerateMembers` with various config filters. |
| `tests/delphi/TOML.Tests.Mapper.RttiCache.pas` | Tests for `TTomlRttiCache` hit/miss/invalidation. |
| `tests/delphi/TOML.Tests.Mapper.Config.pas` | Tests for every `ITomlMapperConfig` setter and every preset. |

**Modified files:**

| File | Change |
|---|---|
| `tests/delphi/TOML.Tests.dpr` | Add the new source units and test units to the `uses` clause. |

---

## Conventions used in this plan

- **Compile step**: every "compile" instruction means *use the `delphi-build` MCP server* (`mcp__delphi-build__compile_delphi_project`) on `tests/delphi/TOML.Tests.dproj`, target `Win64`, config `Debug`. Never compile manually per project policy.
- **Run step**: invoke the produced executable `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Exit code 0 = all passed.
- **Commit step**: every task ends with a commit. Author is already configured (`BastianTeufel-GTR <b.teufel@gtr.de>`); do not re-set it. Use imperative commit messages, no AI attribution.
- **TDD ordering**: tests are added in the same task as the implementation they cover; the test step always comes before the implementation step within the task.
- **DUnitX fixture skeleton**: every test unit follows the same shape as `tests/delphi/TOML.Tests.Comments.pas`. Use the GTR file-header banner, `{$IFDEF FPC}` guards are not needed (these files are Delphi-only and live only in `tests/delphi/`).

---

## Task 1: Create the empty Types unit and register it in the test runner

**Files:**
- Create: `src/TOML.Mapper.Types.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

- [ ] **Step 1: Create the empty unit**

Write `src/TOML.Mapper.Types.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper.Types
  Purpose:   Foundation types for the TOML object mapper: enums, exception
             classes, error-collector interface, and the case-converter
             function reference type. No dependencies on other mapper units.

  Copyright (c) 1984-2026 GTR mbH

  Dependencies:
    - System.SysUtils
    - System.Classes
*******************************************************************************}
unit TOML.Mapper.Types;

interface

uses
  System.SysUtils,
  System.Classes;

type
  /// <summary>Member-name casing strategies for the mapper.</summary>
  TTomlMemberCase = (
    tmcUnchanged,
    tmcPascal,
    tmcCamel,
    tmcSnake,
    tmcKebab,
    tmcScreamingSnake,
    tmcCustom);

  /// <summary>Which RTTI members the mapper considers.</summary>
  TTomlMembersSet = (
    tmsFields,
    tmsProperties,
    tmsStandardProperties);

  /// <summary>Visibility levels accepted by the mapper.</summary>
  TTomlVisibilityKind = (mvPrivate, mvProtected, mvPublic, mvPublished);
  TTomlVisibility    = set of TTomlVisibilityKind;

  /// <summary>When a member's value is written to TOML.</summary>
  TTomlIncludeMode = (timAlways, timNotDefault, timNotEmpty);

  /// <summary>TOML datetime variant emitted for a TDateTime member.</summary>
  TTomlDateTimeKind = (
    tdkLocalDateTime,
    tdkOffsetDateTime,
    tdkLocalDate,
    tdkLocalTime);

  /// <summary>Error handling policy.</summary>
  TTomlErrorMode = (temRaise, temCollect);

  /// <summary>Multiline string style override for [TomlMultiline].</summary>
  TTomlMultilineStyle = (tmsBasic, tmsLiteral);

  /// <summary>Integer literal style override for [TomlFormat].</summary>
  TTomlIntFormat = (tifDecimal, tifHex, tifOct, tifBin, tifUnderscore);

  /// <summary>Custom casing function reference.</summary>
  TCaseFunc = reference to function(const AName: string): string;

  /// <summary>
  /// Exception raised by the TOML object mapper. Carries a structured Path
  /// breadcrumb pointing at the offending member, e.g. "database.replicas[2].port".
  /// </summary>
  ETomlMapperException = class(Exception)
  private
    FPath: string;
  public
    constructor Create(const AMessage, APath: string); overload;
    constructor Create(const AMessage, APath: string;
                       AInnerException: Exception); overload;
    property Path: string read FPath;
  end;

  /// <summary>One captured non-fatal mapping error in collect-mode.</summary>
  TTomlMapperError = record
    Path: string;
    Message: string;
  end;

  /// <summary>Collector for non-fatal mapping errors when ErrorMode = temCollect.</summary>
  ITomlMapperErrors = interface
    ['{2D5D2C2D-3F0E-46D6-9E4A-2B7C1E8B5A11}']
    function GetCount: Integer;
    function GetError(AIndex: Integer): TTomlMapperError;
    function GetAll: TArray<TTomlMapperError>;
    procedure Add(const APath, AMessage: string);
    procedure Clear;
    property Count: Integer read GetCount;
    property Errors[AIndex: Integer]: TTomlMapperError read GetError; default;
  end;

  /// <summary>Default ITomlMapperErrors implementation.</summary>
  TTomlMapperErrors = class(TInterfacedObject, ITomlMapperErrors)
  private
    FErrors: TArray<TTomlMapperError>;
    function GetCount: Integer;
    function GetError(AIndex: Integer): TTomlMapperError;
    function GetAll: TArray<TTomlMapperError>;
  public
    procedure Add(const APath, AMessage: string);
    procedure Clear;
  end;

{ Path-building helpers used by Reader/Writer in later phases. Exposed here
  because the exception's structured Path lives in this unit. }

/// <summary>Concatenate a parent path with a member name. Empty parent yields the name unchanged.</summary>
function JoinPath(const AParent, AMember: string): string;

/// <summary>Append an array index to a path: "items" + 3 -> "items[3]".</summary>
function IndexPath(const AParent: string; AIndex: Integer): string;

implementation

{ ETomlMapperException }

constructor ETomlMapperException.Create(const AMessage, APath: string);
begin
  inherited Create(AMessage);
  FPath := APath;
end;

constructor ETomlMapperException.Create(const AMessage, APath: string;
                                        AInnerException: Exception);
begin
  inherited Create(AMessage);
  FPath := APath;
  if AInnerException <> nil then
    Self.Message := Self.Message + ' (inner: ' + AInnerException.ClassName +
                    ': ' + AInnerException.Message + ')';
end;

{ TTomlMapperErrors }

procedure TTomlMapperErrors.Add(const APath, AMessage: string);
var
  Err: TTomlMapperError;
begin
  Err.Path := APath;
  Err.Message := AMessage;
  FErrors := FErrors + [Err];
end;

procedure TTomlMapperErrors.Clear;
begin
  FErrors := nil;
end;

function TTomlMapperErrors.GetAll: TArray<TTomlMapperError>;
begin
  Result := Copy(FErrors);
end;

function TTomlMapperErrors.GetCount: Integer;
begin
  Result := Length(FErrors);
end;

function TTomlMapperErrors.GetError(AIndex: Integer): TTomlMapperError;
begin
  Result := FErrors[AIndex];
end;

{ Path helpers }

function JoinPath(const AParent, AMember: string): string;
begin
  if AParent = '' then
    Result := AMember
  else
    Result := AParent + '.' + AMember;
end;

function IndexPath(const AParent: string; AIndex: Integer): string;
begin
  Result := AParent + '[' + IntToStr(AIndex) + ']';
end;

end.
```

- [ ] **Step 2: Register the unit in `TOML.Tests.dpr`**

Edit `tests/delphi/TOML.Tests.dpr`. After the `TOML.Serializer in '..\..\src\TOML.Serializer.pas',` line, add:

```pascal
  TOML.Mapper.Types in '..\..\src\TOML.Mapper.Types.pas',
```

- [ ] **Step 3: Compile the test project**

Use the `delphi-build` MCP server to compile `tests/delphi/TOML.Tests.dproj` with target `Win64`, config `Debug`. Expected: no errors.

- [ ] **Step 4: Commit**

```bash
git add src/TOML.Mapper.Types.pas tests/delphi/TOML.Tests.dpr
git commit -m "Add foundation types unit for TOML mapper"
```

---

## Task 2: Test ETomlMapperException carries Path and inner-exception text

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Exceptions.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Exceptions.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Exceptions
  Purpose:   DUnitX tests for ETomlMapperException Path and inner-exception
             text propagation.

  Copyright (c) 1984-2026 GTR mbH

  Dependencies:
    - DUnitX.TestFramework
    - TOML.Mapper.Types
*******************************************************************************}
unit TOML.Tests.Mapper.Exceptions;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Mapper.Types;

type
  [TestFixture]
  TTomlMapperExceptionTests = class
  published
    [Test]
    procedure CreateWithPath_SetsPathProperty;
    [Test]
    procedure CreateWithInner_AppendsInnerClassAndMessage;
    [Test]
    procedure CreateWithNilInner_DoesNotAppend;
    [Test]
    procedure JoinPath_EmptyParent_ReturnsMember;
    [Test]
    procedure JoinPath_NonEmptyParent_JoinsWithDot;
    [Test]
    procedure IndexPath_AppendsBracketedIndex;
  end;

implementation

procedure TTomlMapperExceptionTests.CreateWithPath_SetsPathProperty;
var
  E: ETomlMapperException;
begin
  E := ETomlMapperException.Create('bad value', 'server.port');
  try
    Assert.AreEqual('bad value', E.Message);
    Assert.AreEqual('server.port', E.Path);
  finally
    E.Free;
  end;
end;

procedure TTomlMapperExceptionTests.CreateWithInner_AppendsInnerClassAndMessage;
var
  Inner: Exception;
  Outer: ETomlMapperException;
begin
  Inner := EConvertError.Create('not a number');
  try
    Outer := ETomlMapperException.Create('coerce failed', 'cfg.port', Inner);
    try
      Assert.Contains(Outer.Message, 'coerce failed');
      Assert.Contains(Outer.Message, 'EConvertError');
      Assert.Contains(Outer.Message, 'not a number');
      Assert.AreEqual('cfg.port', Outer.Path);
    finally
      Outer.Free;
    end;
  finally
    Inner.Free;
  end;
end;

procedure TTomlMapperExceptionTests.CreateWithNilInner_DoesNotAppend;
var
  E: ETomlMapperException;
begin
  E := ETomlMapperException.Create('plain', 'a.b', nil);
  try
    Assert.AreEqual('plain', E.Message);
    Assert.AreEqual('a.b', E.Path);
  finally
    E.Free;
  end;
end;

procedure TTomlMapperExceptionTests.JoinPath_EmptyParent_ReturnsMember;
begin
  Assert.AreEqual('child', JoinPath('', 'child'));
end;

procedure TTomlMapperExceptionTests.JoinPath_NonEmptyParent_JoinsWithDot;
begin
  Assert.AreEqual('a.b.c', JoinPath(JoinPath('a', 'b'), 'c'));
end;

procedure TTomlMapperExceptionTests.IndexPath_AppendsBracketedIndex;
begin
  Assert.AreEqual('items[3]', IndexPath('items', 3));
  Assert.AreEqual('a.b[0]', IndexPath('a.b', 0));
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperExceptionTests);

end.
```

- [ ] **Step 2: Register the test unit in `TOML.Tests.dpr`**

After `TOML.Tests.Locale in 'TOML.Tests.Locale.pas';` change the line to remove the semicolon and add:

```pascal
  TOML.Tests.Locale in 'TOML.Tests.Locale.pas',
  TOML.Tests.Mapper.Exceptions in 'TOML.Tests.Mapper.Exceptions.pas';
```

- [ ] **Step 3: Compile and run**

Compile via `delphi-build` MCP. Run `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Expected: all 6 new tests pass; existing tests still pass.

- [ ] **Step 4: Commit**

```bash
git add tests/delphi/TOML.Tests.Mapper.Exceptions.pas tests/delphi/TOML.Tests.dpr
git commit -m "Add tests for ETomlMapperException and path helpers"
```

---

## Task 3: Test TTomlMapperErrors collector

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Errors.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Errors.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Errors
  Purpose:   Tests for the TTomlMapperErrors collector used in temCollect mode.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Errors;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types;

type
  [TestFixture]
  TTomlMapperErrorsTests = class
  published
    [Test] procedure Empty_CountZero;
    [Test] procedure AddOne_CountOne_PreservesFields;
    [Test] procedure AddMultiple_PreservesOrder;
    [Test] procedure Clear_ResetsCount;
    [Test] procedure GetAll_ReturnsCopy_NotInternalArray;
  end;

implementation

uses
  System.SysUtils;

procedure TTomlMapperErrorsTests.Empty_CountZero;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Assert.AreEqual(0, Errors.Count);
end;

procedure TTomlMapperErrorsTests.AddOne_CountOne_PreservesFields;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('server.port', 'expected integer');
  Assert.AreEqual(1, Errors.Count);
  Assert.AreEqual('server.port', Errors[0].Path);
  Assert.AreEqual('expected integer', Errors[0].Message);
end;

procedure TTomlMapperErrorsTests.AddMultiple_PreservesOrder;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('a', 'first');
  Errors.Add('b', 'second');
  Errors.Add('c', 'third');
  Assert.AreEqual(3, Errors.Count);
  Assert.AreEqual('a', Errors[0].Path);
  Assert.AreEqual('b', Errors[1].Path);
  Assert.AreEqual('c', Errors[2].Path);
end;

procedure TTomlMapperErrorsTests.Clear_ResetsCount;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('a', 'x');
  Errors.Add('b', 'y');
  Errors.Clear;
  Assert.AreEqual(0, Errors.Count);
end;

procedure TTomlMapperErrorsTests.GetAll_ReturnsCopy_NotInternalArray;
var
  Errors: ITomlMapperErrors;
  Snapshot: TArray<TTomlMapperError>;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('a', 'x');
  Snapshot := Errors.GetAll;
  Errors.Add('b', 'y');
  Assert.AreEqual(1, Length(Snapshot),
    'Snapshot must not reflect later additions');
  Assert.AreEqual(2, Errors.Count);
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperErrorsTests);

end.
```

- [ ] **Step 2: Register in `TOML.Tests.dpr`**

Replace the line `TOML.Tests.Mapper.Exceptions in 'TOML.Tests.Mapper.Exceptions.pas';` with:

```pascal
  TOML.Tests.Mapper.Exceptions in 'TOML.Tests.Mapper.Exceptions.pas',
  TOML.Tests.Mapper.Errors in 'TOML.Tests.Mapper.Errors.pas';
```

- [ ] **Step 3: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 5 new tests pass.

- [ ] **Step 4: Commit**

```bash
git add tests/delphi/TOML.Tests.Mapper.Errors.pas tests/delphi/TOML.Tests.dpr
git commit -m "Add tests for TTomlMapperErrors collector"
```

---

## Task 4: Declare all Toml* attribute classes

**Files:**
- Create: `src/TOML.Mapper.Attributes.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

Foundation phase declares every attribute class with its public surface but no behavior. Consumers (Writer/Reader/RTTI) bind to them in later phases. We test only that they instantiate, expose their declared properties, and are discoverable via RTTI.

- [ ] **Step 1: Create the attributes unit**

Write `src/TOML.Mapper.Attributes.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper.Attributes
  Purpose:   Every attribute class used by the TOML object mapper. Pure
             declarations - no logic. See docs/superpowers/specs/
             2026-05-13-toml-object-mapper-design.md section 4 for semantics.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Attributes;

interface

uses
  System.Rtti,
  TOML.Mapper.Types;

type
  { ---- Core member targeting ---- }

  /// <summary>Rename a member in the TOML output: [TomlProperty('display-name')].</summary>
  TomlPropertyAttribute = class(TCustomAttribute)
  private
    FName: string;
  public
    constructor Create(const AName: string);
    property Name: string read FName;
  end;

  /// <summary>Skip this member entirely on read and write.</summary>
  TomlIgnoreAttribute = class(TCustomAttribute);

  /// <summary>Include policy override: [TomlInclude(timAlways)].</summary>
  TomlIncludeAttribute = class(TCustomAttribute)
  private
    FMode: TTomlIncludeMode;
  public
    constructor Create(AMode: TTomlIncludeMode);
    property Mode: TTomlIncludeMode read FMode;
  end;

  /// <summary>Per-class members-set override.</summary>
  TomlMembersSetAttribute = class(TCustomAttribute)
  private
    FValue: TTomlMembersSet;
  public
    constructor Create(AValue: TTomlMembersSet);
    property Value: TTomlMembersSet read FValue;
  end;

  /// <summary>Per-class visibility override.</summary>
  TomlVisibilityAttribute = class(TCustomAttribute)
  private
    FValue: TTomlVisibility;
  public
    constructor Create(AValue: TTomlVisibility);
    property Value: TTomlVisibility read FValue;
  end;

  { ---- Naming ---- }

  /// <summary>Per-class casing override.</summary>
  TomlNamingAttribute = class(TCustomAttribute)
  private
    FCase: TTomlMemberCase;
  public
    constructor Create(ACase: TTomlMemberCase);
    property &Case: TTomlMemberCase read FCase;
  end;

  { ---- TOML-shape control ---- }

  /// <summary>Force a sub-table or array-of-table into inline form.</summary>
  TomlInlineAttribute = class(TCustomAttribute);

  /// <summary>Force a string member to multiline-basic or literal style.</summary>
  TomlMultilineAttribute = class(TCustomAttribute)
  private
    FStyle: TTomlMultilineStyle;
  public
    constructor Create(AStyle: TTomlMultilineStyle);
    property Style: TTomlMultilineStyle read FStyle;
  end;

  /// <summary>Emit a # comment line before this member or table header.</summary>
  TomlCommentAttribute = class(TCustomAttribute)
  private
    FText: string;
  public
    constructor Create(const AText: string);
    property Text: string read FText;
  end;

  /// <summary>Place a flat property into a specific dotted-path table.</summary>
  TomlSectionAttribute = class(TCustomAttribute)
  private
    FPath: string;
  public
    constructor Create(const APath: string);
    property Path: string read FPath;
  end;

  { ---- Datetime variants ---- }

  TomlDateOnlyAttribute        = class(TCustomAttribute);
  TomlTimeOnlyAttribute        = class(TCustomAttribute);
  TomlLocalDateTimeAttribute   = class(TCustomAttribute);
  TomlOffsetDateTimeAttribute  = class(TCustomAttribute);

  { ---- Enums and numbers ---- }

  /// <summary>Override identifier names for enum members.</summary>
  TomlEnumNamesAttribute = class(TCustomAttribute)
  private
    FNames: string;
  public
    constructor Create(const ANames: string);
    property Names: string read FNames;
  end;

  /// <summary>Emit enum as integer instead of string.</summary>
  TomlEnumAsIntAttribute = class(TCustomAttribute);

  /// <summary>Integer literal style.</summary>
  TomlFormatAttribute = class(TCustomAttribute)
  private
    FFormat: TTomlIntFormat;
  public
    constructor Create(AFormat: TTomlIntFormat);
    property Format: TTomlIntFormat read FFormat;
  end;

  { ---- Construction and polymorphism ---- }

  TomlAutoCreateAttribute = class(TCustomAttribute)
  private
    FValue: Boolean;
  public
    constructor Create(AValue: Boolean);
    property Value: Boolean read FValue;
  end;

  /// <summary>Build instance via a TTomlFactory. Class declared in later phase;
  ///   stored as TClass here to avoid a forward dependency.</summary>
  TomlFactoryAttribute = class(TCustomAttribute)
  private
    FFactoryClass: TClass;
  public
    constructor Create(AFactoryClass: TClass);
    property FactoryClass: TClass read FFactoryClass;
  end;

  /// <summary>Factory for items inside a TObjectList&lt;TBase&gt;.</summary>
  TomlItemFactoryAttribute = class(TCustomAttribute)
  private
    FFactoryClass: TClass;
  public
    constructor Create(AFactoryClass: TClass);
    property FactoryClass: TClass read FFactoryClass;
  end;

  /// <summary>Mark a constructor as the deserialization entry point.</summary>
  TomlCreatorAttribute = class(TCustomAttribute);

  /// <summary>Map a constructor parameter to a TOML key.</summary>
  TomlInjectAttribute = class(TCustomAttribute)
  private
    FKey: string;
  public
    constructor Create(const AKey: string);
    property Key: string read FKey;
  end;

  TomlSetterAttribute = class(TCustomAttribute);
  TomlGetterAttribute = class(TCustomAttribute);

  { ---- Custom (de)serialization hooks ---- }

  /// <summary>Use a custom serializer when writing this member.</summary>
  TomlSerializeAttribute = class(TCustomAttribute)
  private
    FSerializerClass: TClass;
  public
    constructor Create(ASerializerClass: TClass);
    property SerializerClass: TClass read FSerializerClass;
  end;

  /// <summary>Use a custom serializer when reading this member.</summary>
  TomlDeserializeAttribute = class(TCustomAttribute)
  private
    FSerializerClass: TClass;
  public
    constructor Create(ASerializerClass: TClass);
    property SerializerClass: TClass read FSerializerClass;
  end;

implementation

constructor TomlPropertyAttribute.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

constructor TomlIncludeAttribute.Create(AMode: TTomlIncludeMode);
begin
  inherited Create;
  FMode := AMode;
end;

constructor TomlMembersSetAttribute.Create(AValue: TTomlMembersSet);
begin
  inherited Create;
  FValue := AValue;
end;

constructor TomlVisibilityAttribute.Create(AValue: TTomlVisibility);
begin
  inherited Create;
  FValue := AValue;
end;

constructor TomlNamingAttribute.Create(ACase: TTomlMemberCase);
begin
  inherited Create;
  FCase := ACase;
end;

constructor TomlMultilineAttribute.Create(AStyle: TTomlMultilineStyle);
begin
  inherited Create;
  FStyle := AStyle;
end;

constructor TomlCommentAttribute.Create(const AText: string);
begin
  inherited Create;
  FText := AText;
end;

constructor TomlSectionAttribute.Create(const APath: string);
begin
  inherited Create;
  FPath := APath;
end;

constructor TomlEnumNamesAttribute.Create(const ANames: string);
begin
  inherited Create;
  FNames := ANames;
end;

constructor TomlFormatAttribute.Create(AFormat: TTomlIntFormat);
begin
  inherited Create;
  FFormat := AFormat;
end;

constructor TomlAutoCreateAttribute.Create(AValue: Boolean);
begin
  inherited Create;
  FValue := AValue;
end;

constructor TomlFactoryAttribute.Create(AFactoryClass: TClass);
begin
  inherited Create;
  FFactoryClass := AFactoryClass;
end;

constructor TomlItemFactoryAttribute.Create(AFactoryClass: TClass);
begin
  inherited Create;
  FFactoryClass := AFactoryClass;
end;

constructor TomlInjectAttribute.Create(const AKey: string);
begin
  inherited Create;
  FKey := AKey;
end;

constructor TomlSerializeAttribute.Create(ASerializerClass: TClass);
begin
  inherited Create;
  FSerializerClass := ASerializerClass;
end;

constructor TomlDeserializeAttribute.Create(ASerializerClass: TClass);
begin
  inherited Create;
  FSerializerClass := ASerializerClass;
end;

end.
```

- [ ] **Step 2: Register the unit in `TOML.Tests.dpr`**

Insert after the `TOML.Mapper.Types` line:

```pascal
  TOML.Mapper.Attributes in '..\..\src\TOML.Mapper.Attributes.pas',
```

- [ ] **Step 3: Compile**

Use `delphi-build` MCP. Expected: no errors.

- [ ] **Step 4: Commit**

```bash
git add src/TOML.Mapper.Attributes.pas tests/delphi/TOML.Tests.dpr
git commit -m "Declare all Toml* attribute classes for the mapper"
```

---

## Task 5: Test attribute construction and RTTI discoverability

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Attributes.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Attributes.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Attributes
  Purpose:   Verify every Toml* attribute is declared, constructible with the
             expected payload, and discoverable via RTTI when applied to a
             sample class.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Attributes;

interface

uses
  DUnitX.TestFramework,
  System.Rtti,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes;

type
  /// <summary>Sample class decorated with one of every attribute for RTTI discovery tests.</summary>
  [TomlNaming(tmcSnake)]
  [TomlComment('A decorated sample')]
  [TomlVisibility([mvPublic, mvPublished])]
  [TomlMembersSet(tmsStandardProperties)]
  TDecoratedSample = class
  public
    [TomlProperty('renamed')]
    [TomlInclude(timAlways)]
    FieldA: Integer;

    [TomlIgnore]
    FieldB: string;

    [TomlInline]
    [TomlMultiline(tmsLiteral)]
    [TomlComment('big text')]
    [TomlSection('parent.child')]
    FieldC: string;

    [TomlDateOnly]    FieldD1: Integer;
    [TomlTimeOnly]    FieldD2: Integer;
    [TomlLocalDateTime]   FieldD3: Integer;
    [TomlOffsetDateTime]  FieldD4: Integer;

    [TomlEnumNames('a,b,c')]
    [TomlEnumAsInt]
    [TomlFormat(tifHex)]
    FieldE: Integer;

    [TomlAutoCreate(False)]
    [TomlFactory(TObject)]
    [TomlItemFactory(TObject)]
    FieldF: TObject;

    [TomlSerialize(TObject)]
    [TomlDeserialize(TObject)]
    FieldG: Integer;

    [TomlInject('init')]
    FieldH: Integer;

    [TomlSetter] procedure DoSet;
    [TomlGetter] function DoGet: Integer;
    [TomlCreator] constructor Create;
  end;

  [TestFixture]
  TTomlMapperAttributeTests = class
  published
    [Test] procedure Property_StoresName;
    [Test] procedure Include_StoresMode;
    [Test] procedure MembersSet_StoresValue;
    [Test] procedure Visibility_StoresSet;
    [Test] procedure Naming_StoresCase;
    [Test] procedure Multiline_StoresStyle;
    [Test] procedure Comment_StoresText;
    [Test] procedure Section_StoresPath;
    [Test] procedure EnumNames_StoresCsv;
    [Test] procedure Format_StoresKind;
    [Test] procedure AutoCreate_StoresFlag;
    [Test] procedure Factory_StoresClass;
    [Test] procedure ItemFactory_StoresClass;
    [Test] procedure Inject_StoresKey;
    [Test] procedure Serialize_StoresClass;
    [Test] procedure Deserialize_StoresClass;

    [Test] procedure Class_Attributes_DiscoverableViaRtti;
    [Test] procedure Field_Attributes_DiscoverableViaRtti;
    [Test] procedure Method_Attributes_DiscoverableViaRtti;
  end;

implementation

uses
  System.SysUtils;

{ TDecoratedSample }

constructor TDecoratedSample.Create;
begin
  inherited Create;
end;

procedure TDecoratedSample.DoSet;
begin
end;

function TDecoratedSample.DoGet: Integer;
begin
  Result := 0;
end;

{ Helpers }

function FindAttr<T: TCustomAttribute>(AAttrs: TArray<TCustomAttribute>): T;
var
  A: TCustomAttribute;
begin
  for A in AAttrs do
    if A is T then
      Exit(T(A));
  Result := nil;
end;

{ Construction tests }

procedure TTomlMapperAttributeTests.Property_StoresName;
var A: TomlPropertyAttribute;
begin
  A := TomlPropertyAttribute.Create('renamed');
  try Assert.AreEqual('renamed', A.Name); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Include_StoresMode;
var A: TomlIncludeAttribute;
begin
  A := TomlIncludeAttribute.Create(timAlways);
  try Assert.AreEqual(Ord(timAlways), Ord(A.Mode)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.MembersSet_StoresValue;
var A: TomlMembersSetAttribute;
begin
  A := TomlMembersSetAttribute.Create(tmsFields);
  try Assert.AreEqual(Ord(tmsFields), Ord(A.Value)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Visibility_StoresSet;
var A: TomlVisibilityAttribute;
begin
  A := TomlVisibilityAttribute.Create([mvPublic, mvPublished]);
  try
    Assert.IsTrue(mvPublic in A.Value);
    Assert.IsTrue(mvPublished in A.Value);
    Assert.IsFalse(mvPrivate in A.Value);
  finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Naming_StoresCase;
var A: TomlNamingAttribute;
begin
  A := TomlNamingAttribute.Create(tmcKebab);
  try Assert.AreEqual(Ord(tmcKebab), Ord(A.&Case)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Multiline_StoresStyle;
var A: TomlMultilineAttribute;
begin
  A := TomlMultilineAttribute.Create(tmsLiteral);
  try Assert.AreEqual(Ord(tmsLiteral), Ord(A.Style)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Comment_StoresText;
var A: TomlCommentAttribute;
begin
  A := TomlCommentAttribute.Create('hello');
  try Assert.AreEqual('hello', A.Text); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Section_StoresPath;
var A: TomlSectionAttribute;
begin
  A := TomlSectionAttribute.Create('a.b.c');
  try Assert.AreEqual('a.b.c', A.Path); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.EnumNames_StoresCsv;
var A: TomlEnumNamesAttribute;
begin
  A := TomlEnumNamesAttribute.Create('x,y,z');
  try Assert.AreEqual('x,y,z', A.Names); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Format_StoresKind;
var A: TomlFormatAttribute;
begin
  A := TomlFormatAttribute.Create(tifHex);
  try Assert.AreEqual(Ord(tifHex), Ord(A.Format)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.AutoCreate_StoresFlag;
var A: TomlAutoCreateAttribute;
begin
  A := TomlAutoCreateAttribute.Create(False);
  try Assert.IsFalse(A.Value); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Factory_StoresClass;
var A: TomlFactoryAttribute;
begin
  A := TomlFactoryAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.FactoryClass); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.ItemFactory_StoresClass;
var A: TomlItemFactoryAttribute;
begin
  A := TomlItemFactoryAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.FactoryClass); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Inject_StoresKey;
var A: TomlInjectAttribute;
begin
  A := TomlInjectAttribute.Create('init');
  try Assert.AreEqual('init', A.Key); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Serialize_StoresClass;
var A: TomlSerializeAttribute;
begin
  A := TomlSerializeAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.SerializerClass); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Deserialize_StoresClass;
var A: TomlDeserializeAttribute;
begin
  A := TomlDeserializeAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.SerializerClass); finally A.Free; end;
end;

{ RTTI discoverability }

procedure TTomlMapperAttributeTests.Class_Attributes_DiscoverableViaRtti;
var
  Ctx: TRttiContext;
  T: TRttiType;
  Naming: TomlNamingAttribute;
  Comment: TomlCommentAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    Naming  := FindAttr<TomlNamingAttribute>(T.GetAttributes);
    Comment := FindAttr<TomlCommentAttribute>(T.GetAttributes);
    Assert.IsNotNull(Naming,  'TomlNaming missing on class');
    Assert.IsNotNull(Comment, 'TomlComment missing on class');
    Assert.AreEqual(Ord(tmcSnake), Ord(Naming.&Case));
    Assert.AreEqual('A decorated sample', Comment.Text);
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.Field_Attributes_DiscoverableViaRtti;
var
  Ctx: TRttiContext;
  T: TRttiType;
  F: TRttiField;
  Prop: TomlPropertyAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    F := T.GetField('FieldA');
    Assert.IsNotNull(F, 'FieldA not found');
    Prop := FindAttr<TomlPropertyAttribute>(F.GetAttributes);
    Assert.IsNotNull(Prop, 'TomlProperty missing on FieldA');
    Assert.AreEqual('renamed', Prop.Name);

    F := T.GetField('FieldB');
    Assert.IsNotNull(FindAttr<TomlIgnoreAttribute>(F.GetAttributes),
      'TomlIgnore missing on FieldB');
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.Method_Attributes_DiscoverableViaRtti;
var
  Ctx: TRttiContext;
  T: TRttiType;
  M: TRttiMethod;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    M := T.GetMethod('DoSet');
    Assert.IsNotNull(FindAttr<TomlSetterAttribute>(M.GetAttributes));
    M := T.GetMethod('DoGet');
    Assert.IsNotNull(FindAttr<TomlGetterAttribute>(M.GetAttributes));
  finally
    Ctx.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperAttributeTests);

end.
```

- [ ] **Step 2: Register the test in `TOML.Tests.dpr`**

Replace the trailing `TOML.Tests.Mapper.Errors in 'TOML.Tests.Mapper.Errors.pas';` with:

```pascal
  TOML.Tests.Mapper.Errors in 'TOML.Tests.Mapper.Errors.pas',
  TOML.Tests.Mapper.Attributes in 'TOML.Tests.Mapper.Attributes.pas';
```

- [ ] **Step 3: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 19 new tests pass.

- [ ] **Step 4: Commit**

```bash
git add tests/delphi/TOML.Tests.Mapper.Attributes.pas tests/delphi/TOML.Tests.dpr
git commit -m "Add tests for Toml* attribute construction and RTTI discovery"
```

---

## Task 6: Implement case-conversion functions in TOML.Mapper.RTTI

**Files:**
- Create: `src/TOML.Mapper.RTTI.pas` (case-conversion portion only — member walking and cache come in Tasks 8 and 10)
- Create: `tests/delphi/TOML.Tests.Mapper.CaseConversion.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

Rules (Pascal as the canonical "source" form, member identifiers like `MaxConnections`, `HTTPPort`, `_FooBar`, `F` prefix already stripped by caller before this function — these functions only see the raw identifier post-prefix-strip):

- **PascalToSnake**: insert `_` before each upper-case letter that follows a lower-case letter, and before each upper-case letter that precedes a lower-case letter (so `HTTPPort` → `http_port`, `MaxConnections` → `max_connections`); lowercase the whole result.
- **SnakeToPascal**: split on `_`, upper-case each segment's first letter, lower-case the rest, concatenate.
- **PascalToCamel**: same as Pascal but with first letter lower-cased; preserve the acronym rule (`HTTPPort` → `httpPort`).
- **CamelToPascal**: upper-case the first letter.
- **PascalToKebab**: `PascalToSnake` then replace `_` with `-`.
- **KebabToPascal**: replace `-` with `_` then `SnakeToPascal`.
- **PascalToScreamingSnake**: `PascalToSnake` then uppercase the result.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.CaseConversion.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.CaseConversion
  Purpose:   Verify every case-conversion function in TOML.Mapper.RTTI.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.CaseConversion;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types,
  TOML.Mapper.RTTI;

type
  [TestFixture]
  TCaseConversionTests = class
  published
    [Test] procedure PascalToSnake_Simple;
    [Test] procedure PascalToSnake_Acronym;
    [Test] procedure PascalToSnake_SingleWord;
    [Test] procedure PascalToSnake_AlreadyLower;
    [Test] procedure SnakeToPascal_Basic;
    [Test] procedure SnakeToPascal_SingleSegment;
    [Test] procedure PascalToCamel_Simple;
    [Test] procedure PascalToCamel_Acronym;
    [Test] procedure CamelToPascal_Basic;
    [Test] procedure PascalToKebab_Simple;
    [Test] procedure KebabToPascal_Basic;
    [Test] procedure PascalToScreamingSnake_Simple;
    [Test] procedure ApplyCase_AllStrategies;
    [Test] procedure ApplyCase_CustomFuncInvoked;
  end;

implementation

procedure TCaseConversionTests.PascalToSnake_Simple;
begin
  Assert.AreEqual('max_connections', PascalToSnake('MaxConnections'));
  Assert.AreEqual('user_name',       PascalToSnake('UserName'));
end;

procedure TCaseConversionTests.PascalToSnake_Acronym;
begin
  Assert.AreEqual('http_port',  PascalToSnake('HTTPPort'));
  Assert.AreEqual('xml_parser', PascalToSnake('XMLParser'));
end;

procedure TCaseConversionTests.PascalToSnake_SingleWord;
begin
  Assert.AreEqual('port', PascalToSnake('Port'));
end;

procedure TCaseConversionTests.PascalToSnake_AlreadyLower;
begin
  Assert.AreEqual('port', PascalToSnake('port'));
end;

procedure TCaseConversionTests.SnakeToPascal_Basic;
begin
  Assert.AreEqual('MaxConnections', SnakeToPascal('max_connections'));
  Assert.AreEqual('Port',           SnakeToPascal('port'));
end;

procedure TCaseConversionTests.SnakeToPascal_SingleSegment;
begin
  Assert.AreEqual('Port', SnakeToPascal('port'));
end;

procedure TCaseConversionTests.PascalToCamel_Simple;
begin
  Assert.AreEqual('maxConnections', PascalToCamel('MaxConnections'));
end;

procedure TCaseConversionTests.PascalToCamel_Acronym;
begin
  Assert.AreEqual('httpPort', PascalToCamel('HTTPPort'));
end;

procedure TCaseConversionTests.CamelToPascal_Basic;
begin
  Assert.AreEqual('MaxConnections', CamelToPascal('maxConnections'));
end;

procedure TCaseConversionTests.PascalToKebab_Simple;
begin
  Assert.AreEqual('max-connections', PascalToKebab('MaxConnections'));
  Assert.AreEqual('http-port',       PascalToKebab('HTTPPort'));
end;

procedure TCaseConversionTests.KebabToPascal_Basic;
begin
  Assert.AreEqual('MaxConnections', KebabToPascal('max-connections'));
end;

procedure TCaseConversionTests.PascalToScreamingSnake_Simple;
begin
  Assert.AreEqual('MAX_CONNECTIONS', PascalToScreamingSnake('MaxConnections'));
end;

procedure TCaseConversionTests.ApplyCase_AllStrategies;
begin
  Assert.AreEqual('MaxConnections',  ApplyCase('MaxConnections', tmcUnchanged, nil));
  Assert.AreEqual('MaxConnections',  ApplyCase('MaxConnections', tmcPascal, nil));
  Assert.AreEqual('maxConnections',  ApplyCase('MaxConnections', tmcCamel, nil));
  Assert.AreEqual('max_connections', ApplyCase('MaxConnections', tmcSnake, nil));
  Assert.AreEqual('max-connections', ApplyCase('MaxConnections', tmcKebab, nil));
  Assert.AreEqual('MAX_CONNECTIONS', ApplyCase('MaxConnections', tmcScreamingSnake, nil));
end;

procedure TCaseConversionTests.ApplyCase_CustomFuncInvoked;
var
  Fn: TCaseFunc;
begin
  Fn := function(const AName: string): string
        begin
          Result := '*' + AName + '*';
        end;
  Assert.AreEqual('*foo*', ApplyCase('foo', tmcCustom, Fn));
end;

initialization
  TDUnitX.RegisterTestFixture(TCaseConversionTests);

end.
```

- [ ] **Step 2: Create the RTTI unit with case-conversion only**

Write `src/TOML.Mapper.RTTI.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper.RTTI
  Purpose:   RTTI helpers for the TOML object mapper: case conversion,
             member enumeration, attribute lookup, and the per-PTypeInfo
             RTTI cache.

             This file grows incrementally across Phase 1 tasks: case
             conversion (Task 6), attribute helpers (Task 7 inline),
             member enumeration (Task 8), RTTI cache (Task 10).

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.RTTI;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Character,
  TOML.Mapper.Types;

{ ---- Case conversion ---- }

/// <summary>"MaxConnections" -> "max_connections"; "HTTPPort" -> "http_port".</summary>
function PascalToSnake(const AName: string): string;

/// <summary>"max_connections" -> "MaxConnections".</summary>
function SnakeToPascal(const AName: string): string;

/// <summary>"MaxConnections" -> "maxConnections"; "HTTPPort" -> "httpPort".</summary>
function PascalToCamel(const AName: string): string;

/// <summary>"maxConnections" -> "MaxConnections".</summary>
function CamelToPascal(const AName: string): string;

/// <summary>"MaxConnections" -> "max-connections".</summary>
function PascalToKebab(const AName: string): string;

/// <summary>"max-connections" -> "MaxConnections".</summary>
function KebabToPascal(const AName: string): string;

/// <summary>"MaxConnections" -> "MAX_CONNECTIONS".</summary>
function PascalToScreamingSnake(const AName: string): string;

/// <summary>Apply a casing strategy. When ACase = tmcCustom, ACustom must be assigned.</summary>
function ApplyCase(const AName: string; ACase: TTomlMemberCase;
                   const ACustom: TCaseFunc): string;

implementation

function PascalToSnake(const AName: string): string;
var
  I: Integer;
  C, Prev, Next: Char;
  Sb: TStringBuilder;
begin
  if AName = '' then Exit('');
  Sb := TStringBuilder.Create(Length(AName) * 2);
  try
    for I := 1 to Length(AName) do
    begin
      C := AName[I];
      if C.IsUpper then
      begin
        if I > 1 then
        begin
          Prev := AName[I - 1];
          if Prev.IsLower then
            Sb.Append('_')
          else if (I < Length(AName)) then
          begin
            Next := AName[I + 1];
            if Next.IsLower then
              Sb.Append('_');
          end;
        end;
        Sb.Append(C.ToLower);
      end
      else
        Sb.Append(C);
    end;
    Result := Sb.ToString;
  finally
    Sb.Free;
  end;
end;

function SnakeToPascal(const AName: string): string;
var
  Parts: TArray<string>;
  P: string;
  Sb: TStringBuilder;
begin
  if AName = '' then Exit('');
  Parts := AName.Split(['_']);
  Sb := TStringBuilder.Create(Length(AName));
  try
    for P in Parts do
      if P <> '' then
      begin
        Sb.Append(Char(P[1]).ToUpper);
        if Length(P) > 1 then
          Sb.Append(Copy(P, 2, Length(P) - 1).ToLower);
      end;
    Result := Sb.ToString;
  finally
    Sb.Free;
  end;
end;

function PascalToCamel(const AName: string): string;
begin
  Result := PascalToSnake(AName); { lowercase + underscores }
  Result := SnakeToPascal(Result);
  if Result <> '' then
    Result[1] := Char(Result[1]).ToLower;
end;

function CamelToPascal(const AName: string): string;
begin
  Result := AName;
  if Result <> '' then
    Result[1] := Char(Result[1]).ToUpper;
end;

function PascalToKebab(const AName: string): string;
begin
  Result := PascalToSnake(AName).Replace('_', '-');
end;

function KebabToPascal(const AName: string): string;
begin
  Result := SnakeToPascal(AName.Replace('-', '_'));
end;

function PascalToScreamingSnake(const AName: string): string;
begin
  Result := PascalToSnake(AName).ToUpper;
end;

function ApplyCase(const AName: string; ACase: TTomlMemberCase;
                   const ACustom: TCaseFunc): string;
begin
  case ACase of
    tmcUnchanged:       Result := AName;
    tmcPascal:          Result := CamelToPascal(AName);
    tmcCamel:           Result := PascalToCamel(AName);
    tmcSnake:           Result := PascalToSnake(AName);
    tmcKebab:           Result := PascalToKebab(AName);
    tmcScreamingSnake:  Result := PascalToScreamingSnake(AName);
    tmcCustom:
      begin
        if not Assigned(ACustom) then
          raise ETomlMapperException.Create(
            'tmcCustom requires a custom case function', '');
        Result := ACustom(AName);
      end;
  else
    Result := AName;
  end;
end;

end.
```

- [ ] **Step 3: Register both units in `TOML.Tests.dpr`**

After the `TOML.Mapper.Attributes` source line add:

```pascal
  TOML.Mapper.RTTI in '..\..\src\TOML.Mapper.RTTI.pas',
```

After `TOML.Tests.Mapper.Attributes in 'TOML.Tests.Mapper.Attributes.pas',` change the terminator:

```pascal
  TOML.Tests.Mapper.Attributes in 'TOML.Tests.Mapper.Attributes.pas',
  TOML.Tests.Mapper.CaseConversion in 'TOML.Tests.Mapper.CaseConversion.pas';
```

- [ ] **Step 4: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 14 new tests pass.

- [ ] **Step 5: Commit**

```bash
git add src/TOML.Mapper.RTTI.pas \
        tests/delphi/TOML.Tests.Mapper.CaseConversion.pas \
        tests/delphi/TOML.Tests.dpr
git commit -m "Add case-conversion helpers to TOML.Mapper.RTTI"
```

---

## Task 7: Add attribute-lookup helpers to TOML.Mapper.RTTI

**Files:**
- Modify: `src/TOML.Mapper.RTTI.pas`
- Create: tests inlined into the existing `TOML.Tests.Mapper.Attributes.pas` fixture (the decorated sample class is already there).

Generic helpers: `FindAttribute<T>(AAttrs)`, `FindAttribute<T>(AMember: TRttiObject)`, `FindAttributes<T>(AAttrs)`. Returns `nil` if not found.

- [ ] **Step 1: Write the failing tests**

Append the following tests to `tests/delphi/TOML.Tests.Mapper.Attributes.pas`. Add them to the `published` section of `TTomlMapperAttributeTests`:

```pascal
    [Test] procedure FindAttribute_OnArray_ReturnsTypedInstance;
    [Test] procedure FindAttribute_OnArray_Missing_ReturnsNil;
    [Test] procedure FindAttribute_OnRttiObject_Class_Returns;
    [Test] procedure FindAttribute_OnRttiObject_Field_Returns;
    [Test] procedure FindAttributes_ReturnsAllMatching;
```

Add the matching implementations at the bottom of the implementation section, **before** the `initialization`:

```pascal
procedure TTomlMapperAttributeTests.FindAttribute_OnArray_ReturnsTypedInstance;
var
  Attrs: TArray<TCustomAttribute>;
  A1: TomlPropertyAttribute;
  Found: TomlPropertyAttribute;
begin
  A1 := TomlPropertyAttribute.Create('x');
  try
    Attrs := [A1];
    Found := TOML.Mapper.RTTI.FindAttribute<TomlPropertyAttribute>(Attrs);
    Assert.AreSame(A1, Found);
  finally
    A1.Free;
  end;
end;

procedure TTomlMapperAttributeTests.FindAttribute_OnArray_Missing_ReturnsNil;
var
  Attrs: TArray<TCustomAttribute>;
begin
  Attrs := [];
  Assert.IsNull(TOML.Mapper.RTTI.FindAttribute<TomlPropertyAttribute>(Attrs));
end;

procedure TTomlMapperAttributeTests.FindAttribute_OnRttiObject_Class_Returns;
var
  Ctx: TRttiContext;
  T: TRttiType;
  Naming: TomlNamingAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    Naming := TOML.Mapper.RTTI.FindAttribute<TomlNamingAttribute>(T);
    Assert.IsNotNull(Naming);
    Assert.AreEqual(Ord(tmcSnake), Ord(Naming.&Case));
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.FindAttribute_OnRttiObject_Field_Returns;
var
  Ctx: TRttiContext;
  T: TRttiType;
  F: TRttiField;
  Prop: TomlPropertyAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    F := T.GetField('FieldA');
    Prop := TOML.Mapper.RTTI.FindAttribute<TomlPropertyAttribute>(F);
    Assert.IsNotNull(Prop);
    Assert.AreEqual('renamed', Prop.Name);
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.FindAttributes_ReturnsAllMatching;
var
  Ctx: TRttiContext;
  T: TRttiType;
  F: TRttiField;
  All: TArray<TomlCommentAttribute>;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    F := T.GetField('FieldC');
    All := TOML.Mapper.RTTI.FindAttributes<TomlCommentAttribute>(F);
    Assert.AreEqual(1, Length(All));
    Assert.AreEqual('big text', All[0].Text);
  finally
    Ctx.Free;
  end;
end;
```

Also add `System.Rtti` and `TOML.Mapper.RTTI` to the `uses` clause of `TOML.Tests.Mapper.Attributes.pas` (`TOML.Mapper.RTTI` is the new one; `System.Rtti` is already there).

- [ ] **Step 2: Add the helpers to `TOML.Mapper.RTTI.pas`**

In the interface section, **after** the case-conversion declarations and **before** the `implementation` keyword, add:

```pascal
{ ---- Attribute lookup ---- }

uses
  System.Rtti;

/// <summary>Find first attribute of type T in an array of attributes, or nil.</summary>
function FindAttribute<T: TCustomAttribute>(const AAttrs: TArray<TCustomAttribute>): T; overload;

/// <summary>Find first attribute of type T on a TRttiObject, or nil.</summary>
function FindAttribute<T: TCustomAttribute>(AObject: TRttiObject): T; overload;

/// <summary>Return all attributes of type T on a TRttiObject.</summary>
function FindAttributes<T: TCustomAttribute>(AObject: TRttiObject): TArray<T>;
```

Wait — Pascal doesn't allow a second `uses` clause inside the interface. Instead, edit the existing `uses` at the top of `TOML.Mapper.RTTI.pas` to add `System.Rtti`:

```pascal
uses
  System.SysUtils,
  System.Classes,
  System.Character,
  System.Rtti,
  TOML.Mapper.Types;
```

And the new interface declarations become simply (no second `uses`):

```pascal
{ ---- Attribute lookup ---- }

function FindAttribute<T: TCustomAttribute>(const AAttrs: TArray<TCustomAttribute>): T; overload;
function FindAttribute<T: TCustomAttribute>(AObject: TRttiObject): T; overload;
function FindAttributes<T: TCustomAttribute>(AObject: TRttiObject): TArray<T>;
```

In the implementation section, append:

```pascal
function FindAttribute<T>(const AAttrs: TArray<TCustomAttribute>): T;
var
  A: TCustomAttribute;
begin
  for A in AAttrs do
    if A is T then
      Exit(T(A));
  Result := nil;
end;

function FindAttribute<T>(AObject: TRttiObject): T;
begin
  Result := FindAttribute<T>(AObject.GetAttributes);
end;

function FindAttributes<T>(AObject: TRttiObject): TArray<T>;
var
  A: TCustomAttribute;
begin
  Result := nil;
  for A in AObject.GetAttributes do
    if A is T then
      Result := Result + [T(A)];
end;
```

- [ ] **Step 3: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 5 new tests pass; previous tests still pass.

- [ ] **Step 4: Commit**

```bash
git add src/TOML.Mapper.RTTI.pas tests/delphi/TOML.Tests.Mapper.Attributes.pas
git commit -m "Add generic attribute-lookup helpers to TOML.Mapper.RTTI"
```

---

## Task 8: Implement member enumeration with config filtering

**Files:**
- Modify: `src/TOML.Mapper.RTTI.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.MemberEnumeration.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

The enumerator returns a normalized list of "considered" members for a given type, given:
- `MembersSet` — fields / properties / standard-properties
- `Visibility` — set of accepted member visibilities
- `IgnoreFieldPrefix` — strip leading `F` from field names before applying case
- `MemberCase` + `CustomCase` — applied to compute the TOML key
- `IgnoreMembers` — exact post-case TOML key names to skip
- attributes on the member: `[TomlIgnore]` skip; `[TomlProperty]` overrides computed key

Phase 1 returns a value-typed record per member with the resolved key + reference to the underlying RTTI member. Methods/setter/getter binding lands in Phase 5.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.MemberEnumeration.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.MemberEnumeration
  Purpose:   Verify EnumerateMembers honors config filters and member attributes.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.MemberEnumeration;

interface

uses
  DUnitX.TestFramework,
  System.Generics.Defaults,
  System.Generics.Collections,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.RTTI;

type
  TPlainCfg = class
  public
    MaxConnections: Integer;
    UserName: string;
    [TomlIgnore]
    InternalCounter: Integer;
    [TomlProperty('listen-port')]
    HTTPPort: Integer;
  end;

  TFieldPrefixCfg = class
  private
    FFirstName: string;
    FLastName: string;
  end;

  [TestFixture]
  TMemberEnumerationTests = class
  private
    function FindKey(const AItems: TArray<TTomlMemberDescriptor>;
                     const AKey: string): Boolean;
  published
    [Test] procedure Snake_StandardProperties_PicksPublicFields;
    [Test] procedure TomlIgnore_SkipsMember;
    [Test] procedure TomlProperty_OverridesComputedKey;
    [Test] procedure FieldPrefix_Stripped_WhenIgnoreFieldPrefixTrue;
    [Test] procedure FieldPrefix_Preserved_WhenIgnoreFieldPrefixFalse;
    [Test] procedure IgnoreMembers_RemovesMatchingKeys;
  end;

implementation

uses
  System.Rtti,
  System.SysUtils;

function TMemberEnumerationTests.FindKey(
  const AItems: TArray<TTomlMemberDescriptor>; const AKey: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AItems) do
    if AItems[I].Key = AKey then Exit(True);
  Result := False;
end;

procedure TMemberEnumerationTests.Snake_StandardProperties_PicksPublicFields;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase := tmcSnake;
  Opts.MembersSet := tmsStandardProperties;
  Opts.Visibility := [mvPublic, mvPublished];
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'max_connections'));
  Assert.IsTrue(FindKey(Items, 'user_name'));
  Assert.IsTrue(FindKey(Items, 'listen-port')); { TomlProperty override }
  Assert.IsFalse(FindKey(Items, 'internal_counter'));
end;

procedure TMemberEnumerationTests.TomlIgnore_SkipsMember;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase := tmcSnake;
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsFalse(FindKey(Items, 'internal_counter'));
end;

procedure TMemberEnumerationTests.TomlProperty_OverridesComputedKey;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase := tmcSnake;
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'listen-port'));
  Assert.IsFalse(FindKey(Items, 'http_port'));
end;

procedure TMemberEnumerationTests.FieldPrefix_Stripped_WhenIgnoreFieldPrefixTrue;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase        := tmcSnake;
  Opts.MembersSet        := tmsFields;
  Opts.Visibility        := [mvPrivate];
  Opts.IgnoreFieldPrefix := True;
  Items := EnumerateMembers(TypeInfo(TFieldPrefixCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'first_name'));
  Assert.IsTrue(FindKey(Items, 'last_name'));
end;

procedure TMemberEnumerationTests.FieldPrefix_Preserved_WhenIgnoreFieldPrefixFalse;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase        := tmcSnake;
  Opts.MembersSet        := tmsFields;
  Opts.Visibility        := [mvPrivate];
  Opts.IgnoreFieldPrefix := False;
  Items := EnumerateMembers(TypeInfo(TFieldPrefixCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'f_first_name'));
end;

procedure TMemberEnumerationTests.IgnoreMembers_RemovesMatchingKeys;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase     := tmcSnake;
  Opts.IgnoreMembers  := ['user_name'];
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsFalse(FindKey(Items, 'user_name'));
  Assert.IsTrue(FindKey(Items, 'max_connections'));
end;

initialization
  TDUnitX.RegisterTestFixture(TMemberEnumerationTests);

end.
```

- [ ] **Step 2: Add enumeration to `TOML.Mapper.RTTI.pas`**

Append to the interface section, after the attribute-lookup declarations:

```pascal
{ ---- Member enumeration ---- }

type
  /// <summary>Kind of underlying RTTI element for a descriptor.</summary>
  TTomlMemberKind = (tmkField, tmkInstanceProperty, tmkIndexedProperty);

  /// <summary>One member of an enumerated type, with its resolved TOML key.</summary>
  TTomlMemberDescriptor = record
    Kind: TTomlMemberKind;
    Key: string;             { resolved TOML key after case + property override }
    RawName: string;         { Pascal identifier, post-prefix-strip if applied }
    RttiField: TRttiField;   { non-nil for tmkField }
    RttiProp:  TRttiProperty;{ non-nil for tmkInstanceProperty }
    Attributes: TArray<TCustomAttribute>;
  end;

  /// <summary>Filter / case options passed to EnumerateMembers.</summary>
  TTomlEnumerationOptions = record
    MembersSet:        TTomlMembersSet;
    Visibility:        TTomlVisibility;
    IgnoreFieldPrefix: Boolean;
    MemberCase:        TTomlMemberCase;
    CustomCase:        TCaseFunc;
    IgnoreMembers:     TArray<string>;
    class function Defaults: TTomlEnumerationOptions; static;
  end;

/// <summary>Enumerate the members of AType honoring AOptions and attribute overrides.</summary>
function EnumerateMembers(ATypeInfo: PTypeInfo;
                          const AOptions: TTomlEnumerationOptions)
                          : TArray<TTomlMemberDescriptor>;
```

Update the unit's `uses` clause to include `System.TypInfo`:

```pascal
uses
  System.SysUtils,
  System.Classes,
  System.Character,
  System.Rtti,
  System.TypInfo,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes;
```

Append to the implementation section:

```pascal
{ ---- Member enumeration ---- }

class function TTomlEnumerationOptions.Defaults: TTomlEnumerationOptions;
begin
  Result.MembersSet        := tmsStandardProperties;
  Result.Visibility        := [mvPublic, mvPublished];
  Result.IgnoreFieldPrefix := True;
  Result.MemberCase        := tmcSnake;
  Result.CustomCase        := nil;
  Result.IgnoreMembers     := nil;
end;

function VisibilityFromRtti(AVis: TMemberVisibility): TTomlVisibilityKind;
begin
  case AVis of
    mvPrivate:   Result := TTomlVisibilityKind.mvPrivate;
    mvProtected: Result := TTomlVisibilityKind.mvProtected;
    mvPublic:    Result := TTomlVisibilityKind.mvPublic;
    mvPublished: Result := TTomlVisibilityKind.mvPublished;
  else
    Result := TTomlVisibilityKind.mvPublic;
  end;
end;

function StripFieldPrefix(const AName: string; AEnabled: Boolean): string;
begin
  if AEnabled and (Length(AName) >= 2) and (AName[1] = 'F') and
     Char(AName[2]).IsUpper then
    Result := Copy(AName, 2, Length(AName) - 1)
  else
    Result := AName;
end;

function InIgnoreList(const AKey: string;
                      const AList: TArray<string>): Boolean;
var
  S: string;
begin
  for S in AList do
    if SameText(S, AKey) then Exit(True);
  Result := False;
end;

function ComputeKey(const ARawName: string;
                    const AAttrs: TArray<TCustomAttribute>;
                    const AOptions: TTomlEnumerationOptions): string;
var
  Prop: TomlPropertyAttribute;
begin
  Prop := FindAttribute<TomlPropertyAttribute>(AAttrs);
  if (Prop <> nil) and (Prop.Name <> '') then
    Exit(Prop.Name);
  Result := ApplyCase(ARawName, AOptions.MemberCase, AOptions.CustomCase);
end;

function EnumerateMembers(ATypeInfo: PTypeInfo;
                          const AOptions: TTomlEnumerationOptions)
                          : TArray<TTomlMemberDescriptor>;
var
  Ctx: TRttiContext;
  RType: TRttiType;
  Field: TRttiField;
  Prop:  TRttiProperty;
  Desc:  TTomlMemberDescriptor;
  Raw:   string;
begin
  Result := nil;
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    if RType = nil then Exit;

    if AOptions.MembersSet in [tmsFields] then
    begin
      for Field in RType.GetFields do
      begin
        if not (VisibilityFromRtti(Field.Visibility) in AOptions.Visibility) then Continue;
        if FindAttribute<TomlIgnoreAttribute>(Field) <> nil then Continue;
        Raw := StripFieldPrefix(Field.Name, AOptions.IgnoreFieldPrefix);
        Desc := Default(TTomlMemberDescriptor);
        Desc.Kind       := tmkField;
        Desc.RawName    := Raw;
        Desc.RttiField  := Field;
        Desc.Attributes := Field.GetAttributes;
        Desc.Key        := ComputeKey(Raw, Desc.Attributes, AOptions);
        if InIgnoreList(Desc.Key, AOptions.IgnoreMembers) then Continue;
        Result := Result + [Desc];
      end;
    end;

    if AOptions.MembersSet in [tmsProperties, tmsStandardProperties] then
    begin
      for Prop in RType.GetProperties do
      begin
        if not (VisibilityFromRtti(Prop.Visibility) in AOptions.Visibility) then Continue;
        if FindAttribute<TomlIgnoreAttribute>(Prop) <> nil then Continue;
        Raw := Prop.Name;
        Desc := Default(TTomlMemberDescriptor);
        Desc.Kind       := tmkInstanceProperty;
        Desc.RawName    := Raw;
        Desc.RttiProp   := Prop;
        Desc.Attributes := Prop.GetAttributes;
        Desc.Key        := ComputeKey(Raw, Desc.Attributes, AOptions);
        if InIgnoreList(Desc.Key, AOptions.IgnoreMembers) then Continue;
        Result := Result + [Desc];
      end;
    end;

    { tmsStandardProperties: also include public/published fields that have
      no matching published property. For Phase 1 the simplest interpretation
      is "fields + properties union", deduping by Pascal name. }
    if AOptions.MembersSet = tmsStandardProperties then
    begin
      for Field in RType.GetFields do
      begin
        if not (VisibilityFromRtti(Field.Visibility) in AOptions.Visibility) then Continue;
        if FindAttribute<TomlIgnoreAttribute>(Field) <> nil then Continue;
        if RType.GetProperty(Field.Name) <> nil then Continue;
        Raw := StripFieldPrefix(Field.Name, AOptions.IgnoreFieldPrefix);
        Desc := Default(TTomlMemberDescriptor);
        Desc.Kind       := tmkField;
        Desc.RawName    := Raw;
        Desc.RttiField  := Field;
        Desc.Attributes := Field.GetAttributes;
        Desc.Key        := ComputeKey(Raw, Desc.Attributes, AOptions);
        if InIgnoreList(Desc.Key, AOptions.IgnoreMembers) then Continue;
        Result := Result + [Desc];
      end;
    end;
  finally
    Ctx.Free;
  end;
end;
```

- [ ] **Step 3: Register the test unit in `TOML.Tests.dpr`**

Replace the trailing `TOML.Tests.Mapper.CaseConversion in 'TOML.Tests.Mapper.CaseConversion.pas';` with:

```pascal
  TOML.Tests.Mapper.CaseConversion in 'TOML.Tests.Mapper.CaseConversion.pas',
  TOML.Tests.Mapper.MemberEnumeration in 'TOML.Tests.Mapper.MemberEnumeration.pas';
```

- [ ] **Step 4: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 6 new tests pass.

- [ ] **Step 5: Commit**

```bash
git add src/TOML.Mapper.RTTI.pas \
        tests/delphi/TOML.Tests.Mapper.MemberEnumeration.pas \
        tests/delphi/TOML.Tests.dpr
git commit -m "Add member enumeration with config filtering to TOML.Mapper.RTTI"
```

---

## Task 9: Implement `ITomlMapperConfig` with all setters and presets

**Files:**
- Create: `src/TOML.Mapper.Config.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

The config is mutable until the first read/write; later phases can freeze it. For Phase 1 we expose every setter, the eight presets, and the getter surface needed by the RTTI cache. Per-type rules (`ForClass<T>` / `ForRecord<T>`) and the serializer/factory registry are stubbed: setters exist and store the value but registry-side effects land in Phase 5.

- [ ] **Step 1: Create the config unit**

Write `src/TOML.Mapper.Config.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Mapper.Config
  Purpose:   ITomlMapperConfig interface and the TTomlMapperConfig class
             implementing every setter and the eight presets defined in spec
             section 5.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Config;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  TOML.Mapper.Types;

type
  ITomlMapperConfig = interface;

  /// <summary>Per-type override rules. Phase 1 stub - getters/setters only.</summary>
  ITomlMapperConfigType = interface
    ['{1B3F0E8B-78A1-4FCE-9F6A-7F2DDA3C4012}']
    function ApplyConfig: ITomlMapperConfig;
  end;

  ITomlMapperConfig = interface
    ['{E4B3B5E4-2D87-4B7C-A2AA-2DAA7E1F1A11}']
    { member selection }
    function SetMembersSet(AValue: TTomlMembersSet): ITomlMapperConfig;
    function SetVisibility(AValue: TTomlVisibility): ITomlMapperConfig;
    function SetIgnoreFieldPrefix(AValue: Boolean): ITomlMapperConfig;
    function SetIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
    function AddIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;

    { naming }
    function SetMemberCase(AValue: TTomlMemberCase): ITomlMapperConfig;
    function SetMemberCustomCase(AValue: TCaseFunc): ITomlMapperConfig;

    { numbers / dates / enums }
    function SetEnumAsInt(AValue: Boolean): ITomlMapperConfig;
    function SetDefaultDateTimeKind(AValue: TTomlDateTimeKind): ITomlMapperConfig;
    function SetUseUTCDate(AValue: Boolean): ITomlMapperConfig;

    { write shape }
    function SetDefaultIncludeMode(AValue: TTomlIncludeMode): ITomlMapperConfig;
    function SetInlineThreshold(AValue: Integer): ITomlMapperConfig;
    function SetEmitComments(AValue: Boolean): ITomlMapperConfig;
    function SetPrettyPrint(AValue: Boolean): ITomlMapperConfig;

    { read shape }
    function SetAutoCreate(AValue: Boolean): ITomlMapperConfig;
    function SetStrictTypes(AValue: Boolean): ITomlMapperConfig;
    function SetIgnoreUnknownKeys(AValue: Boolean): ITomlMapperConfig;

    { errors }
    function SetErrorMode(AValue: TTomlErrorMode): ITomlMapperConfig;
    function SetRaiseExceptions(AValue: Boolean): ITomlMapperConfig;

    { extensibility (registry side-effects land in Phase 5; setters store the
      class references so later phases can read them back) }
    function RegisterSerializer(AClass: TClass): ITomlMapperConfig;
    function RegisterFactory(AClass: TClass): ITomlMapperConfig;

    { getters used by RTTI cache and later phases }
    function GetMembersSet:        TTomlMembersSet;
    function GetVisibility:        TTomlVisibility;
    function GetIgnoreFieldPrefix: Boolean;
    function GetIgnoreMembers:     TArray<string>;
    function GetMemberCase:        TTomlMemberCase;
    function GetMemberCustomCase:  TCaseFunc;
    function GetEnumAsInt:         Boolean;
    function GetDefaultDateTimeKind: TTomlDateTimeKind;
    function GetUseUTCDate:        Boolean;
    function GetDefaultIncludeMode: TTomlIncludeMode;
    function GetInlineThreshold:   Integer;
    function GetEmitComments:      Boolean;
    function GetPrettyPrint:       Boolean;
    function GetAutoCreate:        Boolean;
    function GetStrictTypes:       Boolean;
    function GetIgnoreUnknownKeys: Boolean;
    function GetErrorMode:         TTomlErrorMode;
    function GetRegisteredSerializers: TArray<TClass>;
    function GetRegisteredFactories:   TArray<TClass>;
  end;

  TTomlMapperConfig = class(TInterfacedObject, ITomlMapperConfig)
  private
    FMembersSet:         TTomlMembersSet;
    FVisibility:         TTomlVisibility;
    FIgnoreFieldPrefix:  Boolean;
    FIgnoreMembers:      TArray<string>;
    FMemberCase:         TTomlMemberCase;
    FMemberCustomCase:   TCaseFunc;
    FEnumAsInt:          Boolean;
    FDefaultDateTimeKind: TTomlDateTimeKind;
    FUseUTCDate:         Boolean;
    FDefaultIncludeMode: TTomlIncludeMode;
    FInlineThreshold:    Integer;
    FEmitComments:       Boolean;
    FPrettyPrint:        Boolean;
    FAutoCreate:         Boolean;
    FStrictTypes:        Boolean;
    FIgnoreUnknownKeys:  Boolean;
    FErrorMode:          TTomlErrorMode;
    FSerializers:        TArray<TClass>;
    FFactories:          TArray<TClass>;
  public
    constructor Create;

    { ITomlMapperConfig setters }
    function SetMembersSet(AValue: TTomlMembersSet): ITomlMapperConfig;
    function SetVisibility(AValue: TTomlVisibility): ITomlMapperConfig;
    function SetIgnoreFieldPrefix(AValue: Boolean): ITomlMapperConfig;
    function SetIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
    function AddIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
    function SetMemberCase(AValue: TTomlMemberCase): ITomlMapperConfig;
    function SetMemberCustomCase(AValue: TCaseFunc): ITomlMapperConfig;
    function SetEnumAsInt(AValue: Boolean): ITomlMapperConfig;
    function SetDefaultDateTimeKind(AValue: TTomlDateTimeKind): ITomlMapperConfig;
    function SetUseUTCDate(AValue: Boolean): ITomlMapperConfig;
    function SetDefaultIncludeMode(AValue: TTomlIncludeMode): ITomlMapperConfig;
    function SetInlineThreshold(AValue: Integer): ITomlMapperConfig;
    function SetEmitComments(AValue: Boolean): ITomlMapperConfig;
    function SetPrettyPrint(AValue: Boolean): ITomlMapperConfig;
    function SetAutoCreate(AValue: Boolean): ITomlMapperConfig;
    function SetStrictTypes(AValue: Boolean): ITomlMapperConfig;
    function SetIgnoreUnknownKeys(AValue: Boolean): ITomlMapperConfig;
    function SetErrorMode(AValue: TTomlErrorMode): ITomlMapperConfig;
    function SetRaiseExceptions(AValue: Boolean): ITomlMapperConfig;
    function RegisterSerializer(AClass: TClass): ITomlMapperConfig;
    function RegisterFactory(AClass: TClass): ITomlMapperConfig;

    { ITomlMapperConfig getters }
    function GetMembersSet:        TTomlMembersSet;
    function GetVisibility:        TTomlVisibility;
    function GetIgnoreFieldPrefix: Boolean;
    function GetIgnoreMembers:     TArray<string>;
    function GetMemberCase:        TTomlMemberCase;
    function GetMemberCustomCase:  TCaseFunc;
    function GetEnumAsInt:         Boolean;
    function GetDefaultDateTimeKind: TTomlDateTimeKind;
    function GetUseUTCDate:        Boolean;
    function GetDefaultIncludeMode: TTomlIncludeMode;
    function GetInlineThreshold:   Integer;
    function GetEmitComments:      Boolean;
    function GetPrettyPrint:       Boolean;
    function GetAutoCreate:        Boolean;
    function GetStrictTypes:       Boolean;
    function GetIgnoreUnknownKeys: Boolean;
    function GetErrorMode:         TTomlErrorMode;
    function GetRegisteredSerializers: TArray<TClass>;
    function GetRegisteredFactories:   TArray<TClass>;

    { presets }
    class function Default: ITomlMapperConfig; static;
    class function Strict: ITomlMapperConfig; static;
    class function Compact: ITomlMapperConfig; static;
    class function Pascal: ITomlMapperConfig; static;
    class function Snake: ITomlMapperConfig; static;
    class function Camel: ITomlMapperConfig; static;
    class function Kebab: ITomlMapperConfig; static;
    class function ScreamingSnake: ITomlMapperConfig; static;
  end;

implementation

{ TTomlMapperConfig }

constructor TTomlMapperConfig.Create;
begin
  inherited Create;
  FMembersSet         := tmsStandardProperties;
  FVisibility         := [mvPublic, mvPublished];
  FIgnoreFieldPrefix  := True;
  FIgnoreMembers      := nil;
  FMemberCase         := tmcSnake;
  FMemberCustomCase   := nil;
  FEnumAsInt          := False;
  FDefaultDateTimeKind:= tdkLocalDateTime;
  FUseUTCDate         := False;
  FDefaultIncludeMode := timNotDefault;
  FInlineThreshold    := 0;
  FEmitComments       := True;
  FPrettyPrint        := True;
  FAutoCreate         := True;
  FStrictTypes        := False;
  FIgnoreUnknownKeys  := True;
  FErrorMode          := temRaise;
end;

function TTomlMapperConfig.SetMembersSet(AValue: TTomlMembersSet): ITomlMapperConfig;
begin FMembersSet := AValue; Result := Self; end;

function TTomlMapperConfig.SetVisibility(AValue: TTomlVisibility): ITomlMapperConfig;
begin FVisibility := AValue; Result := Self; end;

function TTomlMapperConfig.SetIgnoreFieldPrefix(AValue: Boolean): ITomlMapperConfig;
begin FIgnoreFieldPrefix := AValue; Result := Self; end;

function TTomlMapperConfig.SetIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
begin FIgnoreMembers := Copy(AList); Result := Self; end;

function TTomlMapperConfig.AddIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
begin FIgnoreMembers := FIgnoreMembers + AList; Result := Self; end;

function TTomlMapperConfig.SetMemberCase(AValue: TTomlMemberCase): ITomlMapperConfig;
begin FMemberCase := AValue; Result := Self; end;

function TTomlMapperConfig.SetMemberCustomCase(AValue: TCaseFunc): ITomlMapperConfig;
begin FMemberCustomCase := AValue; Result := Self; end;

function TTomlMapperConfig.SetEnumAsInt(AValue: Boolean): ITomlMapperConfig;
begin FEnumAsInt := AValue; Result := Self; end;

function TTomlMapperConfig.SetDefaultDateTimeKind(AValue: TTomlDateTimeKind): ITomlMapperConfig;
begin FDefaultDateTimeKind := AValue; Result := Self; end;

function TTomlMapperConfig.SetUseUTCDate(AValue: Boolean): ITomlMapperConfig;
begin FUseUTCDate := AValue; Result := Self; end;

function TTomlMapperConfig.SetDefaultIncludeMode(AValue: TTomlIncludeMode): ITomlMapperConfig;
begin FDefaultIncludeMode := AValue; Result := Self; end;

function TTomlMapperConfig.SetInlineThreshold(AValue: Integer): ITomlMapperConfig;
begin FInlineThreshold := AValue; Result := Self; end;

function TTomlMapperConfig.SetEmitComments(AValue: Boolean): ITomlMapperConfig;
begin FEmitComments := AValue; Result := Self; end;

function TTomlMapperConfig.SetPrettyPrint(AValue: Boolean): ITomlMapperConfig;
begin FPrettyPrint := AValue; Result := Self; end;

function TTomlMapperConfig.SetAutoCreate(AValue: Boolean): ITomlMapperConfig;
begin FAutoCreate := AValue; Result := Self; end;

function TTomlMapperConfig.SetStrictTypes(AValue: Boolean): ITomlMapperConfig;
begin FStrictTypes := AValue; Result := Self; end;

function TTomlMapperConfig.SetIgnoreUnknownKeys(AValue: Boolean): ITomlMapperConfig;
begin FIgnoreUnknownKeys := AValue; Result := Self; end;

function TTomlMapperConfig.SetErrorMode(AValue: TTomlErrorMode): ITomlMapperConfig;
begin FErrorMode := AValue; Result := Self; end;

function TTomlMapperConfig.SetRaiseExceptions(AValue: Boolean): ITomlMapperConfig;
begin
  if AValue then FErrorMode := temRaise else FErrorMode := temCollect;
  Result := Self;
end;

function TTomlMapperConfig.RegisterSerializer(AClass: TClass): ITomlMapperConfig;
begin FSerializers := FSerializers + [AClass]; Result := Self; end;

function TTomlMapperConfig.RegisterFactory(AClass: TClass): ITomlMapperConfig;
begin FFactories := FFactories + [AClass]; Result := Self; end;

{ Getters }

function TTomlMapperConfig.GetMembersSet:        TTomlMembersSet;    begin Result := FMembersSet; end;
function TTomlMapperConfig.GetVisibility:        TTomlVisibility;    begin Result := FVisibility; end;
function TTomlMapperConfig.GetIgnoreFieldPrefix: Boolean;            begin Result := FIgnoreFieldPrefix; end;
function TTomlMapperConfig.GetIgnoreMembers:     TArray<string>;     begin Result := Copy(FIgnoreMembers); end;
function TTomlMapperConfig.GetMemberCase:        TTomlMemberCase;    begin Result := FMemberCase; end;
function TTomlMapperConfig.GetMemberCustomCase:  TCaseFunc;          begin Result := FMemberCustomCase; end;
function TTomlMapperConfig.GetEnumAsInt:         Boolean;            begin Result := FEnumAsInt; end;
function TTomlMapperConfig.GetDefaultDateTimeKind: TTomlDateTimeKind;begin Result := FDefaultDateTimeKind; end;
function TTomlMapperConfig.GetUseUTCDate:        Boolean;            begin Result := FUseUTCDate; end;
function TTomlMapperConfig.GetDefaultIncludeMode: TTomlIncludeMode;  begin Result := FDefaultIncludeMode; end;
function TTomlMapperConfig.GetInlineThreshold:   Integer;            begin Result := FInlineThreshold; end;
function TTomlMapperConfig.GetEmitComments:      Boolean;            begin Result := FEmitComments; end;
function TTomlMapperConfig.GetPrettyPrint:       Boolean;            begin Result := FPrettyPrint; end;
function TTomlMapperConfig.GetAutoCreate:        Boolean;            begin Result := FAutoCreate; end;
function TTomlMapperConfig.GetStrictTypes:       Boolean;            begin Result := FStrictTypes; end;
function TTomlMapperConfig.GetIgnoreUnknownKeys: Boolean;            begin Result := FIgnoreUnknownKeys; end;
function TTomlMapperConfig.GetErrorMode:         TTomlErrorMode;     begin Result := FErrorMode; end;
function TTomlMapperConfig.GetRegisteredSerializers: TArray<TClass>; begin Result := Copy(FSerializers); end;
function TTomlMapperConfig.GetRegisteredFactories:   TArray<TClass>; begin Result := Copy(FFactories); end;

{ Presets }

class function TTomlMapperConfig.Default: ITomlMapperConfig;
begin
  Result := TTomlMapperConfig.Create; { defaults already match }
end;

class function TTomlMapperConfig.Snake: ITomlMapperConfig;
begin
  Result := Default;
end;

class function TTomlMapperConfig.Pascal: ITomlMapperConfig;
begin
  Result := TTomlMapperConfig.Create.SetMemberCase(tmcPascal);
end;

class function TTomlMapperConfig.Camel: ITomlMapperConfig;
begin
  Result := TTomlMapperConfig.Create.SetMemberCase(tmcCamel);
end;

class function TTomlMapperConfig.Kebab: ITomlMapperConfig;
begin
  Result := TTomlMapperConfig.Create.SetMemberCase(tmcKebab);
end;

class function TTomlMapperConfig.ScreamingSnake: ITomlMapperConfig;
begin
  Result := TTomlMapperConfig.Create.SetMemberCase(tmcScreamingSnake);
end;

class function TTomlMapperConfig.Strict: ITomlMapperConfig;
begin
  Result := TTomlMapperConfig.Create
    .SetStrictTypes(True)
    .SetIgnoreUnknownKeys(False);
end;

class function TTomlMapperConfig.Compact: ITomlMapperConfig;
begin
  Result := TTomlMapperConfig.Create
    .SetInlineThreshold(4)
    .SetPrettyPrint(False);
end;

end.
```

- [ ] **Step 2: Register the unit in `TOML.Tests.dpr`**

After the `TOML.Mapper.RTTI` line insert:

```pascal
  TOML.Mapper.Config in '..\..\src\TOML.Mapper.Config.pas',
```

- [ ] **Step 3: Compile**

Compile via `delphi-build` MCP. Expected: no errors.

- [ ] **Step 4: Commit**

```bash
git add src/TOML.Mapper.Config.pas tests/delphi/TOML.Tests.dpr
git commit -m "Add ITomlMapperConfig and TTomlMapperConfig with presets"
```

---

## Task 10: Test every config setter and every preset

**Files:**
- Create: `tests/delphi/TOML.Tests.Mapper.Config.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.Config.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Config
  Purpose:   Exercise every ITomlMapperConfig setter and every preset.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Config;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types,
  TOML.Mapper.Config;

type
  [TestFixture]
  TTomlMapperConfigTests = class
  published
    [Test] procedure Default_HasExpectedValues;
    [Test] procedure Snake_EqualsDefault;
    [Test] procedure Camel_SetsCamelCase;
    [Test] procedure Kebab_SetsKebabCase;
    [Test] procedure Pascal_SetsPascalCase;
    [Test] procedure ScreamingSnake_SetsScreamingSnake;
    [Test] procedure Strict_SetsStrictTypesAndUnknownKeys;
    [Test] procedure Compact_SetsInlineAndNoPretty;

    [Test] procedure SetMembersSet_PersistsValue;
    [Test] procedure SetVisibility_PersistsValue;
    [Test] procedure SetIgnoreFieldPrefix_PersistsValue;
    [Test] procedure SetIgnoreMembers_ReplacesList;
    [Test] procedure AddIgnoreMembers_Appends;
    [Test] procedure SetMemberCase_PersistsValue;
    [Test] procedure SetMemberCustomCase_PersistsAndInvocable;
    [Test] procedure SetEnumAsInt_PersistsValue;
    [Test] procedure SetDefaultDateTimeKind_PersistsValue;
    [Test] procedure SetUseUTCDate_PersistsValue;
    [Test] procedure SetDefaultIncludeMode_PersistsValue;
    [Test] procedure SetInlineThreshold_PersistsValue;
    [Test] procedure SetEmitComments_PersistsValue;
    [Test] procedure SetPrettyPrint_PersistsValue;
    [Test] procedure SetAutoCreate_PersistsValue;
    [Test] procedure SetStrictTypes_PersistsValue;
    [Test] procedure SetIgnoreUnknownKeys_PersistsValue;
    [Test] procedure SetErrorMode_PersistsValue;
    [Test] procedure SetRaiseExceptions_True_SetsRaise;
    [Test] procedure SetRaiseExceptions_False_SetsCollect;
    [Test] procedure RegisterSerializer_AppendsToList;
    [Test] procedure RegisterFactory_AppendsToList;

    [Test] procedure Fluent_SettersReturnSelf;
  end;

implementation

uses
  System.SysUtils;

procedure TTomlMapperConfigTests.Default_HasExpectedValues;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default;
  Assert.AreEqual(Ord(tmsStandardProperties), Ord(C.GetMembersSet));
  Assert.IsTrue(mvPublic in C.GetVisibility);
  Assert.IsTrue(mvPublished in C.GetVisibility);
  Assert.IsTrue(C.GetIgnoreFieldPrefix);
  Assert.AreEqual(Ord(tmcSnake), Ord(C.GetMemberCase));
  Assert.AreEqual(Ord(timNotDefault), Ord(C.GetDefaultIncludeMode));
  Assert.IsTrue(C.GetIgnoreUnknownKeys);
  Assert.IsTrue(C.GetAutoCreate);
  Assert.IsFalse(C.GetStrictTypes);
  Assert.IsTrue(C.GetEmitComments);
  Assert.IsTrue(C.GetPrettyPrint);
  Assert.AreEqual(Ord(tdkLocalDateTime), Ord(C.GetDefaultDateTimeKind));
  Assert.AreEqual(Ord(temRaise), Ord(C.GetErrorMode));
end;

procedure TTomlMapperConfigTests.Snake_EqualsDefault;
begin
  Assert.AreEqual(Ord(tmcSnake), Ord(TTomlMapperConfig.Snake.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Camel_SetsCamelCase;
begin
  Assert.AreEqual(Ord(tmcCamel), Ord(TTomlMapperConfig.Camel.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Kebab_SetsKebabCase;
begin
  Assert.AreEqual(Ord(tmcKebab), Ord(TTomlMapperConfig.Kebab.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Pascal_SetsPascalCase;
begin
  Assert.AreEqual(Ord(tmcPascal), Ord(TTomlMapperConfig.Pascal.GetMemberCase));
end;

procedure TTomlMapperConfigTests.ScreamingSnake_SetsScreamingSnake;
begin
  Assert.AreEqual(Ord(tmcScreamingSnake),
                  Ord(TTomlMapperConfig.ScreamingSnake.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Strict_SetsStrictTypesAndUnknownKeys;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Strict;
  Assert.IsTrue(C.GetStrictTypes);
  Assert.IsFalse(C.GetIgnoreUnknownKeys);
end;

procedure TTomlMapperConfigTests.Compact_SetsInlineAndNoPretty;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Compact;
  Assert.AreEqual(4, C.GetInlineThreshold);
  Assert.IsFalse(C.GetPrettyPrint);
end;

procedure TTomlMapperConfigTests.SetMembersSet_PersistsValue;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.SetMembersSet(tmsFields);
  Assert.AreEqual(Ord(tmsFields), Ord(C.GetMembersSet));
end;

procedure TTomlMapperConfigTests.SetVisibility_PersistsValue;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.SetVisibility([mvPrivate]);
  Assert.IsTrue(mvPrivate in C.GetVisibility);
  Assert.IsFalse(mvPublic in C.GetVisibility);
end;

procedure TTomlMapperConfigTests.SetIgnoreFieldPrefix_PersistsValue;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.SetIgnoreFieldPrefix(False);
  Assert.IsFalse(C.GetIgnoreFieldPrefix);
end;

procedure TTomlMapperConfigTests.SetIgnoreMembers_ReplacesList;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default
    .SetIgnoreMembers(['a', 'b'])
    .SetIgnoreMembers(['c']);
  Assert.AreEqual(1, Length(C.GetIgnoreMembers));
  Assert.AreEqual('c', C.GetIgnoreMembers[0]);
end;

procedure TTomlMapperConfigTests.AddIgnoreMembers_Appends;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default
    .SetIgnoreMembers(['a'])
    .AddIgnoreMembers(['b', 'c']);
  Assert.AreEqual(3, Length(C.GetIgnoreMembers));
end;

procedure TTomlMapperConfigTests.SetMemberCase_PersistsValue;
begin
  Assert.AreEqual(Ord(tmcKebab),
    Ord(TTomlMapperConfig.Default.SetMemberCase(tmcKebab).GetMemberCase));
end;

procedure TTomlMapperConfigTests.SetMemberCustomCase_PersistsAndInvocable;
var
  C: ITomlMapperConfig;
  Fn: TCaseFunc;
begin
  Fn := function(const N: string): string begin Result := '!' + N; end;
  C := TTomlMapperConfig.Default.SetMemberCustomCase(Fn);
  Assert.AreEqual('!x', C.GetMemberCustomCase('x'));
end;

procedure TTomlMapperConfigTests.SetEnumAsInt_PersistsValue;
begin
  Assert.IsTrue(TTomlMapperConfig.Default.SetEnumAsInt(True).GetEnumAsInt);
end;

procedure TTomlMapperConfigTests.SetDefaultDateTimeKind_PersistsValue;
begin
  Assert.AreEqual(Ord(tdkOffsetDateTime),
    Ord(TTomlMapperConfig.Default.SetDefaultDateTimeKind(tdkOffsetDateTime)
        .GetDefaultDateTimeKind));
end;

procedure TTomlMapperConfigTests.SetUseUTCDate_PersistsValue;
begin
  Assert.IsTrue(TTomlMapperConfig.Default.SetUseUTCDate(True).GetUseUTCDate);
end;

procedure TTomlMapperConfigTests.SetDefaultIncludeMode_PersistsValue;
begin
  Assert.AreEqual(Ord(timAlways),
    Ord(TTomlMapperConfig.Default.SetDefaultIncludeMode(timAlways)
        .GetDefaultIncludeMode));
end;

procedure TTomlMapperConfigTests.SetInlineThreshold_PersistsValue;
begin
  Assert.AreEqual(7, TTomlMapperConfig.Default.SetInlineThreshold(7)
                       .GetInlineThreshold);
end;

procedure TTomlMapperConfigTests.SetEmitComments_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetEmitComments(False)
                   .GetEmitComments);
end;

procedure TTomlMapperConfigTests.SetPrettyPrint_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetPrettyPrint(False)
                   .GetPrettyPrint);
end;

procedure TTomlMapperConfigTests.SetAutoCreate_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetAutoCreate(False).GetAutoCreate);
end;

procedure TTomlMapperConfigTests.SetStrictTypes_PersistsValue;
begin
  Assert.IsTrue(TTomlMapperConfig.Default.SetStrictTypes(True).GetStrictTypes);
end;

procedure TTomlMapperConfigTests.SetIgnoreUnknownKeys_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetIgnoreUnknownKeys(False)
                   .GetIgnoreUnknownKeys);
end;

procedure TTomlMapperConfigTests.SetErrorMode_PersistsValue;
begin
  Assert.AreEqual(Ord(temCollect),
    Ord(TTomlMapperConfig.Default.SetErrorMode(temCollect).GetErrorMode));
end;

procedure TTomlMapperConfigTests.SetRaiseExceptions_True_SetsRaise;
begin
  Assert.AreEqual(Ord(temRaise),
    Ord(TTomlMapperConfig.Default.SetRaiseExceptions(True).GetErrorMode));
end;

procedure TTomlMapperConfigTests.SetRaiseExceptions_False_SetsCollect;
begin
  Assert.AreEqual(Ord(temCollect),
    Ord(TTomlMapperConfig.Default.SetRaiseExceptions(False).GetErrorMode));
end;

procedure TTomlMapperConfigTests.RegisterSerializer_AppendsToList;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default
    .RegisterSerializer(TObject)
    .RegisterSerializer(TInterfacedObject);
  Assert.AreEqual(2, Length(C.GetRegisteredSerializers));
end;

procedure TTomlMapperConfigTests.RegisterFactory_AppendsToList;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.RegisterFactory(TObject);
  Assert.AreEqual(1, Length(C.GetRegisteredFactories));
end;

procedure TTomlMapperConfigTests.Fluent_SettersReturnSelf;
var
  Base, Returned: ITomlMapperConfig;
begin
  Base := TTomlMapperConfig.Default;
  Returned := Base.SetMemberCase(tmcCamel);
  Assert.AreSame(Pointer(Base), Pointer(Returned),
    'setters must return the same instance for fluent chaining');
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperConfigTests);

end.
```

- [ ] **Step 2: Register the test unit**

Replace the trailing `TOML.Tests.Mapper.MemberEnumeration in 'TOML.Tests.Mapper.MemberEnumeration.pas';` with:

```pascal
  TOML.Tests.Mapper.MemberEnumeration in 'TOML.Tests.Mapper.MemberEnumeration.pas',
  TOML.Tests.Mapper.Config in 'TOML.Tests.Mapper.Config.pas';
```

- [ ] **Step 3: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 32 new tests pass.

- [ ] **Step 4: Commit**

```bash
git add tests/delphi/TOML.Tests.Mapper.Config.pas tests/delphi/TOML.Tests.dpr
git commit -m "Add tests for every config setter and preset"
```

---

## Task 11: Implement the MRSW-protected RTTI cache

**Files:**
- Modify: `src/TOML.Mapper.RTTI.pas`
- Create: `tests/delphi/TOML.Tests.Mapper.RttiCache.pas`
- Modify: `tests/delphi/TOML.Tests.dpr`

The cache stores `TArray<TTomlMemberDescriptor>` per `(PTypeInfo, options-fingerprint)` pair. The options-fingerprint covers every input that changes the resolved descriptor (case, custom case ref, members-set, visibility, ignore-prefix, ignore-list). Reads use a shared `TLightweightMREW` read lock; writes use the write lock. The cache exposes `InvalidateAll`, `Stats` (hits/misses) for diagnostics.

- [ ] **Step 1: Write the failing tests**

Create `tests/delphi/TOML.Tests.Mapper.RttiCache.pas`:

```pascal
{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.RttiCache
  Purpose:   Tests for TTomlRttiCache hit/miss/invalidation behavior.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.RttiCache;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types,
  TOML.Mapper.RTTI;

type
  TCacheSample = class
  public
    Alpha:   Integer;
    BetaTwo: string;
  end;

  [TestFixture]
  TRttiCacheTests = class
  published
    [Test] procedure FirstGet_Misses;
    [Test] procedure SecondGet_SameOptions_Hits;
    [Test] procedure DifferentCase_Misses;
    [Test] procedure DifferentVisibility_Misses;
    [Test] procedure InvalidateAll_ForcesMiss;
    [Test] procedure Stats_HitsAndMissesCounted;
  end;

implementation

uses
  System.SysUtils;

function MakeOptions(ACase: TTomlMemberCase): TTomlEnumerationOptions;
begin
  Result := TTomlEnumerationOptions.Defaults;
  Result.MemberCase := ACase;
end;

procedure TRttiCacheTests.FirstGet_Misses;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual(Before.Misses + 1, Cache.Stats.Misses);
    Assert.AreEqual(Before.Hits, Cache.Stats.Hits);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.SecondGet_SameOptions_Hits;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual(Before.Hits + 1, Cache.Stats.Hits);
    Assert.AreEqual(Before.Misses, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.DifferentCase_Misses;
var
  Cache: TTomlRttiCache;
  OptsA, OptsB: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    OptsA := MakeOptions(tmcSnake);
    OptsB := MakeOptions(tmcCamel);
    Cache.GetMembers(TypeInfo(TCacheSample), OptsA);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), OptsB);
    Assert.AreEqual(Before.Misses + 1, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.DifferentVisibility_Misses;
var
  Cache: TTomlRttiCache;
  OptsA, OptsB: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    OptsA := MakeOptions(tmcSnake);
    OptsB := MakeOptions(tmcSnake);
    OptsB.Visibility := [mvPrivate];
    Cache.GetMembers(TypeInfo(TCacheSample), OptsA);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), OptsB);
    Assert.AreEqual(Before.Misses + 1, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.InvalidateAll_ForcesMiss;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Cache.InvalidateAll;
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual(Before.Misses + 1, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.Stats_HitsAndMissesCounted;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  I: Integer;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    for I := 1 to 5 do
      Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual(1, Cache.Stats.Misses);
    Assert.AreEqual(4, Cache.Stats.Hits);
  finally
    Cache.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRttiCacheTests);

end.
```

- [ ] **Step 2: Extend `TOML.Mapper.RTTI.pas` with the cache**

Update the unit's `uses` to add `System.SyncObjs` and `System.Hash`:

```pascal
uses
  System.SysUtils,
  System.Classes,
  System.Character,
  System.Rtti,
  System.TypInfo,
  System.SyncObjs,
  System.Hash,
  System.Generics.Collections,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes;
```

Append to the interface section, after the member-enumeration declarations:

```pascal
{ ---- RTTI cache ---- }

type
  TTomlRttiCacheStats = record
    Hits:   Int64;
    Misses: Int64;
  end;

  /// <summary>
  /// Thread-safe (MRSW) cache of EnumerateMembers results keyed by
  /// (PTypeInfo, fingerprint of TTomlEnumerationOptions).
  /// </summary>
  TTomlRttiCache = class
  private
    type
      TKey = record
        Info:        Pointer;     { PTypeInfo }
        Fingerprint: Cardinal;
      end;
    var
      FLock:    TLightweightMREW;
      FEntries: TDictionary<TKey, TArray<TTomlMemberDescriptor>>;
      FHits:    Int64;
      FMisses:  Int64;
    function ComputeFingerprint(const AOptions: TTomlEnumerationOptions): Cardinal;
  public
    constructor Create;
    destructor  Destroy; override;
    function    GetMembers(ATypeInfo: PTypeInfo;
                           const AOptions: TTomlEnumerationOptions)
                           : TArray<TTomlMemberDescriptor>;
    procedure   InvalidateAll;
    function    Stats: TTomlRttiCacheStats;
  end;
```

Append to the implementation section. The key equality comparer uses both record fields:

```pascal
{ ---- TTomlRttiCache ---- }

type
  TKeyEqualityComparer = class(TEqualityComparer<TTomlRttiCache.TKey>)
  public
    function Equals(const Left, Right: TTomlRttiCache.TKey): Boolean; override;
    function GetHashCode(const Value: TTomlRttiCache.TKey): Integer; override;
  end;

function TKeyEqualityComparer.Equals(const Left, Right: TTomlRttiCache.TKey): Boolean;
begin
  Result := (Left.Info = Right.Info) and (Left.Fingerprint = Right.Fingerprint);
end;

function TKeyEqualityComparer.GetHashCode(const Value: TTomlRttiCache.TKey): Integer;
begin
  Result := Integer(THashBobJenkins.GetHashValue(Value, SizeOf(Value), 0));
end;

constructor TTomlRttiCache.Create;
begin
  inherited Create;
  FEntries := TDictionary<TKey, TArray<TTomlMemberDescriptor>>.Create(
    TKeyEqualityComparer.Create);
end;

destructor TTomlRttiCache.Destroy;
begin
  FEntries.Free;
  inherited;
end;

function TTomlRttiCache.ComputeFingerprint(
  const AOptions: TTomlEnumerationOptions): Cardinal;
var
  Buf: array[0..7] of Cardinal;
  S: string;
begin
  Buf[0] := Cardinal(Ord(AOptions.MembersSet));
  Buf[1] := Cardinal(Byte(AOptions.Visibility));
  Buf[2] := Cardinal(Ord(AOptions.IgnoreFieldPrefix));
  Buf[3] := Cardinal(Ord(AOptions.MemberCase));
  Buf[4] := Cardinal(NativeUInt(Pointer(@AOptions.CustomCase)) and $FFFFFFFF);
  Buf[5] := 0;
  for S in AOptions.IgnoreMembers do
    Buf[5] := Buf[5] xor Cardinal(THashBobJenkins.GetHashValue(S));
  Buf[6] := 0;
  Buf[7] := 0;
  Result := Cardinal(THashBobJenkins.GetHashValue(Buf, SizeOf(Buf), 0));
end;

function TTomlRttiCache.GetMembers(ATypeInfo: PTypeInfo;
  const AOptions: TTomlEnumerationOptions): TArray<TTomlMemberDescriptor>;
var
  Key: TKey;
  Found: Boolean;
begin
  Key.Info := ATypeInfo;
  Key.Fingerprint := ComputeFingerprint(AOptions);

  FLock.BeginRead;
  try
    Found := FEntries.TryGetValue(Key, Result);
  finally
    FLock.EndRead;
  end;

  if Found then
  begin
    TInterlocked.Increment(FHits);
    Exit;
  end;

  Result := EnumerateMembers(ATypeInfo, AOptions);

  FLock.BeginWrite;
  try
    if not FEntries.ContainsKey(Key) then
      FEntries.Add(Key, Result);
  finally
    FLock.EndWrite;
  end;
  TInterlocked.Increment(FMisses);
end;

procedure TTomlRttiCache.InvalidateAll;
begin
  FLock.BeginWrite;
  try
    FEntries.Clear;
  finally
    FLock.EndWrite;
  end;
end;

function TTomlRttiCache.Stats: TTomlRttiCacheStats;
begin
  Result.Hits   := TInterlocked.Read(FHits);
  Result.Misses := TInterlocked.Read(FMisses);
end;
```

- [ ] **Step 3: Register the test in `TOML.Tests.dpr`**

Replace the trailing `TOML.Tests.Mapper.Config in 'TOML.Tests.Mapper.Config.pas';` with:

```pascal
  TOML.Tests.Mapper.Config in 'TOML.Tests.Mapper.Config.pas',
  TOML.Tests.Mapper.RttiCache in 'TOML.Tests.Mapper.RttiCache.pas';
```

- [ ] **Step 4: Compile and run**

Compile via `delphi-build` MCP. Run `TOML.Tests.exe -exit:Continue`. Expected: 6 new tests pass.

- [ ] **Step 5: Commit**

```bash
git add src/TOML.Mapper.RTTI.pas \
        tests/delphi/TOML.Tests.Mapper.RttiCache.pas \
        tests/delphi/TOML.Tests.dpr
git commit -m "Add MRSW-protected RTTI cache to TOML.Mapper.RTTI"
```

---

## Task 12: Full-suite smoke run and Phase 1 close-out

**Files:**
- No new code. Verify everything compiles together and all tests pass.

- [ ] **Step 1: Clean compile**

Delete `tests/delphi/Win64/Debug/` (or whatever build output directory exists). Compile via `delphi-build` MCP. Expected: no warnings related to the new units, no errors.

- [ ] **Step 2: Full test run**

Run `tests/delphi/Win64/Debug/TOML.Tests.exe -exit:Continue`. Expected: every existing test still passes; every new test from Tasks 2, 3, 5, 6, 7, 8, 10, 11 passes. Exit code 0.

- [ ] **Step 3: Record the close-out commit**

```bash
git commit --allow-empty -m "Close Phase 1: foundations for TOML object mapper"
```

The empty commit acts as a phase marker for future log inspection.

---

## Self-review

**Spec coverage:**

- §3.2 unit layout → Tasks 1, 4, 6, 9, 11 create the five Phase 1 units.
- §4 attribute set → Task 4 declares every attribute; Task 5 verifies construction and RTTI discovery.
- §5 configuration → Tasks 9 and 10 implement and verify every setter and preset.
- §8.4 RTTI cache → Task 11.
- §11 Phase 1 contents (Types, Attributes, Config + presets, RTTI helpers, tests for case conversion, attribute discovery, config builders) → all present.
- §2 Delphi-only mapper → no FPC test units added; tests live only in `tests/delphi/`.

**Placeholder scan:** every step contains the actual code, exact paths, and exact commands. No "TBD", "TODO", "implement later" appears.

**Type consistency:**

- `TTomlMemberDescriptor`, `TTomlEnumerationOptions`, `TTomlRttiCacheStats`, `TTomlRttiCache`, `ITomlMapperConfig`, `ITomlMapperConfigType`, `ETomlMapperException`, `TTomlMapperErrors`, `ITomlMapperErrors`, `TTomlMapperError` are each defined in exactly one place and used consistently in later tasks.
- `TomlFactoryAttribute.FactoryClass` is typed `TClass` (not `TTomlFactoryClass`) since the factory base class lands in Phase 5. Same for `TomlItemFactoryAttribute`, `TomlSerializeAttribute`, `TomlDeserializeAttribute`, and `ITomlMapperConfig.RegisterSerializer` / `RegisterFactory`. This is intentional and consistent across the plan; Phase 5 will narrow these.
- Visibility uses `TTomlVisibilityKind` (single element) and `TTomlVisibility` (set). The RTTI helper `VisibilityFromRtti` translates `System.Rtti.TMemberVisibility` to `TTomlVisibilityKind`. Each call site uses the right one.
- `ApplyCase` and the seven `Pascal*` / `*ToPascal` helpers are declared in Task 6 and referenced in Task 8's `ComputeKey`.

No issues found.
