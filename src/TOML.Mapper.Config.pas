{*******************************************************************************
  Unit Name: TOML.Mapper.Config
  Purpose:   ITomlMapperConfig interface and TTomlMapperConfig class
             implementing every setter and the eight presets defined in spec
             section 5.

  Copyright (c) 1984-2026 GTR mbH

  Description:
    Provides a fluent-interface configuration object for the TOML object
    mapper. The config is mutable; per-type rules and serializer/factory
    registry side-effects are stubbed for Phase 1 - setters store the values
    so later phases can read them back.

  Dependencies:
    - System.SysUtils
    - System.Classes
    - System.Generics.Collections
    - TOML.Mapper.Types

  Usage Example:
    var
      Cfg: ITomlMapperConfig;
    begin
      Cfg := TTomlMapperConfig.Default
        .SetIgnoreUnknownKeys(False)
        .SetMemberCase(tmcCamel);
    end;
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

  /// <summary>Per-type override rules. Phase 1 stub - setters only; registry side-effects land in Phase 5.</summary>
  ITomlMapperConfigType = interface
    ['{1B3F0E8B-78A1-4FCE-9F6A-7F2DDA3C4012}']
    /// <summary>Returns the parent config after applying per-type overrides.</summary>
    function ApplyConfig: ITomlMapperConfig;
  end;

  /// <summary>
  /// Fluent configuration interface for the TOML object mapper.
  /// All setters return Self so calls can be chained.
  /// </summary>
  ITomlMapperConfig = interface
    ['{E4B3B5E4-2D87-4B7C-A2AA-2DAA7E1F1A11}']
    { member selection }
    /// <summary>Sets which RTTI members the mapper considers.</summary>
    function SetMembersSet(AValue: TTomlMembersSet): ITomlMapperConfig;
    /// <summary>Sets the visibility levels accepted by the mapper.</summary>
    function SetVisibility(AValue: TTomlVisibility): ITomlMapperConfig;
    /// <summary>When True the mapper strips a leading 'F' from field names.</summary>
    function SetIgnoreFieldPrefix(AValue: Boolean): ITomlMapperConfig;
    /// <summary>Replace the ignored-member list. Names are matched against the
    ///   computed TOML key (after case conversion), NOT the Pascal identifier.
    ///   E.g. with MemberCase = tmcSnake, pass 'user_name' to ignore UserName.</summary>
    function SetIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
    /// <summary>Appends AList to the existing ignored-member list.</summary>
    function AddIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;

    { naming }
    /// <summary>Sets the member-name casing strategy.</summary>
    function SetMemberCase(AValue: TTomlMemberCase): ITomlMapperConfig;
    /// <summary>Sets a custom casing function (implies tmcCustom).</summary>
    function SetMemberCustomCase(AValue: TCaseFunc): ITomlMapperConfig;

    { numbers / dates / enums }
    /// <summary>When True enums are serialized as integers instead of strings.</summary>
    function SetEnumAsInt(AValue: Boolean): ITomlMapperConfig;
    /// <summary>Sets the default TOML datetime kind emitted for TDateTime members.</summary>
    function SetDefaultDateTimeKind(AValue: TTomlDateTimeKind): ITomlMapperConfig;
    /// <summary>When True dates are adjusted to UTC before writing.</summary>
    function SetUseUTCDate(AValue: Boolean): ITomlMapperConfig;

    { write shape }
    /// <summary>Sets when a member value is included in the TOML output.</summary>
    function SetDefaultIncludeMode(AValue: TTomlIncludeMode): ITomlMapperConfig;
    /// <summary>Tables with <= N scalar leaves are emitted inline ({a=1,b=2}).
    ///   0 disables inline-emission entirely. Phase 2 honors this setting; the
    ///   default is 0.</summary>
    function SetInlineThreshold(AValue: Integer): ITomlMapperConfig;
    /// <summary>When True attribute-sourced comments are emitted.</summary>
    function SetEmitComments(AValue: Boolean): ITomlMapperConfig;
    /// <summary>When True the output is indented for human readability.</summary>
    function SetPrettyPrint(AValue: Boolean): ITomlMapperConfig;

    { read shape }
    /// <summary>When True nil object references are created automatically during deserialization.</summary>
    function SetAutoCreate(AValue: Boolean): ITomlMapperConfig;
    /// <summary>When True a TOML type mismatch raises an error instead of coercing.</summary>
    function SetStrictTypes(AValue: Boolean): ITomlMapperConfig;
    /// <summary>When True keys present in TOML but absent from the target type are silently ignored.</summary>
    function SetIgnoreUnknownKeys(AValue: Boolean): ITomlMapperConfig;

    { errors }
    /// <summary>Sets the error-handling policy (raise vs. collect).</summary>
    function SetErrorMode(AValue: TTomlErrorMode): ITomlMapperConfig;
    /// <summary>Convenience: True maps to temRaise, False maps to temCollect.</summary>
    function SetRaiseExceptions(AValue: Boolean): ITomlMapperConfig;

    { extensibility - registry side-effects land in Phase 5; setters store the
      class references so later phases can read them back }
    /// <summary>Registers a custom serializer class. Phase 5 activates the registry entry.</summary>
    function RegisterSerializer(AClass: TClass): ITomlMapperConfig;
    /// <summary>Registers a custom factory class. Phase 5 activates the registry entry.</summary>
    function RegisterFactory(AClass: TClass): ITomlMapperConfig;
    /// <summary>Returns the list of registered serializer class references.</summary>
    function GetSerializers: TArray<TClass>;
    /// <summary>Returns the list of registered factory class references.</summary>
    function GetFactories: TArray<TClass>;

    { getters used by RTTI cache and later phases }
    /// <summary>Returns the current member-set policy.</summary>
    function GetMembersSet: TTomlMembersSet;
    /// <summary>Returns the current visibility filter.</summary>
    function GetVisibility: TTomlVisibility;
    /// <summary>Returns whether the leading field-prefix ('F') is stripped.</summary>
    function GetIgnoreFieldPrefix: Boolean;
    /// <summary>Returns a copy of the ignored-member list.</summary>
    function GetIgnoreMembers: TArray<string>;
    /// <summary>Returns the active member-name casing strategy.</summary>
    function GetMemberCase: TTomlMemberCase;
    /// <summary>Returns the custom casing function, or nil.</summary>
    function GetMemberCustomCase: TCaseFunc;
    /// <summary>Returns whether enums are serialized as integers.</summary>
    function GetEnumAsInt: Boolean;
    /// <summary>Returns the default datetime kind for TDateTime members.</summary>
    function GetDefaultDateTimeKind: TTomlDateTimeKind;
    /// <summary>Returns whether dates are adjusted to UTC before writing.</summary>
    function GetUseUTCDate: Boolean;
    /// <summary>Returns the include-mode policy for member values.</summary>
    function GetDefaultIncludeMode: TTomlIncludeMode;
    /// <summary>Returns the inline-style cardinality threshold.</summary>
    function GetInlineThreshold: Integer;
    /// <summary>Returns whether attribute-sourced comments are emitted.</summary>
    function GetEmitComments: Boolean;
    /// <summary>Returns whether output is indented.</summary>
    function GetPrettyPrint: Boolean;
    /// <summary>Returns whether nil object references are auto-created.</summary>
    function GetAutoCreate: Boolean;
    /// <summary>Returns whether type mismatches raise errors instead of coercing.</summary>
    function GetStrictTypes: Boolean;
    /// <summary>Returns whether unknown TOML keys are silently ignored.</summary>
    function GetIgnoreUnknownKeys: Boolean;
    /// <summary>Returns the active error-handling policy.</summary>
    function GetErrorMode: TTomlErrorMode;
    /// <summary>Returns a copy of the registered serializer class list.</summary>
    function GetRegisteredSerializers: TArray<TClass>;
    /// <summary>Returns a copy of the registered factory class list.</summary>
    function GetRegisteredFactories: TArray<TClass>;
  end;

  /// <summary>
  /// Concrete implementation of ITomlMapperConfig.
  /// Use the class-function presets as starting points, then chain setters
  /// to override individual settings.
  /// </summary>
  TTomlMapperConfig = class(TInterfacedObject, ITomlMapperConfig)
  private
    FMembersSet:          TTomlMembersSet;
    FVisibility:          TTomlVisibility;
    FIgnoreFieldPrefix:   Boolean;
    FIgnoreMembers:       TArray<string>;
    FMemberCase:          TTomlMemberCase;
    FMemberCustomCase:    TCaseFunc;
    FEnumAsInt:           Boolean;
    FDefaultDateTimeKind: TTomlDateTimeKind;
    FUseUTCDate:          Boolean;
    FDefaultIncludeMode:  TTomlIncludeMode;
    FInlineThreshold:     Integer;
    FEmitComments:        Boolean;
    FPrettyPrint:         Boolean;
    FAutoCreate:          Boolean;
    FStrictTypes:         Boolean;
    FIgnoreUnknownKeys:   Boolean;
    FErrorMode:           TTomlErrorMode;
    FSerializers:         TArray<TClass>;
    FFactories:           TArray<TClass>;
  public
    /// <summary>Creates a config instance with the Default preset values.</summary>
    constructor Create;

    { ITomlMapperConfig setters }
    function SetMembersSet(AValue: TTomlMembersSet): ITomlMapperConfig;
    function SetVisibility(AValue: TTomlVisibility): ITomlMapperConfig;
    function SetIgnoreFieldPrefix(AValue: Boolean): ITomlMapperConfig;
    /// <summary>Replace the ignored-member list. Names are matched against the
    ///   computed TOML key (after case conversion), NOT the Pascal identifier.
    ///   E.g. with MemberCase = tmcSnake, pass 'user_name' to ignore UserName.</summary>
    function SetIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
    function AddIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
    function SetMemberCase(AValue: TTomlMemberCase): ITomlMapperConfig;
    function SetMemberCustomCase(AValue: TCaseFunc): ITomlMapperConfig;
    function SetEnumAsInt(AValue: Boolean): ITomlMapperConfig;
    function SetDefaultDateTimeKind(AValue: TTomlDateTimeKind): ITomlMapperConfig;
    function SetUseUTCDate(AValue: Boolean): ITomlMapperConfig;
    function SetDefaultIncludeMode(AValue: TTomlIncludeMode): ITomlMapperConfig;
    /// <summary>Tables with <= N scalar leaves are emitted inline ({a=1,b=2}).
    ///   0 disables inline-emission entirely. Phase 2 honors this setting; the
    ///   default is 0.</summary>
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
    function GetSerializers: TArray<TClass>;
    function GetFactories: TArray<TClass>;

    { ITomlMapperConfig getters }
    function GetMembersSet: TTomlMembersSet;
    function GetVisibility: TTomlVisibility;
    function GetIgnoreFieldPrefix: Boolean;
    function GetIgnoreMembers: TArray<string>;
    function GetMemberCase: TTomlMemberCase;
    function GetMemberCustomCase: TCaseFunc;
    function GetEnumAsInt: Boolean;
    function GetDefaultDateTimeKind: TTomlDateTimeKind;
    function GetUseUTCDate: Boolean;
    function GetDefaultIncludeMode: TTomlIncludeMode;
    function GetInlineThreshold: Integer;
    function GetEmitComments: Boolean;
    function GetPrettyPrint: Boolean;
    function GetAutoCreate: Boolean;
    function GetStrictTypes: Boolean;
    function GetIgnoreUnknownKeys: Boolean;
    function GetErrorMode: TTomlErrorMode;
    function GetRegisteredSerializers: TArray<TClass>;
    function GetRegisteredFactories: TArray<TClass>;

    { presets - always fully-qualified at call sites to avoid 'Default' keyword ambiguity }
    /// <summary>Returns a config with the standard default settings (snake_case, public+published, raise on error).</summary>
    class function Default: ITomlMapperConfig; static;
    /// <summary>Returns a config identical to Default (snake_case naming).</summary>
    class function Snake: ITomlMapperConfig; static;
    /// <summary>Returns a config with strict type checking and no unknown-key tolerance.</summary>
    class function Strict: ITomlMapperConfig; static;
    /// <summary>Returns a config optimised for compact output (inline tables, no pretty-print).</summary>
    class function Compact: ITomlMapperConfig; static;
    /// <summary>Returns a config preserving PascalCase member names as-is.</summary>
    class function Pascal: ITomlMapperConfig; static;
    /// <summary>Returns a config that converts member names to camelCase.</summary>
    class function Camel: ITomlMapperConfig; static;
    /// <summary>Returns a config that converts member names to kebab-case.</summary>
    class function Kebab: ITomlMapperConfig; static;
    /// <summary>Returns a config that converts member names to SCREAMING_SNAKE_CASE.</summary>
    class function ScreamingSnake: ITomlMapperConfig; static;
  end;

implementation

uses
  TOML.Mapper.Serializers.RTL;

{ TTomlMapperConfig }

constructor TTomlMapperConfig.Create;
begin
  inherited Create;
  FMembersSet          := tmsStandardProperties;
  FVisibility          := [mvPublic, mvPublished];
  FIgnoreFieldPrefix   := True;
  FIgnoreMembers       := nil;
  FMemberCase          := tmcSnake;
  FMemberCustomCase    := nil;
  FEnumAsInt           := False;
  FDefaultDateTimeKind := tdkLocalDateTime;
  FUseUTCDate          := False;
  FDefaultIncludeMode  := timNotDefault;
  FInlineThreshold     := 0;
  FEmitComments        := True;
  FPrettyPrint         := True;
  FAutoCreate          := True;
  FStrictTypes         := False;
  FIgnoreUnknownKeys   := True;
  FErrorMode           := temRaise;
end;

{ Setters }

function TTomlMapperConfig.SetMembersSet(AValue: TTomlMembersSet): ITomlMapperConfig;
begin
  FMembersSet := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetVisibility(AValue: TTomlVisibility): ITomlMapperConfig;
begin
  FVisibility := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetIgnoreFieldPrefix(AValue: Boolean): ITomlMapperConfig;
begin
  FIgnoreFieldPrefix := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
begin
  FIgnoreMembers := Copy(AList);
  Result := Self;
end;

function TTomlMapperConfig.AddIgnoreMembers(const AList: TArray<string>): ITomlMapperConfig;
begin
  FIgnoreMembers := FIgnoreMembers + AList;
  Result := Self;
end;

function TTomlMapperConfig.SetMemberCase(AValue: TTomlMemberCase): ITomlMapperConfig;
begin
  FMemberCase := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetMemberCustomCase(AValue: TCaseFunc): ITomlMapperConfig;
begin
  FMemberCustomCase := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetEnumAsInt(AValue: Boolean): ITomlMapperConfig;
begin
  FEnumAsInt := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetDefaultDateTimeKind(AValue: TTomlDateTimeKind): ITomlMapperConfig;
begin
  FDefaultDateTimeKind := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetUseUTCDate(AValue: Boolean): ITomlMapperConfig;
begin
  FUseUTCDate := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetDefaultIncludeMode(AValue: TTomlIncludeMode): ITomlMapperConfig;
begin
  FDefaultIncludeMode := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetInlineThreshold(AValue: Integer): ITomlMapperConfig;
begin
  FInlineThreshold := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetEmitComments(AValue: Boolean): ITomlMapperConfig;
begin
  FEmitComments := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetPrettyPrint(AValue: Boolean): ITomlMapperConfig;
begin
  FPrettyPrint := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetAutoCreate(AValue: Boolean): ITomlMapperConfig;
begin
  FAutoCreate := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetStrictTypes(AValue: Boolean): ITomlMapperConfig;
begin
  FStrictTypes := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetIgnoreUnknownKeys(AValue: Boolean): ITomlMapperConfig;
begin
  FIgnoreUnknownKeys := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetErrorMode(AValue: TTomlErrorMode): ITomlMapperConfig;
begin
  FErrorMode := AValue;
  Result := Self;
end;

function TTomlMapperConfig.SetRaiseExceptions(AValue: Boolean): ITomlMapperConfig;
begin
  if AValue then
    FErrorMode := temRaise
  else
    FErrorMode := temCollect;
  Result := Self;
end;

function TTomlMapperConfig.RegisterSerializer(AClass: TClass): ITomlMapperConfig;
begin
  FSerializers := FSerializers + [AClass];
  Result := Self;
end;

function TTomlMapperConfig.RegisterFactory(AClass: TClass): ITomlMapperConfig;
begin
  FFactories := FFactories + [AClass];
  Result := Self;
end;

function TTomlMapperConfig.GetSerializers: TArray<TClass>;
begin
  Result := FSerializers;
end;

function TTomlMapperConfig.GetFactories: TArray<TClass>;
begin
  Result := FFactories;
end;

{ Getters }

function TTomlMapperConfig.GetMembersSet: TTomlMembersSet;
begin
  Result := FMembersSet;
end;

function TTomlMapperConfig.GetVisibility: TTomlVisibility;
begin
  Result := FVisibility;
end;

function TTomlMapperConfig.GetIgnoreFieldPrefix: Boolean;
begin
  Result := FIgnoreFieldPrefix;
end;

function TTomlMapperConfig.GetIgnoreMembers: TArray<string>;
begin
  Result := Copy(FIgnoreMembers);
end;

function TTomlMapperConfig.GetMemberCase: TTomlMemberCase;
begin
  Result := FMemberCase;
end;

function TTomlMapperConfig.GetMemberCustomCase: TCaseFunc;
begin
  Result := FMemberCustomCase;
end;

function TTomlMapperConfig.GetEnumAsInt: Boolean;
begin
  Result := FEnumAsInt;
end;

function TTomlMapperConfig.GetDefaultDateTimeKind: TTomlDateTimeKind;
begin
  Result := FDefaultDateTimeKind;
end;

function TTomlMapperConfig.GetUseUTCDate: Boolean;
begin
  Result := FUseUTCDate;
end;

function TTomlMapperConfig.GetDefaultIncludeMode: TTomlIncludeMode;
begin
  Result := FDefaultIncludeMode;
end;

function TTomlMapperConfig.GetInlineThreshold: Integer;
begin
  Result := FInlineThreshold;
end;

function TTomlMapperConfig.GetEmitComments: Boolean;
begin
  Result := FEmitComments;
end;

function TTomlMapperConfig.GetPrettyPrint: Boolean;
begin
  Result := FPrettyPrint;
end;

function TTomlMapperConfig.GetAutoCreate: Boolean;
begin
  Result := FAutoCreate;
end;

function TTomlMapperConfig.GetStrictTypes: Boolean;
begin
  Result := FStrictTypes;
end;

function TTomlMapperConfig.GetIgnoreUnknownKeys: Boolean;
begin
  Result := FIgnoreUnknownKeys;
end;

function TTomlMapperConfig.GetErrorMode: TTomlErrorMode;
begin
  Result := FErrorMode;
end;

function TTomlMapperConfig.GetRegisteredSerializers: TArray<TClass>;
begin
  Result := Copy(FSerializers);
end;

function TTomlMapperConfig.GetRegisteredFactories: TArray<TClass>;
begin
  Result := Copy(FFactories);
end;

{ Presets }

class function TTomlMapperConfig.Default: ITomlMapperConfig;
var
  Cfg: ITomlMapperConfig;
begin
  { Constructor defaults already match the Default preset }
  Cfg := TTomlMapperConfig.Create;
  Cfg.RegisterSerializer(TTomlStringListSerializer);
  Cfg.RegisterSerializer(TTomlGuidSerializer);
  Cfg.RegisterSerializer(TTomlBytesSerializer);
  Cfg.RegisterSerializer(TTomlTomlValueSerializer);
  Result := Cfg;
end;

class function TTomlMapperConfig.Snake: ITomlMapperConfig;
begin
  { Snake is identical to Default - both use tmcSnake }
  Result := TTomlMapperConfig.Default;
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
