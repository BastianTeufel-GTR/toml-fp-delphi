{*******************************************************************************
  Unit Name: TOML.Mapper.Types
  Purpose:   Foundation types for the TOML object mapper: enums, exception
             classes, error-collector interface, the case-converter function
             reference type, and abstract base classes for custom serializers
             and factories. No dependencies on other mapper units (the
             ITomlMapperConfig reference is forward-declared only).

  Copyright (c) 1984-2026 GTR mbH

  Dependencies:
    - System.SysUtils
    - System.Classes
    - System.Rtti
    - System.TypInfo
    - TOML.Types
*******************************************************************************}
unit TOML.Mapper.Types;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  System.TypInfo,
  TOML.Types;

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
    FInnerException: Exception;
  public
    constructor Create(const AMessage, APath: string); overload;
    constructor Create(const AMessage, APath: string;
                       AInnerException: Exception); overload;
    property Path: string read FPath;
    property InnerException: Exception read FInnerException;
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

  TTomlCustomSerializer = class;

  /// <summary>Context passed to a custom serializer during object-to-TOML conversion.
  ///   GetConfig returns IInterface; callers in TOML.Mapper.Config cast to ITomlMapperConfig.</summary>
  ITomlSerializerContext = interface
    ['{C0D11CE0-1111-4001-8000-DE51EE111101}']
    // Returns ITomlMapperConfig; typed as IInterface to avoid a circular unit dependency.
    function GetConfig: IInterface;
    function WriteValue(const AValue: TValue): TTOMLValue;
    procedure LogError(const AMessage: string);
  end;

  /// <summary>Context passed to a custom serializer during TOML-to-object conversion.
  ///   GetConfig returns IInterface; callers in TOML.Mapper.Config cast to ITomlMapperConfig.</summary>
  ITomlDeserializerContext = interface
    ['{C0D11CE0-1111-4001-8000-DE51EE111102}']
    // Returns ITomlMapperConfig; typed as IInterface to avoid a circular unit dependency.
    function GetConfig: IInterface;
    function ReadValue(AToml: TTOMLValue; ARttiType: TRttiType;
                       const AData: TValue): TValue;
    procedure LogError(const AMessage: string);
  end;

  /// <summary>Abstract base for user-supplied serializers. Subclasses implement
  ///   GetTargetInfo (the PTypeInfo handled) and the Serialize/Deserialize methods.</summary>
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

  /// <summary>Abstract base for factories that build instances of polymorphic class members.</summary>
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

{ Path-building helpers used by Reader/Writer in later phases. Exposed here
  because the exception's structured Path lives in this unit. }

/// <summary>Concatenate a parent path with a member name. Empty parent yields the name unchanged.</summary>
function JoinPath(const AParent, AMember: string): string;

/// <summary>Append an array index to a path: "items" + 3 -> "items[3]".</summary>
function IndexPath(const AParent: string; AIndex: Integer): string;

implementation

{ TTomlCustomSerializer }

class function TTomlCustomSerializer.CanHandle(AType: PTypeInfo): Boolean;
begin
  Result := AType = GetTargetInfo;
end;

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
  FInnerException := AInnerException;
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
