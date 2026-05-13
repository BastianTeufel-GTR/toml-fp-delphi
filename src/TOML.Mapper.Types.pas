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
