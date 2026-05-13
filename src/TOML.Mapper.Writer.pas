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
  strict private
    /// <summary>Build enumeration options from the supplied config interface.</summary>
    function OptionsFromConfig(AConfig: ITomlMapperConfig): TTomlEnumerationOptions;
    /// <summary>Convert a TValue holding any integer kind to a TTOMLInteger.
    /// Raises ETomlMapperException if a UInt64 exceeds Int64.MaxValue.</summary>
    function MakeIntegerValue(const AValue: TValue;
                              const APath: string): TTOMLValue;
    /// <summary>Dispatch a member TValue to the appropriate TTOMLValue factory.</summary>
    function MakeMemberValue(const AValue: TValue;
                             const AMember: TTomlMemberDescriptor;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TTOMLValue;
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

{ TTomlWriter }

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

function TTomlWriter.MakeMemberValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
begin
  case AValue.Kind of
    tkInteger, tkInt64:
      Result := MakeIntegerValue(AValue, APath);
  else
    raise ETomlMapperException.Create(
      'Unsupported member kind for ' + AMember.RawName +
      ' (' + IntToStr(Ord(AValue.Kind)) + ')', APath);
  end;
end;

function TTomlWriter.WriteObject(AObject: TObject;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache): TTOMLTable;
var
  Opts:    TTomlEnumerationOptions;
  Members: TArray<TTomlMemberDescriptor>;
  Member:  TTomlMemberDescriptor;
  V:       TValue;
  Value:   TTOMLValue;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('ObjectToToml: AObject is nil', '');
  Result := TTOMLTable.Create;
  try
    Opts    := OptionsFromConfig(AConfig);
    Members := ACache.GetMembers(AObject.ClassInfo, Opts);
    for Member in Members do
    begin
      if Member.RttiField <> nil then
        V := Member.RttiField.GetValue(AObject)
      else
        V := Member.RttiProp.GetValue(AObject);
      Value := MakeMemberValue(V, Member, AConfig, Member.Key);
      Result.Add(Member.Key, Value);
    end;
  except
    Result.Free;
    raise;
  end;
end;

end.
