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
