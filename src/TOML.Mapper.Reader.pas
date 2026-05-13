{*******************************************************************************
  Unit Name: TOML.Mapper.Reader
  Purpose:   Walk a TTOMLTable and populate the public fields/properties of a
             Pascal class via RTTI. Phase 3 covers scalars, enums, datetime,
             arrays of primitives, and flat classes. Phase 4 extends to nested
             classes and class-typed containers.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Reader;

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
  TTomlReader = class
  public
    procedure PopulateObject(AObject: TObject;
                             ATable: TTOMLTable;
                             AConfig: ITomlMapperConfig;
                             ACache: TTomlRttiCache);
  end;

implementation

procedure TTomlReader.PopulateObject(AObject: TObject;
  ATable: TTOMLTable; AConfig: ITomlMapperConfig;
  ACache: TTomlRttiCache);
begin
  if AObject = nil then
    raise ETomlMapperException.Create('PopulateFromToml: AObject is nil', '');
  if ATable = nil then
    raise ETomlMapperException.Create('PopulateFromToml: ATable is nil', '');
  { Phase 3 grows this method incrementally per task. }
end;

end.
