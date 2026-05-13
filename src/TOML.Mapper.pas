{*******************************************************************************
  Unit Name: TOML.Mapper
  Purpose:   Public façade for the TOML object mapper. Exposes TTomlMapper
             with class methods for object<->TOML conversion. Owns a shared
             TTomlRttiCache used across calls.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper;

interface

uses
  System.SysUtils,
  System.Classes,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Config,
  TOML.Mapper.RTTI,
  TOML.Mapper.Writer;

type
  TTomlMapper = class
  strict private
    class var FCache: TTomlRttiCache;
    class function Cache: TTomlRttiCache; static;
  public
    class destructor Destroy;

    /// <summary>Serialize AObject to a fresh TTOMLTable.</summary>
    class function ObjectToToml(AObject: TObject;
                                AConfig: ITomlMapperConfig = nil): TTOMLTable;
    /// <summary>Serialize AObject to a TOML-formatted string.</summary>
    class function ObjectToTomlString(AObject: TObject;
                                      AConfig: ITomlMapperConfig = nil): string;
    /// <summary>Serialize AObject to a TOML file. Returns True on success.</summary>
    class function ObjectToTomlFile(AObject: TObject;
                                    const AFileName: string;
                                    AConfig: ITomlMapperConfig = nil): Boolean;
  end;

implementation

uses
  TOML.Serializer;

class function TTomlMapper.Cache: TTomlRttiCache;
begin
  if FCache = nil then
    FCache := TTomlRttiCache.Create;
  Result := FCache;
end;

class destructor TTomlMapper.Destroy;
begin
  FreeAndNil(FCache);
end;

class function TTomlMapper.ObjectToToml(AObject: TObject;
  AConfig: ITomlMapperConfig): TTOMLTable;
var
  Writer: TTomlWriter;
  Config: ITomlMapperConfig;
begin
  if AConfig <> nil then
    Config := AConfig
  else
    Config := TTomlMapperConfig.Default;
  Writer := TTomlWriter.Create;
  try
    Result := Writer.WriteObject(AObject, Config, Cache);
  finally
    Writer.Free;
  end;
end;

class function TTomlMapper.ObjectToTomlString(AObject: TObject;
  AConfig: ITomlMapperConfig): string;
var
  Table: TTOMLTable;
begin
  Table := ObjectToToml(AObject, AConfig);
  try
    Result := TOML.Serializer.SerializeTOML(Table);
  finally
    Table.Free;
  end;
end;

class function TTomlMapper.ObjectToTomlFile(AObject: TObject;
  const AFileName: string; AConfig: ITomlMapperConfig): Boolean;
var
  Table: TTOMLTable;
begin
  Table := ObjectToToml(AObject, AConfig);
  try
    Result := TOML.Serializer.SerializeTOMLToFile(Table, AFileName);
  finally
    Table.Free;
  end;
end;

end.
