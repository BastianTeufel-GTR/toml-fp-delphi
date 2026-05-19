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
  TOML.Mapper.Writer,
  TOML.Mapper.Reader;

type
  TTomlMapper = class
  strict private
    class var FCache: TTomlRttiCache;
    class var FLastErrors: ITomlMapperErrors;
    class function Cache: TTomlRttiCache; static;
  public
    class destructor Destroy;
    /// <summary>Returns the error collector from the most recent deserialization call.
    ///   Non-nil when ErrorMode = temCollect was used; nil otherwise.</summary>
    class function GetLastErrors: ITomlMapperErrors; static;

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

    {-- Read entry points --}

    /// <summary>Deserialize ATable into a new instance of T.</summary>
    class function TomlToObject<T: class, constructor>(ATable: TTOMLTable;
      AConfig: ITomlMapperConfig = nil): T; overload; static;
    /// <summary>Parse ATomlText and deserialize into a new instance of T.</summary>
    class function TomlToObject<T: class, constructor>(const ATomlText: string;
      AConfig: ITomlMapperConfig = nil): T; overload; static;
    /// <summary>Parse a TOML file and deserialize into a new instance of T.</summary>
    class function TomlFileToObject<T: class, constructor>(
      const AFileName: string;
      AConfig: ITomlMapperConfig = nil): T; static;
    /// <summary>Populate AObject from ATable in-place.</summary>
    class procedure PopulateFromToml(AObject: TObject; ATable: TTOMLTable;
      AConfig: ITomlMapperConfig = nil); static;
    /// <summary>Populate AObject from a TOML file in-place.</summary>
    class procedure PopulateFromTomlFile(AObject: TObject;
      const AFileName: string;
      AConfig: ITomlMapperConfig = nil); static;
  end;

implementation

uses
  TOML.Serializer,
  TOML.Parser;

class function TTomlMapper.Cache: TTomlRttiCache;
begin
  if FCache = nil then
    FCache := TTomlRttiCache.Create;
  Result := FCache;
end;

class function TTomlMapper.GetLastErrors: ITomlMapperErrors;
begin
  Result := FLastErrors;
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
    try
      Result := Writer.WriteObject(AObject, Config, Cache);
      FLastErrors := Writer.GetErrors;
    except
      FLastErrors := Writer.GetErrors;
      raise;
    end;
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

class procedure TTomlMapper.PopulateFromToml(AObject: TObject;
  ATable: TTOMLTable; AConfig: ITomlMapperConfig);
var
  Reader: TTomlReader;
  Config: ITomlMapperConfig;
begin
  if AConfig <> nil then
    Config := AConfig
  else
    Config := TTomlMapperConfig.Default;
  Reader := TTomlReader.Create;
  try
    try
      Reader.PopulateObject(AObject, ATable, Config, Cache);
      FLastErrors := Reader.GetErrors;
    except
      FLastErrors := Reader.GetErrors;
      raise;
    end;
  finally
    Reader.Free;
  end;
end;

class procedure TTomlMapper.PopulateFromTomlFile(AObject: TObject;
  const AFileName: string; AConfig: ITomlMapperConfig);
var
  Table: TTOMLTable;
begin
  Table := TOML.Parser.ParseTOMLFile(AFileName);
  try
    PopulateFromToml(AObject, Table, AConfig);
  finally
    Table.Free;
  end;
end;

class function TTomlMapper.TomlToObject<T>(ATable: TTOMLTable;
  AConfig: ITomlMapperConfig): T;
begin
  Result := T.Create;
  try
    PopulateFromToml(Result, ATable, AConfig);
  except
    Result.Free;
    raise;
  end;
end;

class function TTomlMapper.TomlToObject<T>(const ATomlText: string;
  AConfig: ITomlMapperConfig): T;
var
  Table: TTOMLTable;
begin
  Table := TOML.Parser.ParseTOMLString(ATomlText);
  try
    Result := TomlToObject<T>(Table, AConfig);
  finally
    Table.Free;
  end;
end;

class function TTomlMapper.TomlFileToObject<T>(const AFileName: string;
  AConfig: ITomlMapperConfig): T;
var
  Table: TTOMLTable;
begin
  Table := TOML.Parser.ParseTOMLFile(AFileName);
  try
    Result := TomlToObject<T>(Table, AConfig);
  finally
    Table.Free;
  end;
end;

end.
