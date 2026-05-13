unit TOML.Tests.Mapper.Reader.NestedClass;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Config,
  TOML.Mapper.Types;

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
