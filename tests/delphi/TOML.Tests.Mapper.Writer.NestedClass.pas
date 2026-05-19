unit TOML.Tests.Mapper.Writer.NestedClass;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper;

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
  TWriterNestedClassTests = class
  public
    [Test] procedure NestedClass_EmittedAsSubTable;
    [Test] procedure NestedNil_OmittedByDefaultIncludeMode;
  end;

implementation

constructor TAppCfg.Create;
begin
  inherited Create;
  Database := TDbSettings.Create;
end;

destructor TAppCfg.Destroy;
begin
  Database.Free;
  inherited;
end;

procedure TWriterNestedClassTests.NestedClass_EmittedAsSubTable;
var
  Cfg: TAppCfg;
  Tbl: TTOMLTable;
  Sub: TTOMLValue;
  HostVal, PortVal: TTOMLValue;
begin
  Cfg := TAppCfg.Create;
  try
    Cfg.AppName       := 'demo';
    Cfg.Database.Host := 'localhost';
    Cfg.Database.Port := 5432;
    Tbl := TTomlMapper.ObjectToToml(Cfg);
    try
      Assert.IsTrue(Tbl.TryGetValue('database', Sub));
      Assert.IsTrue(Sub is TTOMLTable);
      Assert.IsTrue(TTOMLTable(Sub).TryGetValue('host', HostVal));
      Assert.AreEqual('localhost', TTOMLString(HostVal).Value);
      Assert.IsTrue(TTOMLTable(Sub).TryGetValue('port', PortVal));
      Assert.AreEqual<Int64>(5432, TTOMLInteger(PortVal).Value);
    finally
      Tbl.Free;
    end;
  finally
    Cfg.Free;
  end;
end;

procedure TWriterNestedClassTests.NestedNil_OmittedByDefaultIncludeMode;
var
  Cfg: TAppCfg;
  Tbl: TTOMLTable;
  Sub: TTOMLValue;
begin
  Cfg := TAppCfg.Create;
  try
    Cfg.AppName := 'demo';
    Cfg.Database.Free;
    Cfg.Database := nil;
    Tbl := TTomlMapper.ObjectToToml(Cfg);
    try
      Assert.IsFalse(Tbl.TryGetValue('database', Sub));
    finally
      Tbl.Free;
    end;
  finally
    Cfg.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterNestedClassTests);

end.
