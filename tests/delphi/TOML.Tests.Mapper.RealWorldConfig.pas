{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.RealWorldConfig
  Purpose:   End-to-end real-world configuration round-trip covering every
             Phase 4 feature: nested classes, list of classes, dict, record,
             comments, and enum.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.RealWorldConfig;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.TypInfo,
  System.Generics.Collections,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes;

type
  { Enum used solely in this fixture to avoid name collision with RoundTrip. }
  TRwLogLevel = (rwllDebug, rwllInfo, rwllWarn, rwllError);

  TRwPoint = record
    X: Integer;
    Y: Integer;
  end;

  TRwServerCfg = class
  public
    Host: string;
    Port: Integer;
  end;

  TRwDatabaseCfg = class
  public
    Driver: string;
    Dsn:    string;
    [TomlComment('Connection pool size at boot')]
    PoolSize: Integer;
  end;

  TRwAppConfig = class
  public
    [TomlComment('Real-world demo configuration')]
    AppName:  string;
    LogLevel: TRwLogLevel;
    Database: TRwDatabaseCfg;
    Servers:  TObjectList<TRwServerCfg>;
    Origin:   TRwPoint;
    Limits:   TDictionary<string, Integer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TRealWorldConfigTests = class
  public
    [Test] procedure RoundTripsAllPhase4Features;
  end;

implementation

{ TRwAppConfig }

constructor TRwAppConfig.Create;
begin
  inherited;
  Database := TRwDatabaseCfg.Create;
  Servers  := TObjectList<TRwServerCfg>.Create(True);
  Limits   := TDictionary<string, Integer>.Create;
end;

destructor TRwAppConfig.Destroy;
begin
  Database.Free;
  Servers.Free;
  Limits.Free;
  inherited;
end;

{ TRealWorldConfigTests }

procedure TRealWorldConfigTests.RoundTripsAllPhase4Features;
var
  Src, Dst: TRwAppConfig;
  Toml:     string;
  S:        TRwServerCfg;
begin
  Src := TRwAppConfig.Create;
  try
    Src.AppName           := 'real-world';
    Src.LogLevel          := rwllInfo;
    Src.Database.Driver   := 'pg';
    Src.Database.Dsn      := 'host=db';
    Src.Database.PoolSize := 10;

    S := TRwServerCfg.Create; S.Host := 'a'; S.Port := 1;
    Src.Servers.Add(S);
    S := TRwServerCfg.Create; S.Host := 'b'; S.Port := 2;
    Src.Servers.Add(S);

    Src.Origin.X := 100;
    Src.Origin.Y := 200;

    Src.Limits.Add('cpu', 4);
    Src.Limits.Add('mem', 16);

    Toml := TTomlMapper.ObjectToTomlString(Src);

    Dst := TTomlMapper.TomlToObject<TRwAppConfig>(Toml);
    try
      Assert.AreEqual('real-world', Dst.AppName, 'AppName');
      Assert.IsTrue(Dst.LogLevel = rwllInfo, 'LogLevel mismatch');
      Assert.AreEqual('pg', Dst.Database.Driver, 'Database.Driver');
      Assert.AreEqual<Int64>(10, Dst.Database.PoolSize, 'Database.PoolSize');
      Assert.AreEqual<Int64>(2, Dst.Servers.Count, 'Servers.Count');
      Assert.AreEqual('b', Dst.Servers[1].Host, 'Servers[1].Host');
      Assert.AreEqual<Int64>(100, Dst.Origin.X, 'Origin.X');
      Assert.AreEqual<Int64>(4, Dst.Limits['cpu'], 'Limits[cpu]');
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRealWorldConfigTests);

end.
