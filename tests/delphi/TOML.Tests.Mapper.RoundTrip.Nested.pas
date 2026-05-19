{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.RoundTrip.Nested
  Purpose:   End-to-end round-trip integration tests for the TOML object mapper.
             Builds an object graph, serializes it to TOML, deserializes back
             into a fresh instance, and asserts equality. Catches any seam
             between writer and reader that isolated unit tests would miss.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.RoundTrip.Nested;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.Variants,
  System.DateUtils,
  DUnitX.TestFramework,
  TOML,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes;

type
  /// <summary>Primitive bag used by the scalar-only round-trip test.</summary>
  TPrimBag = class
  public
    I:   Integer;
    I64: Int64;
    F:   Double;
    S:   string;
    B:   Boolean;
    D:   TDateTime;
  end;

  /// <summary>Nested object representing a database configuration block.</summary>
  TServer = class
  public
    Host:    string;
    Port:    Integer;
    Enabled: Boolean;
  end;

  /// <summary>Nested object representing a database configuration block.</summary>
  TDatabase = class
  public
    Url:            string;
    MaxConnections: Integer;
    ReadOnly:       Boolean;
  end;

  /// <summary>Realistic top-level application configuration with nested
  /// object, object list, and string array members.</summary>
  TAppConfig = class
  public
    Name:     string;
    Version:  string;
    Database: TDatabase;
    Servers:  TObjectList<TServer>;
    Tags:     TArray<string>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TMapperNestedRoundTripTests = class
  public
    [Test] procedure ScalarsOnly_RoundTrip;
    [Test] procedure NestedObject_RoundTrip;
    [Test] procedure ObjectListAndStringArray_RoundTrip;
    [Test] procedure RealisticAppConfig_RoundTrip;
  end;

implementation

constructor TAppConfig.Create;
begin
  inherited Create;
  Servers := TObjectList<TServer>.Create(True);
end;

destructor TAppConfig.Destroy;
begin
  Database.Free;
  Servers.Free;
  inherited;
end;

procedure TMapperNestedRoundTripTests.ScalarsOnly_RoundTrip;
var
  Src, Dst: TPrimBag;
  Toml:     string;
begin
  Src := TPrimBag.Create;
  try
    Src.I   := 42;
    Src.I64 := Int64(9000000000);
    Src.F   := 3.14159;
    Src.S   := 'hello "world"';
    Src.B   := True;
    Src.D   := EncodeDate(2026, 5, 14) + EncodeTime(12, 34, 56, 0);

    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TPrimBag>(Toml);
    try
      Assert.AreEqual<Integer>(Src.I,   Dst.I);
      Assert.AreEqual<Int64>(Src.I64,   Dst.I64);
      Assert.AreEqual(Src.F,            Dst.F, Double(1e-9));
      Assert.AreEqual(Src.S,            Dst.S);
      Assert.AreEqual(Src.B,            Dst.B);
      Assert.AreEqual(Double(Src.D),    Double(Dst.D), Double(1e-6));
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TMapperNestedRoundTripTests.NestedObject_RoundTrip;
var
  Src, Dst: TAppConfig;
  Toml:     string;
begin
  Src := TAppConfig.Create;
  try
    Src.Name     := 'demo';
    Src.Version  := '1.0';
    Src.Database := TDatabase.Create;
    Src.Database.Url            := 'postgres://localhost/db';
    Src.Database.MaxConnections := 25;
    Src.Database.ReadOnly       := False;

    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAppConfig>(Toml);
    try
      Assert.AreEqual(Src.Name,    Dst.Name);
      Assert.AreEqual(Src.Version, Dst.Version);
      Assert.IsNotNull(Dst.Database, 'Database must be auto-created on read');
      Assert.AreEqual(Src.Database.Url,                       Dst.Database.Url);
      Assert.AreEqual<Integer>(Src.Database.MaxConnections,   Dst.Database.MaxConnections);
      Assert.AreEqual(Src.Database.ReadOnly,                  Dst.Database.ReadOnly);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TMapperNestedRoundTripTests.ObjectListAndStringArray_RoundTrip;
var
  Src, Dst: TAppConfig;
  Toml:     string;
  I:        Integer;
  Srv:      TServer;
begin
  Src := TAppConfig.Create;
  try
    Src.Name    := 'cluster';
    Src.Version := '2.0';
    for I := 1 to 3 do
    begin
      Srv := TServer.Create;
      Srv.Host    := 'host' + IntToStr(I) + '.local';
      Srv.Port    := 8000 + I;
      Srv.Enabled := (I mod 2) = 1;
      Src.Servers.Add(Srv);
    end;
    Src.Tags := TArray<string>.Create('alpha', 'beta', 'gamma');

    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAppConfig>(Toml);
    try
      Assert.IsNotNull(Dst.Servers);
      Assert.AreEqual<Integer>(3, Dst.Servers.Count);
      for I := 0 to 2 do
      begin
        Assert.AreEqual(Src.Servers[I].Host,             Dst.Servers[I].Host);
        Assert.AreEqual<Integer>(Src.Servers[I].Port,    Dst.Servers[I].Port);
        Assert.AreEqual(Src.Servers[I].Enabled,          Dst.Servers[I].Enabled);
      end;
      Assert.AreEqual<Integer>(3, Length(Dst.Tags));
      Assert.AreEqual('alpha', Dst.Tags[0]);
      Assert.AreEqual('beta',  Dst.Tags[1]);
      Assert.AreEqual('gamma', Dst.Tags[2]);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TMapperNestedRoundTripTests.RealisticAppConfig_RoundTrip;
var
  Src, Dst: TAppConfig;
  Toml:     string;
  I:        Integer;
  Srv:      TServer;
begin
  Src := TAppConfig.Create;
  try
    Src.Name     := 'realistic';
    Src.Version  := '3.1.4';
    Src.Database := TDatabase.Create;
    Src.Database.Url            := 'postgres://db.example.com:5432/prod';
    Src.Database.MaxConnections := 128;
    Src.Database.ReadOnly       := True;

    for I := 1 to 2 do
    begin
      Srv := TServer.Create;
      Srv.Host    := 'app' + IntToStr(I) + '.example.com';
      Srv.Port    := 9000 + I;
      Srv.Enabled := (I mod 2) = 1;
      Src.Servers.Add(Srv);
    end;
    Src.Tags := TArray<string>.Create('prod', 'eu-west', 'critical');

    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAppConfig>(Toml);
    try
      Assert.AreEqual(Src.Name,    Dst.Name);
      Assert.AreEqual(Src.Version, Dst.Version);

      Assert.IsNotNull(Dst.Database, 'Database must be auto-created on read');
      Assert.AreEqual(Src.Database.Url,                     Dst.Database.Url);
      Assert.AreEqual<Integer>(Src.Database.MaxConnections, Dst.Database.MaxConnections);
      Assert.AreEqual(Src.Database.ReadOnly,                Dst.Database.ReadOnly);

      Assert.IsNotNull(Dst.Servers);
      Assert.AreEqual<Integer>(2, Dst.Servers.Count);
      for I := 0 to 1 do
      begin
        Assert.AreEqual(Src.Servers[I].Host,             Dst.Servers[I].Host);
        Assert.AreEqual<Integer>(Src.Servers[I].Port,    Dst.Servers[I].Port);
        Assert.AreEqual(Src.Servers[I].Enabled,          Dst.Servers[I].Enabled);
      end;

      Assert.AreEqual<Integer>(3, Length(Dst.Tags));
      Assert.AreEqual('prod',     Dst.Tags[0]);
      Assert.AreEqual('eu-west',  Dst.Tags[1]);
      Assert.AreEqual('critical', Dst.Tags[2]);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMapperNestedRoundTripTests);

end.
