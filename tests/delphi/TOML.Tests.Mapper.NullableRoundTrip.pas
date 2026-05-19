unit TOML.Tests.Mapper.NullableRoundTrip;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Nullables;

type
  TS6N_Cfg = class
  public
    Name:     string;
    MaxConn:  Nullable<Integer>;
    LogLevel: Nullable<string>;
  end;

  [TestFixture]
  TNullableRoundTripTests = class
  public
    [Test] procedure AbsentKey_LeavesFieldNull;
    [Test] procedure PresentKey_PopulatesNullable;
    [Test] procedure WriteThenRead_NullPreserved;
    [Test] procedure WriteThenRead_ValuePreserved;
  end;

implementation

procedure TNullableRoundTripTests.AbsentKey_LeavesFieldNull;
const SRC = 'name = "n"' + sLineBreak;
var Cfg: TS6N_Cfg;
begin
  Cfg := TTomlMapper.TomlToObject<TS6N_Cfg>(SRC);
  try
    Assert.AreEqual('n', Cfg.Name);
    Assert.IsTrue(Cfg.MaxConn.IsNull);
    Assert.IsTrue(Cfg.LogLevel.IsNull);
  finally Cfg.Free; end;
end;

procedure TNullableRoundTripTests.PresentKey_PopulatesNullable;
const SRC = 'name = "n"' + sLineBreak +
            'max_conn = 100' + sLineBreak +
            'log_level = "warn"' + sLineBreak;
var Cfg: TS6N_Cfg;
begin
  Cfg := TTomlMapper.TomlToObject<TS6N_Cfg>(SRC);
  try
    Assert.IsTrue(Cfg.MaxConn.HasValue);
    Assert.AreEqual<Integer>(100, Cfg.MaxConn.Value);
    Assert.AreEqual('warn', Cfg.LogLevel.Value);
  finally Cfg.Free; end;
end;

procedure TNullableRoundTripTests.WriteThenRead_NullPreserved;
var Src, Dst: TS6N_Cfg; Toml: string;
begin
  Src := TS6N_Cfg.Create;
  try
    Src.Name := 'k';
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6N_Cfg>(Toml);
    try
      Assert.IsTrue(Dst.MaxConn.IsNull);
      Assert.IsTrue(Dst.LogLevel.IsNull);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

procedure TNullableRoundTripTests.WriteThenRead_ValuePreserved;
var Src, Dst: TS6N_Cfg; Toml: string;
begin
  Src := TS6N_Cfg.Create;
  try
    Src.Name     := 'v';
    Src.MaxConn  := Nullable<Integer>.Create(7);
    Src.LogLevel := Nullable<string>.Create('debug');
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6N_Cfg>(Toml);
    try
      Assert.AreEqual<Integer>(7, Dst.MaxConn.Value);
      Assert.AreEqual('debug',     Dst.LogLevel.Value);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TNullableRoundTripTests);

end.
