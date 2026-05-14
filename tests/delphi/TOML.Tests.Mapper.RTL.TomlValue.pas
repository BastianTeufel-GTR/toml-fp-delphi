{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.RTL.TomlValue
  Purpose:   DUnitX tests for TTomlTomlValueSerializer pass-through.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.RTL.TomlValue;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Config;

type
  TS5V_Wrap = class
  public
    Name: string;
    Raw:  TTOMLValue;
    destructor Destroy; override;
  end;

  [TestFixture]
  TTomlValuePassThroughTests = class
  public
    [Test] procedure ReadsScalarStringIntoTTOMLValue;
    [Test] procedure ReadsScalarIntegerIntoTTOMLValue;
    [Test] procedure RoundTripsStringMember;
  end;

implementation

destructor TS5V_Wrap.Destroy;
begin
  Raw.Free;
  inherited;
end;

procedure TTomlValuePassThroughTests.ReadsScalarStringIntoTTOMLValue;
const SRC = 'name = "n"' + sLineBreak + 'raw = "hello"' + sLineBreak;
var
  W:   TS5V_Wrap;
begin
  W := TTomlMapper.TomlToObject<TS5V_Wrap>(SRC);
  try
    Assert.IsNotNull(W.Raw);
    Assert.IsTrue(W.Raw is TTOMLString);
    Assert.AreEqual('hello', TTOMLString(W.Raw).Value);
  finally W.Free; end;
end;

procedure TTomlValuePassThroughTests.ReadsScalarIntegerIntoTTOMLValue;
const SRC = 'name = "n"' + sLineBreak + 'raw = 42' + sLineBreak;
var
  W:   TS5V_Wrap;
begin
  W := TTomlMapper.TomlToObject<TS5V_Wrap>(SRC);
  try
    Assert.IsTrue(W.Raw is TTOMLInteger);
    Assert.AreEqual<Int64>(42, TTOMLInteger(W.Raw).Value);
  finally W.Free; end;
end;

procedure TTomlValuePassThroughTests.RoundTripsStringMember;
var
  Src, Dst: TS5V_Wrap;
  Toml: string;
begin
  Src := TS5V_Wrap.Create;
  try
    Src.Name := 'r';
    Src.Raw  := TTOMLString.Create('inside', tssBasic);
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS5V_Wrap>(Toml);
    try
      Assert.IsTrue(Dst.Raw is TTOMLString);
      Assert.AreEqual('inside', TTOMLString(Dst.Raw).Value);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlValuePassThroughTests);

end.
