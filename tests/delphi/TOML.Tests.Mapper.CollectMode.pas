{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.CollectMode
  Purpose:   Tests for temCollect error mode and TTomlMapper.GetLastErrors.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.CollectMode;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config;

type
  TS6C_Cfg = class
  public
    Name: string;
    Port: Integer;
    Host: string;
  end;

  [TestFixture]
  TCollectModeTests = class
  public
    [Test] procedure StrictTypeMismatch_CollectedNotRaised;
    [Test] procedure GoodFieldsStillPopulated;
    [Test] procedure ErrorPathReported;
  end;

implementation

procedure TCollectModeTests.StrictTypeMismatch_CollectedNotRaised;
const SRC = 'name = "n"' + sLineBreak +
            'port = "not_a_number"' + sLineBreak +
            'host = "localhost"' + sLineBreak;
var
  CfgInt: ITomlMapperConfig;
  C: TS6C_Cfg;
  Errs: ITomlMapperErrors;
begin
  CfgInt := TTomlMapperConfig.Default
              .SetStrictTypes(True)
              .SetErrorMode(temCollect);
  C := TTomlMapper.TomlToObject<TS6C_Cfg>(SRC, CfgInt);
  try
    Errs := TTomlMapper.GetLastErrors;
    Assert.IsNotNull(Errs);
    Assert.IsTrue(Errs.Count >= 1, 'Expected at least one collected error');
  finally
    C.Free;
  end;
end;

procedure TCollectModeTests.GoodFieldsStillPopulated;
const SRC = 'name = "n"' + sLineBreak +
            'port = "bad"' + sLineBreak +
            'host = "h"' + sLineBreak;
var
  CfgInt: ITomlMapperConfig;
  C: TS6C_Cfg;
begin
  CfgInt := TTomlMapperConfig.Default
              .SetStrictTypes(True)
              .SetErrorMode(temCollect);
  C := TTomlMapper.TomlToObject<TS6C_Cfg>(SRC, CfgInt);
  try
    Assert.AreEqual('n', C.Name);
    Assert.AreEqual('h', C.Host);
    Assert.AreEqual<Int64>(0, C.Port);
  finally
    C.Free;
  end;
end;

procedure TCollectModeTests.ErrorPathReported;
const SRC = 'name = "n"' + sLineBreak +
            'port = "x"' + sLineBreak;
var
  CfgInt: ITomlMapperConfig;
  C: TS6C_Cfg;
  Errs: ITomlMapperErrors;
begin
  CfgInt := TTomlMapperConfig.Default
              .SetStrictTypes(True)
              .SetErrorMode(temCollect);
  C := TTomlMapper.TomlToObject<TS6C_Cfg>(SRC, CfgInt);
  try
    Errs := TTomlMapper.GetLastErrors;
    Assert.IsTrue(Errs.Count >= 1);
    Assert.AreEqual('port', Errs[0].Path);
  finally
    C.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TCollectModeTests);

end.
