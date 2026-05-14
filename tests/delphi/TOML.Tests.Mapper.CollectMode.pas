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
  System.Rtti,
  System.TypInfo,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config,
  TOML.Mapper.Attributes;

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

  /// <summary>Custom serializer that always raises during Serialize,
  /// used to drive temCollect capture on the writer path.</summary>
  TS6C_AlwaysRaiseSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS6C_HostWithBad = class
  public
    Name: string;
    [TomlSerialize(TS6C_AlwaysRaiseSerializer)]
    Trigger: string;
  end;

  [TestFixture]
  TCollectModeWriterTests = class
  public
    [Test] procedure WriterErrorCollected_WhenSerializerRaises;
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

{ TS6C_AlwaysRaiseSerializer }

class function TS6C_AlwaysRaiseSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(string);
end;

function TS6C_AlwaysRaiseSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
begin
  raise Exception.Create('intentional');
end;

function TS6C_AlwaysRaiseSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
begin
  Result := TValue.Empty;
end;

{ TCollectModeWriterTests }

procedure TCollectModeWriterTests.WriterErrorCollected_WhenSerializerRaises;
var
  CfgInt: ITomlMapperConfig;
  H: TS6C_HostWithBad;
  T: TTOMLTable;
  Errs: ITomlMapperErrors;
begin
  CfgInt := TTomlMapperConfig.Default.SetErrorMode(temCollect);
  H := TS6C_HostWithBad.Create;
  try
    H.Name    := 'n';
    H.Trigger := 'x';
    T := TTomlMapper.ObjectToToml(H, CfgInt);
    try
      Errs := TTomlMapper.GetLastErrors;
      Assert.IsTrue(Errs.Count >= 1);
      Assert.AreEqual('trigger', Errs[0].Path);
    finally
      T.Free;
    end;
  finally
    H.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TCollectModeTests);
  TDUnitX.RegisterTestFixture(TCollectModeWriterTests);

end.
