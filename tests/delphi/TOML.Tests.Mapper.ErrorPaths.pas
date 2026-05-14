unit TOML.Tests.Mapper.ErrorPaths;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config;

type
  /// <summary>Simple class with a single integer member for path error tests.</summary>
  TS6E_Cfg = class
  public
    Port: Integer;
  end;

  /// <summary>Simple class with an integer array member for path error tests.</summary>
  TS6E_Arr = class
  public
    Ports: TArray<Integer>;
  end;

  /// <summary>
  ///   Verifies that ETomlMapperException carries meaningful path breadcrumbs
  ///   when type mismatches occur at known positions in the document.
  /// </summary>
  [TestFixture]
  TErrorPathTests = class
  public
    /// <summary>A top-level member type mismatch reports the TOML key as path.</summary>
    [Test] procedure TopLevelMember_PathIsMemberKey;
    /// <summary>An array element type mismatch reports the index-tagged path.</summary>
    [Test] procedure ArrayElement_PathIncludesIndex;
  end;

implementation

procedure TErrorPathTests.TopLevelMember_PathIsMemberKey;
const
  SRC = 'port = "bad"' + sLineBreak;
var
  CfgInt:        ITomlMapperConfig;
  Caught:        Boolean;
  CapturedPath:  string;
begin
  CfgInt        := TTomlMapperConfig.Default.SetStrictTypes(True);
  Caught        := False;
  CapturedPath  := '';
  try
    TTomlMapper.TomlToObject<TS6E_Cfg>(SRC, CfgInt).Free;
  except
    on E: ETomlMapperException do
    begin
      Caught       := True;
      CapturedPath := E.Path;
    end;
  end;
  Assert.IsTrue(Caught, 'Expected ETomlMapperException');
  Assert.AreEqual('port', CapturedPath);
end;

procedure TErrorPathTests.ArrayElement_PathIncludesIndex;
const
  SRC = 'ports = [1, "bad", 3]' + sLineBreak;
var
  CfgInt:        ITomlMapperConfig;
  Caught:        Boolean;
  CapturedPath:  string;
begin
  CfgInt        := TTomlMapperConfig.Default.SetStrictTypes(True);
  Caught        := False;
  CapturedPath  := '';
  try
    TTomlMapper.TomlToObject<TS6E_Arr>(SRC, CfgInt).Free;
  except
    on E: ETomlMapperException do
    begin
      Caught       := True;
      CapturedPath := E.Path;
    end;
  end;
  Assert.IsTrue(Caught, 'Expected ETomlMapperException');
  Assert.IsTrue(CapturedPath.Contains('['),
    Format('Path "%s" should contain "[" for array element error',
           [CapturedPath]));
end;

initialization
  TDUnitX.RegisterTestFixture(TErrorPathTests);

end.
