unit TOML.Tests.Mapper.Writer.Facade2;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  TOML.Types,
  TOML,
  TOML.Mapper;

type
  TSimpleConfig = class
  public
    Host: string;
    Port: Integer;
    Enabled: Boolean;
  end;

  [TestFixture]
  TWriterFacade2Tests = class
  published
    [Test] procedure ObjectToTomlString_ProducesParseableOutput;
    [Test] procedure ObjectToTomlFile_WritesParseableFile;
    [Test] procedure ObjectToToml_TableIsCallerOwned;
  end;

implementation

procedure TWriterFacade2Tests.ObjectToTomlString_ProducesParseableOutput;
var
  S: TSimpleConfig;
  Output: string;
  Parsed: TTOMLTable;
  V: TTOMLValue;
begin
  S := TSimpleConfig.Create;
  try
    S.Host := 'example.com';
    S.Port := 8443;
    S.Enabled := True;
    Output := TTomlMapper.ObjectToTomlString(S);
    Parsed := ParseTOML(Output);
    try
      Assert.IsTrue(Parsed.TryGetValue('host', V));
      Assert.AreEqual('example.com', V.AsString);
      Assert.IsTrue(Parsed.TryGetValue('port', V));
      Assert.AreEqual<Int64>(8443, V.AsInteger);
      Assert.IsTrue(Parsed.TryGetValue('enabled', V));
      Assert.IsTrue(V.AsBoolean);
    finally Parsed.Free; end;
  finally S.Free; end;
end;

procedure TWriterFacade2Tests.ObjectToTomlFile_WritesParseableFile;
var
  S: TSimpleConfig;
  Path: string;
  Parsed: TTOMLTable;
  V: TTOMLValue;
begin
  S := TSimpleConfig.Create;
  try
    S.Host := 'example.com';
    S.Port := 8443;
    Path := TPath.GetTempFileName;
    try
      Assert.IsTrue(TTomlMapper.ObjectToTomlFile(S, Path));
      Parsed := ParseTOMLFromFile(Path);
      try
        Assert.IsTrue(Parsed.TryGetValue('host', V));
        Assert.AreEqual('example.com', V.AsString);
      finally Parsed.Free; end;
    finally
      if TFile.Exists(Path) then TFile.Delete(Path);
    end;
  finally S.Free; end;
end;

procedure TWriterFacade2Tests.ObjectToToml_TableIsCallerOwned;
var
  S: TSimpleConfig;
  T1, T2: TTOMLTable;
begin
  S := TSimpleConfig.Create;
  try
    S.Host := 'a';
    T1 := TTomlMapper.ObjectToToml(S);
    T2 := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T1 = T2,
        'Two calls must return distinct table instances');
    finally
      T1.Free;
      T2.Free;
    end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterFacade2Tests);

end.
