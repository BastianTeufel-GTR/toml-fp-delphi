{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.RoundTrip
  Purpose:   End-to-end round-trip integration (write -> parse -> read).
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.RoundTrip;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  System.DateUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TLogLevel = (llDebug, llInfo, llWarning, llError);

  TAppConfig = class
  public
    Host:           string;
    Port:           Integer;
    Enabled:        Boolean;
    Threshold:      Double;
    Created:        TDateTime;
    [TomlEnumNames('debug,info,warning,error')]
    Level:          TLogLevel;
    Tags:           TArray<string>;
    Limits:         TArray<Integer>;
  end;

  [TestFixture]
  TRoundTripTests = class
  published
    [Test] procedure WriteThenRead_PreservesAllFields;
    [Test] procedure WriteToFile_ReadBack_PreservesAllFields;
    [Test] procedure WriteThenRead_OmittedDefaults_AreZeroOnRead;
  end;

implementation

function ArraysEqual(const A, B: TArray<string>): Boolean; overload;
var I: Integer;
begin
  if Length(A) <> Length(B) then Exit(False);
  for I := 0 to High(A) do
    if A[I] <> B[I] then Exit(False);
  Result := True;
end;

function ArraysEqual(const A, B: TArray<Integer>): Boolean; overload;
var I: Integer;
begin
  if Length(A) <> Length(B) then Exit(False);
  for I := 0 to High(A) do
    if A[I] <> B[I] then Exit(False);
  Result := True;
end;

procedure TRoundTripTests.WriteThenRead_PreservesAllFields;
var
  Src, Loaded: TAppConfig;
  Toml: string;
begin
  Src := TAppConfig.Create;
  try
    Src.Host      := 'example.com';
    Src.Port      := 8443;
    Src.Enabled   := True;
    Src.Threshold := 3.14159;
    Src.Created   := EncodeDateTime(2026, 5, 13, 14, 30, 0, 0);
    Src.Level     := llWarning;
    Src.Tags      := ['prod', 'web'];
    Src.Limits    := [10, 100, 1000];

    Toml := TTomlMapper.ObjectToTomlString(Src);

    Loaded := TTomlMapper.TomlToObject<TAppConfig>(Toml);
    try
      Assert.AreEqual(Src.Host, Loaded.Host);
      Assert.AreEqual<Integer>(Src.Port, Loaded.Port);
      Assert.AreEqual(Src.Enabled, Loaded.Enabled);
      Assert.AreEqual<Double>(Src.Threshold, Loaded.Threshold);
      Assert.AreEqual<TDateTime>(Src.Created, Loaded.Created);
      Assert.AreEqual(Ord(Src.Level), Ord(Loaded.Level));
      Assert.IsTrue(ArraysEqual(Src.Tags, Loaded.Tags));
      Assert.IsTrue(ArraysEqual(Src.Limits, Loaded.Limits));
    finally
      Loaded.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TRoundTripTests.WriteToFile_ReadBack_PreservesAllFields;
var
  Src, Loaded: TAppConfig;
  Path: string;
begin
  Src := TAppConfig.Create;
  try
    Src.Host    := 'example.com';
    Src.Port    := 8443;
    Src.Enabled := True;
    Src.Level   := llInfo;

    Path := TPath.GetTempFileName;
    try
      Assert.IsTrue(TTomlMapper.ObjectToTomlFile(Src, Path));

      Loaded := TTomlMapper.TomlFileToObject<TAppConfig>(Path);
      try
        Assert.AreEqual(Src.Host, Loaded.Host);
        Assert.AreEqual<Integer>(Src.Port, Loaded.Port);
        Assert.AreEqual(Src.Enabled, Loaded.Enabled);
        Assert.AreEqual(Ord(Src.Level), Ord(Loaded.Level));
      finally
        Loaded.Free;
      end;
    finally
      if TFile.Exists(Path) then TFile.Delete(Path);
    end;
  finally
    Src.Free;
  end;
end;

procedure TRoundTripTests.WriteThenRead_OmittedDefaults_AreZeroOnRead;
{ Source has all-default values. Writer omits them under timNotDefault.
  Reader leaves the target's fields at their Pascal default values
  (which equal the source's). }
var Src, Loaded: TAppConfig; Toml: string;
begin
  Src := TAppConfig.Create;
  try
    Toml := TTomlMapper.ObjectToTomlString(Src);
    { Toml should be (mostly) empty or contain only the omitted keys' comments. }
    Loaded := TTomlMapper.TomlToObject<TAppConfig>(Toml);
    try
      Assert.AreEqual('',    Loaded.Host);
      Assert.AreEqual<Integer>(0, Loaded.Port);
      Assert.IsFalse(Loaded.Enabled);
      Assert.AreEqual<Double>(0.0, Loaded.Threshold);
      Assert.AreEqual<Integer>(0, Length(Loaded.Tags));
      Assert.AreEqual<Integer>(0, Length(Loaded.Limits));
    finally
      Loaded.Free;
    end;
  finally
    Src.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRoundTripTests);

end.
