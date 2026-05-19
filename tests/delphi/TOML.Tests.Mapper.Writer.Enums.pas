unit TOML.Tests.Mapper.Writer.Enums;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TPriority = (prLow, prMedium, prHigh, prCritical);

  TEnumSample = class
  public
    Priority: TPriority;
  end;

  TEnumAsIntSample = class
  public
    [TomlEnumAsInt]
    Priority: TPriority;
  end;

  TEnumNamesSample = class
  public
    [TomlEnumNames('low,medium,high,critical')]
    Priority: TPriority;
  end;

  [TestFixture]
  TWriterEnumTests = class
  published
    [Test] procedure Enum_DefaultStyle_EmitsIdentifierName;
    [Test] procedure Enum_TomlEnumAsInt_EmitsOrdinal;
    [Test] procedure Enum_GlobalEnumAsInt_EmitsOrdinal;
    [Test] procedure Enum_TomlEnumNames_EmitsAltName;
    [Test] procedure Enum_DefaultOrdinalZero_OmittedUnderNotDefault;
  end;

implementation

uses
  System.SysUtils;

procedure TWriterEnumTests.Enum_DefaultStyle_EmitsIdentifierName;
var S: TEnumSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumSample.Create;
  try
    S.Priority := prHigh;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual('prHigh', V.AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_TomlEnumAsInt_EmitsOrdinal;
var S: TEnumAsIntSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumAsIntSample.Create;
  try
    S.Priority := prHigh;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual<Int64>(Ord(prHigh), V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_GlobalEnumAsInt_EmitsOrdinal;
var S: TEnumSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumSample.Create;
  try
    S.Priority := prMedium;
    T := TTomlMapper.ObjectToToml(S,
      TTomlMapperConfig.Default.SetEnumAsInt(True));
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual<Int64>(Ord(prMedium), V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_TomlEnumNames_EmitsAltName;
var S: TEnumNamesSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumNamesSample.Create;
  try
    S.Priority := prHigh;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('priority', V));
      Assert.AreEqual('high', V.AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterEnumTests.Enum_DefaultOrdinalZero_OmittedUnderNotDefault;
var S: TEnumSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TEnumSample.Create;
  try
    S.Priority := prLow;  { ordinal 0 = default }
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('priority', V),
        'Default-ordinal enum must be omitted under timNotDefault');
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterEnumTests);

end.
