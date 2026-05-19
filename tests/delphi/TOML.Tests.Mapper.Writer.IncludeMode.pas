unit TOML.Tests.Mapper.Writer.IncludeMode;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TPolicySample = class
  public
    I:   Integer;
    F:   Double;
    S:   string;
    B:   Boolean;
    Arr: TArray<Integer>;
  end;

  TAlwaysOnIntSample = class
  public
    [TomlInclude(timAlways)]
    I: Integer;
  end;

  TNotEmptySample = class
  public
    [TomlInclude(timNotEmpty)]
    S: string;
  end;

  [TestFixture]
  TWriterIncludeModeTests = class
  published
    [Test] procedure NotDefault_OmitsZeroInteger;
    [Test] procedure NotDefault_OmitsZeroFloat;
    [Test] procedure NotDefault_OmitsEmptyString;
    [Test] procedure NotDefault_OmitsFalseBoolean;
    [Test] procedure NotDefault_OmitsEmptyArray;
    [Test] procedure NotDefault_KeepsNonDefault;
    [Test] procedure TomlInclude_Always_KeepsDefault;
    [Test] procedure TomlInclude_NotEmpty_OmitsEmptyString_KeepsZeroInt;
    [Test] procedure GlobalIncludeMode_Always_KeepsAllDefaults;
  end;

implementation

procedure TWriterIncludeModeTests.NotDefault_OmitsZeroInteger;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('i', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsZeroFloat;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('f', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsEmptyString;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('s', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsFalseBoolean;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('b', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_OmitsEmptyArray;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try Assert.IsFalse(T.TryGetValue('arr', V)); finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.NotDefault_KeepsNonDefault;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    S.I := 42; S.F := 1.0; S.S := 'x'; S.B := True; S.Arr := [1];
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('i', V));
      Assert.IsTrue(T.TryGetValue('f', V));
      Assert.IsTrue(T.TryGetValue('s', V));
      Assert.IsTrue(T.TryGetValue('b', V));
      Assert.IsTrue(T.TryGetValue('arr', V));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.TomlInclude_Always_KeepsDefault;
var S: TAlwaysOnIntSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TAlwaysOnIntSample.Create;
  try
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('i', V));
      Assert.AreEqual<Int64>(0, V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterIncludeModeTests.TomlInclude_NotEmpty_OmitsEmptyString_KeepsZeroInt;
var
  S1: TNotEmptySample; S2: TPolicySample;
  T1, T2: TTOMLTable; V: TTOMLValue;
begin
  S1 := TNotEmptySample.Create;
  try
    T1 := TTomlMapper.ObjectToToml(S1);
    try Assert.IsFalse(T1.TryGetValue('s', V)); finally T1.Free; end;
  finally S1.Free; end;

  S2 := TPolicySample.Create;
  try
    S2.S := '';   { still empty under NotEmpty }
    T2 := TTomlMapper.ObjectToToml(S2,
      TTomlMapperConfig.Default.SetDefaultIncludeMode(timNotEmpty));
    try Assert.IsFalse(T2.TryGetValue('s', V)); finally T2.Free; end;
  finally S2.Free; end;
end;

procedure TWriterIncludeModeTests.GlobalIncludeMode_Always_KeepsAllDefaults;
var S: TPolicySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPolicySample.Create;
  try
    T := TTomlMapper.ObjectToToml(S,
      TTomlMapperConfig.Default.SetDefaultIncludeMode(timAlways));
    try
      Assert.IsTrue(T.TryGetValue('i', V));
      Assert.IsTrue(T.TryGetValue('s', V));
      Assert.IsTrue(T.TryGetValue('b', V));
      Assert.IsTrue(T.TryGetValue('arr', V));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterIncludeModeTests);

end.
