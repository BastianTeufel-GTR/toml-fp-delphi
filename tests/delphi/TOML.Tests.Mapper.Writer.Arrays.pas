unit TOML.Tests.Mapper.Writer.Arrays;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TColor = (clRed, clGreen, clBlue);
  TColorSet = set of TColor;

  TArraySample = class
  public
    Numbers: TArray<Integer>;
    Names:   TArray<string>;
    Flags:   TArray<Boolean>;
    Floats:  TArray<Double>;
    Colors:  TColorSet;
  end;

  [TestFixture]
  TWriterArrayTests = class
  private
    function GetArr(ATable: TTOMLTable; const AKey: string): TTOMLArray;
  published
    [Test] procedure ArrayOfInteger_Emits;
    [Test] procedure ArrayOfString_Emits;
    [Test] procedure ArrayOfBoolean_Emits;
    [Test] procedure ArrayOfDouble_Emits;
    [Test] procedure EmptyArray_OmittedUnderNotDefault;
    [Test] procedure EmptyArray_EmittedUnderTimAlways;
    [Test] procedure SetOfEnum_EmitsAsStringArray;
  end;

implementation

uses
  TOML.Mapper.Attributes,
  TOML.Mapper.Config;

type
  TAlwaysSample = class
  public
    [TomlInclude(timAlways)]
    Numbers: TArray<Integer>;
  end;

function TWriterArrayTests.GetArr(ATable: TTOMLTable;
  const AKey: string): TTOMLArray;
var V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V), AKey + ' missing');
  Assert.IsTrue(V is TTOMLArray, AKey + ' not an array');
  Result := TTOMLArray(V);
end;

procedure TWriterArrayTests.ArrayOfInteger_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Numbers := [1, 2, 3];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'numbers');
      Assert.AreEqual(3, A.Count);
      Assert.AreEqual<Int64>(2, A.Items[1].AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.ArrayOfString_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Names := ['alice', 'bob'];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'names');
      Assert.AreEqual(2, A.Count);
      Assert.AreEqual('alice', A.Items[0].AsString);
      Assert.AreEqual('bob', A.Items[1].AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.ArrayOfBoolean_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Flags := [True, False, True];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'flags');
      Assert.AreEqual(3, A.Count);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.ArrayOfDouble_Emits;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Floats := [1.5, 2.5];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'floats');
      Assert.AreEqual(2, A.Count);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.EmptyArray_OmittedUnderNotDefault;
var S: TArraySample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TArraySample.Create;
  try
    S.Numbers := nil;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('numbers', V),
        'Empty array must be omitted under timNotDefault');
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.EmptyArray_EmittedUnderTimAlways;
var S: TAlwaysSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TAlwaysSample.Create;
  try
    S.Numbers := nil;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('numbers', V),
        'Empty array under timAlways must still be emitted');
      Assert.IsTrue(V is TTOMLArray);
      Assert.AreEqual(0, TTOMLArray(V).Count);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterArrayTests.SetOfEnum_EmitsAsStringArray;
var S: TArraySample; T: TTOMLTable; A: TTOMLArray;
begin
  S := TArraySample.Create;
  try
    S.Colors := [clRed, clBlue];
    T := TTomlMapper.ObjectToToml(S);
    try
      A := GetArr(T, 'colors');
      Assert.AreEqual(2, A.Count);
      Assert.AreEqual('clRed', A.Items[0].AsString);
      Assert.AreEqual('clBlue', A.Items[1].AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterArrayTests);

end.
