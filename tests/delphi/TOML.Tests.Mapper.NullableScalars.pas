unit TOML.Tests.Mapper.NullableScalars;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Nullables;

type
  [TestFixture]
  TNullableScalarTests = class
  public
    [Test] procedure Default_IsNull;
    [Test] procedure CreateWithValue_HasValueIsTrue;
    [Test] procedure Clear_RestoresNullState;
    [Test] procedure ValueOnNull_Raises;
    [Test] procedure ImplicitFromT_SetsValue;
    [Test] procedure ExplicitToT_ReturnsValue;
  end;

type
  TS6N_Settings = class
  public
    Name:     string;
    MaxConn:  Nullable<Integer>;
    LogLevel: Nullable<string>;
  end;

  [TestFixture]
  TNullableWriteTests = class
  public
    [Test] procedure NullField_Omitted;
    [Test] procedure NonNullField_EmittedWithInnerValue;
    [Test] procedure MixedFields_EmitsOnlyHasValue;
  end;

implementation

procedure TNullableScalarTests.Default_IsNull;
var N: Nullable<Integer>;
begin
  Assert.IsTrue(N.IsNull);
  Assert.IsFalse(N.HasValue);
end;

procedure TNullableScalarTests.CreateWithValue_HasValueIsTrue;
var N: Nullable<Integer>;
begin
  N := Nullable<Integer>.Create(42);
  Assert.IsTrue(N.HasValue);
  Assert.AreEqual<Integer>(42, N.Value);
end;

procedure TNullableScalarTests.Clear_RestoresNullState;
var N: Nullable<string>;
begin
  N := Nullable<string>.Create('hi');
  Assert.IsTrue(N.HasValue);
  N.Clear;
  Assert.IsTrue(N.IsNull);
end;

procedure TNullableScalarTests.ValueOnNull_Raises;
var N: Nullable<Integer>;
begin
  Assert.WillRaise(
    procedure
    var Dummy: Integer;
    begin Dummy := N.Value; end,
    ENullableValueIsNull);
end;

procedure TNullableScalarTests.ImplicitFromT_SetsValue;
var N: Nullable<Integer>;
begin
  N := 7;
  Assert.IsTrue(N.HasValue);
  Assert.AreEqual<Integer>(7, N.Value);
end;

procedure TNullableScalarTests.ExplicitToT_ReturnsValue;
var
  N: Nullable<Integer>;
  V: Integer;
begin
  N := Nullable<Integer>.Create(9);
  V := Integer(N);
  Assert.AreEqual<Integer>(9, V);
end;

procedure TNullableWriteTests.NullField_Omitted;
var
  S: TS6N_Settings;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  S := TS6N_Settings.Create;
  try
    S.Name := 'n';
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('name', V));
      Assert.IsFalse(T.TryGetValue('max_conn', V));
      Assert.IsFalse(T.TryGetValue('log_level', V));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TNullableWriteTests.NonNullField_EmittedWithInnerValue;
var
  S: TS6N_Settings;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  S := TS6N_Settings.Create;
  try
    S.MaxConn := Nullable<Integer>.Create(50);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('max_conn', V));
      Assert.IsTrue(V is TTOMLInteger);
      Assert.AreEqual<Int64>(50, TTOMLInteger(V).Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TNullableWriteTests.MixedFields_EmitsOnlyHasValue;
var
  S: TS6N_Settings;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  S := TS6N_Settings.Create;
  try
    S.Name     := 'm';
    S.LogLevel := Nullable<string>.Create('info');
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('log_level', V));
      Assert.AreEqual('info', TTOMLString(V).Value);
      Assert.IsFalse(T.TryGetValue('max_conn', V));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TNullableScalarTests);
  TDUnitX.RegisterTestFixture(TNullableWriteTests);

end.
