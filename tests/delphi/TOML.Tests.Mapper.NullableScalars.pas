unit TOML.Tests.Mapper.NullableScalars;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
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

initialization
  TDUnitX.RegisterTestFixture(TNullableScalarTests);

end.
