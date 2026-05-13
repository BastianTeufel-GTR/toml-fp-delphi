{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.BoolFloat
  Purpose:   Reader support for Boolean and floating-point scalars.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.BoolFloat;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TBoolFloatTarget = class
  public
    BBool:     Boolean;
    BByteBool: ByteBool;
    BWordBool: WordBool;
    BLongBool: LongBool;
    FFSingle:   Single;
    FFDouble:   Double;
    FFExtended: Extended;
    FFCurrency: Currency;
  end;

  [TestFixture]
  TReaderBoolFloatTests = class
  published
    [Test] procedure Boolean_True_RoundTrips;
    [Test] procedure Boolean_False_RoundTrips;
    [Test] procedure ByteBool_True;
    [Test] procedure WordBool_True;
    [Test] procedure LongBool_True;
    [Test] procedure Single_RoundTrips;
    [Test] procedure Double_RoundTrips;
    [Test] procedure Extended_RoundTrips;
    [Test] procedure Currency_RoundTrips;
    [Test] procedure IntegerTomlValue_ReadIntoDouble;
  end;

implementation

uses
  System.SysUtils,
  System.Math;

procedure TReaderBoolFloatTests.Boolean_True_RoundTrips;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('b_bool', TTOMLBoolean.Create(True));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(Target.BBool);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.Boolean_False_RoundTrips;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Target.BBool := True;  { make sure False overwrites it }
  Table := TTOMLTable.Create;
  try
    Table.Add('b_bool', TTOMLBoolean.Create(False));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsFalse(Target.BBool);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.ByteBool_True;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('b_byte_bool', TTOMLBoolean.Create(True));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(Boolean(Target.BByteBool));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.WordBool_True;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('b_word_bool', TTOMLBoolean.Create(True));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(Boolean(Target.BWordBool));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.LongBool_True;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('b_long_bool', TTOMLBoolean.Create(True));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(Boolean(Target.BLongBool));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.Single_RoundTrips;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('f_single', TTOMLFloat.Create(3.14));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(SameValue(3.14, Target.FFSingle, 0.0001));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.Double_RoundTrips;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('f_double', TTOMLFloat.Create(2.718281828));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(SameValue(2.718281828, Target.FFDouble, 1e-9));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.Extended_RoundTrips;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('f_extended', TTOMLFloat.Create(1.5));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(SameValue(1.5, Target.FFExtended, 1e-9));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.Currency_RoundTrips;
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('f_currency', TTOMLFloat.Create(19.99));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(SameValue(19.99, Target.FFCurrency, 0.001));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderBoolFloatTests.IntegerTomlValue_ReadIntoDouble;
{ Verifies int -> float widening under default StrictTypes=False. }
var Target: TBoolFloatTarget; Table: TTOMLTable;
begin
  Target := TBoolFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('f_double', TTOMLInteger.Create(42));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(SameValue(42.0, Target.FFDouble, 1e-9));
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderBoolFloatTests);

end.
