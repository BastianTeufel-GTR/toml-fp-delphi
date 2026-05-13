{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Arrays
  Purpose:   Reader support for TArray<T> and set of enum.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Arrays;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TColor = (clRed, clGreen, clBlue);
  TColorSet = set of TColor;

  TArrayTarget = class
  public
    Numbers: TArray<Integer>;
    Names:   TArray<string>;
    Flags:   TArray<Boolean>;
    Floats:  TArray<Double>;
    Colors:  TColorSet;
  end;

  TAltNamesTarget = class
  public
    [TomlEnumNames('red,green,blue')]
    Colors: TColorSet;
  end;

  [TestFixture]
  TReaderArrayTests = class
  published
    [Test] procedure ArrayOfInteger_RoundTrips;
    [Test] procedure ArrayOfString_RoundTrips;
    [Test] procedure ArrayOfBoolean_RoundTrips;
    [Test] procedure ArrayOfDouble_RoundTrips;
    [Test] procedure EmptyArray_AssignsZeroLength;
    [Test] procedure SetOfEnum_FromStringArray;
    [Test] procedure SetOfEnum_FromAltNamesIfPresent;
  end;

implementation

procedure TReaderArrayTests.ArrayOfInteger_RoundTrips;
var Target: TArrayTarget; Table: TTOMLTable; A: TTOMLArray;
begin
  Target := TArrayTarget.Create;
  Table := TTOMLTable.Create;
  A := TTOMLArray.Create;
  try
    A.Add(TTOMLInteger.Create(1));
    A.Add(TTOMLInteger.Create(2));
    A.Add(TTOMLInteger.Create(3));
    Table.Add('numbers', A);  { Table takes ownership of A }
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(3, Length(Target.Numbers));
    Assert.AreEqual<Integer>(1, Target.Numbers[0]);
    Assert.AreEqual<Integer>(2, Target.Numbers[1]);
    Assert.AreEqual<Integer>(3, Target.Numbers[2]);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderArrayTests.ArrayOfString_RoundTrips;
var Target: TArrayTarget; Table: TTOMLTable; A: TTOMLArray;
begin
  Target := TArrayTarget.Create;
  Table := TTOMLTable.Create;
  A := TTOMLArray.Create;
  try
    A.Add(TTOMLString.Create('alice'));
    A.Add(TTOMLString.Create('bob'));
    Table.Add('names', A);
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(2, Length(Target.Names));
    Assert.AreEqual('alice', Target.Names[0]);
    Assert.AreEqual('bob', Target.Names[1]);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderArrayTests.ArrayOfBoolean_RoundTrips;
var Target: TArrayTarget; Table: TTOMLTable; A: TTOMLArray;
begin
  Target := TArrayTarget.Create;
  Table := TTOMLTable.Create;
  A := TTOMLArray.Create;
  try
    A.Add(TTOMLBoolean.Create(True));
    A.Add(TTOMLBoolean.Create(False));
    Table.Add('flags', A);
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(2, Length(Target.Flags));
    Assert.IsTrue(Target.Flags[0]);
    Assert.IsFalse(Target.Flags[1]);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderArrayTests.ArrayOfDouble_RoundTrips;
var Target: TArrayTarget; Table: TTOMLTable; A: TTOMLArray;
begin
  Target := TArrayTarget.Create;
  Table := TTOMLTable.Create;
  A := TTOMLArray.Create;
  try
    A.Add(TTOMLFloat.Create(1.5));
    A.Add(TTOMLFloat.Create(2.5));
    Table.Add('floats', A);
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(2, Length(Target.Floats));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderArrayTests.EmptyArray_AssignsZeroLength;
var Target: TArrayTarget; Table: TTOMLTable; A: TTOMLArray;
begin
  Target := TArrayTarget.Create;
  Target.Numbers := [99, 100, 101];  { pre-fill }
  Table := TTOMLTable.Create;
  A := TTOMLArray.Create;
  try
    Table.Add('numbers', A);
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(0, Length(Target.Numbers));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderArrayTests.SetOfEnum_FromStringArray;
var Target: TArrayTarget; Table: TTOMLTable; A: TTOMLArray;
begin
  Target := TArrayTarget.Create;
  Table := TTOMLTable.Create;
  A := TTOMLArray.Create;
  try
    A.Add(TTOMLString.Create('clRed'));
    A.Add(TTOMLString.Create('clBlue'));
    Table.Add('colors', A);
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(clRed in Target.Colors);
    Assert.IsFalse(clGreen in Target.Colors);
    Assert.IsTrue(clBlue in Target.Colors);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderArrayTests.SetOfEnum_FromAltNamesIfPresent;
var Target: TAltNamesTarget; Table: TTOMLTable; A: TTOMLArray;
begin
  Target := TAltNamesTarget.Create;
  Table := TTOMLTable.Create;
  A := TTOMLArray.Create;
  try
    A.Add(TTOMLString.Create('red'));
    A.Add(TTOMLString.Create('blue'));
    Table.Add('colors', A);
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsTrue(clRed in Target.Colors);
    Assert.IsFalse(clGreen in Target.Colors);
    Assert.IsTrue(clBlue in Target.Colors);
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderArrayTests);

end.
