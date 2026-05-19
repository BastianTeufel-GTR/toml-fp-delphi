{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Integers
  Purpose:   Reader support for every Pascal integer scalar type.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Integers;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TIntegerTarget = class
  public
    AShortInt:  ShortInt;
    ASmallInt:  SmallInt;
    AInteger:   Integer;
    AInt64:     Int64;
    AByte:      Byte;
    AWord:      Word;
    ACardinal:  Cardinal;
    AUint64:    UInt64;
  end;

  [TestFixture]
  TReaderIntegerTests = class
  published
    [Test] procedure ShortInt_RoundTrips;
    [Test] procedure SmallInt_RoundTrips;
    [Test] procedure Integer_RoundTrips;
    [Test] procedure Int64_RoundTrips;
    [Test] procedure Byte_RoundTrips;
    [Test] procedure Word_RoundTrips;
    [Test] procedure Cardinal_RoundTrips;
    [Test] procedure UInt64_RoundTrips;
    [Test] procedure NegativeInteger_RoundTrips;
    [Test] procedure ValueAboveByteRange_Raises;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderIntegerTests.ShortInt_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_short_int', TTOMLInteger.Create(-42));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(-42, Target.AShortInt);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.SmallInt_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_small_int', TTOMLInteger.Create(-1234));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(-1234, Target.ASmallInt);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.Integer_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_integer', TTOMLInteger.Create(1000000));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(1000000, Target.AInteger);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.Int64_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_int64', TTOMLInteger.Create(Int64.MaxValue));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Int64>(Int64.MaxValue, Target.AInt64);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.Byte_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_byte', TTOMLInteger.Create(200));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(200, Target.AByte);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.Word_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_word', TTOMLInteger.Create(50000));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(50000, Target.AWord);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.Cardinal_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_cardinal', TTOMLInteger.Create(3000000000));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Int64>(Int64(3000000000), Int64(Target.ACardinal));
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.UInt64_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_uint64', TTOMLInteger.Create(Int64.MaxValue));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<UInt64>(UInt64(Int64.MaxValue), Target.AUint64);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.NegativeInteger_RoundTrips;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_integer', TTOMLInteger.Create(-7));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(-7, Target.AInteger);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderIntegerTests.ValueAboveByteRange_Raises;
var Target: TIntegerTarget; Table: TTOMLTable;
begin
  Target := TIntegerTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('a_byte', TTOMLInteger.Create(300));
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(Target, Table); end,
      ETomlMapperException);
  finally
    Table.Free;
    Target.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderIntegerTests);

end.
