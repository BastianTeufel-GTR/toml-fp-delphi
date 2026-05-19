{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.Integers
  Purpose:   Writer support for every Pascal integer scalar type.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.Integers;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TIntegerSample = class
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

  TOverflowSample = class
  public
    Big: UInt64;
  end;

  [TestFixture]
  TWriterIntegerTests = class
  private
    function GetInt(ATable: TTOMLTable; const AKey: string): Int64;
  published
    [Test] procedure ShortInt_RoundTrips;
    [Test] procedure SmallInt_RoundTrips;
    [Test] procedure Integer_RoundTrips;
    [Test] procedure Int64_RoundTrips;
    [Test] procedure Byte_RoundTrips;
    [Test] procedure Word_RoundTrips;
    [Test] procedure Cardinal_RoundTrips;
    [Test] procedure UInt64_InRange_RoundTrips;
    [Test] procedure UInt64_AboveInt64Max_Raises;
    [Test] procedure NegativeInteger_RoundTrips;
  end;

implementation

uses
  System.SysUtils;

function TWriterIntegerTests.GetInt(ATable: TTOMLTable; const AKey: string): Int64;
var
  V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V),
                Format('Key %s missing', [AKey]));
  Result := V.AsInteger;
end;

procedure TWriterIntegerTests.ShortInt_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AShortInt := -42;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(-42, GetInt(Table, 'a_short_int'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.SmallInt_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.ASmallInt := -1234;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(-1234, GetInt(Table, 'a_small_int'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Integer_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AInteger := 1000000;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(1000000, GetInt(Table, 'a_integer'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Int64_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AInt64 := Int64.MaxValue;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(Int64.MaxValue, GetInt(Table, 'a_int64'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Byte_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AByte := 200;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(200, GetInt(Table, 'a_byte'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Word_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AWord := 50000;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(50000, GetInt(Table, 'a_word'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.Cardinal_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.ACardinal := 3000000000;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(3000000000, GetInt(Table, 'a_cardinal'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.UInt64_InRange_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AUint64 := UInt64(Int64.MaxValue);
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(Int64.MaxValue, GetInt(Table, 'a_uint64'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.UInt64_AboveInt64Max_Raises;
var Sample: TOverflowSample;
begin
  Sample := TOverflowSample.Create;
  try
    Sample.Big := UInt64(Int64.MaxValue) + 1;
    Assert.WillRaise(
      procedure begin TTomlMapper.ObjectToToml(Sample).Free; end,
      ETomlMapperException);
  finally Sample.Free; end;
end;

procedure TWriterIntegerTests.NegativeInteger_RoundTrips;
var Sample: TIntegerSample; Table: TTOMLTable;
begin
  Sample := TIntegerSample.Create;
  try
    Sample.AInteger := -7;
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.AreEqual<Int64>(-7, GetInt(Table, 'a_integer'));
    finally Table.Free; end;
  finally Sample.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterIntegerTests);

end.
