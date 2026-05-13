{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.BoolFloat
  Purpose:   Writer support for Boolean and floating-point scalars.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.BoolFloat;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper;

type
  TBoolFloatSample = class
  public
    BBool:      Boolean;
    BByteBool:  ByteBool;
    BWordBool:  WordBool;
    BLongBool:  LongBool;
    FFSingle:   Single;    // FF prefix: strip one F -> FSingle -> f_single
    FFDouble:   Double;    // FF prefix: strip one F -> FDouble -> f_double
    FFExtended: Extended;  // FF prefix: strip one F -> FExtended -> f_extended
    FFCurrency: Currency;  // FF prefix: strip one F -> FCurrency -> f_currency
  end;

  [TestFixture]
  TWriterBoolFloatTests = class
  published
    [Test] procedure Boolean_True;
    [Test] procedure Boolean_False;
    [Test] procedure ByteBool_True;
    [Test] procedure WordBool_True;
    [Test] procedure LongBool_True;
    [Test] procedure Single_RoundTrips;
    [Test] procedure Double_RoundTrips;
    [Test] procedure Extended_RoundTrips;
    [Test] procedure Currency_RoundTrips;
  end;

implementation

uses
  System.SysUtils,
  System.Math;

procedure TWriterBoolFloatTests.Boolean_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Boolean_False;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BBool := False;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('b_bool', V),
        'False boolean must be omitted under timNotDefault');
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.ByteBool_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BByteBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_byte_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.WordBool_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BWordBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_word_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.LongBool_True;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.BLongBool := True;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('b_long_bool', V));
      Assert.IsTrue(V.AsBoolean);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Single_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FFSingle := 3.14;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_single', V));
      Assert.IsTrue(SameValue(3.14, V.AsFloat, 0.0001));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Double_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FFDouble := 2.718281828;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_double', V));
      Assert.IsTrue(SameValue(2.718281828, V.AsFloat, 1e-9));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Extended_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FFExtended := 1.5;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_extended', V));
      Assert.IsTrue(SameValue(1.5, V.AsFloat, 1e-9));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterBoolFloatTests.Currency_RoundTrips;
var S: TBoolFloatSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TBoolFloatSample.Create;
  try
    S.FFCurrency := 19.99;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('f_currency', V));
      Assert.IsTrue(SameValue(19.99, V.AsFloat, 0.001));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterBoolFloatTests);

end.
