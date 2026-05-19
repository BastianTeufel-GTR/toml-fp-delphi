{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.RoundTrip.FailureModes
  Purpose:   Advanced round-trip tests for Nullable<T>, Variant, and
             TDictionary members.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.RoundTrip.FailureModes;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.Variants,
  DUnitX.TestFramework,
  TOML,
  TOML.Mapper,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.Nullables;

type
  TAdvancedBag = class
  public
    OptionalInt: Nullable<Integer>;
    OptionalStr: Nullable<string>;
    AnyValue:    Variant;
    Properties:  TDictionary<string, string>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TAdvancedRoundTripTests = class
  public
    [Test] procedure NullableSet_RoundTrip;
    [Test] procedure NullableNull_OmittedAndPreserved;
    [Test] procedure Variant_RoundTrip_String;
    [Test] procedure Variant_RoundTrip_Integer;
    [Test] procedure Dictionary_StringString_RoundTrip;
  end;

implementation

{ TAdvancedBag }

constructor TAdvancedBag.Create;
begin
  inherited Create;
  Properties := TDictionary<string, string>.Create;
end;

destructor TAdvancedBag.Destroy;
begin
  Properties.Free;
  inherited Destroy;
end;

{ TAdvancedRoundTripTests }

procedure TAdvancedRoundTripTests.NullableSet_RoundTrip;
var
  Src, Dst: TAdvancedBag;
  Toml: string;
begin
  Src := TAdvancedBag.Create;
  try
    Src.OptionalInt := Nullable<Integer>.Create(99);
    Src.OptionalStr := 'present';
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAdvancedBag>(Toml);
    try
      Assert.IsTrue(Dst.OptionalInt.HasValue);
      Assert.AreEqual<Integer>(99, Dst.OptionalInt.Value);
      Assert.IsTrue(Dst.OptionalStr.HasValue);
      Assert.AreEqual('present', Dst.OptionalStr.Value);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TAdvancedRoundTripTests.NullableNull_OmittedAndPreserved;
var
  Src, Dst: TAdvancedBag;
  Toml: string;
begin
  Src := TAdvancedBag.Create;
  try
    Src.OptionalInt.Clear;
    Src.OptionalStr.Clear;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Assert.IsFalse(Toml.Contains('optional_int'),
      'Cleared Nullable<Integer> must be omitted from TOML output');
    Assert.IsFalse(Toml.Contains('optional_str'),
      'Cleared Nullable<string> must be omitted from TOML output');
    Dst := TTomlMapper.TomlToObject<TAdvancedBag>(Toml);
    try
      Assert.IsFalse(Dst.OptionalInt.HasValue);
      Assert.IsFalse(Dst.OptionalStr.HasValue);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TAdvancedRoundTripTests.Variant_RoundTrip_String;
var
  Src, Dst: TAdvancedBag;
  Toml: string;
begin
  Src := TAdvancedBag.Create;
  try
    Src.AnyValue := 'variant-string';
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAdvancedBag>(Toml);
    try
      Assert.AreEqual('variant-string', VarToStr(Dst.AnyValue));
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TAdvancedRoundTripTests.Variant_RoundTrip_Integer;
var
  Src, Dst: TAdvancedBag;
  Toml: string;
begin
  Src := TAdvancedBag.Create;
  try
    Src.AnyValue := 12345;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAdvancedBag>(Toml);
    try
      Assert.AreEqual(Int64(12345), Int64(Dst.AnyValue));
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TAdvancedRoundTripTests.Dictionary_StringString_RoundTrip;
var
  Src, Dst: TAdvancedBag;
  Toml: string;
begin
  Src := TAdvancedBag.Create;
  try
    Src.Properties.Add('alpha', 'one');
    Src.Properties.Add('beta',  'two');
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TAdvancedBag>(Toml);
    try
      Assert.AreEqual<Integer>(2, Dst.Properties.Count);
      Assert.AreEqual('one', Dst.Properties['alpha']);
      Assert.AreEqual('two', Dst.Properties['beta']);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TAdvancedRoundTripTests);

end.
