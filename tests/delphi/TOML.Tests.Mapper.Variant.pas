unit TOML.Tests.Mapper.Variant;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Variants,
  TOML, TOML.Types, TOML.Mapper;

type
  TS6V_Box = class
  public
    Name: string;
    Any:  Variant;
  end;

  [TestFixture]
  TVariantWriteTests = class
  public
    [Test] procedure VariantInteger_EmitsAsInteger;
    [Test] procedure VariantFloat_EmitsAsFloat;
    [Test] procedure VariantString_EmitsAsString;
    [Test] procedure VariantBoolean_EmitsAsBoolean;
    [Test] procedure VariantNull_Omitted;
  end;

  [TestFixture]
  TVariantRoundTripTests = class
  public
    [Test] procedure RoundTrips_Integer;
    [Test] procedure RoundTrips_String;
  end;

implementation

procedure TVariantWriteTests.VariantInteger_EmitsAsInteger;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Name := 'b'; B.Any := 42;
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.IsTrue(V is TTOMLInteger);
      Assert.AreEqual<Int64>(42, TTOMLInteger(V).Value);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantFloat_EmitsAsFloat;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Any := Double(3.14);
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.IsTrue(V is TTOMLFloat);
      Assert.AreEqual(3.14, TTOMLFloat(V).Value, 0.0001);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantString_EmitsAsString;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Any := 'hello';
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.AreEqual('hello', TTOMLString(V).Value);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantBoolean_EmitsAsBoolean;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Any := True;
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsTrue(T.TryGetValue('any', V));
      Assert.IsTrue(V is TTOMLBoolean);
      Assert.IsTrue(TTOMLBoolean(V).Value);
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantWriteTests.VariantNull_Omitted;
var B: TS6V_Box; T: TTOMLTable; V: TTOMLValue;
begin
  B := TS6V_Box.Create;
  try
    B.Name := 'n'; B.Any := Null;
    T := TTomlMapper.ObjectToToml(B);
    try
      Assert.IsFalse(T.TryGetValue('any', V));
    finally T.Free; end;
  finally B.Free; end;
end;

procedure TVariantRoundTripTests.RoundTrips_Integer;
var Src, Dst: TS6V_Box; Toml: string;
begin
  Src := TS6V_Box.Create;
  try
    Src.Name := 'r'; Src.Any := 99;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6V_Box>(Toml);
    try
      Assert.AreEqual<Int64>(99, Integer(Dst.Any));
    finally Dst.Free; end;
  finally Src.Free; end;
end;

procedure TVariantRoundTripTests.RoundTrips_String;
var Src, Dst: TS6V_Box; Toml: string;
begin
  Src := TS6V_Box.Create;
  try
    Src.Name := 'r'; Src.Any := 'world';
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS6V_Box>(Toml);
    try
      Assert.AreEqual('world', string(Dst.Any));
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVariantWriteTests);
  TDUnitX.RegisterTestFixture(TVariantRoundTripTests);

end.
