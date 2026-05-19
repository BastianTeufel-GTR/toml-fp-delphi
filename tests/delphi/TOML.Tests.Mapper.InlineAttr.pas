unit TOML.Tests.Mapper.InlineAttr;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Attributes;

type
  TPoint = class
  public
    X, Y: Integer;
  end;

  TShape = class
  public
    Name: string;
    [TomlInline]
    Origin: TPoint;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TInlineTests = class
  public
    [Test] procedure InlineAttribute_ProducesInlineTable;
    [Test] procedure InlineAttribute_SerializesAsBraces;
    [Test] procedure InlineAttribute_RoundTrips;
  end;

implementation

uses
  TOML;

constructor TShape.Create;
begin
  inherited;
  Origin := TPoint.Create;
end;

destructor TShape.Destroy;
begin
  Origin.Free;
  inherited;
end;

procedure TInlineTests.InlineAttribute_ProducesInlineTable;
var
  S: TShape;
  T: TTOMLTable;
  Sub: TTOMLValue;
begin
  S := TShape.Create;
  try
    S.Name := 'sq';
    S.Origin.X := 1; S.Origin.Y := 2;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue(T.TryGetValue('origin', Sub));
      Assert.IsTrue(Sub is TTOMLTable);
      Assert.AreEqual(Ord(tvtInlineTable), Ord(Sub.ValueType));
    finally
      T.Free;
    end;
  finally
    S.Free;
  end;
end;

procedure TInlineTests.InlineAttribute_SerializesAsBraces;
var
  S: TShape;
  Output: string;
begin
  S := TShape.Create;
  try
    S.Name := 'sq';
    S.Origin.X := 1; S.Origin.Y := 2;
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.Contains(Output, 'origin = {');
    Assert.Contains(Output, 'x = 1');
    Assert.Contains(Output, 'y = 2');
  finally
    S.Free;
  end;
end;

procedure TInlineTests.InlineAttribute_RoundTrips;
var
  Src, Dst: TShape;
  Toml: string;
begin
  Src := TShape.Create;
  try
    Src.Name := 'sq';
    Src.Origin.X := 7; Src.Origin.Y := 9;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst := TTomlMapper.TomlToObject<TShape>(Toml);
    try
      Assert.AreEqual('sq',         Dst.Name);
      Assert.AreEqual<Int64>(7,     Dst.Origin.X);
      Assert.AreEqual<Int64>(9,     Dst.Origin.Y);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TInlineTests);

end.
