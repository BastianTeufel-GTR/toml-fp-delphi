unit TOML.Tests.Mapper.Records;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types, TOML.Mapper;

type
  TSize = record
    W, H: Integer;
  end;

  TImg = class
  public
    Name: string;
    Size: TSize;
  end;

  [TestFixture]
  TRecordTests = class
  public
    [Test] procedure Record_WritesAsInlineTable;
    [Test] procedure Record_ReadsFromInlineTable;
    [Test] procedure Record_ReadsFromStandardTable;
    [Test] procedure Record_RoundTrips;
  end;

implementation

procedure TRecordTests.Record_WritesAsInlineTable;
var I: TImg; T: TTOMLTable; V: TTOMLValue;
begin
  I := TImg.Create;
  try
    I.Name := 'a'; I.Size.W := 10; I.Size.H := 20;
    T := TTomlMapper.ObjectToToml(I);
    try
      Assert.IsTrue(T.TryGetValue('size', V));
      Assert.AreEqual(Ord(tvtInlineTable), Ord(V.ValueType));
    finally T.Free; end;
  finally I.Free; end;
end;

procedure TRecordTests.Record_ReadsFromInlineTable;
const SRC = 'name = "x"' + sLineBreak +
            'size = { w = 3, h = 4 }' + sLineBreak;
var I: TImg;
begin
  I := TTomlMapper.TomlToObject<TImg>(SRC);
  try
    Assert.AreEqual('x', I.Name);
    Assert.AreEqual<Int64>(3, I.Size.W);
    Assert.AreEqual<Int64>(4, I.Size.H);
  finally I.Free; end;
end;

procedure TRecordTests.Record_ReadsFromStandardTable;
const SRC = 'name = "x"' + sLineBreak +
            '[size]' + sLineBreak +
            'w = 5' + sLineBreak + 'h = 6' + sLineBreak;
var I: TImg;
begin
  I := TTomlMapper.TomlToObject<TImg>(SRC);
  try
    Assert.AreEqual<Int64>(5, I.Size.W);
    Assert.AreEqual<Int64>(6, I.Size.H);
  finally I.Free; end;
end;

procedure TRecordTests.Record_RoundTrips;
var Src, Dst: TImg; Toml: string;
begin
  Src := TImg.Create;
  try
    Src.Name := 'r'; Src.Size.W := 7; Src.Size.H := 8;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TImg>(Toml);
    try
      Assert.AreEqual('r',      Dst.Name);
      Assert.AreEqual<Int64>(7, Dst.Size.W);
      Assert.AreEqual<Int64>(8, Dst.Size.H);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRecordTests);

end.
