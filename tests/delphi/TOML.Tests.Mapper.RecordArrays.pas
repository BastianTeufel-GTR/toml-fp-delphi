unit TOML.Tests.Mapper.RecordArrays;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, TOML, TOML.Types, TOML.Mapper;

type
  TPt = record X, Y: Integer; end;

  TPath = class
  public
    Name:   string;
    Points: TArray<TPt>;
  end;

  [TestFixture]
  TRecordArrayTests = class
  public
    [Test] procedure WritesAsArrayOfInlineTables;
    [Test] procedure RoundTrips;
  end;

implementation

procedure TRecordArrayTests.WritesAsArrayOfInlineTables;
var
  P: TPath; T: TTOMLTable; V: TTOMLValue; A: TTOMLArray;
begin
  P := TPath.Create;
  try
    P.Name := 'p';
    SetLength(P.Points, 2);
    P.Points[0].X := 1; P.Points[0].Y := 2;
    P.Points[1].X := 3; P.Points[1].Y := 4;
    T := TTomlMapper.ObjectToToml(P);
    try
      Assert.IsTrue(T.TryGetValue('points', V));
      A := V as TTOMLArray;
      Assert.AreEqual<Int64>(2, A.Count);
      Assert.AreEqual(Ord(tvtInlineTable), Ord(A.Items[0].ValueType));
    finally T.Free; end;
  finally P.Free; end;
end;

procedure TRecordArrayTests.RoundTrips;
var Src, Dst: TPath; Toml: string;
begin
  Src := TPath.Create;
  try
    Src.Name := 'r';
    SetLength(Src.Points, 2);
    Src.Points[0].X := 1; Src.Points[0].Y := 2;
    Src.Points[1].X := 3; Src.Points[1].Y := 4;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TPath>(Toml);
    try
      Assert.AreEqual<Int64>(2, Length(Dst.Points));
      Assert.AreEqual<Int64>(3, Dst.Points[1].X);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRecordArrayTests);

end.
