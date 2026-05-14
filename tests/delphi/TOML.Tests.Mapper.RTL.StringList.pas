unit TOML.Tests.Mapper.RTL.StringList;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Classes,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Config, TOML.Mapper.Serializers.RTL;

type
  TS5L_Notes = class
  public
    Title: string;
    Items: TStringList;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TStringListSerializerTests = class
  public
    [Test] procedure WritesAsArrayOfStrings;
    [Test] procedure ReadsFromArrayOfStrings;
    [Test] procedure RoundTrips;
  end;

implementation

constructor TS5L_Notes.Create;
begin inherited; Items := TStringList.Create; end;

destructor TS5L_Notes.Destroy;
begin Items.Free; inherited; end;

procedure TStringListSerializerTests.WritesAsArrayOfStrings;
var
  Cfg: ITomlMapperConfig;
  N:   TS5L_Notes;
  T:   TTOMLTable; V: TTOMLValue; A: TTOMLArray;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlStringListSerializer);
  N := TS5L_Notes.Create;
  try
    N.Title := 't';
    N.Items.Add('a'); N.Items.Add('b');
    T := TTomlMapper.ObjectToToml(N, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('items', V));
      A := V as TTOMLArray;
      Assert.AreEqual<Int64>(2, A.Count);
      Assert.AreEqual('a', TTOMLString(A.Items[0]).Value);
      Assert.AreEqual('b', TTOMLString(A.Items[1]).Value);
    finally T.Free; end;
  finally N.Free; end;
end;

procedure TStringListSerializerTests.ReadsFromArrayOfStrings;
const SRC = 'title = "t"' + sLineBreak +
            'items = ["x", "y", "z"]' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  N:   TS5L_Notes;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlStringListSerializer);
  N := TTomlMapper.TomlToObject<TS5L_Notes>(SRC, Cfg);
  try
    Assert.AreEqual<Int64>(3, N.Items.Count);
    Assert.AreEqual('y', N.Items[1]);
  finally N.Free; end;
end;

procedure TStringListSerializerTests.RoundTrips;
var
  Cfg: ITomlMapperConfig;
  Src, Dst: TS5L_Notes;
  Toml: string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlStringListSerializer);
  Src := TS5L_Notes.Create;
  try
    Src.Title := 'r';
    Src.Items.Add('one'); Src.Items.Add('two'); Src.Items.Add('three');
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5L_Notes>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(3, Dst.Items.Count);
      Assert.AreEqual('three', Dst.Items[2]);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TStringListSerializerTests);

end.
