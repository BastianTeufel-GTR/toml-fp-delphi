unit TOML.Tests.Mapper.RTL.Guid;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Config;

type
  TS5G_Tag = class
  public
    Name: string;
    Id:   TGUID;
  end;

  [TestFixture]
  TGuidSerializerTests = class
  public
    [Test] procedure WritesAsLowercaseString;
    [Test] procedure ReadsFromString;
    [Test] procedure RoundTrips;
  end;

implementation

procedure TGuidSerializerTests.WritesAsLowercaseString;
var
  Tag: TS5G_Tag;
  T:   TTOMLTable;
  V:   TTOMLValue;
begin
  Tag := TS5G_Tag.Create;
  try
    Tag.Name := 'main';
    Tag.Id   := StringToGUID('{11111111-2222-3333-4444-555555555555}');
    T := TTomlMapper.ObjectToToml(Tag);
    try
      Assert.IsTrue(T.TryGetValue('id', V));
      Assert.IsTrue(V is TTOMLString);
      Assert.AreEqual('11111111-2222-3333-4444-555555555555',
                      TTOMLString(V).Value);
    finally T.Free; end;
  finally Tag.Free; end;
end;

procedure TGuidSerializerTests.ReadsFromString;
const SRC = 'name = "n"' + sLineBreak +
            'id = "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"' + sLineBreak;
var
  Tag: TS5G_Tag;
begin
  Tag := TTomlMapper.TomlToObject<TS5G_Tag>(SRC);
  try
    Assert.IsTrue(IsEqualGUID(Tag.Id,
      StringToGUID('{aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee}')));
  finally Tag.Free; end;
end;

procedure TGuidSerializerTests.RoundTrips;
var
  Src, Dst: TS5G_Tag;
  Toml: string;
begin
  Src := TS5G_Tag.Create;
  try
    Src.Name := 'r';
    Src.Id   := StringToGUID('{0F00BA12-1234-5678-9ABC-DEF012345678}');
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TS5G_Tag>(Toml);
    try
      Assert.IsTrue(IsEqualGUID(Src.Id, Dst.Id));
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TGuidSerializerTests);

end.
