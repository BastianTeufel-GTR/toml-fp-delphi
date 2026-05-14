unit TOML.Tests.Mapper.RTL.Bytes;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.NetEncoding,
  TOML.Types, TOML.Mapper.Types,
  TOML.Mapper, TOML.Mapper.Config, TOML.Mapper.Serializers.RTL;

type
  TS5B_Payload = class
  public
    Name: string;
    Data: TBytes;
  end;

  [TestFixture]
  TBytesSerializerTests = class
  public
    [Test] procedure WritesAsBase64String;
    [Test] procedure ReadsFromBase64String;
    [Test] procedure RoundTripPreservesAllBytes;
    [Test] procedure EmptyBytes_RoundTrips;
  end;

implementation

procedure TBytesSerializerTests.WritesAsBase64String;
var
  Cfg: ITomlMapperConfig;
  P:   TS5B_Payload;
  T:   TTOMLTable;
  V:   TTOMLValue;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer);
  P := TS5B_Payload.Create;
  try
    P.Name := 'p';
    P.Data := TBytes.Create($48, $69);   // 'Hi'
    T := TTomlMapper.ObjectToToml(P, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('data', V));
      Assert.AreEqual('SGk=', TTOMLString(V).Value);
    finally T.Free; end;
  finally P.Free; end;
end;

procedure TBytesSerializerTests.ReadsFromBase64String;
const SRC = 'name = "p"' + sLineBreak +
            'data = "SGVsbG8="' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  P:   TS5B_Payload;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer);
  P := TTomlMapper.TomlToObject<TS5B_Payload>(SRC, Cfg);
  try
    Assert.AreEqual<Int64>(5, Length(P.Data));
    Assert.AreEqual<Int64>(Ord('H'), P.Data[0]);
    Assert.AreEqual<Int64>(Ord('o'), P.Data[4]);
  finally P.Free; end;
end;

procedure TBytesSerializerTests.RoundTripPreservesAllBytes;
var
  Cfg:      ITomlMapperConfig;
  Src, Dst: TS5B_Payload;
  Toml:     string;
  I:        Integer;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer);
  Src := TS5B_Payload.Create;
  try
    SetLength(Src.Data, 256);
    for I := 0 to 255 do Src.Data[I] := I;
    Src.Name := 'all';
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5B_Payload>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(256, Length(Dst.Data));
      for I := 0 to 255 do
        Assert.AreEqual<Int64>(I, Dst.Data[I]);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

procedure TBytesSerializerTests.EmptyBytes_RoundTrips;
var
  Cfg:      ITomlMapperConfig;
  Src, Dst: TS5B_Payload;
  Toml:     string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TTomlBytesSerializer)
         .SetDefaultIncludeMode(timAlways);
  Src := TS5B_Payload.Create;
  try
    Src.Name := 'e';
    SetLength(Src.Data, 0);
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst := TTomlMapper.TomlToObject<TS5B_Payload>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(0, Length(Dst.Data));
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TBytesSerializerTests);

end.
