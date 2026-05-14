unit TOML.Tests.Mapper.SerializerRead;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.TypInfo, System.Rtti, System.StrUtils,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config, TOML.Mapper.Attributes;

type
  TS5R_IPv4 = record
    A, B, C, D: Byte;
  end;

  TS5R_IPv4Serializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS5R_Host = class
  public
    Name: string;
    Addr: TS5R_IPv4;
  end;

  [TestFixture]
  TSerializerReadTests = class
  public
    [Test] procedure Registry_DeserializesFromString;
    [Test] procedure RoundTripPreservesIPv4;
  end;

implementation

class function TS5R_IPv4Serializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TS5R_IPv4);
end;

function TS5R_IPv4Serializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var V: TS5R_IPv4;
begin
  V := AValue.AsType<TS5R_IPv4>;
  Result := TTOMLString.Create(
    Format('%d.%d.%d.%d', [V.A, V.B, V.C, V.D]), tssBasic);
end;

function TS5R_IPv4Serializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  S:     string;
  Parts: TArray<string>;
  V:     TS5R_IPv4;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create('TS5R_IPv4: expected string', '');
  S := TTOMLString(AToml).Value;
  Parts := SplitString(S, '.');
  if Length(Parts) <> 4 then
    raise ETomlMapperException.Create('TS5R_IPv4: malformed "' + S + '"', '');
  V.A := StrToInt(Parts[0]);
  V.B := StrToInt(Parts[1]);
  V.C := StrToInt(Parts[2]);
  V.D := StrToInt(Parts[3]);
  Result := TValue.From<TS5R_IPv4>(V);
end;

procedure TSerializerReadTests.Registry_DeserializesFromString;
const
  SRC = 'name = "h"' + sLineBreak + 'addr = "1.2.3.4"' + sLineBreak;
var
  Cfg: ITomlMapperConfig;
  H:   TS5R_Host;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5R_IPv4Serializer);
  H := TTomlMapper.TomlToObject<TS5R_Host>(SRC, Cfg);
  try
    Assert.AreEqual('h', H.Name);
    Assert.AreEqual<Int64>(1, H.Addr.A);
    Assert.AreEqual<Int64>(4, H.Addr.D);
  finally H.Free; end;
end;

procedure TSerializerReadTests.RoundTripPreservesIPv4;
var
  Cfg:      ITomlMapperConfig;
  Src, Dst: TS5R_Host;
  Toml:     string;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5R_IPv4Serializer);
  Src := TS5R_Host.Create;
  try
    Src.Name   := 'h';
    Src.Addr.A := 10; Src.Addr.B := 0; Src.Addr.C := 0; Src.Addr.D := 250;
    Toml := TTomlMapper.ObjectToTomlString(Src, Cfg);
    Dst  := TTomlMapper.TomlToObject<TS5R_Host>(Toml, Cfg);
    try
      Assert.AreEqual<Int64>(10,  Dst.Addr.A);
      Assert.AreEqual<Int64>(250, Dst.Addr.D);
    finally Dst.Free; end;
  finally Src.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSerializerReadTests);

end.
