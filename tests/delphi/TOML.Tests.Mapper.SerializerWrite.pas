{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.SerializerWrite
  Purpose:   End-to-end writer tests exercising the custom-serializer dispatch
             path in TTomlWriter.MakeScalarValue. Covers both the registry
             path (type registered via ITomlMapperConfig.RegisterSerializer)
             and the member-attribute path ([TomlSerialize(...)]).

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.SerializerWrite;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.TypInfo, System.Rtti,
  TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Config, TOML.Mapper.Attributes;

type
  TS5W_IPv4 = record
    A, B, C, D: Byte;
  end;

  TS5W_IPv4Serializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS5W_Host = class
  public
    Name: string;
    Addr: TS5W_IPv4;
  end;

  TS5W_MemberLevelHost = class
  public
    Name: string;
    [TomlSerialize(TS5W_IPv4Serializer)]
    Addr: TS5W_IPv4;
  end;

  [TestFixture]
  TSerializerWriteTests = class
  public
    [Test] procedure Registry_SerializesIPv4AsString;
    [Test] procedure MemberAttribute_OverridesAndSerializesAsString;
  end;

implementation

class function TS5W_IPv4Serializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TS5W_IPv4);
end;

function TS5W_IPv4Serializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  V: TS5W_IPv4;
  S: string;
begin
  V := AValue.AsType<TS5W_IPv4>;
  S := Format('%d.%d.%d.%d', [V.A, V.B, V.C, V.D]);
  Result := TTOMLString.Create(S, tssBasic);
end;

function TS5W_IPv4Serializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
begin
  Result := TValue.Empty;
end;

procedure TSerializerWriteTests.Registry_SerializesIPv4AsString;
var
  H:   TS5W_Host;
  Cfg: ITomlMapperConfig;
  T:   TTOMLTable;
  V:   TTOMLValue;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5W_IPv4Serializer);
  H := TS5W_Host.Create;
  try
    H.Name := 'h';
    H.Addr.A := 192; H.Addr.B := 168; H.Addr.C := 1; H.Addr.D := 7;
    T := TTomlMapper.ObjectToToml(H, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('addr', V));
      Assert.IsTrue(V is TTOMLString);
      Assert.AreEqual('192.168.1.7', TTOMLString(V).Value);
    finally T.Free; end;
  finally H.Free; end;
end;

procedure TSerializerWriteTests.MemberAttribute_OverridesAndSerializesAsString;
var
  H:   TS5W_MemberLevelHost;
  T:   TTOMLTable;
  V:   TTOMLValue;
begin
  H := TS5W_MemberLevelHost.Create;
  try
    H.Name := 'h';
    H.Addr.A := 10; H.Addr.B := 0; H.Addr.C := 0; H.Addr.D := 1;
    T := TTomlMapper.ObjectToToml(H);
    try
      Assert.IsTrue(T.TryGetValue('addr', V));
      Assert.IsTrue(V is TTOMLString);
      Assert.AreEqual('10.0.0.1', TTOMLString(V).Value);
    finally T.Free; end;
  finally H.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSerializerWriteTests);

end.
