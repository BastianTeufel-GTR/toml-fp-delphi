unit TOML.Tests.Mapper.SerializerInfra;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Rtti, System.TypInfo,
  TOML.Types,
  TOML.Mapper.Types;

type
  TS5_DummySerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS5_DummyFactory = class(TTomlFactory)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Build(AType: TRttiType; AToml: TTOMLValue): TObject; override;
  end;

  [TestFixture]
  TSerializerInfraTests = class
  public
    [Test] procedure CustomSerializer_GetTargetInfo_ReturnsTypeInfo;
    [Test] procedure CustomSerializer_CanHandle_DefaultMatchesGetTargetInfo;
    [Test] procedure CustomSerializer_CanHandle_RejectsOtherType;
    [Test] procedure Factory_GetTargetInfo_ReturnsTypeInfo;
  end;

implementation

{ TS5_DummySerializer }

class function TS5_DummySerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(Integer);
end;

function TS5_DummySerializer.Serialize(const AValue: TValue;
                                       AContext: ITomlSerializerContext): TTOMLValue;
begin
  Result := nil;
end;

function TS5_DummySerializer.Deserialize(AToml: TTOMLValue; const AData: TValue;
                                         AContext: ITomlDeserializerContext): TValue;
begin
  Result := TValue.Empty;
end;

{ TS5_DummyFactory }

class function TS5_DummyFactory.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TObject);
end;

function TS5_DummyFactory.Build(AType: TRttiType; AToml: TTOMLValue): TObject;
begin
  Result := nil;
end;

{ TSerializerInfraTests }

procedure TSerializerInfraTests.CustomSerializer_GetTargetInfo_ReturnsTypeInfo;
begin
  Assert.IsTrue(TS5_DummySerializer.GetTargetInfo = TypeInfo(Integer));
end;

procedure TSerializerInfraTests.CustomSerializer_CanHandle_DefaultMatchesGetTargetInfo;
begin
  Assert.IsTrue(TS5_DummySerializer.CanHandle(TypeInfo(Integer)));
end;

procedure TSerializerInfraTests.CustomSerializer_CanHandle_RejectsOtherType;
begin
  Assert.IsFalse(TS5_DummySerializer.CanHandle(TypeInfo(string)));
end;

procedure TSerializerInfraTests.Factory_GetTargetInfo_ReturnsTypeInfo;
begin
  Assert.IsTrue(TS5_DummyFactory.GetTargetInfo = TypeInfo(TObject));
end;

initialization
  TDUnitX.RegisterTestFixture(TSerializerInfraTests);

end.
