unit TOML.Tests.Mapper.SerializerInfra;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Rtti, System.TypInfo,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Config,
  TOML.Mapper.RTTI;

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

  TS5_StringSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Serialize(const AValue: TValue;
                       AContext: ITomlSerializerContext): TTOMLValue; override;
    function Deserialize(AToml: TTOMLValue; const AData: TValue;
                         AContext: ITomlDeserializerContext): TValue; override;
  end;

  TS5_LocalChild = class(TObject);

  [TestFixture]
  TResolutionOrderTests = class
  public
    [Test] procedure RegistryLookup_MatchesByExactType;
    [Test] procedure RegistryLookup_NoMatch_ReturnsNone;
    [Test] procedure ClassDistance_SameClass_IsZero;
    [Test] procedure ClassDistance_DirectChild_IsOne;
    [Test] procedure ClassDistance_Unrelated_IsMinusOne;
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

{ TS5_StringSerializer }

class function TS5_StringSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(string);
end;

function TS5_StringSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
begin
  Result := nil;
end;

function TS5_StringSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
begin
  Result := TValue.Empty;
end;

{ TResolutionOrderTests }

procedure TResolutionOrderTests.RegistryLookup_MatchesByExactType;
var
  Cfg: ITomlMapperConfig;
  R:   TTomlSerializerResolution;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5_StringSerializer);
  R := ResolveCustomSerializer(TypeInfo(string), nil, Cfg, 'W');
  Assert.AreEqual(Ord(tsrRegistry), Ord(R.Source));
  Assert.IsTrue(R.SerializerClass = TS5_StringSerializer);
end;

procedure TResolutionOrderTests.RegistryLookup_NoMatch_ReturnsNone;
var
  Cfg: ITomlMapperConfig;
  R:   TTomlSerializerResolution;
begin
  Cfg := TTomlMapperConfig.Default.RegisterSerializer(TS5_StringSerializer);
  R := ResolveCustomSerializer(TypeInfo(Integer), nil, Cfg, 'W');
  Assert.AreEqual(Ord(tsrNone), Ord(R.Source));
  Assert.IsTrue(R.SerializerClass = nil);
end;

procedure TResolutionOrderTests.ClassDistance_SameClass_IsZero;
begin
  Assert.AreEqual(0, ClassDistance(TObject, TObject));
end;

procedure TResolutionOrderTests.ClassDistance_DirectChild_IsOne;
begin
  Assert.AreEqual(1, ClassDistance(TS5_LocalChild, TObject));
end;

procedure TResolutionOrderTests.ClassDistance_Unrelated_IsMinusOne;
begin
  Assert.AreEqual(-1, ClassDistance(TObject, Exception));
end;

initialization
  TDUnitX.RegisterTestFixture(TSerializerInfraTests);
  TDUnitX.RegisterTestFixture(TResolutionOrderTests);

end.
