unit TOML.Tests.Mapper.Writer.MemberAttrs;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TRenamedSample = class
  public
    [TomlProperty('listen-port')]
    Port: Integer;
  end;

  TIgnoredSample = class
  public
    Visible: Integer;
    [TomlIgnore]
    Hidden: Integer;
  end;

  TPrivateFieldsSample = class
  private
    FName: string;
  public
    constructor Create(const AName: string);
  end;

  [TestFixture]
  TWriterMemberAttrsTests = class
  published
    [Test] procedure TomlProperty_RenamesKey;
    [Test] procedure TomlIgnore_OmitsMember;
    [Test] procedure PrivateField_PickedUpWhenVisibilityAllows;
    [Test] procedure PrivateField_OmittedByDefault;
  end;

implementation

constructor TPrivateFieldsSample.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

procedure TWriterMemberAttrsTests.TomlProperty_RenamesKey;
var S: TRenamedSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TRenamedSample.Create;
  try
    S.Port := 8080;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('port', V));
      Assert.IsTrue (T.TryGetValue('listen-port', V));
      Assert.AreEqual<Int64>(8080, V.AsInteger);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterMemberAttrsTests.TomlIgnore_OmitsMember;
var S: TIgnoredSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TIgnoredSample.Create;
  try
    S.Visible := 1;
    S.Hidden  := 2;
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsTrue (T.TryGetValue('visible', V));
      Assert.IsFalse(T.TryGetValue('hidden',  V));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterMemberAttrsTests.PrivateField_PickedUpWhenVisibilityAllows;
var
  S: TPrivateFieldsSample;
  T: TTOMLTable;
  V: TTOMLValue;
  Cfg: ITomlMapperConfig;
begin
  S := TPrivateFieldsSample.Create('alice');
  try
    Cfg := TTomlMapperConfig.Default
      .SetVisibility([mvPrivate, mvPublic, mvPublished])
      .SetMembersSet(tmsFields);
    T := TTomlMapper.ObjectToToml(S, Cfg);
    try
      Assert.IsTrue(T.TryGetValue('name', V),
        'Private FName should be picked up with stripped F prefix');
      Assert.AreEqual('alice', V.AsString);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterMemberAttrsTests.PrivateField_OmittedByDefault;
var S: TPrivateFieldsSample; T: TTOMLTable; V: TTOMLValue;
begin
  S := TPrivateFieldsSample.Create('alice');
  try
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.IsFalse(T.TryGetValue('name', V),
        'Private field must NOT be emitted under default visibility');
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterMemberAttrsTests);

end.
