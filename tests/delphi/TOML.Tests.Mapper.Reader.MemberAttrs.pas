{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.MemberAttrs
  Purpose:   Verify reader honors TomlProperty/TomlIgnore and visibility config.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.MemberAttrs;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TRenamedTarget = class
  public
    [TomlProperty('listen-port')]
    Port: Integer;
  end;

  TIgnoredTarget = class
  public
    Visible: Integer;
    [TomlIgnore]
    Hidden: Integer;
  end;

  TPrivateFieldsTarget = class
  private
    FName: string;
  public
    function GetName: string;
  end;

  [TestFixture]
  TReaderMemberAttrsTests = class
  published
    [Test] procedure TomlProperty_ReadsFromRenamedKey;
    [Test] procedure TomlProperty_DoesNotReadOriginalKey;
    [Test] procedure TomlIgnore_DoesNotPopulateField;
    [Test] procedure PrivateField_PopulatedWhenVisibilityAllows;
    [Test] procedure PrivateField_NotPopulatedByDefault;
  end;

implementation

uses
  System.SysUtils;

function TPrivateFieldsTarget.GetName: string;
begin
  Result := FName;
end;

procedure TReaderMemberAttrsTests.TomlProperty_ReadsFromRenamedKey;
var Target: TRenamedTarget; Table: TTOMLTable;
begin
  Target := TRenamedTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('listen-port', TTOMLInteger.Create(8080));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(8080, Target.Port);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderMemberAttrsTests.TomlProperty_DoesNotReadOriginalKey;
var Target: TRenamedTarget; Table: TTOMLTable;
begin
  Target := TRenamedTarget.Create;
  Table := TTOMLTable.Create;
  try
    { 'port' is the snake-case of the Pascal name, but [TomlProperty] redirects
      the key to 'listen-port'. So 'port' must NOT populate the field. }
    Table.Add('port', TTOMLInteger.Create(8080));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(0, Target.Port);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderMemberAttrsTests.TomlIgnore_DoesNotPopulateField;
var Target: TIgnoredTarget; Table: TTOMLTable;
begin
  Target := TIgnoredTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('visible', TTOMLInteger.Create(1));
    Table.Add('hidden', TTOMLInteger.Create(2));
    { Default IgnoreUnknownKeys = True, so 'hidden' is silently skipped because
      EnumerateMembers excludes it. }
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Integer>(1, Target.Visible);
    Assert.AreEqual<Integer>(0, Target.Hidden);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderMemberAttrsTests.PrivateField_PopulatedWhenVisibilityAllows;
var
  Target: TPrivateFieldsTarget;
  Table: TTOMLTable;
  Cfg: ITomlMapperConfig;
begin
  Target := TPrivateFieldsTarget.Create;
  Table := TTOMLTable.Create;
  try
    Cfg := TTomlMapperConfig.Default
      .SetVisibility([mvPrivate, mvPublic, mvPublished])
      .SetMembersSet(tmsFields);
    Table.Add('name', TTOMLString.Create('alice'));
    TTomlMapper.PopulateFromToml(Target, Table, Cfg);
    Assert.AreEqual('alice', Target.GetName);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderMemberAttrsTests.PrivateField_NotPopulatedByDefault;
var Target: TPrivateFieldsTarget; Table: TTOMLTable;
begin
  Target := TPrivateFieldsTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('name', TTOMLString.Create('alice'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('', Target.GetName);
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderMemberAttrsTests);

end.
