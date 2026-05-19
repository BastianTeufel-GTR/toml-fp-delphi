{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.MemberEnumeration
  Purpose:   Verify EnumerateMembers honors config filters and member attributes.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.MemberEnumeration;

interface

uses
  DUnitX.TestFramework,
  System.Generics.Defaults,
  System.Generics.Collections,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.RTTI;

type
  TPlainCfg = class
  public
    MaxConnections: Integer;
    UserName: string;
    [TomlIgnore]
    InternalCounter: Integer;
    [TomlProperty('listen-port')]
    HTTPPort: Integer;
  end;

  TFieldPrefixCfg = class
  private
    FFirstName: string;
    FLastName: string;
  end;

  /// <summary>Class with both an FValue field and a Value property to exercise dedup.</summary>
  TPropertyBackedCfg = class
  private
    FValue: Integer;
  public
    property Value: Integer read FValue write FValue;
  end;

  [TestFixture]
  TMemberEnumerationTests = class
  private
    function FindKey(const AItems: TArray<TTomlMemberDescriptor>;
                     const AKey: string): Boolean;
  published
    [Test] procedure Snake_StandardProperties_PicksPublicFields;
    [Test] procedure TomlIgnore_SkipsMember;
    [Test] procedure TomlProperty_OverridesComputedKey;
    [Test] procedure FieldPrefix_Stripped_WhenIgnoreFieldPrefixTrue;
    [Test] procedure FieldPrefix_Preserved_WhenIgnoreFieldPrefixFalse;
    [Test] procedure IgnoreMembers_RemovesMatchingKeys;
    [Test] procedure StandardProperties_DedupsFieldAgainstStrippedName;
  end;

implementation

uses
  System.Rtti,
  System.SysUtils;

function TMemberEnumerationTests.FindKey(
  const AItems: TArray<TTomlMemberDescriptor>; const AKey: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AItems) do
    if AItems[I].Key = AKey then Exit(True);
  Result := False;
end;

procedure TMemberEnumerationTests.Snake_StandardProperties_PicksPublicFields;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase := tmcSnake;
  Opts.MembersSet := tmsStandardProperties;
  Opts.Visibility := [mvPublic, mvPublished];
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'max_connections'));
  Assert.IsTrue(FindKey(Items, 'user_name'));
  Assert.IsTrue(FindKey(Items, 'listen-port')); { TomlProperty override }
  Assert.IsFalse(FindKey(Items, 'internal_counter'));
end;

procedure TMemberEnumerationTests.TomlIgnore_SkipsMember;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase := tmcSnake;
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsFalse(FindKey(Items, 'internal_counter'));
end;

procedure TMemberEnumerationTests.TomlProperty_OverridesComputedKey;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase := tmcSnake;
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'listen-port'));
  Assert.IsFalse(FindKey(Items, 'http_port'));
end;

procedure TMemberEnumerationTests.FieldPrefix_Stripped_WhenIgnoreFieldPrefixTrue;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase        := tmcSnake;
  Opts.MembersSet        := tmsFields;
  Opts.Visibility        := [mvPrivate];
  Opts.IgnoreFieldPrefix := True;
  Items := EnumerateMembers(TypeInfo(TFieldPrefixCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'first_name'));
  Assert.IsTrue(FindKey(Items, 'last_name'));
end;

procedure TMemberEnumerationTests.FieldPrefix_Preserved_WhenIgnoreFieldPrefixFalse;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase        := tmcSnake;
  Opts.MembersSet        := tmsFields;
  Opts.Visibility        := [mvPrivate];
  Opts.IgnoreFieldPrefix := False;
  Items := EnumerateMembers(TypeInfo(TFieldPrefixCfg), Opts);
  Assert.IsTrue(FindKey(Items, 'f_first_name'));
end;

procedure TMemberEnumerationTests.IgnoreMembers_RemovesMatchingKeys;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase     := tmcSnake;
  Opts.IgnoreMembers  := ['user_name'];
  Items := EnumerateMembers(TypeInfo(TPlainCfg), Opts);
  Assert.IsFalse(FindKey(Items, 'user_name'));
  Assert.IsTrue(FindKey(Items, 'max_connections'));
end;

procedure TMemberEnumerationTests.StandardProperties_DedupsFieldAgainstStrippedName;
var
  Opts: TTomlEnumerationOptions;
  Items: TArray<TTomlMemberDescriptor>;
  Count: Integer;
  Desc: TTomlMemberDescriptor;
begin
  Opts := TTomlEnumerationOptions.Defaults;
  Opts.MemberCase        := tmcSnake;
  Opts.MembersSet        := tmsStandardProperties;
  Opts.Visibility        := [mvPrivate, mvPublic, mvPublished];
  Opts.IgnoreFieldPrefix := True;
  Items := EnumerateMembers(TypeInfo(TPropertyBackedCfg), Opts);

  Count := 0;
  for Desc in Items do
    if Desc.Key = 'value' then Inc(Count);

  Assert.AreEqual(1, Count,
    'Field FValue must be deduped against property Value when keys collide');
end;

initialization
  TDUnitX.RegisterTestFixture(TMemberEnumerationTests);

end.
