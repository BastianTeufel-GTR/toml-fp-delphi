{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Config
  Purpose:   Exercise every ITomlMapperConfig setter and every preset.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Config;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types,
  TOML.Mapper.Config;

type
  [TestFixture]
  TTomlMapperConfigTests = class
  published
    [Test] procedure Default_HasExpectedValues;
    [Test] procedure Snake_EqualsDefault;
    [Test] procedure Camel_SetsCamelCase;
    [Test] procedure Kebab_SetsKebabCase;
    [Test] procedure Pascal_SetsPascalCase;
    [Test] procedure ScreamingSnake_SetsScreamingSnake;
    [Test] procedure Strict_SetsStrictTypesAndUnknownKeys;
    [Test] procedure Compact_SetsInlineAndNoPretty;

    [Test] procedure SetMembersSet_PersistsValue;
    [Test] procedure SetVisibility_PersistsValue;
    [Test] procedure SetIgnoreFieldPrefix_PersistsValue;
    [Test] procedure SetIgnoreMembers_ReplacesList;
    [Test] procedure AddIgnoreMembers_Appends;
    [Test] procedure SetMemberCase_PersistsValue;
    [Test] procedure SetMemberCustomCase_PersistsAndInvocable;
    [Test] procedure SetEnumAsInt_PersistsValue;
    [Test] procedure SetDefaultDateTimeKind_PersistsValue;
    [Test] procedure SetUseUTCDate_PersistsValue;
    [Test] procedure SetDefaultIncludeMode_PersistsValue;
    [Test] procedure SetInlineThreshold_PersistsValue;
    [Test] procedure SetEmitComments_PersistsValue;
    [Test] procedure SetPrettyPrint_PersistsValue;
    [Test] procedure SetAutoCreate_PersistsValue;
    [Test] procedure SetStrictTypes_PersistsValue;
    [Test] procedure SetIgnoreUnknownKeys_PersistsValue;
    [Test] procedure SetErrorMode_PersistsValue;
    [Test] procedure SetRaiseExceptions_True_SetsRaise;
    [Test] procedure SetRaiseExceptions_False_SetsCollect;
    [Test] procedure RegisterSerializer_AppendsToList;
    [Test] procedure RegisterFactory_AppendsToList;

    [Test] procedure Fluent_SettersReturnSelf;
  end;

implementation

uses
  System.SysUtils;

procedure TTomlMapperConfigTests.Default_HasExpectedValues;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default;
  Assert.AreEqual(Ord(tmsStandardProperties), Ord(C.GetMembersSet));
  Assert.IsTrue(mvPublic in C.GetVisibility);
  Assert.IsTrue(mvPublished in C.GetVisibility);
  Assert.IsTrue(C.GetIgnoreFieldPrefix);
  Assert.AreEqual(Ord(tmcSnake), Ord(C.GetMemberCase));
  Assert.AreEqual(Ord(timNotDefault), Ord(C.GetDefaultIncludeMode));
  Assert.IsTrue(C.GetIgnoreUnknownKeys);
  Assert.IsTrue(C.GetAutoCreate);
  Assert.IsFalse(C.GetStrictTypes);
  Assert.IsTrue(C.GetEmitComments);
  Assert.IsTrue(C.GetPrettyPrint);
  Assert.AreEqual(Ord(tdkLocalDateTime), Ord(C.GetDefaultDateTimeKind));
  Assert.AreEqual(Ord(temRaise), Ord(C.GetErrorMode));
end;

procedure TTomlMapperConfigTests.Snake_EqualsDefault;
begin
  Assert.AreEqual(Ord(tmcSnake), Ord(TTomlMapperConfig.Snake.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Camel_SetsCamelCase;
begin
  Assert.AreEqual(Ord(tmcCamel), Ord(TTomlMapperConfig.Camel.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Kebab_SetsKebabCase;
begin
  Assert.AreEqual(Ord(tmcKebab), Ord(TTomlMapperConfig.Kebab.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Pascal_SetsPascalCase;
begin
  Assert.AreEqual(Ord(tmcPascal), Ord(TTomlMapperConfig.Pascal.GetMemberCase));
end;

procedure TTomlMapperConfigTests.ScreamingSnake_SetsScreamingSnake;
begin
  Assert.AreEqual(Ord(tmcScreamingSnake),
                  Ord(TTomlMapperConfig.ScreamingSnake.GetMemberCase));
end;

procedure TTomlMapperConfigTests.Strict_SetsStrictTypesAndUnknownKeys;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Strict;
  Assert.IsTrue(C.GetStrictTypes);
  Assert.IsFalse(C.GetIgnoreUnknownKeys);
end;

procedure TTomlMapperConfigTests.Compact_SetsInlineAndNoPretty;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Compact;
  Assert.AreEqual(4, C.GetInlineThreshold);
  Assert.IsFalse(C.GetPrettyPrint);
end;

procedure TTomlMapperConfigTests.SetMembersSet_PersistsValue;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.SetMembersSet(tmsFields);
  Assert.AreEqual(Ord(tmsFields), Ord(C.GetMembersSet));
end;

procedure TTomlMapperConfigTests.SetVisibility_PersistsValue;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.SetVisibility([mvPrivate]);
  Assert.IsTrue(mvPrivate in C.GetVisibility);
  Assert.IsFalse(mvPublic in C.GetVisibility);
end;

procedure TTomlMapperConfigTests.SetIgnoreFieldPrefix_PersistsValue;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.SetIgnoreFieldPrefix(False);
  Assert.IsFalse(C.GetIgnoreFieldPrefix);
end;

procedure TTomlMapperConfigTests.SetIgnoreMembers_ReplacesList;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default
    .SetIgnoreMembers(['a', 'b'])
    .SetIgnoreMembers(['c']);
  Assert.AreEqual(1, Integer(Length(C.GetIgnoreMembers)));
  Assert.AreEqual('c', C.GetIgnoreMembers[0]);
end;

procedure TTomlMapperConfigTests.AddIgnoreMembers_Appends;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default
    .SetIgnoreMembers(['a'])
    .AddIgnoreMembers(['b', 'c']);
  Assert.AreEqual(3, Integer(Length(C.GetIgnoreMembers)));
end;

procedure TTomlMapperConfigTests.SetMemberCase_PersistsValue;
begin
  Assert.AreEqual(Ord(tmcKebab),
    Ord(TTomlMapperConfig.Default.SetMemberCase(tmcKebab).GetMemberCase));
end;

procedure TTomlMapperConfigTests.SetMemberCustomCase_PersistsAndInvocable;
var
  C:       ITomlMapperConfig;
  Fn:      TCaseFunc;
  Got:     TCaseFunc;
begin
  Fn := function(const N: string): string begin Result := '!' + N; end;
  C  := TTomlMapperConfig.Default.SetMemberCustomCase(Fn);
  Got := C.GetMemberCustomCase;
  Assert.AreEqual('!x', Got('x'));
end;

procedure TTomlMapperConfigTests.SetEnumAsInt_PersistsValue;
begin
  Assert.IsTrue(TTomlMapperConfig.Default.SetEnumAsInt(True).GetEnumAsInt);
end;

procedure TTomlMapperConfigTests.SetDefaultDateTimeKind_PersistsValue;
begin
  Assert.AreEqual(Ord(tdkOffsetDateTime),
    Ord(TTomlMapperConfig.Default.SetDefaultDateTimeKind(tdkOffsetDateTime)
        .GetDefaultDateTimeKind));
end;

procedure TTomlMapperConfigTests.SetUseUTCDate_PersistsValue;
begin
  Assert.IsTrue(TTomlMapperConfig.Default.SetUseUTCDate(True).GetUseUTCDate);
end;

procedure TTomlMapperConfigTests.SetDefaultIncludeMode_PersistsValue;
begin
  Assert.AreEqual(Ord(timAlways),
    Ord(TTomlMapperConfig.Default.SetDefaultIncludeMode(timAlways)
        .GetDefaultIncludeMode));
end;

procedure TTomlMapperConfigTests.SetInlineThreshold_PersistsValue;
begin
  Assert.AreEqual(7, TTomlMapperConfig.Default.SetInlineThreshold(7)
                       .GetInlineThreshold);
end;

procedure TTomlMapperConfigTests.SetEmitComments_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetEmitComments(False)
                   .GetEmitComments);
end;

procedure TTomlMapperConfigTests.SetPrettyPrint_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetPrettyPrint(False)
                   .GetPrettyPrint);
end;

procedure TTomlMapperConfigTests.SetAutoCreate_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetAutoCreate(False).GetAutoCreate);
end;

procedure TTomlMapperConfigTests.SetStrictTypes_PersistsValue;
begin
  Assert.IsTrue(TTomlMapperConfig.Default.SetStrictTypes(True).GetStrictTypes);
end;

procedure TTomlMapperConfigTests.SetIgnoreUnknownKeys_PersistsValue;
begin
  Assert.IsFalse(TTomlMapperConfig.Default.SetIgnoreUnknownKeys(False)
                   .GetIgnoreUnknownKeys);
end;

procedure TTomlMapperConfigTests.SetErrorMode_PersistsValue;
begin
  Assert.AreEqual(Ord(temCollect),
    Ord(TTomlMapperConfig.Default.SetErrorMode(temCollect).GetErrorMode));
end;

procedure TTomlMapperConfigTests.SetRaiseExceptions_True_SetsRaise;
begin
  Assert.AreEqual(Ord(temRaise),
    Ord(TTomlMapperConfig.Default.SetRaiseExceptions(True).GetErrorMode));
end;

procedure TTomlMapperConfigTests.SetRaiseExceptions_False_SetsCollect;
begin
  Assert.AreEqual(Ord(temCollect),
    Ord(TTomlMapperConfig.Default.SetRaiseExceptions(False).GetErrorMode));
end;

procedure TTomlMapperConfigTests.RegisterSerializer_AppendsToList;
var C: ITomlMapperConfig;
begin
  { Default pre-registers 4 bundled serializers; adding 2 more gives 6. }
  C := TTomlMapperConfig.Default
    .RegisterSerializer(TObject)
    .RegisterSerializer(TInterfacedObject);
  Assert.AreEqual(6, Integer(Length(C.GetRegisteredSerializers)));
end;

procedure TTomlMapperConfigTests.RegisterFactory_AppendsToList;
var C: ITomlMapperConfig;
begin
  C := TTomlMapperConfig.Default.RegisterFactory(TObject);
  Assert.AreEqual(1, Integer(Length(C.GetRegisteredFactories)));
end;

procedure TTomlMapperConfigTests.Fluent_SettersReturnSelf;
var
  Base, Returned: ITomlMapperConfig;
  BaseObj, ReturnedObj: TObject;
begin
  Base     := TTomlMapperConfig.Default;
  Returned := Base.SetMemberCase(tmcCamel);
  BaseObj     := Base     as TObject;
  ReturnedObj := Returned as TObject;
  Assert.IsTrue(BaseObj = ReturnedObj,
    'setters must return the same instance for fluent chaining');
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperConfigTests);

end.
