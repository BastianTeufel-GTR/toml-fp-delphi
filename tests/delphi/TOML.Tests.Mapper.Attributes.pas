{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Attributes
  Purpose:   Verify every Toml* attribute is declared, constructible with the
             expected payload, and discoverable via RTTI when applied to a
             sample class.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Attributes;

interface

uses
  DUnitX.TestFramework,
  System.Rtti,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes;

type
  /// <summary>Sample class decorated with one of every attribute for RTTI discovery tests.</summary>
  [TomlNaming(tmcSnake)]
  [TomlComment('A decorated sample')]
  [TomlVisibility([mvPublic, mvPublished])]
  [TomlMembersSet(tmsStandardProperties)]
  TDecoratedSample = class
  public
    [TomlProperty('renamed')]
    [TomlInclude(timAlways)]
    FieldA: Integer;

    [TomlIgnore]
    FieldB: string;

    [TomlInline]
    [TomlMultiline(tmsLiteral)]
    [TomlComment('big text')]
    [TomlSection('parent.child')]
    FieldC: string;

    [TomlDateOnly]    FieldD1: Integer;
    [TomlTimeOnly]    FieldD2: Integer;
    [TomlLocalDateTime]   FieldD3: Integer;
    [TomlOffsetDateTime]  FieldD4: Integer;

    [TomlEnumNames('a,b,c')]
    [TomlEnumAsInt]
    [TomlFormat(tifHex)]
    FieldE: Integer;

    [TomlAutoCreate(False)]
    [TomlFactory(TObject)]
    [TomlItemFactory(TObject)]
    FieldF: TObject;

    [TomlSerialize(TObject)]
    [TomlDeserialize(TObject)]
    FieldG: Integer;

    [TomlInject('init')]
    FieldH: Integer;

    [TomlSetter] procedure DoSet;
    [TomlGetter] function DoGet: Integer;
    [TomlCreator] constructor Create;
  end;

  /// <summary>Helper that wraps generic attribute search as a class method,
  ///   because Delphi does not support standalone generic functions.</summary>
  TAttrHelper = class
  public
    class function Find<T: TCustomAttribute>(
      AAttrs: TArray<TCustomAttribute>): T; static;
  end;

  [TestFixture]
  TTomlMapperAttributeTests = class
  published
    [Test] procedure Property_StoresName;
    [Test] procedure Include_StoresMode;
    [Test] procedure MembersSet_StoresValue;
    [Test] procedure Visibility_StoresSet;
    [Test] procedure Naming_StoresCase;
    [Test] procedure Multiline_StoresStyle;
    [Test] procedure Comment_StoresText;
    [Test] procedure Section_StoresPath;
    [Test] procedure EnumNames_StoresCsv;
    [Test] procedure Format_StoresKind;
    [Test] procedure AutoCreate_StoresFlag;
    [Test] procedure Factory_StoresClass;
    [Test] procedure ItemFactory_StoresClass;
    [Test] procedure Inject_StoresKey;
    [Test] procedure Serialize_StoresClass;
    [Test] procedure Deserialize_StoresClass;

    [Test] procedure Class_Attributes_DiscoverableViaRtti;
    [Test] procedure Field_Attributes_DiscoverableViaRtti;
    [Test] procedure Method_Attributes_DiscoverableViaRtti;

    [Test] procedure FindAttribute_OnArray_ReturnsTypedInstance;
    [Test] procedure FindAttribute_OnArray_Missing_ReturnsNil;
    [Test] procedure FindAttribute_OnRttiObject_Class_Returns;
    [Test] procedure FindAttribute_OnRttiObject_Field_Returns;
    [Test] procedure FindAttributes_ReturnsAllMatching;
  end;

implementation

uses
  System.SysUtils,
  TOML.Mapper.RTTI;

{ TDecoratedSample }

constructor TDecoratedSample.Create;
begin
  inherited Create;
end;

procedure TDecoratedSample.DoSet;
begin
end;

function TDecoratedSample.DoGet: Integer;
begin
  Result := 0;
end;

{ TAttrHelper }

class function TAttrHelper.Find<T>(AAttrs: TArray<TCustomAttribute>): T;
var
  A: TCustomAttribute;
begin
  for A in AAttrs do
    if A is T then
      Exit(T(A));
  Result := nil;
end;

{ Construction tests }

procedure TTomlMapperAttributeTests.Property_StoresName;
var A: TomlPropertyAttribute;
begin
  A := TomlPropertyAttribute.Create('renamed');
  try Assert.AreEqual('renamed', A.Name); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Include_StoresMode;
var A: TomlIncludeAttribute;
begin
  A := TomlIncludeAttribute.Create(timAlways);
  try Assert.AreEqual(Ord(timAlways), Ord(A.Mode)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.MembersSet_StoresValue;
var A: TomlMembersSetAttribute;
begin
  A := TomlMembersSetAttribute.Create(tmsFields);
  try Assert.AreEqual(Ord(tmsFields), Ord(A.Value)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Visibility_StoresSet;
var A: TomlVisibilityAttribute;
begin
  A := TomlVisibilityAttribute.Create([mvPublic, mvPublished]);
  try
    Assert.IsTrue(mvPublic in A.Value);
    Assert.IsTrue(mvPublished in A.Value);
    Assert.IsFalse(mvPrivate in A.Value);
  finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Naming_StoresCase;
var A: TomlNamingAttribute;
begin
  A := TomlNamingAttribute.Create(tmcKebab);
  try Assert.AreEqual(Ord(tmcKebab), Ord(A.&Case)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Multiline_StoresStyle;
var A: TomlMultilineAttribute;
begin
  A := TomlMultilineAttribute.Create(tmsLiteral);
  try Assert.AreEqual(Ord(tmsLiteral), Ord(A.Style)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Comment_StoresText;
var A: TomlCommentAttribute;
begin
  A := TomlCommentAttribute.Create('hello');
  try Assert.AreEqual('hello', A.Text); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Section_StoresPath;
var A: TomlSectionAttribute;
begin
  A := TomlSectionAttribute.Create('a.b.c');
  try Assert.AreEqual('a.b.c', A.Path); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.EnumNames_StoresCsv;
var A: TomlEnumNamesAttribute;
begin
  A := TomlEnumNamesAttribute.Create('x,y,z');
  try Assert.AreEqual('x,y,z', A.Names); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Format_StoresKind;
var A: TomlFormatAttribute;
begin
  A := TomlFormatAttribute.Create(tifHex);
  try Assert.AreEqual(Ord(tifHex), Ord(A.Format)); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.AutoCreate_StoresFlag;
var A: TomlAutoCreateAttribute;
begin
  A := TomlAutoCreateAttribute.Create(False);
  try Assert.IsFalse(A.Value); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Factory_StoresClass;
var A: TomlFactoryAttribute;
begin
  A := TomlFactoryAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.FactoryClass); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.ItemFactory_StoresClass;
var A: TomlItemFactoryAttribute;
begin
  A := TomlItemFactoryAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.FactoryClass); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Inject_StoresKey;
var A: TomlInjectAttribute;
begin
  A := TomlInjectAttribute.Create('init');
  try Assert.AreEqual('init', A.Key); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Serialize_StoresClass;
var A: TomlSerializeAttribute;
begin
  A := TomlSerializeAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.SerializerClass); finally A.Free; end;
end;

procedure TTomlMapperAttributeTests.Deserialize_StoresClass;
var A: TomlDeserializeAttribute;
begin
  A := TomlDeserializeAttribute.Create(TObject);
  try Assert.AreEqual<TClass>(TObject, A.SerializerClass); finally A.Free; end;
end;

{ RTTI discoverability }

procedure TTomlMapperAttributeTests.Class_Attributes_DiscoverableViaRtti;
var
  Ctx: TRttiContext;
  T: TRttiType;
  Naming: TomlNamingAttribute;
  Comment: TomlCommentAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    Naming  := TAttrHelper.Find<TomlNamingAttribute>(T.GetAttributes);
    Comment := TAttrHelper.Find<TomlCommentAttribute>(T.GetAttributes);
    Assert.IsNotNull(Naming,  'TomlNaming missing on class');
    Assert.IsNotNull(Comment, 'TomlComment missing on class');
    Assert.AreEqual(Ord(tmcSnake), Ord(Naming.&Case));
    Assert.AreEqual('A decorated sample', Comment.Text);
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.Field_Attributes_DiscoverableViaRtti;
var
  Ctx: TRttiContext;
  T: TRttiType;
  F: TRttiField;
  Prop: TomlPropertyAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    F := T.GetField('FieldA');
    Assert.IsNotNull(F, 'FieldA not found');
    Prop := TAttrHelper.Find<TomlPropertyAttribute>(F.GetAttributes);
    Assert.IsNotNull(Prop, 'TomlProperty missing on FieldA');
    Assert.AreEqual('renamed', Prop.Name);

    F := T.GetField('FieldB');
    Assert.IsNotNull(
      TAttrHelper.Find<TomlIgnoreAttribute>(F.GetAttributes),
      'TomlIgnore missing on FieldB');
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.Method_Attributes_DiscoverableViaRtti;
var
  Ctx: TRttiContext;
  T: TRttiType;
  M: TRttiMethod;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    M := T.GetMethod('DoSet');
    Assert.IsNotNull(
      TAttrHelper.Find<TomlSetterAttribute>(M.GetAttributes),
      'TomlSetter missing on DoSet');
    M := T.GetMethod('DoGet');
    Assert.IsNotNull(
      TAttrHelper.Find<TomlGetterAttribute>(M.GetAttributes),
      'TomlGetter missing on DoGet');
  finally
    Ctx.Free;
  end;
end;

{ TTomlAttr lookup tests }

procedure TTomlMapperAttributeTests.FindAttribute_OnArray_ReturnsTypedInstance;
var
  Attrs: TArray<TCustomAttribute>;
  A1: TomlPropertyAttribute;
  Found: TomlPropertyAttribute;
begin
  A1 := TomlPropertyAttribute.Create('x');
  try
    Attrs := [A1];
    Found := TTomlAttr.Find<TomlPropertyAttribute>(Attrs);
    Assert.AreSame(A1, Found);
  finally
    A1.Free;
  end;
end;

procedure TTomlMapperAttributeTests.FindAttribute_OnArray_Missing_ReturnsNil;
var
  Attrs: TArray<TCustomAttribute>;
begin
  Attrs := [];
  Assert.IsNull(TTomlAttr.Find<TomlPropertyAttribute>(Attrs));
end;

procedure TTomlMapperAttributeTests.FindAttribute_OnRttiObject_Class_Returns;
var
  Ctx: TRttiContext;
  T: TRttiType;
  Naming: TomlNamingAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    Naming := TTomlAttr.Find<TomlNamingAttribute>(T);
    Assert.IsNotNull(Naming);
    Assert.AreEqual(Ord(tmcSnake), Ord(Naming.&Case));
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.FindAttribute_OnRttiObject_Field_Returns;
var
  Ctx: TRttiContext;
  T: TRttiType;
  F: TRttiField;
  Prop: TomlPropertyAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    F := T.GetField('FieldA');
    Prop := TTomlAttr.Find<TomlPropertyAttribute>(F);
    Assert.IsNotNull(Prop);
    Assert.AreEqual('renamed', Prop.Name);
  finally
    Ctx.Free;
  end;
end;

procedure TTomlMapperAttributeTests.FindAttributes_ReturnsAllMatching;
var
  Ctx: TRttiContext;
  T: TRttiType;
  F: TRttiField;
  All: TArray<TomlCommentAttribute>;
begin
  Ctx := TRttiContext.Create;
  try
    T := Ctx.GetType(TDecoratedSample);
    F := T.GetField('FieldC');
    All := TTomlAttr.FindAll<TomlCommentAttribute>(F);
    Assert.AreEqual(1, Integer(Length(All)));
    Assert.AreEqual('big text', All[0].Text);
  finally
    Ctx.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperAttributeTests);

end.
