unit TOML.Tests.Mapper.ContainerKind;

interface

uses
  DUnitX.TestFramework,
  System.Generics.Collections,
  System.Rtti,
  TOML.Mapper.RTTI;

type
  TFooItem = class
  end;

  [TestFixture]
  TContainerKindTests = class
  public
    [Test] procedure PlainClass_IsPlainClass;
    [Test] procedure TObjectListT_IsObjectList;
    [Test] procedure TListT_IsList;
    [Test] procedure TDictionaryStringInt_IsDictionary;
    [Test] procedure TObjectDictionaryStringObj_IsObjectDictionary;
    [Test] procedure Nil_IsPlainClass;
  end;

implementation

procedure TContainerKindTests.PlainClass_IsPlainClass;
var
  Ctx: TRttiContext;
begin
  Ctx := TRttiContext.Create;
  try
    Assert.AreEqual(Ord(tckPlainClass),
      Ord(ClassContainerKind(Ctx.GetType(TypeInfo(TFooItem)))));
  finally
    Ctx.Free;
  end;
end;

procedure TContainerKindTests.TObjectListT_IsObjectList;
var
  Ctx: TRttiContext;
begin
  Ctx := TRttiContext.Create;
  try
    Assert.AreEqual(Ord(tckObjectList),
      Ord(ClassContainerKind(Ctx.GetType(TypeInfo(TObjectList<TFooItem>)))));
  finally
    Ctx.Free;
  end;
end;

procedure TContainerKindTests.TListT_IsList;
var
  Ctx: TRttiContext;
begin
  Ctx := TRttiContext.Create;
  try
    Assert.AreEqual(Ord(tckList),
      Ord(ClassContainerKind(Ctx.GetType(TypeInfo(TList<Integer>)))));
  finally
    Ctx.Free;
  end;
end;

procedure TContainerKindTests.TDictionaryStringInt_IsDictionary;
var
  Ctx: TRttiContext;
begin
  Ctx := TRttiContext.Create;
  try
    Assert.AreEqual(Ord(tckDictionary),
      Ord(ClassContainerKind(Ctx.GetType(TypeInfo(TDictionary<string, Integer>)))));
  finally
    Ctx.Free;
  end;
end;

procedure TContainerKindTests.TObjectDictionaryStringObj_IsObjectDictionary;
var
  Ctx: TRttiContext;
begin
  Ctx := TRttiContext.Create;
  try
    Assert.AreEqual(Ord(tckObjectDictionary),
      Ord(ClassContainerKind(Ctx.GetType(TypeInfo(TObjectDictionary<string, TFooItem>)))));
  finally
    Ctx.Free;
  end;
end;

procedure TContainerKindTests.Nil_IsPlainClass;
begin
  Assert.AreEqual(Ord(tckPlainClass), Ord(ClassContainerKind(nil)));
end;

initialization
  TDUnitX.RegisterTestFixture(TContainerKindTests);

end.
