{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.FactoryItem
  Purpose:   Tests for [TomlItemFactory] on TObjectList<TBase> members —
             polymorphic per-item construction driven by a TTomlFactory subclass.

  Copyright (c) 1984-2026 GTR mbH

  Description:
    Verifies that when a TObjectList field is annotated with
    [TomlItemFactory(TXxxFactory)], the reader calls TXxxFactory.Build for each
    array-of-tables item rather than constructing the declared base type directly.
    Reuses the TS5F_Animal / TS5F_Dog / TS5F_Cat / TS5F_AnimalFactory types from
    TOML.Tests.Mapper.FactoryClass.
*******************************************************************************}
unit TOML.Tests.Mapper.FactoryItem;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Rtti, System.Generics.Collections,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Attributes,
  TOML.Tests.Mapper.FactoryClass;

type
  TS5I_Zoo = class
  public
    Name: string;
    [TomlItemFactory(TS5F_AnimalFactory)]
    Animals: TObjectList<TS5F_Animal>;
    constructor Create;
    destructor Destroy; override;
  end;

  [TestFixture]
  TItemFactoryTests = class
  public
    [Test]
    procedure ItemFactory_BuildsMixedSubclasses;
  end;

implementation

{ TS5I_Zoo }

constructor TS5I_Zoo.Create;
begin
  inherited;
  Animals := TObjectList<TS5F_Animal>.Create(True);
end;

destructor TS5I_Zoo.Destroy;
begin
  Animals.Free;
  inherited;
end;

{ TItemFactoryTests }

procedure TItemFactoryTests.ItemFactory_BuildsMixedSubclasses;
const
  SRC =
    'name = "central"' + sLineBreak +
    '[[animals]]' + sLineBreak +
    'kind = "dog"' + sLineBreak + 'name = "rex"' + sLineBreak + 'tricks = 3' + sLineBreak +
    '[[animals]]' + sLineBreak +
    'kind = "cat"' + sLineBreak + 'name = "felix"' + sLineBreak + 'whiskers = 16' + sLineBreak;
var
  Z: TS5I_Zoo;
begin
  Z := TTomlMapper.TomlToObject<TS5I_Zoo>(SRC);
  try
    Assert.AreEqual<Int64>(2, Z.Animals.Count);
    Assert.IsTrue(Z.Animals[0] is TS5F_Dog);
    Assert.IsTrue(Z.Animals[1] is TS5F_Cat);
    Assert.AreEqual<Int64>(3, TS5F_Dog(Z.Animals[0]).Tricks);
    Assert.AreEqual<Int64>(16, TS5F_Cat(Z.Animals[1]).Whiskers);
  finally
    Z.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TItemFactoryTests);

end.
