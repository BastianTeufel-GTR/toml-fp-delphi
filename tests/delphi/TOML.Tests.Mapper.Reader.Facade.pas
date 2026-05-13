{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Facade
  Purpose:   Verify TTomlMapper read entry points exist and have correct
             nil-guarding and empty-table semantics.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Facade;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TEmptyTarget = class
  end;

  [TestFixture]
  TReaderFacadeTests = class
  published
    [Test] procedure PopulateFromToml_EmptyTable_OnEmptyClass_NoOp;
    [Test] procedure PopulateFromToml_NilObject_Raises;
    [Test] procedure PopulateFromToml_NilTable_Raises;
    [Test] procedure TomlToObject_FromEmptyTable_ReturnsFreshInstance;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderFacadeTests.PopulateFromToml_EmptyTable_OnEmptyClass_NoOp;
var
  Target: TEmptyTarget;
  Table: TTOMLTable;
begin
  Target := TEmptyTarget.Create;
  Table := TTOMLTable.Create;
  try
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.IsNotNull(Target);
  finally
    Table.Free;
    Target.Free;
  end;
end;

procedure TReaderFacadeTests.PopulateFromToml_NilObject_Raises;
var
  Table: TTOMLTable;
begin
  Table := TTOMLTable.Create;
  try
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(nil, Table); end,
      ETomlMapperException);
  finally
    Table.Free;
  end;
end;

procedure TReaderFacadeTests.PopulateFromToml_NilTable_Raises;
var
  Target: TEmptyTarget;
begin
  Target := TEmptyTarget.Create;
  try
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(Target, nil); end,
      ETomlMapperException);
  finally
    Target.Free;
  end;
end;

procedure TReaderFacadeTests.TomlToObject_FromEmptyTable_ReturnsFreshInstance;
var
  Table: TTOMLTable;
  Obj: TEmptyTarget;
begin
  Table := TTOMLTable.Create;
  try
    Obj := TTomlMapper.TomlToObject<TEmptyTarget>(Table);
    try
      Assert.IsNotNull(Obj);
    finally
      Obj.Free;
    end;
  finally
    Table.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderFacadeTests);

end.
