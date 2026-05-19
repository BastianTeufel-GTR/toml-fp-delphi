{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.RequiredKey
  Purpose:   Tests for [TomlInclude(timAlways)] = "required" semantics on read.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.RequiredKey;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TWithRequired = class
  public
    [TomlInclude(timAlways)]
    Token: string;
    Optional: string;
  end;

  [TestFixture]
  TReaderRequiredKeyTests = class
  published
    [Test] procedure RequiredKey_Present_Populates;
    [Test] procedure RequiredKey_Missing_Raises;
    [Test] procedure OptionalKey_Missing_DoesNotRaise;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderRequiredKeyTests.RequiredKey_Present_Populates;
var Target: TWithRequired; Table: TTOMLTable;
begin
  Target := TWithRequired.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('token', TTOMLString.Create('abc123'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('abc123', Target.Token);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderRequiredKeyTests.RequiredKey_Missing_Raises;
var Target: TWithRequired; Table: TTOMLTable;
begin
  Target := TWithRequired.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('optional', TTOMLString.Create('ok'));
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(Target, Table); end,
      ETomlMapperException);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderRequiredKeyTests.OptionalKey_Missing_DoesNotRaise;
var Target: TWithRequired; Table: TTOMLTable;
begin
  Target := TWithRequired.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('token', TTOMLString.Create('abc'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('abc', Target.Token);
    Assert.AreEqual('', Target.Optional);
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderRequiredKeyTests);

end.
