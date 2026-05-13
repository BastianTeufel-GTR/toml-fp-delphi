{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Enums
  Purpose:   Reader support for enum scalars.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Enums;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TPriority = (prLow, prMedium, prHigh, prCritical);

  TEnumTarget = class
  public
    Priority: TPriority;
  end;

  TEnumNamesTarget = class
  public
    [TomlEnumNames('low,medium,high,critical')]
    Priority: TPriority;
  end;

  [TestFixture]
  TReaderEnumTests = class
  published
    [Test] procedure Enum_FromIdentifierName;
    [Test] procedure Enum_FromOrdinal;
    [Test] procedure Enum_FromAltName_TomlEnumNames;
    [Test] procedure Enum_UnknownName_Raises;
    [Test] procedure Enum_OrdinalOutOfRange_Raises;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderEnumTests.Enum_FromIdentifierName;
var Target: TEnumTarget; Table: TTOMLTable;
begin
  Target := TEnumTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('priority', TTOMLString.Create('prHigh'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual(Ord(prHigh), Ord(Target.Priority));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderEnumTests.Enum_FromOrdinal;
var Target: TEnumTarget; Table: TTOMLTable;
begin
  Target := TEnumTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('priority', TTOMLInteger.Create(2));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual(Ord(prHigh), Ord(Target.Priority));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderEnumTests.Enum_FromAltName_TomlEnumNames;
var Target: TEnumNamesTarget; Table: TTOMLTable;
begin
  Target := TEnumNamesTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('priority', TTOMLString.Create('high'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual(Ord(prHigh), Ord(Target.Priority));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderEnumTests.Enum_UnknownName_Raises;
var Target: TEnumTarget; Table: TTOMLTable;
begin
  Target := TEnumTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('priority', TTOMLString.Create('prUnknown'));
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(Target, Table); end,
      ETomlMapperException);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderEnumTests.Enum_OrdinalOutOfRange_Raises;
var Target: TEnumTarget; Table: TTOMLTable;
begin
  Target := TEnumTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('priority', TTOMLInteger.Create(100));
    Assert.WillRaise(
      procedure begin TTomlMapper.PopulateFromToml(Target, Table); end,
      ETomlMapperException);
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderEnumTests);

end.
