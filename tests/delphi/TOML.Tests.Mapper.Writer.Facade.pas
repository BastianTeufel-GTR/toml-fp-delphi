{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.Facade
  Purpose:   Verify TTomlMapper.ObjectToToml returns a fresh TTOMLTable for
             empty classes and that the facade is wired to the writer.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.Facade;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper;

type
  TEmptyConfig = class
  end;

  [TestFixture]
  TWriterFacadeTests = class
  published
    [Test] procedure ObjectToToml_EmptyClass_ReturnsEmptyTable;
    [Test] procedure ObjectToToml_NilObject_Raises;
  end;

implementation

uses
  System.SysUtils;

procedure TWriterFacadeTests.ObjectToToml_EmptyClass_ReturnsEmptyTable;
var
  Sample: TEmptyConfig;
  Table: TTOMLTable;
begin
  Sample := TEmptyConfig.Create;
  try
    Table := TTomlMapper.ObjectToToml(Sample);
    try
      Assert.IsNotNull(Table);
      Assert.AreEqual<Integer>(0, Table.Items.Count);
    finally
      Table.Free;
    end;
  finally
    Sample.Free;
  end;
end;

procedure TWriterFacadeTests.ObjectToToml_NilObject_Raises;
begin
  Assert.WillRaise(
    procedure begin TTomlMapper.ObjectToToml(nil); end,
    ETomlMapperException);
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterFacadeTests);

end.
