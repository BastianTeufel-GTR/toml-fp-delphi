{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.CaseConversion
  Purpose:   Verify every case-conversion function in TOML.Mapper.RTTI.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.CaseConversion;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types,
  TOML.Mapper.RTTI;

type
  [TestFixture]
  TCaseConversionTests = class
  published
    [Test] procedure PascalToSnake_Simple;
    [Test] procedure PascalToSnake_Acronym;
    [Test] procedure PascalToSnake_SingleWord;
    [Test] procedure PascalToSnake_AlreadyLower;
    [Test] procedure SnakeToPascal_Basic;
    [Test] procedure SnakeToPascal_SingleSegment;
    [Test] procedure PascalToCamel_Simple;
    [Test] procedure PascalToCamel_Acronym;
    [Test] procedure CamelToPascal_Basic;
    [Test] procedure PascalToKebab_Simple;
    [Test] procedure KebabToPascal_Basic;
    [Test] procedure PascalToScreamingSnake_Simple;
    [Test] procedure ApplyCase_AllStrategies;
    [Test] procedure ApplyCase_CustomFuncInvoked;
  end;

implementation

procedure TCaseConversionTests.PascalToSnake_Simple;
begin
  Assert.AreEqual('max_connections', PascalToSnake('MaxConnections'));
  Assert.AreEqual('user_name',       PascalToSnake('UserName'));
end;

procedure TCaseConversionTests.PascalToSnake_Acronym;
begin
  Assert.AreEqual('http_port',  PascalToSnake('HTTPPort'));
  Assert.AreEqual('xml_parser', PascalToSnake('XMLParser'));
end;

procedure TCaseConversionTests.PascalToSnake_SingleWord;
begin
  Assert.AreEqual('port', PascalToSnake('Port'));
end;

procedure TCaseConversionTests.PascalToSnake_AlreadyLower;
begin
  Assert.AreEqual('port', PascalToSnake('port'));
end;

procedure TCaseConversionTests.SnakeToPascal_Basic;
begin
  Assert.AreEqual('MaxConnections', SnakeToPascal('max_connections'));
  Assert.AreEqual('Port',           SnakeToPascal('port'));
end;

procedure TCaseConversionTests.SnakeToPascal_SingleSegment;
begin
  Assert.AreEqual('Port', SnakeToPascal('port'));
end;

procedure TCaseConversionTests.PascalToCamel_Simple;
begin
  Assert.AreEqual('maxConnections', PascalToCamel('MaxConnections'));
end;

procedure TCaseConversionTests.PascalToCamel_Acronym;
begin
  Assert.AreEqual('httpPort', PascalToCamel('HTTPPort'));
end;

procedure TCaseConversionTests.CamelToPascal_Basic;
begin
  Assert.AreEqual('MaxConnections', CamelToPascal('maxConnections'));
end;

procedure TCaseConversionTests.PascalToKebab_Simple;
begin
  Assert.AreEqual('max-connections', PascalToKebab('MaxConnections'));
  Assert.AreEqual('http-port',       PascalToKebab('HTTPPort'));
end;

procedure TCaseConversionTests.KebabToPascal_Basic;
begin
  Assert.AreEqual('MaxConnections', KebabToPascal('max-connections'));
end;

procedure TCaseConversionTests.PascalToScreamingSnake_Simple;
begin
  Assert.AreEqual('MAX_CONNECTIONS', PascalToScreamingSnake('MaxConnections'));
end;

procedure TCaseConversionTests.ApplyCase_AllStrategies;
begin
  Assert.AreEqual('MaxConnections',  ApplyCase('MaxConnections', tmcUnchanged, nil));
  Assert.AreEqual('MaxConnections',  ApplyCase('MaxConnections', tmcPascal, nil));
  Assert.AreEqual('maxConnections',  ApplyCase('MaxConnections', tmcCamel, nil));
  Assert.AreEqual('max_connections', ApplyCase('MaxConnections', tmcSnake, nil));
  Assert.AreEqual('max-connections', ApplyCase('MaxConnections', tmcKebab, nil));
  Assert.AreEqual('MAX_CONNECTIONS', ApplyCase('MaxConnections', tmcScreamingSnake, nil));
end;

procedure TCaseConversionTests.ApplyCase_CustomFuncInvoked;
var
  Fn: TCaseFunc;
begin
  Fn := function(const AName: string): string
        begin
          Result := '*' + AName + '*';
        end;
  Assert.AreEqual('*foo*', ApplyCase('foo', tmcCustom, Fn));
end;

initialization
  TDUnitX.RegisterTestFixture(TCaseConversionTests);

end.
