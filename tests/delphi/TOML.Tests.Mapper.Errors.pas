{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Errors
  Purpose:   Tests for the TTomlMapperErrors collector used in temCollect mode.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Errors;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types;

type
  [TestFixture]
  TTomlMapperErrorsTests = class
  published
    [Test] procedure Empty_CountZero;
    [Test] procedure AddOne_CountOne_PreservesFields;
    [Test] procedure AddMultiple_PreservesOrder;
    [Test] procedure Clear_ResetsCount;
    [Test] procedure GetAll_ReturnsCopy_NotInternalArray;
  end;

implementation

uses
  System.SysUtils;

procedure TTomlMapperErrorsTests.Empty_CountZero;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Assert.AreEqual(0, Errors.Count);
end;

procedure TTomlMapperErrorsTests.AddOne_CountOne_PreservesFields;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('server.port', 'expected integer');
  Assert.AreEqual(1, Errors.Count);
  Assert.AreEqual('server.port', Errors[0].Path);
  Assert.AreEqual('expected integer', Errors[0].Message);
end;

procedure TTomlMapperErrorsTests.AddMultiple_PreservesOrder;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('a', 'first');
  Errors.Add('b', 'second');
  Errors.Add('c', 'third');
  Assert.AreEqual(3, Errors.Count);
  Assert.AreEqual('a', Errors[0].Path);
  Assert.AreEqual('b', Errors[1].Path);
  Assert.AreEqual('c', Errors[2].Path);
end;

procedure TTomlMapperErrorsTests.Clear_ResetsCount;
var
  Errors: ITomlMapperErrors;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('a', 'x');
  Errors.Add('b', 'y');
  Errors.Clear;
  Assert.AreEqual(0, Errors.Count);
end;

procedure TTomlMapperErrorsTests.GetAll_ReturnsCopy_NotInternalArray;
var
  Errors: ITomlMapperErrors;
  Snapshot: TArray<TTomlMapperError>;
begin
  Errors := TTomlMapperErrors.Create;
  Errors.Add('a', 'x');
  Snapshot := Errors.GetAll;
  Errors.Add('b', 'y');
  Assert.AreEqual(1, Integer(Length(Snapshot)),
    'Snapshot must not reflect later additions');
  Assert.AreEqual(2, Errors.Count);
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperErrorsTests);

end.
