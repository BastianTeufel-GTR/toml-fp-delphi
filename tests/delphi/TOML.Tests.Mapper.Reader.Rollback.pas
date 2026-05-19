{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Rollback
  Purpose:   Verify TomlToObject auto-frees its constructed instance on raise.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Rollback;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TRollbackTarget = class
  public
    [TomlInclude(timAlways)]
    Token: string;
  end;

  TPlainTarget = class
  public
    Host: string;
  end;

  [TestFixture]
  TReaderRollbackTests = class
  published
    [Test] procedure TomlToObject_RaiseDuringRead_DoesNotLeak;
    [Test] procedure TomlToObject_SuccessfulRead_ReturnsInstance;
    [Test] procedure PopulateFromToml_RaiseDuringRead_LeavesObjectCallerOwned;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderRollbackTests.TomlToObject_RaiseDuringRead_DoesNotLeak;
var Table: TTOMLTable;
begin
  Table := TTOMLTable.Create;
  try
    { Empty table; Token is required (timAlways), so PopulateFromToml raises. }
    Assert.WillRaise(
      procedure
      var Obj: TRollbackTarget;
      begin
        Obj := TTomlMapper.TomlToObject<TRollbackTarget>(Table);
        Obj.Free;  { unreachable }
      end,
      ETomlMapperException);
    { If TomlToObject leaked the constructed Obj, DUnitX would report a leak. }
  finally
    Table.Free;
  end;
end;

procedure TReaderRollbackTests.TomlToObject_SuccessfulRead_ReturnsInstance;
var Table: TTOMLTable; Obj: TRollbackTarget;
begin
  Table := TTOMLTable.Create;
  try
    Table.Add('token', TTOMLString.Create('abc'));
    Obj := TTomlMapper.TomlToObject<TRollbackTarget>(Table);
    try
      Assert.IsNotNull(Obj);
      Assert.AreEqual('abc', Obj.Token);
    finally
      Obj.Free;
    end;
  finally
    Table.Free;
  end;
end;

procedure TReaderRollbackTests.PopulateFromToml_RaiseDuringRead_LeavesObjectCallerOwned;
{ When PopulateFromToml is called on a caller-owned instance and raises,
  the caller's instance is still alive and the caller must Free it.
  This test verifies the instance is NOT freed by the mapper. }
var Target: TRollbackTarget;
  Table: TTOMLTable;
  Raised: Boolean;
begin
  Target := TRollbackTarget.Create;
  Table := TTOMLTable.Create;
  Raised := False;
  try
    { Empty table; Token is required. }
    try
      TTomlMapper.PopulateFromToml(Target, Table);
    except
      on E: ETomlMapperException do
        Raised := True;
    end;
    Assert.IsTrue(Raised, 'Expected ETomlMapperException');
    Assert.IsNotNull(Target,
      'PopulateFromToml must NOT free caller-owned Target on raise');
    { If Target had been freed by the mapper, the next access (assigning a
      field) would be a use-after-free. }
    Target.Token := 'still-alive';
    Assert.AreEqual('still-alive', Target.Token);
  finally
    Table.Free;
    Target.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderRollbackTests);

end.
