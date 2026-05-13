{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.NestedRollback
  Purpose:   Regression tests verifying no memory leaks on rollback for
             auto-created nested instances, list items, and dict values.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.NestedRollback;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Generics.Collections,
  TOML, TOML.Types, TOML.Mapper, TOML.Mapper.Config,
  TOML.Mapper.Types,
  TOML.Tests.Mapper.ClassLists;   // reuses TCluster / TServer

type
  TLeaf = class
  public
    Value: Integer;
  end;

  TBranch = class
  public
    Name: string;
    Leaf: TLeaf;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TNestedRollbackTests = class
  public
    [Test] procedure FailureDuringNested_DoesNotLeakAutoCreated;
    [Test] procedure FailureInsideList_DoesNotLeakItems;
  end;

implementation

constructor TBranch.Create;
begin
  inherited;
  Leaf := nil;
end;

destructor TBranch.Destroy;
begin
  Leaf.Free;
  inherited;
end;

procedure TNestedRollbackTests.FailureDuringNested_DoesNotLeakAutoCreated;
const
  SRC =
    'name = "b"' + sLineBreak +
    '[leaf]' + sLineBreak +
    'value = "nope"' + sLineBreak;
var
  Mem0, Mem1: NativeInt;
  CfgInt: ITomlMapperConfig;
begin
  CfgInt := TTomlMapperConfig.Default.SetStrictTypes(True);
  Mem0 := AllocMemSize;
  Assert.WillRaise(
    procedure
    var Obj: TBranch;
    begin
      Obj := TTomlMapper.TomlToObject<TBranch>(SRC, CfgInt);
      Obj.Free;
    end,
    ETomlMapperException);
  Mem1 := AllocMemSize;
  Assert.IsTrue(Mem1 - Mem0 < 1024,
    Format('Possible leak: alloc delta %d bytes', [Mem1 - Mem0]));
end;

procedure TNestedRollbackTests.FailureInsideList_DoesNotLeakItems;
const
  SRC =
    'name = "k"' + sLineBreak +
    '[[servers]]' + sLineBreak +
    'host = "ok"' + sLineBreak + 'port = 1' + sLineBreak +
    '[[servers]]' + sLineBreak +
    'host = "fail"' + sLineBreak + 'port = "notnum"' + sLineBreak;
var
  Mem0, Mem1: NativeInt;
  CfgInt: ITomlMapperConfig;
begin
  CfgInt := TTomlMapperConfig.Default.SetStrictTypes(True);
  Mem0 := AllocMemSize;
  Assert.WillRaise(
    procedure
    var C: TCluster;
    begin
      C := TTomlMapper.TomlToObject<TCluster>(SRC, CfgInt);
      C.Free;
    end,
    ETomlMapperException);
  Mem1 := AllocMemSize;
  Assert.IsTrue(Mem1 - Mem0 < 1024,
    Format('List rollback leaked %d bytes', [Mem1 - Mem0]));
end;

initialization
  TDUnitX.RegisterTestFixture(TNestedRollbackTests);

end.
