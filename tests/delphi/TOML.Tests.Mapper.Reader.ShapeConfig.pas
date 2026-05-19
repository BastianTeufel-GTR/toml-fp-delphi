{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.ShapeConfig
  Purpose:   Tests for IgnoreUnknownKeys and StrictTypes read-shape config.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.ShapeConfig;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TKnownKeyTarget = class
  public
    Host: string;
  end;

  TFloatTarget = class
  public
    Threshold: Double;
  end;

  TIntTarget = class
  public
    Port: Integer;
  end;

  [TestFixture]
  TReaderShapeConfigTests = class
  published
    [Test] procedure IgnoreUnknownKeys_True_SkipsUnknown;
    [Test] procedure IgnoreUnknownKeys_False_RaisesOnUnknown;
    [Test] procedure StrictTypes_False_AllowsIntToFloat;
    [Test] procedure StrictTypes_True_RejectsIntToFloat;
    [Test] procedure StrictTypes_True_RejectsStringToInt;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderShapeConfigTests.IgnoreUnknownKeys_True_SkipsUnknown;
var Target: TKnownKeyTarget; Table: TTOMLTable;
begin
  Target := TKnownKeyTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('host', TTOMLString.Create('localhost'));
    Table.Add('port', TTOMLInteger.Create(8080));  { unknown }
    TTomlMapper.PopulateFromToml(Target, Table);   { default = True }
    Assert.AreEqual('localhost', Target.Host);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderShapeConfigTests.IgnoreUnknownKeys_False_RaisesOnUnknown;
var Target: TKnownKeyTarget; Table: TTOMLTable;
begin
  Target := TKnownKeyTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('host', TTOMLString.Create('localhost'));
    Table.Add('port', TTOMLInteger.Create(8080));  { unknown }
    Assert.WillRaise(
      procedure
      begin
        TTomlMapper.PopulateFromToml(Target, Table,
          TTomlMapperConfig.Default.SetIgnoreUnknownKeys(False));
      end,
      ETomlMapperException);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderShapeConfigTests.StrictTypes_False_AllowsIntToFloat;
var Target: TFloatTarget; Table: TTOMLTable;
begin
  Target := TFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('threshold', TTOMLInteger.Create(42));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<Double>(42.0, Target.Threshold);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderShapeConfigTests.StrictTypes_True_RejectsIntToFloat;
var Target: TFloatTarget; Table: TTOMLTable;
begin
  Target := TFloatTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('threshold', TTOMLInteger.Create(42));
    Assert.WillRaise(
      procedure
      begin
        TTomlMapper.PopulateFromToml(Target, Table,
          TTomlMapperConfig.Strict);
      end,
      ETomlMapperException);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderShapeConfigTests.StrictTypes_True_RejectsStringToInt;
{ Phase 3 never coerces string->int regardless of StrictTypes; this test
  documents that and confirms the existing raise still fires. }
var Target: TIntTarget; Table: TTOMLTable;
begin
  Target := TIntTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('port', TTOMLString.Create('8080'));
    Assert.WillRaise(
      procedure
      begin
        TTomlMapper.PopulateFromToml(Target, Table,
          TTomlMapperConfig.Strict);
      end,
      ETomlMapperException);
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderShapeConfigTests);

end.
