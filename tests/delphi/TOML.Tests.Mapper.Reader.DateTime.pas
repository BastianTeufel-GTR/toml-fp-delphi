{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.DateTime
  Purpose:   Reader support for TDateTime/TDate/TTime with attribute kinds.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.DateTime;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.DateUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TStampTarget = class
  public
    Stamp: TDateTime;
  end;

  TDateOnlyTarget = class
  public
    [TomlDateOnly]
    OnlyDate: TDateTime;
  end;

  TTimeOnlyTarget = class
  public
    [TomlTimeOnly]
    OnlyTime: TDateTime;
  end;

  TOffsetTarget = class
  public
    [TomlOffsetDateTime]
    Stamp: TDateTime;
  end;

  TLocalDtTarget = class
  public
    [TomlLocalDateTime]
    Stamp: TDateTime;
  end;

  TDateAliasTarget = class
  public
    D: TDate;
  end;

  TTimeAliasTarget = class
  public
    T: TTime;
  end;

  [TestFixture]
  TReaderDateTimeTests = class
  private
    function MakeDt(Y, M, D, H, Mn, S: Integer): TDateTime;
  published
    [Test] procedure TDateTime_Default_PreservesValue;
    [Test] procedure TomlDateOnly_PreservesDatePart;
    [Test] procedure TomlTimeOnly_PreservesTimePart;
    [Test] procedure TomlOffsetDateTime_PreservesValue;
    [Test] procedure TomlLocalDateTime_PreservesValue;
    [Test] procedure TDate_Alias_StripsTime;
    [Test] procedure TTime_Alias_StripsDate;
  end;

implementation

function TReaderDateTimeTests.MakeDt(Y, M, D, H, Mn, S: Integer): TDateTime;
begin
  Result := EncodeDateTime(Y, M, D, H, Mn, S, 0);
end;

procedure TReaderDateTimeTests.TDateTime_Default_PreservesValue;
var Target: TStampTarget; Table: TTOMLTable; Dt: TDateTime;
begin
  Target := TStampTarget.Create;
  Table := TTOMLTable.Create;
  try
    Dt := MakeDt(2026, 5, 13, 14, 30, 0);
    Table.Add('stamp', TTOMLDateTime.Create(Dt));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<TDateTime>(Dt, Target.Stamp);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderDateTimeTests.TomlDateOnly_PreservesDatePart;
var Target: TDateOnlyTarget; Table: TTOMLTable; Dt: TDateTime;
begin
  Target := TDateOnlyTarget.Create;
  Table := TTOMLTable.Create;
  try
    Dt := MakeDt(2026, 1, 31, 9, 15, 0);
    Table.Add('only_date', TTOMLDateTime.Create(Dt));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<TDateTime>(Trunc(Dt), Target.OnlyDate);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderDateTimeTests.TomlTimeOnly_PreservesTimePart;
var Target: TTimeOnlyTarget; Table: TTOMLTable; Dt: TDateTime;
begin
  Target := TTimeOnlyTarget.Create;
  Table := TTOMLTable.Create;
  try
    Dt := MakeDt(2026, 1, 31, 9, 15, 30);
    Table.Add('only_time', TTOMLDateTime.Create(Dt));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<TDateTime>(Frac(Dt), Target.OnlyTime);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderDateTimeTests.TomlOffsetDateTime_PreservesValue;
var Target: TOffsetTarget; Table: TTOMLTable; Dt: TDateTime;
begin
  Target := TOffsetTarget.Create;
  Table := TTOMLTable.Create;
  try
    Dt := MakeDt(2026, 5, 13, 14, 30, 0);
    Table.Add('stamp', TTOMLDateTime.Create(Dt));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<TDateTime>(Dt, Target.Stamp);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderDateTimeTests.TomlLocalDateTime_PreservesValue;
var Target: TLocalDtTarget; Table: TTOMLTable; Dt: TDateTime;
begin
  Target := TLocalDtTarget.Create;
  Table := TTOMLTable.Create;
  try
    Dt := MakeDt(2026, 5, 13, 14, 30, 0);
    Table.Add('stamp', TTOMLDateTime.Create(Dt));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<TDateTime>(Dt, Target.Stamp);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderDateTimeTests.TDate_Alias_StripsTime;
var Target: TDateAliasTarget; Table: TTOMLTable; Dt: TDateTime;
begin
  Target := TDateAliasTarget.Create;
  Table := TTOMLTable.Create;
  try
    Dt := MakeDt(2026, 5, 13, 14, 30, 0);
    Table.Add('d', TTOMLDateTime.Create(Dt));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<TDateTime>(Trunc(Dt), Target.D);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderDateTimeTests.TTime_Alias_StripsDate;
var Target: TTimeAliasTarget; Table: TTOMLTable; Dt: TDateTime;
begin
  Target := TTimeAliasTarget.Create;
  Table := TTOMLTable.Create;
  try
    Dt := MakeDt(2026, 5, 13, 14, 30, 0);
    Table.Add('t', TTOMLDateTime.Create(Dt));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual<TDateTime>(Frac(Dt), Target.T);
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderDateTimeTests);

end.
