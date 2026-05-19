unit TOML.Tests.Mapper.Writer.DateTime;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.DateUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  TDateTimeSample = class
  public
    Stamp: TDateTime;
  end;

  TDateOnlySample = class
  public
    [TomlDateOnly]
    OnlyDate: TDateTime;
  end;

  TTimeOnlySample = class
  public
    [TomlTimeOnly]
    OnlyTime: TDateTime;
  end;

  TOffsetSample = class
  public
    [TomlOffsetDateTime]
    Stamp: TDateTime;
  end;

  TDateAlias = class
  public
    D: TDate;
  end;

  TTimeAlias = class
  public
    T: TTime;
  end;

  [TestFixture]
  TWriterDateTimeTests = class
  private
    function GetDate(ATable: TTOMLTable; const AKey: string): TDateTime;
  published
    [Test] procedure TDateTime_Default_PreservesValue;
    [Test] procedure TomlDateOnly_PreservesDatePart;
    [Test] procedure TomlTimeOnly_PreservesTimePart;
    [Test] procedure TomlOffsetDateTime_PreservesValue;
    [Test] procedure ConfigDefaultDateTimeKind_AppliesWhenNoAttribute;
    [Test] procedure TDate_PreservesValue;
    [Test] procedure TTime_PreservesValue;
  end;

implementation

function TWriterDateTimeTests.GetDate(ATable: TTOMLTable;
  const AKey: string): TDateTime;
var V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V), AKey + ' missing');
  Assert.IsTrue(V is TTOMLDateTime, AKey + ' not a datetime');
  Result := TTOMLDateTime(V).Value;
end;

procedure TWriterDateTimeTests.TDateTime_Default_PreservesValue;
var S: TDateTimeSample; T: TTOMLTable;
begin
  S := TDateTimeSample.Create;
  try
    S.Stamp := EncodeDateTime(2026, 5, 13, 14, 30, 0, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.Stamp, GetDate(T, 'stamp'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TomlDateOnly_PreservesDatePart;
var S: TDateOnlySample; T: TTOMLTable;
begin
  S := TDateOnlySample.Create;
  try
    S.OnlyDate := EncodeDate(2026, 1, 31);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.OnlyDate, GetDate(T, 'only_date'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TomlTimeOnly_PreservesTimePart;
var S: TTimeOnlySample; T: TTOMLTable;
begin
  S := TTimeOnlySample.Create;
  try
    S.OnlyTime := EncodeTime(9, 15, 30, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.OnlyTime, GetDate(T, 'only_time'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TomlOffsetDateTime_PreservesValue;
var S: TOffsetSample; T: TTOMLTable;
begin
  S := TOffsetSample.Create;
  try
    S.Stamp := EncodeDateTime(2026, 5, 13, 14, 30, 0, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.Stamp, GetDate(T, 'stamp'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.ConfigDefaultDateTimeKind_AppliesWhenNoAttribute;
var S: TDateTimeSample; T: TTOMLTable; Cfg: ITomlMapperConfig;
begin
  S := TDateTimeSample.Create;
  try
    S.Stamp := EncodeDateTime(2026, 5, 13, 14, 30, 0, 0);
    Cfg := TTomlMapperConfig.Default.SetDefaultDateTimeKind(tdkLocalDate);
    T := TTomlMapper.ObjectToToml(S, Cfg);
    try
      Assert.AreEqual<TDateTime>(S.Stamp, GetDate(T, 'stamp'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TDate_PreservesValue;
var S: TDateAlias; T: TTOMLTable;
begin
  S := TDateAlias.Create;
  try
    S.D := EncodeDate(2026, 5, 13);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.D, GetDate(T, 'd'));
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterDateTimeTests.TTime_PreservesValue;
var S: TTimeAlias; T: TTOMLTable;
begin
  S := TTimeAlias.Create;
  try
    S.T := EncodeTime(11, 45, 0, 0);
    T := TTomlMapper.ObjectToToml(S);
    try
      Assert.AreEqual<TDateTime>(S.T, GetDate(T, 't'));
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterDateTimeTests);

end.
