{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Dictionaries
  Purpose:   Writer-only tests for TDictionary<string,V> serialization as a
             nested TOML sub-table (Task 9). Read-path tests are deferred to
             Task 10.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Dictionaries;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Generics.Collections,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TLimits = class
  public
    Maxes: TDictionary<string, Integer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  TBadKey = class
  public
    Bad: TDictionary<Integer, string>;
    constructor Create;
    destructor  Destroy; override;
  end;

  [TestFixture]
  TDictionaryWriterTests = class
  public
    [Test]
    procedure StringIntDict_EmittedAsSubTable;
    [Test]
    procedure NonStringKey_Raises;
    [Test]
    [Ignore('Read path added in Task 10')]
    procedure StringIntDict_RoundTrips;
  end;

implementation

{ TLimits }

constructor TLimits.Create;
begin
  inherited;
  Maxes := TDictionary<string, Integer>.Create;
end;

destructor TLimits.Destroy;
begin
  Maxes.Free;
  inherited;
end;

{ TBadKey }

constructor TBadKey.Create;
begin
  inherited;
  Bad := TDictionary<Integer, string>.Create;
end;

destructor TBadKey.Destroy;
begin
  Bad.Free;
  inherited;
end;

{ TDictionaryWriterTests }

procedure TDictionaryWriterTests.StringIntDict_EmittedAsSubTable;
var
  L:   TLimits;
  T:   TTOMLTable;
  V:   TTOMLValue;
  Sub: TTOMLTable;
begin
  L := TLimits.Create;
  try
    L.Maxes.Add('cpu', 4);
    L.Maxes.Add('mem', 8);
    T := TTomlMapper.ObjectToToml(L);
    try
      Assert.IsTrue(T.TryGetValue('maxes', V));
      Sub := V as TTOMLTable;
      Assert.AreEqual<Int64>(4, TTOMLInteger(Sub.Items['cpu']).Value);
      Assert.AreEqual<Int64>(8, TTOMLInteger(Sub.Items['mem']).Value);
    finally
      T.Free;
    end;
  finally
    L.Free;
  end;
end;

procedure TDictionaryWriterTests.NonStringKey_Raises;
var
  B: TBadKey;
begin
  B := TBadKey.Create;
  try
    B.Bad.Add(1, 'x');
    Assert.WillRaise(
      procedure
      var
        Tbl: TTOMLTable;
      begin
        Tbl := TTomlMapper.ObjectToToml(B);
        Tbl.Free;
      end,
      ETomlMapperException);
  finally
    B.Free;
  end;
end;

procedure TDictionaryWriterTests.StringIntDict_RoundTrips;
var
  Src, Dst: TLimits;
  Toml:     string;
begin
  Src := TLimits.Create;
  try
    Src.Maxes.Add('a', 1);
    Src.Maxes.Add('b', 2);
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TLimits>(Toml);
    try
      Assert.AreEqual<Int64>(1, Dst.Maxes['a']);
      Assert.AreEqual<Int64>(2, Dst.Maxes['b']);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TDictionaryWriterTests);

end.
