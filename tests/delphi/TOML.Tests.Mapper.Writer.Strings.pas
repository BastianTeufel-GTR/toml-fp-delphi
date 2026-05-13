{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Writer.Strings
  Purpose:   Writer support for Pascal string scalars and TomlMultiline style.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Writer.Strings;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Types;

type
  TStringSample = class
  public
    SUnicode:   string;
    SAnsi:      AnsiString;
    SUtf8:      UTF8String;
    SChar:      Char;
    SWideChar:  WideChar;   { renamed from SWChar so PascalToSnake gives 's_wide_char' }
  end;

  TMultilineSample = class
  public
    [TomlMultiline(tmsBasic)]
    BasicMl: string;
    [TomlMultiline(tmsLiteral)]
    LiteralMl: string;
  end;

  [TestFixture]
  TWriterStringTests = class
  published
    [Test] procedure UnicodeString_RoundTrips;
    [Test] procedure AnsiString_RoundTrips;
    [Test] procedure Utf8String_RoundTrips;
    [Test] procedure Char_RoundTrips;
    [Test] procedure WideChar_RoundTrips;
    [Test] procedure Multiline_Basic_UsesTripleQuotedStyle;
    [Test] procedure Multiline_Literal_UsesSingleQuotedStyle;
    [Test] procedure NonAsciiChars_PreservedExactly;
  end;

implementation

uses
  System.SysUtils;

function GetStr(ATable: TTOMLTable; const AKey: string): TTOMLString;
var V: TTOMLValue;
begin
  Assert.IsTrue(ATable.TryGetValue(AKey, V));
  Assert.IsTrue(V is TTOMLString, AKey + ' is not a TTOMLString');
  Result := TTOMLString(V);
end;

procedure TWriterStringTests.UnicodeString_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SUnicode := 'hello world';
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('hello world', GetStr(T, 's_unicode').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.AnsiString_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SAnsi := AnsiString('plain ascii');
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('plain ascii', GetStr(T, 's_ansi').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Utf8String_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SUtf8 := UTF8String('caf' + #$C3 + #$A9);  { caf + UTF-8 bytes for é }
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('café', GetStr(T, 's_utf8').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Char_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SChar := 'A';
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('A', GetStr(T, 's_char').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.WideChar_RoundTrips;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SWideChar := 'Z';  { plain ASCII WideChar to test basic emission }
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('Z', GetStr(T, 's_wide_char').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Multiline_Basic_UsesTripleQuotedStyle;
var S: TMultilineSample; T: TTOMLTable; Str: TTOMLString;
begin
  S := TMultilineSample.Create;
  try
    S.BasicMl := 'line1' + sLineBreak + 'line2';
    T := TTomlMapper.ObjectToToml(S);
    try
      Str := GetStr(T, 'basic_ml');
      Assert.AreEqual(Ord(tssMultilineBasic), Ord(Str.Style));
      Assert.AreEqual('line1' + sLineBreak + 'line2', Str.Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.Multiline_Literal_UsesSingleQuotedStyle;
var S: TMultilineSample; T: TTOMLTable; Str: TTOMLString;
begin
  S := TMultilineSample.Create;
  try
    S.LiteralMl := 'C:\path\with\backslashes';
    T := TTomlMapper.ObjectToToml(S);
    try
      Str := GetStr(T, 'literal_ml');
      Assert.AreEqual(Ord(tssLiteral), Ord(Str.Style));
      Assert.AreEqual('C:\path\with\backslashes', Str.Value);
    finally T.Free; end;
  finally S.Free; end;
end;

procedure TWriterStringTests.NonAsciiChars_PreservedExactly;
var S: TStringSample; T: TTOMLTable;
begin
  S := TStringSample.Create;
  try
    S.SUnicode := 'Ω is omega — μ is mu';
    T := TTomlMapper.ObjectToToml(S);
    try Assert.AreEqual('Ω is omega — μ is mu', GetStr(T, 's_unicode').Value);
    finally T.Free; end;
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterStringTests);

end.
