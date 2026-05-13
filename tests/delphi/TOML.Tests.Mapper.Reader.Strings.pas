{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Reader.Strings
  Purpose:   Reader support for Pascal string scalars (string/AnsiString/
             UTF8String/WideString/Char/WideChar) plus parse-multiline cases.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.Reader.Strings;

interface

uses
  DUnitX.TestFramework,
  TOML.Types,
  TOML,
  TOML.Mapper,
  TOML.Mapper.Types;

type
  TStringTarget = class
  public
    SUnicode:   string;
    SAnsi:      AnsiString;
    SUtf8:      UTF8String;
    SChar:      Char;
    SWideChar:  WideChar;
  end;

  TMultilineTarget = class
  public
    BasicMl:   string;
    LiteralMl: string;
  end;

  [TestFixture]
  TReaderStringTests = class
  published
    [Test] procedure UnicodeString_RoundTrips;
    [Test] procedure AnsiString_RoundTrips;
    [Test] procedure Utf8String_RoundTrips;
    [Test] procedure Char_RoundTrips;
    [Test] procedure WideChar_RoundTrips;
    [Test] procedure MultilineSource_PreservesText;
    [Test] procedure LiteralSource_PreservesText;
    [Test] procedure EmptyString_IsAssigned;
  end;

implementation

uses
  System.SysUtils;

procedure TReaderStringTests.UnicodeString_RoundTrips;
var Target: TStringTarget; Table: TTOMLTable;
begin
  Target := TStringTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('s_unicode', TTOMLString.Create('hello world'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('hello world', Target.SUnicode);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderStringTests.AnsiString_RoundTrips;
var Target: TStringTarget; Table: TTOMLTable;
begin
  Target := TStringTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('s_ansi', TTOMLString.Create('plain ascii'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('plain ascii', string(Target.SAnsi));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderStringTests.Utf8String_RoundTrips;
var Target: TStringTarget; Table: TTOMLTable;
begin
  Target := TStringTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('s_utf8', TTOMLString.Create('café'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('café', string(Target.SUtf8));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderStringTests.Char_RoundTrips;
var Target: TStringTarget; Table: TTOMLTable;
begin
  Target := TStringTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('s_char', TTOMLString.Create('A'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('A', string(Target.SChar));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderStringTests.WideChar_RoundTrips;
var Target: TStringTarget; Table: TTOMLTable;
begin
  Target := TStringTarget.Create;
  Table := TTOMLTable.Create;
  try
    Table.Add('s_wide_char', TTOMLString.Create('Z'));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('Z', string(Target.SWideChar));
  finally Table.Free; Target.Free; end;
end;

procedure TReaderStringTests.MultilineSource_PreservesText;
var
  Target: TMultilineTarget;
  Table: TTOMLTable;
  Toml: string;
begin
  Target := TMultilineTarget.Create;
  Toml := 'basic_ml = """line1' + sLineBreak + 'line2"""';
  Table := ParseTOML(Toml);
  try
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.Contains(Target.BasicMl, 'line1');
    Assert.Contains(Target.BasicMl, 'line2');
  finally Table.Free; Target.Free; end;
end;

procedure TReaderStringTests.LiteralSource_PreservesText;
var
  Target: TMultilineTarget;
  Table: TTOMLTable;
  Toml: string;
begin
  Target := TMultilineTarget.Create;
  Toml := 'literal_ml = ''C:\path\with\backslashes''';
  Table := ParseTOML(Toml);
  try
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('C:\path\with\backslashes', Target.LiteralMl);
  finally Table.Free; Target.Free; end;
end;

procedure TReaderStringTests.EmptyString_IsAssigned;
var Target: TStringTarget; Table: TTOMLTable;
begin
  Target := TStringTarget.Create;
  Target.SUnicode := 'pre-existing';
  Table := TTOMLTable.Create;
  try
    Table.Add('s_unicode', TTOMLString.Create(''));
    TTomlMapper.PopulateFromToml(Target, Table);
    Assert.AreEqual('', Target.SUnicode);
  finally Table.Free; Target.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TReaderStringTests);

end.
