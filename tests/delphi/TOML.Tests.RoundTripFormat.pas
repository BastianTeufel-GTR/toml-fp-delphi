{*******************************************************************************
  Unit Name: TOML.Tests.RoundTripFormat
  Purpose: DUnitX tests that parse TOML text, serialize it again and compare
           the output text: inline tables, float formatting and implicit
           parent tables

  Copyright (c) 1984-2026 GTR mbH

  Dependencies:
    - DUnitX.TestFramework
    - TOML, TOML.Types
*******************************************************************************}
unit TOML.Tests.RoundTripFormat;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Math,
  TOML,
  TOML.Types;

type
  /// <summary>
  /// Tests for the text format produced by a parse-serialize round trip.
  /// Covers inline tables and arrays of inline tables, floats with a zero
  /// fraction, inf/nan spelling, and implicit parent tables created by
  /// dotted table headers.
  /// </summary>
  /// <remarks>
  /// The serializer writes a blank line before every [table] header and
  /// between items of an array of tables, but not before the first
  /// [[array]] header. Expected texts follow that rule.
  /// </remarks>
  [TestFixture]
  TTOMLRoundTripFormatTests = class
  private
    /// <summary>Joins lines with sLineBreak and appends a final line break.</summary>
    function Lines(const ALines: array of string): string;
    /// <summary>Parses ATOML, serializes the result and returns the text.</summary>
    function RoundTrip(const ATOML: string): string;
  published
    /// <summary>A parsed inline table has ValueType tvtInlineTable and supports table lookups.</summary>
    [Test]
    procedure Parse_InlineTable_IsInlineAndReadable;

    /// <summary>An inline table value is written back inline, not as a [section].</summary>
    [Test]
    procedure RoundTrip_InlineTable_StaysInline;

    /// <summary>An array of inline tables is written back inline, not as [[array]] items.</summary>
    [Test]
    procedure RoundTrip_ArrayOfInlineTables_StaysInline;

    /// <summary>Nested array of tables with inline fields round trips to identical text.</summary>
    [Test]
    procedure RoundTrip_NestedArrayItemWithInlineFields_Identical;

    /// <summary>Adding a key to a parsed inline table keeps it inline on output.</summary>
    [Test]
    procedure Modify_ParsedInlineTable_StaysInline;

    /// <summary>Dotted keys inside an inline table are written as nested inline tables.</summary>
    [Test]
    procedure RoundTrip_InlineTableWithDottedKey_StaysInline;

    /// <summary>A standard table built through the API inside an inline table is written inline.</summary>
    [Test]
    procedure Serialize_ApiTableInsideInlineTable_WrittenInline;

    /// <summary>A mixed array whose first item is a table is written as a value array.</summary>
    [Test]
    procedure Serialize_MixedArrayStartingWithTable_Written;

    /// <summary>Floats without fraction keep a ".0" and read back as tvtFloat.</summary>
    [Test]
    procedure RoundTrip_WholeFloats_KeepFraction;

    /// <summary>Floats with a fraction or exponent keep their current text.</summary>
    [Test]
    procedure Serialize_FloatWithFraction_Unchanged;

    /// <summary>A float with an exponent gets no ".0" and reads back as tvtFloat.</summary>
    [Test]
    procedure RoundTrip_FloatWithExponent_NoFractionAppended;

    /// <summary>inf, -inf and nan are written in TOML spelling.</summary>
    [Test]
    procedure RoundTrip_InfNan_TomlSpelling;

    /// <summary>Implicit parent tables of dotted headers get no header of their own.</summary>
    [Test]
    procedure RoundTrip_ImplicitParent_HeaderOmitted;

    /// <summary>Implicit parent of a [[a.b]] header gets no header of its own.</summary>
    [Test]
    procedure RoundTrip_ImplicitParentOfArrayTable_HeaderOmitted;

    /// <summary>An explicit parent header with own keys is kept.</summary>
    [Test]
    procedure RoundTrip_ExplicitParent_HeaderKept;

    /// <summary>An explicit parent header without own keys is kept.</summary>
    [Test]
    procedure RoundTrip_ExplicitEmptyParent_HeaderKept;

    /// <summary>Negative zero keeps its sign on output.</summary>
    [Test]
    procedure RoundTrip_NegativeZero_KeepsSign;

    /// <summary>A parent created only by a dotted header is implicit, the named table is not.</summary>
    [Test]
    procedure Parse_DottedHeader_MarksParentImplicit;

    /// <summary>A later explicit header clears the implicit flag of the parent table.</summary>
    [Test]
    procedure Parse_LaterExplicitHeader_ClearsImplicit;

    /// <summary>An implicit table that gets a key through the API is written with its header.</summary>
    [Test]
    procedure Serialize_ImplicitTableWithApiKey_HeaderWritten;

    /// <summary>Dotted keys in a table body keep today's output.</summary>
    [Test]
    procedure RoundTrip_DottedKeyInBody_Unchanged;
  end;

implementation

{ TTOMLRoundTripFormatTests }

function TTOMLRoundTripFormatTests.Lines(const ALines: array of string): string;
var
  i: Integer;
begin
  Result := '';
  for i := Low(ALines) to High(ALines) do
    Result := Result + ALines[i] + sLineBreak;
end;

function TTOMLRoundTripFormatTests.RoundTrip(const ATOML: string): string;
var
  doc: TTOMLTable;
begin
  doc := ParseTOML(ATOML);
  try
    Result := SerializeTOML(doc);
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.Parse_InlineTable_IsInlineAndReadable;
var
  doc: TTOMLTable;
  value, sub: TTOMLValue;
begin
  doc := ParseTOML(Lines([
    'read_from = {file = "settings", key = "X"}',
    'options = [{value = 0, label = "L1"}]']));
  try
    Assert.IsTrue(doc.TryGetValue('read_from', value), '"read_from" should exist');
    Assert.AreEqual(Ord(tvtInlineTable), Ord(value.ValueType),
      'Parsed inline table should have ValueType tvtInlineTable');
    Assert.IsTrue(value.AsTable.TryGetValue('file', sub), '"read_from.file" should exist');
    Assert.AreEqual('settings', sub.AsString);

    Assert.IsTrue(doc.TryGetValue('options', value), '"options" should exist');
    Assert.AreEqual(Ord(tvtInlineTable), Ord(value.AsArray.GetItem(0).ValueType),
      'Array item should have ValueType tvtInlineTable');
    Assert.AreEqual('L1', value.AsArray.GetItem(0).AsTable.Items['label'].AsString);
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_InlineTable_StaysInline;
var
  input: string;
begin
  input := Lines(['read_from = {file = "settings", section = "Contour", key = "X"}']);
  Assert.AreEqual(input, RoundTrip(input));
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_ArrayOfInlineTables_StaysInline;
var
  input: string;
begin
  input := Lines(['options = [{value = 0, label = "L1"}, {value = 1, label = "L2"}]']);
  Assert.AreEqual(input, RoundTrip(input));
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_NestedArrayItemWithInlineFields_Identical;
var
  input: string;
begin
  input := Lines([
    '[[main_nodes]]',
    'id = "a"',
    '[[main_nodes.settings]]',
    'id = "s1"',
    'read_from = {file = "settings", section = "Contour", key = "X"}',
    'options = [{value = 0, label = "L1"}, {value = 1, label = "L2"}]',
    'write_to = [{file = "settings", section = "Contour", key = "X"}]']);
  Assert.AreEqual(input, RoundTrip(input));
end;

procedure TTOMLRoundTripFormatTests.Modify_ParsedInlineTable_StaysInline;
var
  doc: TTOMLTable;
begin
  doc := ParseTOML(Lines(['point = {x = 1}']));
  try
    doc.Items['point'].AsTable.Add('y', TOMLInteger(2));
    Assert.AreEqual(Lines(['point = {x = 1, y = 2}']), SerializeTOML(doc));
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_InlineTableWithDottedKey_StaysInline;
var
  doc: TTOMLTable;
begin
  doc := ParseTOML(Lines(['p = {a.b = 1}']));
  try
    Assert.AreEqual(Ord(tvtInlineTable), Ord(doc.Items['p'].AsTable.Items['a'].ValueType),
      'Table created for a dotted key inside an inline table should be inline');
    Assert.AreEqual(Lines(['p = {a = {b = 1}}']), SerializeTOML(doc));
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.Serialize_ApiTableInsideInlineTable_WrittenInline;
var
  doc, inlineTable, sub: TTOMLTable;
begin
  doc := TOMLTable;
  try
    inlineTable := TTOMLTable.Create(True);
    doc.Add('p', inlineTable);
    sub := TOMLTable;
    inlineTable.Add('a', sub);
    sub.Add('b', TOMLInteger(1));
    Assert.AreEqual(Lines(['p = {a = {b = 1}}']), SerializeTOML(doc));
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.Serialize_MixedArrayStartingWithTable_Written;
var
  doc, item: TTOMLTable;
  arr: TTOMLArray;
begin
  doc := TOMLTable;
  try
    arr := TOMLArray;
    doc.Add('m', arr);
    item := TOMLTable;
    arr.Add(item);
    item.Add('x', TOMLInteger(1));
    arr.Add(TOMLInteger(2));
    Assert.AreEqual(Lines(['m = [{x = 1}, 2]']), SerializeTOML(doc));
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_WholeFloats_KeepFraction;
var
  input, output: string;
  doc: TTOMLTable;
begin
  input := Lines(['min = 0.0', 'max = -100.0', 'f = 3.0']);
  output := RoundTrip(input);
  Assert.AreEqual(input, output);

  doc := ParseTOML(output);
  try
    Assert.AreEqual(Ord(tvtFloat), Ord(doc.Items['min'].ValueType), 'min should be a float');
    Assert.AreEqual(Ord(tvtFloat), Ord(doc.Items['max'].ValueType), 'max should be a float');
    Assert.AreEqual(Ord(tvtFloat), Ord(doc.Items['f'].ValueType), 'f should be a float');
    Assert.AreEqual(Double(-100.0), doc.Items['max'].AsFloat);
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.Serialize_FloatWithFraction_Unchanged;
var
  doc: TTOMLTable;
begin
  doc := TOMLTable;
  try
    doc.Add('pi', TOMLFloat(3.14));
    doc.Add('small', TOMLFloat(1E-5));
    Assert.AreEqual(Lines(['pi = 3.14', 'small = 1E-5']), SerializeTOML(doc));
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_FloatWithExponent_NoFractionAppended;
var
  doc: TTOMLTable;
  output: string;
begin
  doc := TOMLTable;
  try
    doc.Add('big', TOMLFloat(1E20));
    output := SerializeTOML(doc);
  finally
    doc.Free;
  end;
  Assert.AreEqual(Lines(['big = 1E20']), output);

  doc := ParseTOML(output);
  try
    Assert.AreEqual(Ord(tvtFloat), Ord(doc.Items['big'].ValueType), 'big should be a float');
    Assert.AreEqual(Double(1E20), doc.Items['big'].AsFloat);
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_InfNan_TomlSpelling;
var
  input, output: string;
  doc: TTOMLTable;
begin
  input := Lines(['a = inf', 'b = -inf', 'c = nan']);
  output := RoundTrip(input);
  Assert.AreEqual(input, output);

  doc := ParseTOML(output);
  try
    Assert.IsTrue(IsInfinite(doc.Items['a'].AsFloat) and (doc.Items['a'].AsFloat > 0), 'a should be +inf');
    Assert.IsTrue(IsInfinite(doc.Items['b'].AsFloat) and (doc.Items['b'].AsFloat < 0), 'b should be -inf');
    Assert.IsTrue(IsNan(doc.Items['c'].AsFloat), 'c should be nan');
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_ImplicitParent_HeaderOmitted;
var
  input, expected: string;
begin
  input := Lines([
    '[files.settings]',
    'type = "toml"',
    '',
    '[i18n.de]',
    'a = "x"']);
  // Leading blank line: the serializer writes one before every [table] header
  expected := sLineBreak + input;
  Assert.AreEqual(expected, RoundTrip(input));
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_ImplicitParentOfArrayTable_HeaderOmitted;
var
  input: string;
begin
  input := Lines(['[[a.b]]', 'id = 1', '', '[[a.b]]', 'id = 2']);
  Assert.AreEqual(input, RoundTrip(input));
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_ExplicitParent_HeaderKept;
var
  input, expected: string;
begin
  input := Lines([
    '[files]',
    'x = 1',
    '',
    '[files.settings]',
    'type = "toml"']);
  expected := sLineBreak + input;
  Assert.AreEqual(expected, RoundTrip(input));
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_ExplicitEmptyParent_HeaderKept;
var
  input, expected: string;
begin
  input := Lines([
    '[files]',
    '',
    '[files.settings]',
    'type = "toml"']);
  expected := sLineBreak + input;
  Assert.AreEqual(expected, RoundTrip(input));
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_NegativeZero_KeepsSign;
var
  input, output: string;
  doc: TTOMLTable;
  value: Double;
  bits: UInt64;
begin
  input := Lines(['x = -0.0']);
  output := RoundTrip(input);
  Assert.AreEqual(input, output);

  doc := ParseTOML(output);
  try
    Assert.AreEqual(Ord(tvtFloat), Ord(doc.Items['x'].ValueType), 'x should be a float');
    value := doc.Items['x'].AsFloat;
    Move(value, bits, SizeOf(bits));
    Assert.IsTrue(bits shr 63 = 1, 'x should keep the sign bit after re-parse');
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.Parse_DottedHeader_MarksParentImplicit;
var
  doc: TTOMLTable;
begin
  doc := ParseTOML(Lines(['[files.settings]', 'type = "toml"']));
  try
    Assert.IsTrue(doc.Items['files'].AsTable.IsImplicit,
      'A parent created only by a dotted header should be implicit');
    Assert.IsFalse(doc.Items['files'].AsTable.Items['settings'].AsTable.IsImplicit,
      'The table named in the header should not be implicit');
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.Parse_LaterExplicitHeader_ClearsImplicit;
var
  doc: TTOMLTable;
begin
  doc := ParseTOML(Lines(['[files.settings]', 'type = "toml"', '[files]', 'x = 1']));
  try
    Assert.IsFalse(doc.Items['files'].AsTable.IsImplicit,
      'An explicit [files] header should clear the implicit flag');
    Assert.AreEqual(
      Lines(['', '[files]', 'x = 1', '', '[files.settings]', 'type = "toml"']),
      SerializeTOML(doc));
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.Serialize_ImplicitTableWithApiKey_HeaderWritten;
var
  doc: TTOMLTable;
begin
  doc := ParseTOML(Lines(['[a.b]', 'x = 1']));
  try
    doc.Items['a'].AsTable.Add('k', TOMLInteger(5));
    Assert.AreEqual(Lines(['', '[a]', 'k = 5', '', '[a.b]', 'x = 1']), SerializeTOML(doc));
  finally
    doc.Free;
  end;
end;

procedure TTOMLRoundTripFormatTests.RoundTrip_DottedKeyInBody_Unchanged;
begin
  // Regression guard for today's output, not the desired format: the dotted
  // key a.b = 1 comes back as an empty [server] and a [server.a] section
  Assert.AreEqual(Lines(['', '[server]', '', '[server.a]', 'b = 1']),
    RoundTrip(Lines(['[server]', 'a.b = 1'])));
end;

initialization
  TDUnitX.RegisterTestFixture(TTOMLRoundTripFormatTests);

end.
