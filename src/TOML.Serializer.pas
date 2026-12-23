{ TOML.Serializer.pas
  This unit implements serialization of TOML data structures to text format.
  It handles converting TOML objects into properly formatted TOML text that follows
  the TOML v1.0.0 specification.

  The serializer supports all TOML data types and features:
  - Basic key/value pairs with proper quoting and escaping
  - Tables and inline tables with proper nesting
  - Arrays with proper formatting and type consistency
  - Basic strings and literal strings with proper escaping
  - Numbers in decimal format (integers and floats)
  - Booleans and dates/times in standard format
  
  Key features:
  - Efficient string building using TStringBuilder
  - Proper indentation and formatting for readability
  - Handles nested tables and arrays correctly
  - Preserves table ordering as per TOML spec
  - Proper escaping of special characters in strings
}
unit TOML.Serializer;

{$IF defined(FPC)}
{$mode objfpc}{$H+}{$J-}
{$ELSE}
{$H+} // Enable Long Strings
{$J-} // Disable Writeable Consts
{$ENDIF}

interface

uses
  SysUtils, Classes, TOML.Types, Generics.Collections;

type
{$IF Defined(FPC)}
  { Key-Value pair type for TOML tables }
  TTOMLKeyValuePair = specialize TPair<string, TTOMLValue>;
{$ELSE}
  { Key-Value pair type for TOML tables }
  TTOMLKeyValuePair = TPair<string, TTOMLValue>;
{$ENDIF}

  { TOML serializer class that converts TOML data to text format
    This class handles the conversion of TOML data structures into properly
    formatted TOML text, following the TOML v1.0.0 specification }
  TTOMLSerializer = class
  private
    FStringBuilder: TStringBuilder;  // StringBuilder for efficient string building
    FIndentLevel: Integer;           // Current indentation level
    FCurrentPath: TStringList;       // Tracks current table path for proper nesting
    
    { Writes indentation at current level
      Used to maintain consistent formatting }
    procedure WriteIndent;
    
    { Writes a line with optional content and newline
      @param ALine Optional string content to write }
    procedure WriteLine(const ALine: string = '');
    
    { Writes a TOML key with proper quoting
      @param AKey The key to write
      Handles escaping and quoting of keys as needed }
    procedure WriteKey(const AKey: string);
    
    { Writes a TOML string value with proper escaping
      @param AValue The string to write
      Handles all required string escaping per TOML spec }
    procedure WriteString(const AValue: string);

    { Writes a TOML string value in its original style (basic, literal, multiline)
      @param AValue The TTOMLString instance carrying both value and style
      Falls back to basic double-quoted output when the chosen style cannot
      represent the value losslessly (e.g. single quotes in a literal string) }
    procedure WriteStringValue(const AValue: TTOMLString);
    
    { Writes any TOML value based on its type
      @param AValue The value to write
      Dispatches to appropriate write method based on value type }
    procedure WriteValue(const AValue: TTOMLValue);
    
    { Writes a TOML table
      @param ATable The table to write
      @param AInline Whether to write as inline table
      Handles both standard and inline table formats }
    procedure WriteTable(const ATable: TTOMLTable; const AInline: Boolean = False);
    
    { Writes a TOML array
      @param AArray The array to write
      Handles arrays of any valid TOML type }
    procedure WriteArray(const AArray: TTOMLArray);
    
    { Writes a TOML datetime value
      @param ADateTime The datetime to write
      Formats datetime according to RFC 3339 }
    procedure WriteDateTime(const ADateTime: TDateTime);

    { Writes a TOML float value that always reads back as a float
      @param AValue The float to write
      Appends '.0' to whole numbers and writes inf, -inf and nan in TOML spelling }
    procedure WriteFloat(const AValue: Double);

    { Checks if a float is negative zero
      @param AValue The float to check
      @returns True if AValue is zero with the sign bit set }
    function IsNegativeZero(const AValue: Double): Boolean;

    { Checks if a value is written as its own section instead of key = value
      @param AValue The value to check
      @returns True for a standard table, or a non-empty array whose items
        are all standard tables (array of tables) }
    function IsSectionValue(const AValue: TTOMLValue): Boolean;

    { Checks if a table has entries that are written below its own header
      @param ATable The table to check
      @returns True if the table holds comments or values that are not
        written as sections }
    function HasOwnContent(const ATable: TTOMLTable): Boolean;

    { Writes an inline comment for a value if one is present
      @param AValue The value whose InlineComment property is checked }
    procedure WriteInlineComment(const AValue: TTOMLValue);

    { Returns ' # comment' for a header table, or '' if it has none
      @param ATable The table whose header line is written
      @returns The comment suffix to append to the header line }
    function HeaderCommentSuffix(const ATable: TTOMLTable): string;

    { Checks if a key needs to be quoted
      @param AKey The key to check
      @returns True if key needs quoting, False otherwise }
    function NeedsQuoting(const AKey: string): Boolean;

    { Builds a full dotted path from FCurrentPath components plus an optional key.
      @param AKey Optional key to append. When empty, builds from FCurrentPath alone.
      @returns The full dotted path with proper quoting }
    function BuildPath(const AKey: string = ''): string;
  public
    { Creates a new TOML serializer instance }
    constructor Create;
    
    { Cleans up the serializer instance }
    destructor Destroy; override;
    
    { Serializes a TOML value to string format
      @param AValue The value to serialize
      @returns The serialized TOML string
      @raises ETOMLSerializerException if value cannot be serialized }
    function Serialize(const AValue: TTOMLValue): string;
  end;

{ High-level serialization functions }

{ Serializes a TOML value to string format
  @param AValue The value to serialize
  @returns The serialized TOML string
  @raises ETOMLSerializerException if value cannot be serialized }
function SerializeTOML(const AValue: TTOMLValue): string;

{ Serializes a TOML value to a file
  @param AValue The value to serialize
  @param AFileName The output file path
  @returns True if successful, False otherwise
  @raises ETOMLSerializerException if value cannot be serialized
  @raises EFileStreamError if file cannot be written }
function SerializeTOMLToFile(const AValue: TTOMLValue; const AFileName: string): Boolean;

implementation

uses
  Math, TOML.Parser;

{ High-level function implementations }

function SerializeTOML(const AValue: TTOMLValue): string;
var
  Serializer: TTOMLSerializer;
begin
  Serializer := TTOMLSerializer.Create;
  try
    Result := Serializer.Serialize(AValue);
  finally
    Serializer.Free;
  end;
end;

function SerializeTOMLToFile(const AValue: TTOMLValue; const AFileName: string): Boolean;
var
  TOML: string;
begin
  Result := False;
  try
    TOML := SerializeTOML(AValue);
    with TStringList.Create do
    try
      Text := TOML;
      // TOML files are UTF-8 by specification and ParseTOMLFile decodes them
      // strictly as UTF-8. Without an explicit encoding SaveToFile would write
      // the ANSI code page and break the round-trip for non-ASCII text.
      WriteBOM := False;
      SaveToFile(AFileName, TEncoding.UTF8);
      Result := True;
    finally
      Free;
    end;
  except
    // Return False on any error
  end;
end;

{ TTOMLSerializer implementation }

constructor TTOMLSerializer.Create;
begin
  inherited Create;
  FStringBuilder := TStringBuilder.Create;
  FIndentLevel := 0;
  FCurrentPath := TStringList.Create;
  FCurrentPath.Delimiter := '.';      // Set delimiter for path joining
  FCurrentPath.StrictDelimiter := True; // Use strict delimiter handling
end;

destructor TTOMLSerializer.Destroy;
begin
  FStringBuilder.Free;
  FCurrentPath.Free;
  inherited;
end;

procedure TTOMLSerializer.WriteIndent;
var
  i: Integer;
begin
  for i := 1 to FIndentLevel * 2 do
    FStringBuilder.Append(' ');
end;

procedure TTOMLSerializer.WriteLine(const ALine: string = '');
begin
  if ALine <> '' then
  begin
    WriteIndent;
    FStringBuilder.Append(ALine);
  end;
  FStringBuilder.AppendLine;
end;

function TTOMLSerializer.NeedsQuoting(const AKey: string): Boolean;
var
  i: Integer;
  C: Char;
begin
  // Empty keys need quoting
  if AKey = '' then
    Exit(True);
    
  // Check all characters - must be letter, number, underscore or dash
  for i := 1 to Length(AKey) do
  begin
    C := AKey[i];
    if not ((C in ['A'..'Z']) or (C in ['a'..'z']) or 
            (C in ['0'..'9']) or (C = '_') or (C = '-')) then
      Exit(True);
  end;
  
  Result := False;
end;

function TTOMLSerializer.BuildPath(const AKey: string = ''): string;

  /// Returns AComponent as a bare key, or as an escaped quoted key if it
  /// contains characters a bare key cannot hold.
  function FormatComponent(const AComponent: string): string;
  begin
    if NeedsQuoting(AComponent) then
      Result := '"' + EscapeTomlString(AComponent) + '"'
    else
      Result := AComponent;
  end;

var
  i: Integer;
begin
  Result := '';
  for i := 0 to FCurrentPath.Count - 1 do
  begin
    if i > 0 then
      Result := Result + '.';
    Result := Result + FormatComponent(FCurrentPath[i]);
  end;
  if AKey <> '' then
  begin
    if Result <> '' then
      Result := Result + '.';
    Result := Result + FormatComponent(AKey);
  end;
end;

procedure TTOMLSerializer.WriteKey(const AKey: string);
begin
  if NeedsQuoting(AKey) then
    WriteString(AKey)
  else
    FStringBuilder.Append(AKey);
end;

procedure TTOMLSerializer.WriteString(const AValue: string);
var
  i: Integer;
  C: Char;
begin
  FStringBuilder.Append('"');
  for i := 1 to Length(AValue) do
  begin
    C := AValue[i];
    case C of
      #8:  FStringBuilder.Append('\b');   // Backspace
      #9:  FStringBuilder.Append('\t');   // Tab
      #10: FStringBuilder.Append('\n');   // Line feed
      #13: FStringBuilder.Append('\r');   // Carriage return
      '"': FStringBuilder.Append('\"');   // Quote
      '\': FStringBuilder.Append('\\');   // Backslash
      else
        if (C < #32) or (C = #127) then
          // Control characters (and DEL) as unicode escapes
          FStringBuilder.AppendFormat('\u%.4x', [Ord(C)])
        else
          FStringBuilder.Append(C);
    end;
  end;
  FStringBuilder.Append('"');
end;

procedure TTOMLSerializer.WriteStringValue(const AValue: TTOMLString);

  /// True if S cannot be written as a multi-line literal string: it contains
  /// ''' or a control character other than tab, LF and CR as part of CRLF.
  function NeedsBasicForMultilineLiteral(const S: string): Boolean;
  var
    J: Integer;
  begin
    Result := Pos('''''''', S) > 0;
    J := 1;
    while not Result and (J <= Length(S)) do
    begin
      case S[J] of
        #9, #10: ;
        #13: Result := (J = Length(S)) or (S[J + 1] <> #10);
        #0..#8, #11, #12, #14..#31, #127: Result := True;
      end;
      Inc(J);
    end;
  end;

var
  i: Integer;
  C: Char;
  S: string;
  HasControlChars: Boolean;
begin
  S := AValue.Value;
  case AValue.Style of
    tssBasic:
      WriteString(S);

    tssLiteral:
    begin
      // Fall back to basic if value contains single quote or control chars
      HasControlChars := False;
      for i := 1 to Length(S) do
        if (Ord(S[i]) < 32) or (S[i] = #127) then
        begin
          HasControlChars := True;
          Break;
        end;

      if (Pos('''', S) > 0) or HasControlChars then
        WriteString(S)
      else
      begin
        FStringBuilder.Append('''');
        FStringBuilder.Append(S);
        FStringBuilder.Append('''');
      end;
    end;

    tssMultilineBasic:
    begin
      FStringBuilder.Append('"""');
      FStringBuilder.AppendLine;
      for i := 1 to Length(S) do
      begin
        C := S[i];
        case C of
          '\': FStringBuilder.Append('\\');
          '"': begin
            // Only escape if three consecutive quotes
            if (i + 2 <= Length(S)) and (S[i+1] = '"') and (S[i+2] = '"') then
              FStringBuilder.Append('\"')
            else
              FStringBuilder.Append('"');
          end;
          #8:  FStringBuilder.Append('\b');
          #9:  FStringBuilder.Append(#9);   // Tab allowed literally in multiline
          #10: FStringBuilder.Append(#10);  // Newline allowed literally
          #13:
            // CR is allowed literally only as part of CRLF
            if (i < Length(S)) and (S[i + 1] = #10) then
              FStringBuilder.Append(#13)
            else
              FStringBuilder.Append('\r');
          else
            if (C < #32) or (C = #127) then
              FStringBuilder.AppendFormat('\u%.4x', [Ord(C)])
            else
              FStringBuilder.Append(C);
        end;
      end;
      FStringBuilder.Append('"""');
    end;

    tssMultilineLiteral:
    begin
      // Fall back to multiline basic if the value contains ''' or control
      // characters that a literal string cannot hold
      if NeedsBasicForMultilineLiteral(S) then
      begin
        // Output as multiline basic instead
        FStringBuilder.Append('"""');
        FStringBuilder.AppendLine;
        FStringBuilder.Append(EscapeTomlString(S));
        FStringBuilder.Append('"""');
      end
      else
      begin
        FStringBuilder.Append('''''''');
        FStringBuilder.AppendLine;
        FStringBuilder.Append(S);
        FStringBuilder.Append('''''''');
      end;
    end;
  end;
end;

procedure TTOMLSerializer.WriteDateTime(const ADateTime: TDateTime);
begin
  // Format as RFC 3339 UTC datetime
  FStringBuilder.Append(FormatDateTime('yyyy-mm-dd"T"hh:nn:ss.zzz"Z"', ADateTime, TOMLFormatSettings));
end;

function TTOMLSerializer.IsNegativeZero(const AValue: Double): Boolean;
var
  Bits: UInt64;
begin
  Result := False;
  if AValue = 0 then
  begin
    Move(AValue, Bits, SizeOf(Bits));
    Result := (Bits shr 63) = 1;
  end;
end;

procedure TTOMLSerializer.WriteFloat(const AValue: Double);
var
  S: string;
begin
  if IsNan(AValue) then
    S := 'nan'
  else if IsInfinite(AValue) then
  begin
    if AValue > 0 then
      S := 'inf'
    else
      S := '-inf';
  end
  else if IsNegativeZero(AValue) then
    // FloatToStr drops the sign of negative zero
    S := '-0.0'
  else
  begin
    S := FloatToStr(AValue, TOMLFormatSettings);
    // A float without fraction or exponent would read back as an integer
    if (Pos('.', S) = 0) and (Pos('e', S) = 0) and (Pos('E', S) = 0) then
      S := S + '.0';
  end;
  FStringBuilder.Append(S);
end;

function TTOMLSerializer.IsSectionValue(const AValue: TTOMLValue): Boolean;
var
  i: Integer;
  ArrayValue: TTOMLArray;
begin
  if AValue.ValueType = tvtTable then
    Exit(True);
  if AValue.ValueType <> tvtArray then
    Exit(False);
  ArrayValue := AValue.AsArray;
  Result := ArrayValue.Count > 0;
  for i := 0 to ArrayValue.Count - 1 do
    if ArrayValue.GetItem(i).ValueType <> tvtTable then
      Exit(False);
end;

function TTOMLSerializer.HasOwnContent(const ATable: TTOMLTable): Boolean;
var
  i: Integer;
  Value: TTOMLValue;
begin
  for i := 0 to ATable.Body.Count - 1 do
  begin
    Value := ATable.Body[i].Value;
    // Comments and plain values are written below the table's own header
    if not IsSectionValue(Value) then
      Exit(True);
  end;
  Result := False;
end;

procedure TTOMLSerializer.WriteInlineComment(const AValue: TTOMLValue);
begin
  if AValue.InlineComment <> '' then
  begin
    FStringBuilder.Append(' # ');
    FStringBuilder.Append(AValue.InlineComment);
  end;
end;

function TTOMLSerializer.HeaderCommentSuffix(const ATable: TTOMLTable): string;
begin
  if ATable.InlineComment <> '' then
    Result := ' # ' + ATable.InlineComment
  else
    Result := '';
end;

procedure TTOMLSerializer.WriteArray(const AArray: TTOMLArray);
var
  i: Integer;
  Item: TTOMLValue;
begin
  // Arrays of tables are handled specially during top-level serialization
  if not IsSectionValue(AArray) then
  begin
    FStringBuilder.Append('[');
    
    if AArray.Count > 0 then
    begin
      for i := 0 to AArray.Count - 1 do
      begin
        if i > 0 then
          FStringBuilder.Append(', ');
        
        Item := AArray.GetItem(i);
        // Tables in a value array (e.g. mixed with scalars) are written inline
        if Item is TTOMLTable then
          WriteTable(TTOMLTable(Item), True)
        else
          WriteValue(Item);
      end;
    end;
    
    FStringBuilder.Append(']');
  end;
end;

procedure TTOMLSerializer.WriteValue(const AValue: TTOMLValue);
begin
  case AValue.ValueType of
    tvtString:
      WriteStringValue(TTOMLString(AValue));
      
    tvtInteger:
      FStringBuilder.Append(IntToStr(AValue.AsInteger));
      
    tvtFloat:
      WriteFloat(AValue.AsFloat);
      
    tvtBoolean:
      if AValue.AsBoolean then
        FStringBuilder.Append('true')
      else
        FStringBuilder.Append('false');
        
    tvtDateTime:
      WriteDateTime(AValue.AsDateTime);
      
    tvtArray:
      WriteArray(AValue.AsArray);
      
    tvtTable, tvtInlineTable:
      WriteTable(AValue.AsTable, AValue.ValueType = tvtInlineTable);

    tvtComment:
    begin
      FStringBuilder.Append('# ');
      FStringBuilder.Append(TTOMLComment(AValue).Text);
    end;
  end;
end;

procedure TTOMLSerializer.WriteTable(const ATable: TTOMLTable; const AInline: Boolean = False);
var
  First: Boolean;
  Entry: TTOMLTableEntry;
  SubTable: TTOMLTable;
  i, j: Integer;
  ArrayValue: TTOMLArray;
begin
  if AInline then
  begin
    FStringBuilder.Append('{');
    First := True;

    for i := 0 to ATable.Body.Count - 1 do
    begin
      Entry := ATable.Body[i];
      if Entry.Value is TTOMLComment then
        Continue;

      if not First then
        FStringBuilder.Append(', ')
      else
        First := False;

      WriteKey(Entry.Key);
      FStringBuilder.Append(' = ');
      // Nested tables (e.g. from dotted keys {a.b = 1}) must stay inline too
      if Entry.Value is TTOMLTable then
        WriteTable(TTOMLTable(Entry.Value), True)
      else
        WriteValue(Entry.Value);
    end;

    FStringBuilder.Append('}');
  end
  else
  begin
    // First pass: write all non-table, non-array-of-tables values and comments
    for i := 0 to ATable.Body.Count - 1 do
    begin
      Entry := ATable.Body[i];

      if Entry.Value is TTOMLComment then
      begin
        WriteValue(Entry.Value);
        WriteLine;
        Continue;
      end;

      if IsSectionValue(Entry.Value) then
        Continue;

      WriteKey(Entry.Key);
      FStringBuilder.Append(' = ');
      WriteValue(Entry.Value);
      WriteInlineComment(Entry.Value);
      WriteLine;
    end;

    // Second pass: write arrays of tables, then sub-tables (preserving body order)
    for i := 0 to ATable.Body.Count - 1 do
    begin
      Entry := ATable.Body[i];

      if (Entry.Value is TTOMLComment) or not IsSectionValue(Entry.Value) then
        Continue;

      if Entry.Value.ValueType = tvtArray then
      begin
        ArrayValue := Entry.Value.AsArray;
        for j := 0 to ArrayValue.Count - 1 do
        begin
          if j > 0 then
            WriteLine;
          WriteLine('[[' + BuildPath(Entry.Key) + ']]' +
            HeaderCommentSuffix(ArrayValue.GetItem(j).AsTable));
          FCurrentPath.Add(Entry.Key);
          WriteTable(ArrayValue.GetItem(j).AsTable);
          FCurrentPath.Delete(FCurrentPath.Count - 1);
        end;
      end
      else
      begin
        SubTable := Entry.Value.AsTable;
        // An implicit parent without own content needs no header: its
        // sub-tables carry the full dotted path in their own headers
        if not (SubTable.IsImplicit and not HasOwnContent(SubTable)) then
        begin
          WriteLine;
          WriteLine('[' + BuildPath(Entry.Key) + ']' + HeaderCommentSuffix(SubTable));
        end;
        if SubTable.Body.Count > 0 then
        begin
          FCurrentPath.Add(Entry.Key);
          WriteTable(SubTable);
          FCurrentPath.Delete(FCurrentPath.Count - 1);
        end;
      end;
    end;
  end;
end;

function TTOMLSerializer.Serialize(const AValue: TTOMLValue): string;
begin
  FStringBuilder.Clear;
  WriteValue(AValue);
  Result := FStringBuilder.ToString;
end;

end.
