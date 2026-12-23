# File Encoding Detection and Strict String Lexing: Design

**Date:** 2026-12-23
**Status:** Approved (brainstorming complete)
**Author:** Bastian Teufel

## 1. Problem

`ParseTOMLFile` (`src/TOML.Parser.pas`) decodes every file strictly as
UTF-8 through `TStringStream.Create('', TEncoding.UTF8)`. A single ANSI
byte such as `FC` (u-umlaut in Windows-1252) makes `DataString` raise
`EEncodingError`, even when the byte sits in a comment. Files written by
toml-fp before v1.4.1, or edited by hand in an ANSI editor, therefore
crash `ParseTOMLFromFile` and `TTomlMapper.LoadFromFile`.

A first fix (`ParseTOMLFile_Encoding`, delivered outside the repository)
was reviewed with a probe program over 35 inputs. It reads ANSI files,
but:

- it adds a new function, so `ParseTOMLFile`, `ParseTOMLFromFile` and
  the mapper still raise `EEncodingError`;
- UTF-16 files (Windows Notepad "Unicode") fail with
  `Unexpected character`, because the UTF-8 validity check runs before
  any BOM detection;
- it uses `Winapi.Windows`, which breaks Linux64;
- `TEncoding.ANSI` depends on the machine's code page.

The same probe found reading bugs in `TTOMLLexer.ScanString`:

- A single-line string without closing quote does not stop at the end
  of the line. `k = "abc` followed by `j = 1` yields
  `k = "abc\nj = 1"` and silently drops `j`. Unclosed strings at end of
  file, single- or multi-line, are accepted too.
- Raw control characters (for example NUL) inside strings are accepted.
- Escaped surrogates such as `\uD800` are accepted.
- `\b` and `\f` (TOML 1.0) are rejected as `Invalid escape sequence`,
  although `EscapeTomlString` writes them. Such strings cannot be read
  back.
- A line-ending backslash followed by whitespace before the newline is
  rejected, although the TOML spec allows it.

## 2. Goals

- `ParseTOMLFile` reads UTF-8 (with or without BOM), UTF-16 LE/BE (with
  BOM) and Windows-1252 files. All callers benefit without code changes.
- Same result on Win32, Win64 and Linux64, independent of system locale.
- Writing stays UTF-8 without BOM (unchanged).
- `ScanString` rejects malformed strings with `ETOMLParserException`
  including line and column, and accepts the valid TOML 1.0 forms it
  rejects today.

Non-goals: FPC compatibility for the new code, Android builds, UTF-32,
control characters in comments, rejecting the tolerated `\'` escape.

## 3. Design

### 3.1 New unit `src/TOML.Encoding.pas`

`TOML.Parser.pas` already exceeds 1000 lines, so decoding goes into its
own unit. It uses `SysUtils` only (no `Winapi`, no `IOUtils`).

```delphi
/// Decodes raw TOML file bytes into a string.
function DecodeTOMLBytes(const ABytes: TBytes): string;
```

Decision order:

1. BOM `EF BB BF`: UTF-8, BOM stripped. `FF FE`: UTF-16 LE.
   `FE FF`: UTF-16 BE.
2. No BOM and the bytes are valid UTF-8: decode as UTF-8. Validation is
   own Pascal code and rejects overlong forms, encoded surrogates
   (`ED A0..BF xx`), code points above U+10FFFF and truncated sequences.
3. Otherwise: Windows-1252 through a constant table
   `array[$80..$FF] of Word`. The undefined bytes 81, 8D, 8F, 90 and 9D
   map to U+0081 etc., as Windows does. This step cannot fail.

Known ambiguity: ANSI text whose bytes happen to form valid UTF-8 (for
example `C3 A4`) is read as UTF-8. A test documents this.

### 3.2 `ParseTOMLFile`

Reads the file into `TBytes` through `TFileStream`
(`fmOpenRead or fmShareDenyWrite`), calls `DecodeTOMLBytes`, then
`ParseTOMLString`. `ParseTOMLFile_Encoding` and
`ParseTOMLFromFile_Encoding` are not taken over.

### 3.3 `TTOMLLexer.ScanString`

All new errors raise `ETOMLParserException` with line and column.

- **Unterminated strings.** Single-line basic and literal strings raise
  `Unterminated string` on LF, CR or end of input before the closing
  quote. Multi-line strings raise `Unterminated multi-line string` at
  end of input.
- **Control characters.** U+0000..U+001F and U+007F are rejected when
  they appear raw in a string. Tab is allowed everywhere. LF and CRLF
  are allowed in multi-line strings only; a lone CR is rejected.
  Escapes such as `\u0000` stay valid.
- **Surrogates.** `\u`/`\U` escapes in D800..DFFF are rejected, like
  values above 10FFFF already are.
- **`\b` and `\f`** are decoded to #8 and #12.
- **Line-ending backslash.** Applies to multi-line basic strings. A `\`
  may be followed by spaces or tabs before LF or CRLF. The lexer then
  trims the newline and the leading whitespace of the following lines.
  A `\` followed by whitespace but no newline stays an invalid escape.

### 3.4 Writing

`SerializeTOMLToFile` already writes UTF-8 without BOM. A round-trip
test covers ANSI in, UTF-8 out.

The stricter lexer required serializer changes (Task 7). Basic strings
and quoted keys escape DEL and a lone CR. A multi-line literal string
that contains control characters is written as a multi-line basic
string. Quoted keys in table headers are escaped as well.

## 4. Testing

TDD: tests first, see them fail, then implement. Test bytes are built
from byte arrays and code points so results do not depend on the source
file encoding.

- `tests/delphi/TOML.Tests.Encoding.pas` (new) covers `DecodeTOMLBytes`:
  - ASCII, UTF-8 with and without BOM, UTF-16 LE/BE with BOM
  - ANSI with umlauts, sharp s and euro sign
  - empty input, BOM only
  - invalid UTF-8 falling back to 1252: `C0 AF`, `ED A0 80`, truncated
    sequence at end
  - the five undefined 1252 bytes
  - the `C3 A4` ambiguity
- `tests/delphi/TOML.Tests.FileEncoding.pas` (extended):
  - `ParseTOMLFromFile` with an ANSI file, umlaut in value and comment
  - the same through `TTomlMapper.LoadFromFile`
  - a UTF-16 LE file
  - ANSI load, then `SerializeTOMLToFile`: UTF-8 without BOM, same content
- `tests/delphi/TOML.Tests.StringLexing.pas` (new):
  - unterminated strings, all four kinds, at end of line and end of file
  - the swallowed-next-line case
  - NUL, U+001F and U+007F rejected; tab allowed
  - lone CR in multi-line strings rejected
  - `\uD800`, `\uDFFF`, `\U0000D800` rejected
  - `\b` and `\f` read and round-tripped through `EscapeTomlString`
  - line-ending backslash with spaces and tabs before LF and CRLF

Platforms: enable Win32 and Linux64 in `TOML.Tests.dproj` next to Win64.
Build and run the full suite on Win32 and Win64. Build on Linux64 and
run the console binary in WSL (Ubuntu 24.04). No Android build.

## 5. Documentation

- CHANGELOG entry v1.4.4.
- README: short section on file encoding when reading.
