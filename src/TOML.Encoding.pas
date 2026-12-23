{*******************************************************************************
  Unit Name: TOML.Encoding
  Purpose: Decodes raw TOML file bytes into a string.

  Created: 2026-12-23

  Copyright (c) 1984-2026 GTR mbH

  Description:
    TOML files are UTF-8 by specification, but files written by older
    tools or edited in ANSI editors are common. DecodeTOMLBytes picks the
    encoding in this order:
      1. Byte order mark: UTF-8 (EF BB BF), UTF-16 LE (FF FE),
         UTF-16 BE (FE FF).
      2. Strictly valid UTF-8 without BOM.
      3. Windows-1252 through a fixed table. This step cannot fail.
    The unit uses the RTL only, so the result is the same on Win32,
    Win64 and Linux64 regardless of the system code page.

  Dependencies:
    - SysUtils

  Usage Example:
    Text := DecodeTOMLBytes(TFile.ReadAllBytes('config.toml'));
*******************************************************************************}
unit TOML.Encoding;

{$IF defined(FPC)}
{$mode objfpc}{$H+}{$J-}
{$ELSE}
{$H+}
{$J-}
{$ENDIF}

interface

uses
  SysUtils;

/// <summary>
/// Decodes raw TOML file bytes into a string.
/// </summary>
/// <param name="ABytes">The complete file content.</param>
/// <returns>
/// The decoded text without byte order mark. Never raises for any input.
/// </returns>
/// <remarks>
/// Order: BOM (UTF-8, UTF-16 LE/BE), then strict UTF-8, then Windows-1252.
/// ANSI text whose bytes happen to form valid UTF-8 is read as UTF-8.
/// </remarks>
function DecodeTOMLBytes(const ABytes: TBytes): string;

implementation

const
  /// Windows-1252 code points for bytes $80..$9F. Bytes $A0..$FF map to
  /// the same code point. The undefined bytes 81, 8D, 8F, 90 and 9D map to
  /// the C1 control with the same value, as Windows does.
  Cp1252HighChars: array[$80..$9F] of Word = (
    $20AC, $0081, $201A, $0192, $201E, $2026, $2020, $2021,
    $02C6, $2030, $0160, $2039, $0152, $008D, $017D, $008F,
    $0090, $2018, $2019, $201C, $201D, $2022, $2013, $2014,
    $02DC, $2122, $0161, $203A, $0153, $009D, $017E, $0178);

/// Returns True if ABytes[AStart..] is well-formed UTF-8 (Unicode table 3-7):
/// no overlong forms, no encoded surrogates, nothing above U+10FFFF and no
/// truncated sequence at the end.
function IsValidUtf8(const ABytes: TBytes; AStart: Integer): Boolean;
var
  I, J, Count, Len: Integer;
  Lead, Second: Byte;
begin
  Result := False;
  Len := Length(ABytes);
  I := AStart;
  while I < Len do
  begin
    Lead := ABytes[I];
    if Lead < $80 then
    begin
      Inc(I);
      Continue;
    end;

    case Lead of
      $C2..$DF: Count := 1;
      $E0..$EF: Count := 2;
      $F0..$F4: Count := 3;
    else
      Exit; // continuation byte without lead, C0, C1 or F5..FF
    end;

    if I + Count >= Len then
      Exit; // truncated sequence

    Second := ABytes[I + 1];
    case Lead of
      $E0: if (Second < $A0) or (Second > $BF) then Exit; // overlong
      $ED: if (Second < $80) or (Second > $9F) then Exit; // surrogate
      $F0: if (Second < $90) or (Second > $BF) then Exit; // overlong
      $F4: if (Second < $80) or (Second > $8F) then Exit; // above U+10FFFF
    else
      if (Second < $80) or (Second > $BF) then Exit;
    end;

    for J := 2 to Count do
      if (ABytes[I + J] < $80) or (ABytes[I + J] > $BF) then
        Exit;

    Inc(I, Count + 1);
  end;
  Result := True;
end;

/// Decodes ABytes[AStart..] as Windows-1252.
function DecodeWindows1252(const ABytes: TBytes; AStart: Integer): string;
var
  I: Integer;
  Value: Byte;
begin
  SetLength(Result, Length(ABytes) - AStart);
  for I := AStart to High(ABytes) do
  begin
    Value := ABytes[I];
    if (Value >= $80) and (Value <= $9F) then
      Result[I - AStart + 1] := Char(Cp1252HighChars[Value])
    else
      Result[I - AStart + 1] := Char(Value);
  end;
end;

/// Decodes ABytes[AStart..] as UTF-8 if valid, otherwise as Windows-1252.
function DecodeUtf8OrAnsi(const ABytes: TBytes; AStart: Integer): string;
begin
  if Length(ABytes) <= AStart then
    Exit('');
  if IsValidUtf8(ABytes, AStart) then
    Result := TEncoding.UTF8.GetString(ABytes, AStart, Length(ABytes) - AStart)
  else
    Result := DecodeWindows1252(ABytes, AStart);
end;

/// Decodes ABytes[AStart..] with a UTF-16 encoding. A trailing odd byte is
/// ignored.
function DecodeUtf16(const ABytes: TBytes; AStart: Integer;
  AEncoding: TEncoding): string;
var
  Count: Integer;
begin
  Count := (Length(ABytes) - AStart) and not 1;
  if Count <= 0 then
    Exit('');
  Result := AEncoding.GetString(ABytes, AStart, Count);
end;

function DecodeTOMLBytes(const ABytes: TBytes): string;
var
  Len: Integer;
begin
  Len := Length(ABytes);

  if (Len >= 3) and (ABytes[0] = $EF) and (ABytes[1] = $BB) and (ABytes[2] = $BF) then
    Exit(DecodeUtf8OrAnsi(ABytes, 3));

  if (Len >= 2) and (ABytes[0] = $FF) and (ABytes[1] = $FE) then
    Exit(DecodeUtf16(ABytes, 2, TEncoding.Unicode));

  if (Len >= 2) and (ABytes[0] = $FE) and (ABytes[1] = $FF) then
    Exit(DecodeUtf16(ABytes, 2, TEncoding.BigEndianUnicode));

  Result := DecodeUtf8OrAnsi(ABytes, 0);
end;

end.
