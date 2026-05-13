{*******************************************************************************
  Unit Name: TOML.Mapper.RTTI
  Purpose:   RTTI helpers for the TOML object mapper: case conversion,
             member enumeration, attribute lookup, and the per-PTypeInfo
             RTTI cache.

             This file grows incrementally across Phase 1 tasks: case
             conversion (Task 6), attribute helpers (Task 7 inline),
             member enumeration (Task 8), RTTI cache (Task 10).

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.RTTI;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Character,
  System.Rtti,
  TOML.Mapper.Types;

{ ---- Case conversion ---- }

/// <summary>"MaxConnections" -> "max_connections"; "HTTPPort" -> "http_port".</summary>
function PascalToSnake(const AName: string): string;

/// <summary>"max_connections" -> "MaxConnections".</summary>
function SnakeToPascal(const AName: string): string;

/// <summary>"MaxConnections" -> "maxConnections"; "HTTPPort" -> "httpPort".</summary>
function PascalToCamel(const AName: string): string;

/// <summary>"maxConnections" -> "MaxConnections".</summary>
function CamelToPascal(const AName: string): string;

/// <summary>"MaxConnections" -> "max-connections".</summary>
function PascalToKebab(const AName: string): string;

/// <summary>"max-connections" -> "MaxConnections".</summary>
function KebabToPascal(const AName: string): string;

/// <summary>"MaxConnections" -> "MAX_CONNECTIONS".</summary>
function PascalToScreamingSnake(const AName: string): string;

/// <summary>Apply a casing strategy. When ACase = tmcCustom, ACustom must be assigned.</summary>
function ApplyCase(const AName: string; ACase: TTomlMemberCase;
                   const ACustom: TCaseFunc): string;

{ ---- Attribute lookup ---- }

type
  /// <summary>Generic attribute lookup helpers. Wraps generic methods as class
  ///   functions because Delphi does not support standalone generic functions.</summary>
  TTomlAttr = class
  public
    /// <summary>Find the first attribute of type T in a flat array. Returns nil if not found.</summary>
    class function Find<T: TCustomAttribute>(const AAttrs: TArray<TCustomAttribute>): T; overload; static;
    /// <summary>Find the first attribute of type T on an RTTI object. Returns nil if not found.</summary>
    class function Find<T: TCustomAttribute>(AObject: TRttiObject): T; overload; static;
    /// <summary>Return all attributes of type T on an RTTI object. Returns empty array if none.</summary>
    class function FindAll<T: TCustomAttribute>(AObject: TRttiObject): TArray<T>; static;
  end;

implementation

function PascalToSnake(const AName: string): string;
var
  I: Integer;
  C, Prev, Next: Char;
  Sb: TStringBuilder;
begin
  if AName = '' then Exit('');
  Sb := TStringBuilder.Create(Length(AName) * 2);
  try
    for I := 1 to Length(AName) do
    begin
      C := AName[I];
      if C.IsUpper then
      begin
        if I > 1 then
        begin
          Prev := AName[I - 1];
          if Prev.IsLower then
            Sb.Append('_')
          else if (I < Length(AName)) then
          begin
            Next := AName[I + 1];
            if Next.IsLower then
              Sb.Append('_');
          end;
        end;
        Sb.Append(C.ToLower);
      end
      else
        Sb.Append(C);
    end;
    Result := Sb.ToString;
  finally
    Sb.Free;
  end;
end;

function SnakeToPascal(const AName: string): string;
var
  Parts: TArray<string>;
  P: string;
  Sb: TStringBuilder;
begin
  if AName = '' then Exit('');
  Parts := AName.Split(['_']);
  Sb := TStringBuilder.Create(Length(AName));
  try
    for P in Parts do
      if P <> '' then
      begin
        Sb.Append(Char(P[1]).ToUpper);
        if Length(P) > 1 then
          Sb.Append(Copy(P, 2, Length(P) - 1).ToLower);
      end;
    Result := Sb.ToString;
  finally
    Sb.Free;
  end;
end;

function PascalToCamel(const AName: string): string;
begin
  Result := PascalToSnake(AName); { lowercase + underscores }
  Result := SnakeToPascal(Result);
  if Result <> '' then
    Result[1] := Char(Result[1]).ToLower;
end;

function CamelToPascal(const AName: string): string;
begin
  Result := AName;
  if Result <> '' then
    Result[1] := Char(Result[1]).ToUpper;
end;

function PascalToKebab(const AName: string): string;
begin
  Result := PascalToSnake(AName).Replace('_', '-');
end;

function KebabToPascal(const AName: string): string;
begin
  Result := SnakeToPascal(AName.Replace('-', '_'));
end;

function PascalToScreamingSnake(const AName: string): string;
begin
  Result := PascalToSnake(AName).ToUpper;
end;

function ApplyCase(const AName: string; ACase: TTomlMemberCase;
                   const ACustom: TCaseFunc): string;
begin
  case ACase of
    tmcUnchanged:       Result := AName;
    tmcPascal:          Result := CamelToPascal(AName);
    tmcCamel:           Result := PascalToCamel(AName);
    tmcSnake:           Result := PascalToSnake(AName);
    tmcKebab:           Result := PascalToKebab(AName);
    tmcScreamingSnake:  Result := PascalToScreamingSnake(AName);
    tmcCustom:
      begin
        if not Assigned(ACustom) then
          raise ETomlMapperException.Create(
            'tmcCustom requires a custom case function', '');
        Result := ACustom(AName);
      end;
  else
    Result := AName;
  end;
end;

{ TTomlAttr }

class function TTomlAttr.Find<T>(const AAttrs: TArray<TCustomAttribute>): T;
var
  A: TCustomAttribute;
begin
  for A in AAttrs do
    if A is T then
      Exit(T(A));
  Result := nil;
end;

class function TTomlAttr.Find<T>(AObject: TRttiObject): T;
begin
  Result := Find<T>(AObject.GetAttributes);
end;

class function TTomlAttr.FindAll<T>(AObject: TRttiObject): TArray<T>;
var
  A: TCustomAttribute;
begin
  Result := nil;
  for A in AObject.GetAttributes do
    if A is T then
      Result := Result + [T(A)];
end;

end.
