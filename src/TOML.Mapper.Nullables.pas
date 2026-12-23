{*******************************************************************************
  Unit Name: TOML.Mapper.Nullables
  Purpose:   Generic Nullable<T> record for representing optional values
             without sentinel-value tricks. Used by the TOML mapper to omit
             keys when a value is "not set".

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Nullables;

interface

uses
  System.SysUtils;

type
  ENullableValueIsNull = class(Exception);

  /// <summary>Holds either a value of type T or no value at all.</summary>
  Nullable<T> = record
  strict private
    FHasValue: Boolean;
    FValue:    T;
    function GetValue: T;
  public
    constructor Create(const AValue: T);
    property HasValue: Boolean read FHasValue;
    function IsNull: Boolean;
    property Value: T read GetValue;
    procedure Clear;
    procedure SetValue(const AValue: T);
    class operator Implicit(const AValue: T): Nullable<T>;
    class operator Explicit(const ANullable: Nullable<T>): T;
    /// <summary>
    /// Makes every new Nullable null, including uninitialized local
    /// variables. Without it a local Nullable of an unmanaged T could start
    /// with random stack content and report HasValue = True.
    /// </summary>
    class operator Initialize(out ADest: Nullable<T>);
  end;

implementation

constructor Nullable<T>.Create(const AValue: T);
begin
  FValue    := AValue;
  FHasValue := True;
end;

function Nullable<T>.GetValue: T;
begin
  if not FHasValue then
    raise ENullableValueIsNull.Create('Nullable<T> has no value');
  Result := FValue;
end;

function Nullable<T>.IsNull: Boolean;
begin
  Result := not FHasValue;
end;

procedure Nullable<T>.Clear;
begin
  FHasValue := False;
  FValue    := Default(T);
end;

procedure Nullable<T>.SetValue(const AValue: T);
begin
  FValue    := AValue;
  FHasValue := True;
end;

class operator Nullable<T>.Implicit(const AValue: T): Nullable<T>;
begin
  Result.FValue    := AValue;
  Result.FHasValue := True;
end;

class operator Nullable<T>.Explicit(const ANullable: Nullable<T>): T;
begin
  Result := ANullable.GetValue;
end;

class operator Nullable<T>.Initialize(out ADest: Nullable<T>);
begin
  ADest.FHasValue := False;
  ADest.FValue    := Default(T);
end;

end.
