{*******************************************************************************
  Unit Name: TOML.Mapper.Serializers.RTL
  Purpose:   Bundled TTomlCustomSerializer subclasses for common RTL types.
             Subsequent Phase 5 tasks extend this unit (TGUID, TBytes,
             TTOMLValue pass-through).

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Serializers.RTL;

interface

uses
  System.SysUtils, System.Classes, System.Rtti, System.TypInfo,
  System.NetEncoding,
  TOML.Types, TOML.Mapper.Types;

type
  /// <summary>Maps TStringList / any TStrings descendant to/from a TOML
  ///   array of strings. Default registration covers all TStrings descendants
  ///   via the overridden CanHandle.</summary>
  TTomlStringListSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    class function CanHandle(AType: PTypeInfo): Boolean; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;

  /// <summary>Maps TGUID to/from a basic TOML string (lowercase, no braces).</summary>
  TTomlGuidSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;

  /// <summary>Maps TBytes to/from a base64 TOML string.</summary>
  TTomlBytesSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;

  /// <summary>Pass-through serializer for fields typed as TTOMLValue.
  ///   Clones leaf scalars (TTOMLString, TTOMLInteger, TTOMLFloat,
  ///   TTOMLBoolean, TTOMLDateTime). Tables and arrays raise in v1.</summary>
  TTomlTomlValueSerializer = class(TTomlCustomSerializer)
  public
    class function GetTargetInfo: PTypeInfo; override;
    class function CanHandle(AType: PTypeInfo): Boolean; override;
    function  Serialize(const AValue: TValue;
                        AContext: ITomlSerializerContext): TTOMLValue;
                        override;
    function  Deserialize(AToml: TTOMLValue; const AData: TValue;
                          AContext: ITomlDeserializerContext): TValue;
                          override;
  end;

implementation

class function TTomlStringListSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TStringList);
end;

class function TTomlStringListSerializer.CanHandle(AType: PTypeInfo): Boolean;
var
  Cls: TClass;
begin
  if AType = nil then Exit(False);
  if AType^.Kind <> tkClass then Exit(False);
  Cls := GetTypeData(AType)^.ClassType;
  Result := Cls.InheritsFrom(TStrings);
end;

function TTomlStringListSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  Src: TStrings;
  Arr: TTOMLArray;
  I:   Integer;
begin
  Src := TStrings(AValue.AsObject);
  Arr := TTOMLArray.Create;
  try
    if Src <> nil then
      for I := 0 to Src.Count - 1 do
        Arr.Add(TTOMLString.Create(Src[I], tssBasic));
  except
    Arr.Free; raise;
  end;
  Result := Arr;
end;

function TTomlStringListSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  Src: TTOMLArray;
  Dst: TStringList;
  Old: TObject;
  I:   Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'TStringList serializer: expected TOML array', '');
  Src := TTOMLArray(AToml);

  // Free the existing instance (auto-created by host class constructor) to
  // avoid leaking it when SetMemberValue replaces the slot.
  if not AData.IsEmpty and (AData.Kind = tkClass) then
  begin
    Old := AData.AsObject;
    if Old <> nil then
      Old.Free;
  end;

  Dst := TStringList.Create;
  try
    for I := 0 to Src.Count - 1 do
    begin
      if not (Src.Items[I] is TTOMLString) then
        raise ETomlMapperException.Create(
          'TStringList serializer: element ' + IntToStr(I) +
          ' is not a string', '');
      Dst.Add(TTOMLString(Src.Items[I]).Value);
    end;
  except
    Dst.Free; raise;
  end;
  Result := TValue.From<TStringList>(Dst);
end;

{ TTomlGuidSerializer }

class function TTomlGuidSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TGUID);
end;

function TTomlGuidSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  G: TGUID;
  S: string;
begin
  G := AValue.AsType<TGUID>;
  S := GUIDToString(G);
  if (Length(S) >= 2) and (S[1] = '{') and (S[Length(S)] = '}') then
    S := Copy(S, 2, Length(S) - 2);
  Result := TTOMLString.Create(LowerCase(S), tssBasic);
end;

function TTomlGuidSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  S: string;
  G: TGUID;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create('TGUID serializer: expected string', '');
  S := TTOMLString(AToml).Value;
  if (Length(S) >= 2) and (S[1] <> '{') then
    S := '{' + S + '}';
  G := StringToGUID(S);
  Result := TValue.From<TGUID>(G);
end;

{ TTomlBytesSerializer }

class function TTomlBytesSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TBytes);
end;

function TTomlBytesSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  Bytes: TBytes;
  S:     string;
begin
  Bytes := AValue.AsType<TBytes>;
  S := TNetEncoding.Base64.EncodeBytesToString(Bytes);
  S := S.Replace(sLineBreak, '', [rfReplaceAll]);
  S := S.Replace(#13, '', [rfReplaceAll]).Replace(#10, '', [rfReplaceAll]);
  Result := TTOMLString.Create(S, tssBasic);
end;

function TTomlBytesSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  S:     string;
  Bytes: TBytes;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create('TBytes serializer: expected string', '');
  S := TTOMLString(AToml).Value;
  Bytes := TNetEncoding.Base64.DecodeStringToBytes(S);
  Result := TValue.From<TBytes>(Bytes);
end;

{ TTomlTomlValueSerializer }

class function TTomlTomlValueSerializer.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(TTOMLValue);
end;

class function TTomlTomlValueSerializer.CanHandle(AType: PTypeInfo): Boolean;
var
  Cls: TClass;
begin
  if (AType = nil) or (AType^.Kind <> tkClass) then Exit(False);
  Cls := GetTypeData(AType)^.ClassType;
  Result := Cls.InheritsFrom(TTOMLValue);
end;

function TTomlTomlValueSerializer.Serialize(const AValue: TValue;
  AContext: ITomlSerializerContext): TTOMLValue;
var
  Src: TTOMLValue;
begin
  Src := TTOMLValue(AValue.AsObject);
  if Src = nil then
    Exit(TTOMLString.Create('', tssBasic));
  if Src is TTOMLString then
    Result := TTOMLString.Create(TTOMLString(Src).Value, TTOMLString(Src).Style)
  else if Src is TTOMLInteger then
    Result := TTOMLInteger.Create(TTOMLInteger(Src).Value)
  else if Src is TTOMLFloat then
    Result := TTOMLFloat.Create(TTOMLFloat(Src).Value)
  else if Src is TTOMLBoolean then
    Result := TTOMLBoolean.Create(TTOMLBoolean(Src).Value)
  else if Src is TTOMLDateTime then
    Result := TTOMLDateTime.Create(TTOMLDateTime(Src).Value)
  else
    raise ETomlMapperException.Create(
      'TTOMLValue pass-through serializer only supports leaf scalars in v1; got '
      + Src.ClassName, '');
end;

function TTomlTomlValueSerializer.Deserialize(AToml: TTOMLValue;
  const AData: TValue; AContext: ITomlDeserializerContext): TValue;
var
  Clone: TTOMLValue;
  Old:   TObject;
begin
  if not AData.IsEmpty and (AData.Kind = tkClass) then
  begin
    Old := AData.AsObject;
    if Old <> nil then Old.Free;
  end;

  if AToml = nil then
    Exit(TValue.From<TTOMLValue>(nil));

  if AToml is TTOMLString then
    Clone := TTOMLString.Create(TTOMLString(AToml).Value, TTOMLString(AToml).Style)
  else if AToml is TTOMLInteger then
    Clone := TTOMLInteger.Create(TTOMLInteger(AToml).Value)
  else if AToml is TTOMLFloat then
    Clone := TTOMLFloat.Create(TTOMLFloat(AToml).Value)
  else if AToml is TTOMLBoolean then
    Clone := TTOMLBoolean.Create(TTOMLBoolean(AToml).Value)
  else if AToml is TTOMLDateTime then
    Clone := TTOMLDateTime.Create(TTOMLDateTime(AToml).Value)
  else
    raise ETomlMapperException.Create(
      'TTOMLValue pass-through deserializer only supports leaf scalars in v1; got '
      + AToml.ClassName, '');

  Result := TValue.From<TTOMLValue>(Clone);
end;

end.
