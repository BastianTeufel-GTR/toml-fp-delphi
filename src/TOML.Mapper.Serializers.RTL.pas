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

end.
