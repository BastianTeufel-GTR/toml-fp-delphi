{*******************************************************************************
  Unit Name: TOML.Mapper.Reader
  Purpose:   Walk a TTOMLTable and populate the public fields/properties of a
             Pascal class via RTTI. Phase 3 grows incrementally per task.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Reader;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.Rtti,
  System.TypInfo,
  System.Variants,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.RTTI,
  TOML.Mapper.Config;

type
  TTomlReader = class
  strict private
    FAutoCreated: TList<TObject>;
    FErrors: ITomlMapperErrors;
    FCache: TTomlRttiCache;
    /// <summary>Singleton serializer instances keyed by serializer class.
    /// Shared across all TTomlReader instances; created/freed by class lifecycle.</summary>
    class var FSerializerInstances: TDictionary<TTomlCustomSerializerClass, TTomlCustomSerializer>;
    /// <summary>Singleton factory instances keyed by factory class.
    /// Shared across all TTomlReader instances; created/freed by class lifecycle.</summary>
    class var FFactoryInstances: TDictionary<TTomlFactoryClass, TTomlFactory>;
    class constructor ClassCreate;
    class destructor  ClassDestroy;
    /// <summary>Return (or create) a singleton instance of AClass.</summary>
    class function GetSerializerInstance(
      AClass: TTomlCustomSerializerClass): TTomlCustomSerializer;
    /// <summary>Return (or create) a singleton factory instance of AClass.</summary>
    class function GetFactoryInstance(AClass: TTomlFactoryClass): TTomlFactory;
    function CreateAutoInstance(AClass: TClass): TObject;
    procedure DiscardAutoCreated;
    function OptionsFromConfig(AConfig: ITomlMapperConfig): TTomlEnumerationOptions;
    function MemberIsRequired(const AMember: TTomlMemberDescriptor): Boolean;
    function MemberType(const AMember: TTomlMemberDescriptor): TRttiType;
    procedure SetMemberValue(const AMember: TTomlMemberDescriptor;
                             AInstance: TObject; const AValue: TValue);
    function ReadIntegerValue(AToml: TTOMLValue; ATarget: TRttiType;
                              const APath: string): TValue;
    function ReadBooleanValue(AToml: TTOMLValue; ATarget: TRttiType;
                              const APath: string): TValue;
    function ReadFloatValue(AToml: TTOMLValue; ATarget: TRttiType;
                            AConfig: ITomlMapperConfig;
                            const APath: string): TValue;
    function ReadStringValue(AToml: TTOMLValue; ATarget: TRttiType;
                             const APath: string): TValue;
    function ReadEnumValue(AToml: TTOMLValue; ATarget: TRttiType;
                           const AMember: TTomlMemberDescriptor;
                           const APath: string): TValue;
    function ReadDateTimeValue(AToml: TTOMLValue; ATarget: TRttiType;
                               const AMember: TTomlMemberDescriptor;
                               AConfig: ITomlMapperConfig;
                               const APath: string): TValue;
    function ReadArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
                            const AMember: TTomlMemberDescriptor;
                            AConfig: ITomlMapperConfig;
                            const APath: string): TValue;
    function ReadSetValue(AToml: TTOMLValue; ATarget: TRttiType;
                          const AMember: TTomlMemberDescriptor;
                          const APath: string): TValue;
    function ReadNullableValue(AToml: TTOMLValue; ATarget: TRttiType;
                               const AMember: TTomlMemberDescriptor;
                               AConfig: ITomlMapperConfig;
                               const APath: string): TValue;
    function ReadRecordValue(AToml: TTOMLValue; ATarget: TRttiType;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TValue;
    function ReadClassValue(AToml: TTOMLValue; ATarget: TRttiType;
                            const AMember: TTomlMemberDescriptor;
                            AConfig: ITomlMapperConfig; AInstance: TObject;
                            const APath: string): TValue;
    function ListOwnsObjects(AList: TObject): Boolean;
    function ReadClassArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 const APath: string): TValue;
    function ReadRecordArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
                                  AConfig: ITomlMapperConfig;
                                  const APath: string): TValue;
    function ReadObjectListValue(AToml: TTOMLValue; ATarget: TRttiType;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 AInstance: TObject;
                                 const APath: string): TValue;
    function ReadVariantValue(AToml: TTOMLValue; const APath: string): TValue;
    function DictOwnsValues(ADict: TObject): Boolean;
    function ReadDictionaryValue(AToml: TTOMLValue; ATarget: TRttiType;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 AInstance: TObject;
                                 const APath: string): TValue;
  private
    /// <summary>Dispatch a TOML value to the appropriate Pascal TValue.
    /// Declared private (not strict private) so TTomlReaderContext in the same
    /// unit can call it.</summary>
    function ReadMemberValue(AToml: TTOMLValue;
                             ATarget: TRttiType;
                             const AMember: TTomlMemberDescriptor;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TValue;
  public
    procedure PopulateObject(AObject: TObject;
                             ATable: TTOMLTable;
                             AConfig: ITomlMapperConfig;
                             ACache: TTomlRttiCache);
    /// <summary>Returns the error collector populated during the last top-level
    ///   PopulateObject call (temCollect mode). Nil if never called.</summary>
    function GetErrors: ITomlMapperErrors;
  end;

implementation

{ TTomlReaderContext }

type
  TTomlReaderContext = class(TInterfacedObject, ITomlDeserializerContext)
  strict private
    FReader: TTomlReader;
    FConfig: ITomlMapperConfig;
    FMember: TTomlMemberDescriptor;
    FPath:   string;
  public
    constructor Create(AReader: TTomlReader; AConfig: ITomlMapperConfig;
                       const AMember: TTomlMemberDescriptor;
                       const APath: string);
    function  GetConfig: IInterface;
    function  ReadValue(AToml: TTOMLValue; ARttiType: TRttiType;
                        const AData: TValue): TValue;
    procedure LogError(const AMessage: string);
  end;

constructor TTomlReaderContext.Create(AReader: TTomlReader;
  AConfig: ITomlMapperConfig; const AMember: TTomlMemberDescriptor;
  const APath: string);
begin
  inherited Create;
  FReader := AReader;
  FConfig := AConfig;
  FMember := AMember;
  FPath   := APath;
end;

function TTomlReaderContext.GetConfig: IInterface;
begin
  Result := FConfig;
end;

function TTomlReaderContext.ReadValue(AToml: TTOMLValue;
  ARttiType: TRttiType; const AData: TValue): TValue;
begin
  Result := FReader.ReadMemberValue(AToml, ARttiType, FMember, FConfig, FPath);
end;

procedure TTomlReaderContext.LogError(const AMessage: string);
begin
  raise ETomlMapperException.Create(AMessage, FPath);
end;

{ TTomlReader }

class constructor TTomlReader.ClassCreate;
begin
  FSerializerInstances :=
    TDictionary<TTomlCustomSerializerClass, TTomlCustomSerializer>.Create;
  FFactoryInstances :=
    TDictionary<TTomlFactoryClass, TTomlFactory>.Create;
end;

class destructor TTomlReader.ClassDestroy;
var
  SerPair: TPair<TTomlCustomSerializerClass, TTomlCustomSerializer>;
  FacPair: TPair<TTomlFactoryClass, TTomlFactory>;
begin
  for SerPair in FSerializerInstances do
    SerPair.Value.Free;
  FSerializerInstances.Free;
  for FacPair in FFactoryInstances do
    FacPair.Value.Free;
  FFactoryInstances.Free;
end;

class function TTomlReader.GetSerializerInstance(
  AClass: TTomlCustomSerializerClass): TTomlCustomSerializer;
begin
  if not FSerializerInstances.TryGetValue(AClass, Result) then
  begin
    Result := AClass.Create;
    FSerializerInstances.Add(AClass, Result);
  end;
end;

class function TTomlReader.GetFactoryInstance(
  AClass: TTomlFactoryClass): TTomlFactory;
begin
  if not FFactoryInstances.TryGetValue(AClass, Result) then
  begin
    Result := AClass.Create;
    FFactoryInstances.Add(AClass, Result);
  end;
end;

function TTomlReader.OptionsFromConfig(
  AConfig: ITomlMapperConfig): TTomlEnumerationOptions;
begin
  Result := TTomlEnumerationOptions.Defaults;
  Result.MembersSet        := AConfig.GetMembersSet;
  Result.Visibility        := AConfig.GetVisibility;
  Result.IgnoreFieldPrefix := AConfig.GetIgnoreFieldPrefix;
  Result.MemberCase        := AConfig.GetMemberCase;
  Result.CustomCase        := AConfig.GetMemberCustomCase;
  Result.IgnoreMembers     := AConfig.GetIgnoreMembers;
end;

function TTomlReader.MemberIsRequired(
  const AMember: TTomlMemberDescriptor): Boolean;
var
  Attr: TomlIncludeAttribute;
begin
  Attr := TTomlAttr.Find<TomlIncludeAttribute>(AMember.Attributes);
  Result := (Attr <> nil) and (Attr.Mode = timAlways);
end;

function TTomlReader.MemberType(
  const AMember: TTomlMemberDescriptor): TRttiType;
begin
  if AMember.RttiField <> nil then
    Result := AMember.RttiField.FieldType
  else
    Result := AMember.RttiProp.PropertyType;
end;

procedure TTomlReader.SetMemberValue(
  const AMember: TTomlMemberDescriptor; AInstance: TObject;
  const AValue: TValue);
begin
  if AMember.RttiField <> nil then
    AMember.RttiField.SetValue(AInstance, AValue)
  else
    AMember.RttiProp.SetValue(AInstance, AValue);
end;

function TTomlReader.ReadIntegerValue(AToml: TTOMLValue; ATarget: TRttiType;
  const APath: string): TValue;
var
  I: Int64;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLInteger) then
    raise ETomlMapperException.Create(
      'Expected TOML integer at ' + APath +
      ', got ' + AToml.ClassName, APath);
  I := TTOMLInteger(AToml).Value;
  TI := ATarget.Handle;

  if TI = TypeInfo(ShortInt) then
  begin
    if (I < Low(ShortInt)) or (I > High(ShortInt)) then
      raise ETomlMapperException.Create(
        'Value out of ShortInt range', APath);
    Exit(TValue.From<ShortInt>(ShortInt(I)));
  end;
  if TI = TypeInfo(SmallInt) then
  begin
    if (I < Low(SmallInt)) or (I > High(SmallInt)) then
      raise ETomlMapperException.Create(
        'Value out of SmallInt range', APath);
    Exit(TValue.From<SmallInt>(SmallInt(I)));
  end;
  if TI = TypeInfo(Integer) then
  begin
    if (I < Low(Integer)) or (I > High(Integer)) then
      raise ETomlMapperException.Create(
        'Value out of Integer range', APath);
    Exit(TValue.From<Integer>(Integer(I)));
  end;
  if TI = TypeInfo(Int64) then
    Exit(TValue.From<Int64>(I));
  if TI = TypeInfo(Byte) then
  begin
    if (I < 0) or (I > 255) then
      raise ETomlMapperException.Create(
        'Value out of Byte range', APath);
    Exit(TValue.From<Byte>(Byte(I)));
  end;
  if TI = TypeInfo(Word) then
  begin
    if (I < 0) or (I > 65535) then
      raise ETomlMapperException.Create(
        'Value out of Word range', APath);
    Exit(TValue.From<Word>(Word(I)));
  end;
  if TI = TypeInfo(Cardinal) then
  begin
    if (I < 0) or (I > Int64($FFFFFFFF)) then
      raise ETomlMapperException.Create(
        'Value out of Cardinal range', APath);
    Exit(TValue.From<Cardinal>(Cardinal(I)));
  end;
  if TI = TypeInfo(UInt64) then
  begin
    if I < 0 then
      raise ETomlMapperException.Create(
        'UInt64 cannot accept negative TOML integer', APath);
    Exit(TValue.From<UInt64>(UInt64(I)));
  end;
  raise ETomlMapperException.Create(
    'Unsupported integer target type ' + ATarget.Name, APath);
end;

function TTomlReader.ReadBooleanValue(AToml: TTOMLValue; ATarget: TRttiType;
  const APath: string): TValue;
var
  B: Boolean;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLBoolean) then
    raise ETomlMapperException.Create(
      'Expected TOML boolean at ' + APath, APath);
  B := TTOMLBoolean(AToml).Value;
  TI := ATarget.Handle;
  if TI = TypeInfo(Boolean)  then Exit(TValue.From<Boolean>(B));
  if TI = TypeInfo(ByteBool) then Exit(TValue.From<ByteBool>(ByteBool(B)));
  if TI = TypeInfo(WordBool) then Exit(TValue.From<WordBool>(WordBool(B)));
  if TI = TypeInfo(LongBool) then Exit(TValue.From<LongBool>(LongBool(B)));
  raise ETomlMapperException.Create(
    'Unsupported boolean target type ' + ATarget.Name, APath);
end;

function TTomlReader.ReadFloatValue(AToml: TTOMLValue; ATarget: TRttiType;
  AConfig: ITomlMapperConfig; const APath: string): TValue;
var
  D: Double;
  TI: PTypeInfo;
begin
  if AToml is TTOMLFloat then
    D := TTOMLFloat(AToml).Value
  else if (AToml is TTOMLInteger) and not AConfig.GetStrictTypes then
    D := TTOMLInteger(AToml).Value
  else
    raise ETomlMapperException.Create(
      'Expected TOML float at ' + APath +
      ' (StrictTypes=' + BoolToStr(AConfig.GetStrictTypes, True) + ')',
      APath);
  TI := ATarget.Handle;
  if TI = TypeInfo(Single)   then Exit(TValue.From<Single>(D));
  if TI = TypeInfo(Double)   then Exit(TValue.From<Double>(D));
  if TI = TypeInfo(Extended) then Exit(TValue.From<Extended>(D));
  if TI = TypeInfo(Currency) then Exit(TValue.From<Currency>(Currency(D)));
  raise ETomlMapperException.Create(
    'Unsupported float target type ' + ATarget.Name, APath);
end;

function TTomlReader.ReadStringValue(AToml: TTOMLValue; ATarget: TRttiType;
  const APath: string): TValue;
var
  S: string;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLString) then
    raise ETomlMapperException.Create(
      'Expected TOML string at ' + APath, APath);
  S := TTOMLString(AToml).Value;
  TI := ATarget.Handle;
  if (TI = TypeInfo(string)) or (TI = TypeInfo(UnicodeString)) then
    Exit(TValue.From<string>(S));
  if TI = TypeInfo(AnsiString) then
    Exit(TValue.From<AnsiString>(AnsiString(S)));
  if TI = TypeInfo(UTF8String) then
    Exit(TValue.From<UTF8String>(UTF8String(S)));
  if TI = TypeInfo(WideString) then
    Exit(TValue.From<WideString>(WideString(S)));
  if TI = TypeInfo(Char) then
  begin
    if Length(S) <> 1 then
      raise ETomlMapperException.Create(
        'Expected single-character string for Char', APath);
    Exit(TValue.From<Char>(S[1]));
  end;
  if TI = TypeInfo(WideChar) then
  begin
    if Length(S) <> 1 then
      raise ETomlMapperException.Create(
        'Expected single-character string for WideChar', APath);
    Exit(TValue.From<WideChar>(S[1]));
  end;
  raise ETomlMapperException.Create(
    'Unsupported string target type ' + ATarget.Name, APath);
end;

function TTomlReader.ReadEnumValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; const APath: string): TValue;
var
  TD: PTypeData;
  Ord_: Integer;
  Name: string;
  Names: TomlEnumNamesAttribute;
  AltNames: TArray<string>;
  I: Integer;
begin
  TD := GetTypeData(ATarget.Handle);

  if AToml is TTOMLInteger then
  begin
    Ord_ := TTOMLInteger(AToml).Value;
    if (Ord_ < TD^.MinValue) or (Ord_ > TD^.MaxValue) then
      raise ETomlMapperException.Create(
        'Enum ordinal ' + IntToStr(Ord_) + ' out of range', APath);
    Result := TValue.FromOrdinal(ATarget.Handle, Ord_);
    Exit;
  end;

  if AToml is TTOMLString then
  begin
    Name := TTOMLString(AToml).Value;
    Ord_ := GetEnumValue(ATarget.Handle, Name);
    if Ord_ < 0 then
    begin
      Names := TTomlAttr.Find<TomlEnumNamesAttribute>(AMember.Attributes);
      if Names <> nil then
      begin
        AltNames := Names.Names.Split([',']);
        for I := 0 to High(AltNames) do
          if SameText(Trim(AltNames[I]), Name) then
          begin
            Ord_ := I + TD^.MinValue;
            Break;
          end;
      end;
    end;
    if Ord_ < 0 then
      raise ETomlMapperException.Create(
        'Unknown enum value "' + Name + '" for ' + ATarget.Name, APath);
    Result := TValue.FromOrdinal(ATarget.Handle, Ord_);
    Exit;
  end;

  raise ETomlMapperException.Create(
    'Expected TOML string or integer for enum at ' + APath, APath);
end;

function TTomlReader.ReadDateTimeValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig; const APath: string): TValue;
var
  D: TDateTime;
  Kind: TTomlDateTimeKind;
  TI: PTypeInfo;
begin
  if not (AToml is TTOMLDateTime) then
    raise ETomlMapperException.Create(
      'Expected TOML datetime at ' + APath, APath);
  D := TTOMLDateTime(AToml).Value;
  TI := ATarget.Handle;

  if TTomlAttr.Find<TomlDateOnlyAttribute>(AMember.Attributes) <> nil then
    Kind := tdkLocalDate
  else if TTomlAttr.Find<TomlTimeOnlyAttribute>(AMember.Attributes) <> nil then
    Kind := tdkLocalTime
  else if TTomlAttr.Find<TomlLocalDateTimeAttribute>(AMember.Attributes) <> nil then
    Kind := tdkLocalDateTime
  else if TTomlAttr.Find<TomlOffsetDateTimeAttribute>(AMember.Attributes) <> nil then
    Kind := tdkOffsetDateTime
  else if TI = TypeInfo(TDate) then
    Kind := tdkLocalDate
  else if TI = TypeInfo(TTime) then
    Kind := tdkLocalTime
  else
    Kind := AConfig.GetDefaultDateTimeKind;

  case Kind of
    tdkLocalDate: D := Trunc(D);
    tdkLocalTime: D := Frac(D);
  end;

  if TI = TypeInfo(TDate) then Exit(TValue.From<TDate>(D));
  if TI = TypeInfo(TTime) then Exit(TValue.From<TTime>(D));
  Exit(TValue.From<TDateTime>(D));
end;

function TTomlReader.ReadArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  Src: TTOMLArray;
  Arr: TRttiDynamicArrayType;
  ElemType: TRttiType;
  Elems: array of TValue;
  I: Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'Expected TOML array at ' + APath, APath);
  Src      := TTOMLArray(AToml);
  Arr      := ATarget as TRttiDynamicArrayType;
  ElemType := Arr.ElementType;
  SetLength(Elems, Src.Count);
  for I := 0 to Src.Count - 1 do
    Elems[I] := ReadMemberValue(Src.Items[I], ElemType, AMember, AConfig,
                                APath + '[' + IntToStr(I) + ']');
  Result := TValue.FromArray(ATarget.Handle, Elems);
end;

function TTomlReader.ReadSetValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  const APath: string): TValue;
var
  Src: TTOMLArray;
  TD: PTypeData;
  EnumTI: PTypeInfo;
  EnumTD: PTypeData;
  Mask: Int64;
  I: Integer;
  Item: TTOMLValue;
  Name: string;
  Ord_: Integer;
  Names: TomlEnumNamesAttribute;
  AltNames: TArray<string>;
  J: Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create(
      'Expected TOML array (for set) at ' + APath, APath);
  Src    := TTOMLArray(AToml);
  TD     := GetTypeData(ATarget.Handle);
  EnumTI := TD^.CompType^;
  EnumTD := GetTypeData(EnumTI);

  Names := TTomlAttr.Find<TomlEnumNamesAttribute>(AMember.Attributes);
  if Names <> nil then
    AltNames := Names.Names.Split([','])
  else
    AltNames := nil;

  Mask := 0;
  for I := 0 to Src.Count - 1 do
  begin
    Item := Src.Items[I];
    Ord_ := -1;
    if Item is TTOMLString then
    begin
      Name := TTOMLString(Item).Value;
      Ord_ := GetEnumValue(EnumTI, Name);
      if (Ord_ < 0) and (AltNames <> nil) then
        for J := 0 to High(AltNames) do
          if SameText(Trim(AltNames[J]), Name) then
          begin
            Ord_ := J + EnumTD^.MinValue;
            Break;
          end;
      if Ord_ < 0 then
        raise ETomlMapperException.Create(
          'Unknown set member "' + Name + '"',
          APath + '[' + IntToStr(I) + ']');
    end
    else if Item is TTOMLInteger then
      Ord_ := TTOMLInteger(Item).Value
    else
      raise ETomlMapperException.Create(
        'Expected string or integer for set member at ' +
        APath + '[' + IntToStr(I) + ']', APath);

    Mask := Mask or (Int64(1) shl Ord_);
  end;

  TValue.Make(@Mask, ATarget.Handle, Result);
end;

function TTomlReader.ReadMemberValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  TI:         PTypeInfo;
  Resolution: TTomlSerializerResolution;
  Serializer: TTomlCustomSerializer;
  Context:    ITomlDeserializerContext;
begin
  Resolution := ResolveCustomSerializer(ATarget.Handle, AMember.Attributes,
                                        AConfig, 'R');
  if Resolution.Source <> tsrNone then
  begin
    Serializer := GetSerializerInstance(Resolution.SerializerClass);
    Context    := TTomlReaderContext.Create(Self, AConfig, AMember, APath);
    Result     := Serializer.Deserialize(AToml, TValue.Empty, Context);
    Exit;
  end;

  case ATarget.TypeKind of
    tkInteger, tkInt64:
      Result := ReadIntegerValue(AToml, ATarget, APath);

    tkEnumeration:
      begin
        TI := ATarget.Handle;
        if (TI = TypeInfo(Boolean)) or (TI = TypeInfo(ByteBool)) or
           (TI = TypeInfo(WordBool)) or (TI = TypeInfo(LongBool)) then
          Result := ReadBooleanValue(AToml, ATarget, APath)
        else
          Result := ReadEnumValue(AToml, ATarget, AMember, APath);
      end;

    tkFloat:
      begin
        TI := ATarget.Handle;
        if (TI = TypeInfo(TDateTime)) or
           (TI = TypeInfo(TDate))     or
           (TI = TypeInfo(TTime)) then
          Result := ReadDateTimeValue(AToml, ATarget, AMember, AConfig, APath)
        else
          Result := ReadFloatValue(AToml, ATarget, AConfig, APath);
      end;

    tkUString, tkLString, tkWString, tkString, tkChar, tkWChar:
      Result := ReadStringValue(AToml, ATarget, APath);

    tkDynArray:
      Result := ReadArrayValue(AToml, ATarget, AMember, AConfig, APath);

    tkVariant:
      Result := ReadVariantValue(AToml, APath);

    tkSet:
      Result := ReadSetValue(AToml, ATarget, AMember, APath);

    tkRecord:
      begin
        if IsNullableType(ATarget.Handle) then
          Result := ReadNullableValue(AToml, ATarget, AMember, AConfig, APath)
        else
          Result := ReadRecordValue(AToml, ATarget, AConfig, APath);
      end;

    tkClass:
      begin
        { Used when a class instance is a dict-value or array-element slot
          that has no host object to read an existing reference from.
          Only plain (non-container) classes are supported here. }
        if ClassContainerKind(ATarget) <> tckPlainClass then
          raise ETomlMapperException.Create(
            'Container in array/dict element not supported: ' + ATarget.Name,
            APath);
        if not (AToml is TTOMLTable) then
          raise ETomlMapperException.Create(
            'Expected TOML table for class at ' + APath, APath);
        var NewObj: TObject := CreateAutoInstance(
          TRttiInstanceType(ATarget).MetaclassType);
        PopulateObject(NewObj, TTOMLTable(AToml), AConfig, FCache);
        Result := TValue.From<TObject>(NewObj);
      end;
  else
    raise ETomlMapperException.Create(
      'Unsupported target kind for ' + AMember.RawName +
      ' (' + IntToStr(Ord(ATarget.TypeKind)) + ')', APath);
  end;
end;

function TTomlReader.CreateAutoInstance(AClass: TClass): TObject;
begin
  Result := AClass.Create;
  if FAutoCreated <> nil then
    FAutoCreated.Add(Result);
end;

procedure TTomlReader.DiscardAutoCreated;
var
  I: Integer;
begin
  if FAutoCreated = nil then Exit;
  for I := FAutoCreated.Count - 1 downto 0 do
    FAutoCreated[I].Free;
  FAutoCreated.Free;
  FAutoCreated := nil;
end;

function TTomlReader.GetErrors: ITomlMapperErrors;
begin
  Result := FErrors;
end;

function TTomlReader.ReadNullableValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  HasField: TRttiField;
  ValField: TRttiField;
  Inner:    TValue;
  RecVal:   TValue;
  Buf:      Pointer;
begin
  TValue.Make(nil, ATarget.Handle, RecVal);
  Buf      := RecVal.GetReferenceToRawData;
  HasField := ATarget.GetField('FHasValue');
  ValField := ATarget.GetField('FValue');
  if (HasField = nil) or (ValField = nil) then
    raise ETomlMapperException.Create(
      'Nullable<T> introspection failed for ' + AMember.RawName, APath);

  if AToml = nil then
  begin
    Result := RecVal;
    Exit;
  end;

  Inner := ReadMemberValue(AToml, ValField.FieldType, AMember, AConfig, APath);
  ValField.SetValue(Buf, Inner);
  HasField.SetValue(Buf, TValue.From<Boolean>(True));
  Result := RecVal;
end;

function TTomlReader.ReadRecordValue(AToml: TTOMLValue; ATarget: TRttiType;
  AConfig: ITomlMapperConfig; const APath: string): TValue;
var
  ChildTable: TTOMLTable;
  Field:      TRttiField;
  Sub:        TTOMLValue;
  Raw:        string;
  Key:        string;
  Opts:       TTomlEnumerationOptions;
  Buf:        Pointer;
  RecVal:     TValue;
  FldVal:     TValue;
  Desc:       TTomlMemberDescriptor;
begin
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create(
      'Expected TOML table for record at ' + APath, APath);
  ChildTable := TTOMLTable(AToml);
  TValue.Make(nil, ATarget.Handle, RecVal);
  Buf  := RecVal.GetReferenceToRawData;
  Opts := OptionsFromConfig(AConfig);

  for Field in ATarget.GetFields do
  begin
    Raw := StripFieldPrefix(Field.Name, Opts.IgnoreFieldPrefix);
    Key := ComputeKey(Raw, Field.GetAttributes, Opts);
    if not ChildTable.TryGetValue(Key, Sub) then Continue;

    Desc := Default(TTomlMemberDescriptor);
    Desc.RawName    := Raw;
    Desc.Key        := Key;
    Desc.RttiField  := Field;
    Desc.RttiProp   := nil;
    Desc.Attributes := Field.GetAttributes;

    FldVal := ReadMemberValue(Sub, Field.FieldType, Desc, AConfig,
                              APath + '.' + Key);
    Field.SetValue(Buf, FldVal);
  end;
  Result := RecVal;
end;

function TTomlReader.ReadClassValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig; AInstance: TObject;
  const APath: string): TValue;
var
  ChildTable:  TTOMLTable;
  Existing:    TValue;
  ChildObj:    TObject;
  InstClass:   TClass;
  FactoryAttr: TomlFactoryAttribute;
  Factory:     TTomlFactory;
begin
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create(
      'Expected TOML table at ' + APath +
      ', got ' + AToml.ClassName, APath);
  ChildTable := TTOMLTable(AToml);

  if AMember.RttiField <> nil then
    Existing := AMember.RttiField.GetValue(AInstance)
  else
    Existing := AMember.RttiProp.GetValue(AInstance);

  ChildObj := Existing.AsObject;
  if ChildObj = nil then
  begin
    FactoryAttr := TTomlAttr.Find<TomlFactoryAttribute>(AMember.Attributes);
    if (FactoryAttr <> nil) and (FactoryAttr.FactoryClass <> nil) and
       FactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
    begin
      Factory  := GetFactoryInstance(TTomlFactoryClass(FactoryAttr.FactoryClass));
      ChildObj := Factory.Build(ATarget, AToml);
      if ChildObj = nil then
        raise ETomlMapperException.Create(
          'Factory ' + FactoryAttr.FactoryClass.ClassName +
          ' returned nil for "' + AMember.RawName + '"', APath);
      if FAutoCreated <> nil then
        FAutoCreated.Add(ChildObj);
    end
    else
    begin
      if not AConfig.GetAutoCreate then
        raise ETomlMapperException.Create(
          'Nested class member "' + AMember.RawName +
          '" is nil and AutoCreate is False', APath);
      InstClass := TRttiInstanceType(ATarget).MetaclassType;
      ChildObj  := CreateAutoInstance(InstClass);
    end;
  end;

  PopulateObject(ChildObj, ChildTable, AConfig, FCache);
  Result := TValue.From<TObject>(ChildObj);
end;

function TTomlReader.ListOwnsObjects(AList: TObject): Boolean;
var
  Ctx: TRttiContext;
  P:   TRttiProperty;
begin
  Ctx := TRttiContext.Create;
  try
    P := Ctx.GetType(AList.ClassInfo).GetProperty('OwnsObjects');
    Result := (P <> nil) and P.GetValue(AList).AsBoolean;
  finally
    Ctx.Free;
  end;
end;

function TTomlReader.ReadClassArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  Src:            TTOMLArray;
  ElemRT:         TRttiType;
  ElemClass:      TClass;
  Elems:          array of TValue;
  I:              Integer;
  Obj:            TObject;
  ItemTab:        TTOMLValue;
  ItemFactoryAttr: TomlItemFactoryAttribute;
  Factory:        TTomlFactory;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create('Expected array at ' + APath, APath);
  Src       := TTOMLArray(AToml);
  ElemRT    := TRttiDynamicArrayType(ATarget).ElementType;
  ElemClass := TRttiInstanceType(ElemRT).MetaclassType;

  ItemFactoryAttr := TTomlAttr.Find<TomlItemFactoryAttribute>(AMember.Attributes);
  if (ItemFactoryAttr <> nil) and (ItemFactoryAttr.FactoryClass <> nil) and
     ItemFactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
    Factory := GetFactoryInstance(TTomlFactoryClass(ItemFactoryAttr.FactoryClass))
  else
    Factory := nil;

  SetLength(Elems, Src.Count);
  for I := 0 to Src.Count - 1 do
  begin
    ItemTab := Src.Items[I];
    if not (ItemTab is TTOMLTable) then
      raise ETomlMapperException.Create(
        'Expected table in class array at ' +
        APath + '[' + IntToStr(I) + ']',
        APath + '[' + IntToStr(I) + ']');
    if Factory <> nil then
    begin
      Obj := Factory.Build(ElemRT, TTOMLTable(ItemTab));
      if Obj = nil then
        raise ETomlMapperException.Create(
          'ItemFactory returned nil for ' + AMember.RawName +
          '[' + IntToStr(I) + ']', APath);
      if FAutoCreated <> nil then
        FAutoCreated.Add(Obj);
    end
    else
      Obj := CreateAutoInstance(ElemClass);
    PopulateObject(Obj, TTOMLTable(ItemTab), AConfig, FCache);
    Elems[I] := TValue.From<TObject>(Obj);
  end;
  Result := TValue.FromArray(ATarget.Handle, Elems);
  if AMember.RawName = '' then ;
end;

function TTomlReader.ReadRecordArrayValue(AToml: TTOMLValue; ATarget: TRttiType;
  AConfig: ITomlMapperConfig; const APath: string): TValue;
var
  Src:    TTOMLArray;
  ElemRT: TRttiType;
  Elems:  array of TValue;
  I:      Integer;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create('Expected array at ' + APath, APath);
  Src    := TTOMLArray(AToml);
  ElemRT := TRttiDynamicArrayType(ATarget).ElementType;
  SetLength(Elems, Src.Count);
  for I := 0 to Src.Count - 1 do
    Elems[I] := ReadRecordValue(Src.Items[I], ElemRT, AConfig,
                                APath + '[' + IntToStr(I) + ']');
  Result := TValue.FromArray(ATarget.Handle, Elems);
end;

function TTomlReader.ReadObjectListValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  AInstance: TObject; const APath: string): TValue;
var
  Src:             TTOMLArray;
  Ctx:             TRttiContext;
  RType:           TRttiType;
  ListObj:         TObject;
  ClearM:          TRttiMethod;
  AddM:            TRttiMethod;
  ItemRT:          TRttiType;
  ItemKind:        TClass;
  I:               Integer;
  Obj:             TObject;
  ItemTab:         TTOMLValue;
  ExistingV:       TValue;
  Idx:             Integer;
  ItemFactoryAttr: TomlItemFactoryAttribute;
  Factory:         TTomlFactory;
begin
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create('Expected array at ' + APath, APath);
  Src := TTOMLArray(AToml);

  if AMember.RttiField <> nil then
    ExistingV := AMember.RttiField.GetValue(AInstance)
  else
    ExistingV := AMember.RttiProp.GetValue(AInstance);
  ListObj := ExistingV.AsObject;
  if ListObj = nil then
    raise ETomlMapperException.Create(
      'List "' + AMember.RawName +
      '" must be pre-constructed (auto-create unsupported for TObjectList/TList)',
      APath);

  ItemFactoryAttr := TTomlAttr.Find<TomlItemFactoryAttribute>(AMember.Attributes);
  if (ItemFactoryAttr <> nil) and (ItemFactoryAttr.FactoryClass <> nil) and
     ItemFactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
    Factory := GetFactoryInstance(TTomlFactoryClass(ItemFactoryAttr.FactoryClass))
  else
    Factory := nil;

  Ctx := TRttiContext.Create;
  try
    RType  := Ctx.GetType(ListObj.ClassInfo);
    ClearM := RType.GetMethod('Clear');
    AddM   := RType.GetMethod('Add');
    if (ClearM = nil) or (AddM = nil) then
      raise ETomlMapperException.Create(
        'List type ' + RType.Name + ' lacks Clear/Add', APath);
    ClearM.Invoke(ListObj, []);

    ItemRT   := AddM.GetParameters[0].ParamType;
    ItemKind := TRttiInstanceType(ItemRT).MetaclassType;

    for I := 0 to Src.Count - 1 do
    begin
      ItemTab := Src.Items[I];
      if not (ItemTab is TTOMLTable) then
        raise ETomlMapperException.Create(
          'Expected table at ' + APath + '[' + IntToStr(I) + ']',
          APath + '[' + IntToStr(I) + ']');
      if Factory <> nil then
      begin
        Obj := Factory.Build(ItemRT, ItemTab);
        if Obj = nil then
          raise ETomlMapperException.Create(
            'ItemFactory returned nil for ' + AMember.RawName +
            '[' + IntToStr(I) + ']', APath);
        if FAutoCreated <> nil then
          FAutoCreated.Add(Obj);
      end
      else
        Obj := CreateAutoInstance(ItemKind);
      PopulateObject(Obj, TTOMLTable(ItemTab), AConfig, FCache);
      AddM.Invoke(ListObj, [Obj]);
      // If the list owns its items, remove from rollback tracker to avoid
      // double-free if a subsequent member/item raises.
      if ListOwnsObjects(ListObj) and (FAutoCreated <> nil) then
      begin
        Idx := FAutoCreated.IndexOf(Obj);
        if Idx >= 0 then
          FAutoCreated.Delete(Idx);
      end;
    end;
  finally
    Ctx.Free;
  end;
  Result := TValue.From<TObject>(ListObj);
end;

function TTomlReader.ReadVariantValue(AToml: TTOMLValue;
  const APath: string): TValue;
var
  V: Variant;
begin
  if AToml = nil then
  begin
    V := Null;
    Exit(TValue.FromVariant(V));
  end;
  if AToml is TTOMLInteger then
    V := TTOMLInteger(AToml).Value
  else if AToml is TTOMLFloat then
    V := TTOMLFloat(AToml).Value
  else if AToml is TTOMLBoolean then
    V := TTOMLBoolean(AToml).Value
  else if AToml is TTOMLString then
    V := TTOMLString(AToml).Value
  else if AToml is TTOMLDateTime then
    V := TTOMLDateTime(AToml).Value
  else
    raise ETomlMapperException.Create(
      'Cannot convert ' + AToml.ClassName + ' to Variant', APath);
  Result := TValue.FromVariant(V);
end;

function TTomlReader.DictOwnsValues(ADict: TObject): Boolean;
var
  Ctx: TRttiContext;
  P:   TRttiProperty;
  V:   TValue;
begin
  Ctx := TRttiContext.Create;
  try
    P := Ctx.GetType(ADict.ClassInfo).GetProperty('Ownerships');
    if P = nil then Exit(False);
    V := P.GetValue(ADict);
    { Ownerships is a set of (doOwnsKeys=0, doOwnsValues=1); check bit 1. }
    Result := (PByte(V.GetReferenceToRawData)^ and 2) <> 0;
  finally
    Ctx.Free;
  end;
end;

function TTomlReader.ReadDictionaryValue(AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  AInstance: TObject; const APath: string): TValue;
var
  Src:       TTOMLTable;
  Ctx:       TRttiContext;
  RType:     TRttiType;
  ClearM:    TRttiMethod;
  AddM:      TRttiMethod;
  ValueRT:   TRttiType;
  DictObj:   TObject;
  ExistingV: TValue;
  KV:        TPair<string, TTOMLValue>;
  ValTValue: TValue;
  Desc:      TTomlMemberDescriptor;
  Idx:       Integer;
begin
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create(
      'Expected TOML table for dictionary at ' + APath, APath);
  Src := TTOMLTable(AToml);

  if AMember.RttiField <> nil then
    ExistingV := AMember.RttiField.GetValue(AInstance)
  else
    ExistingV := AMember.RttiProp.GetValue(AInstance);
  DictObj := ExistingV.AsObject;
  if DictObj = nil then
    raise ETomlMapperException.Create(
      'Dictionary "' + AMember.RawName +
      '" must be pre-constructed', APath);

  Ctx := TRttiContext.Create;
  try
    RType  := Ctx.GetType(DictObj.ClassInfo);
    ClearM := RType.GetMethod('Clear');
    AddM   := RType.GetMethod('Add');
    if (ClearM = nil) or (AddM = nil) then
      raise ETomlMapperException.Create(
        'Dictionary lacks Clear/Add', APath);
    ValueRT := AddM.GetParameters[1].ParamType;
    ClearM.Invoke(DictObj, []);

    for KV in Src.Items do
    begin
      Desc         := AMember;
      Desc.RawName := KV.Key;
      Desc.Key     := KV.Key;
      ValTValue := ReadMemberValue(KV.Value, ValueRT, Desc, AConfig,
                                   APath + '.' + KV.Key);
      AddM.Invoke(DictObj, [KV.Key, ValTValue]);
      { Mirror list approach: if the dict owns values, remove from rollback
        tracker after a successful Add to avoid double-free on doOwnsValues. }
      if DictOwnsValues(DictObj) and ValTValue.IsObject and
         (FAutoCreated <> nil) then
      begin
        Idx := FAutoCreated.IndexOf(ValTValue.AsObject);
        if Idx >= 0 then
          FAutoCreated.Delete(Idx);
      end;
    end;
  finally
    Ctx.Free;
  end;
  Result := TValue.From<TObject>(DictObj);
end;

procedure TTomlReader.PopulateObject(AObject: TObject; ATable: TTOMLTable;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache);
var
  Opts:       TTomlEnumerationOptions;
  Members:    TArray<TTomlMemberDescriptor>;
  Member:     TTomlMemberDescriptor;
  Toml:       TTOMLValue;
  Target:     TRttiType;
  Value:      TValue;
  Known:      TStringList;
  KV:         TPair<string, TTOMLValue>;
  OwnsList:   Boolean;
  PrevCache:  TTomlRttiCache;
  Resolution: TTomlSerializerResolution;
  Serializer: TTomlCustomSerializer;
  Context:    ITomlDeserializerContext;
  ExistingV:  TValue;
  FactoryAttr: TomlFactoryAttribute;
  IfFactory:   TTomlFactory;
  IfObj:       TObject;
  IfRef:       IInterface;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('PopulateFromToml: AObject is nil', '');
  if ATable = nil then
    raise ETomlMapperException.Create('PopulateFromToml: ATable is nil', '');

  OwnsList := FAutoCreated = nil;
  if OwnsList then
  begin
    FAutoCreated := TList<TObject>.Create;
    FErrors      := TTomlMapperErrors.Create;
  end;
  PrevCache := FCache;
  FCache    := ACache;
  try
    Opts := OptionsFromConfig(AConfig);
    Members := ACache.GetMembers(AObject.ClassInfo, Opts);

    if not AConfig.GetIgnoreUnknownKeys then
    begin
      Known := TStringList.Create;
      try
        Known.CaseSensitive := True;
        for Member in Members do
          Known.Add(Member.Key);
        for KV in ATable.Items do
          if Known.IndexOf(KV.Key) < 0 then
            raise ETomlMapperException.Create(
              'Unknown TOML key "' + KV.Key + '"', KV.Key);
      finally
        Known.Free;
      end;
    end;

    for Member in Members do
    begin
      try
        if not ATable.TryGetValue(Member.Key, Toml) then
        begin
          if MemberIsRequired(Member) then
            raise ETomlMapperException.Create(
              'Required TOML key "' + Member.Key + '" missing',
              Member.Key);
          Continue;
        end;
        Target := MemberType(Member);

        // Phase 5: custom-serializer resolution takes priority over built-in dispatch
        Resolution := ResolveCustomSerializer(Target.Handle, Member.Attributes,
                                              AConfig, 'R');
        if Resolution.Source <> tsrNone then
        begin
          Serializer := GetSerializerInstance(Resolution.SerializerClass);
          Context    := TTomlReaderContext.Create(Self, AConfig, Member, Member.Key);
          if Member.RttiField <> nil then
            ExistingV := Member.RttiField.GetValue(AObject)
          else
            ExistingV := Member.RttiProp.GetValue(AObject);
          Value := Serializer.Deserialize(Toml, ExistingV, Context);
        end
        else if Target.TypeKind = tkInterface then
        begin
          FactoryAttr := TTomlAttr.Find<TomlFactoryAttribute>(Member.Attributes);
          if (FactoryAttr = nil) or (FactoryAttr.FactoryClass = nil) or
             not FactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
            raise ETomlMapperException.Create(
              'Interface member "' + Member.RawName +
              '" requires [TomlFactory(...)] for construction',
              Member.Key);
          if not (Toml is TTOMLTable) then
            raise ETomlMapperException.Create(
              'Interface member "' + Member.RawName +
              '" expects TOML table', Member.Key);
          IfFactory := GetFactoryInstance(TTomlFactoryClass(FactoryAttr.FactoryClass));
          IfObj := IfFactory.Build(Target, Toml);
          if IfObj = nil then
            raise ETomlMapperException.Create(
              'Factory returned nil for "' + Member.RawName + '"',
              Member.Key);
          // Track for rollback. Subsequent failures in PopulateObject or
          // Supports() will be cleaned up by DiscardAutoCreated.
          if FAutoCreated <> nil then
            FAutoCreated.Add(IfObj);

          PopulateObject(IfObj, TTOMLTable(Toml), AConfig, FCache);

          // Convert TObject → IInterface using Target's interface GUID.
          if not Supports(IfObj, TRttiInterfaceType(Target).GUID, IfRef) then
          begin
            // Remove from rollback list and free directly — the Supports
            // failure cannot be recovered by the caller.
            if FAutoCreated <> nil then
              FAutoCreated.Remove(IfObj);
            IfObj.Free;
            raise ETomlMapperException.Create(
              'Factory-built object does not implement target interface for "' +
              Member.RawName + '"', Member.Key);
          end;
          // Build a TValue typed to the exact interface TypeInfo (not IInterface).
          TValue.Make(@IfRef, Target.Handle, Value);
          SetMemberValue(Member, AObject, Value);
          Continue;   // skip the fall-through SetMemberValue at the loop bottom
        end
        else if Target.TypeKind = tkClass then
        begin
          case ClassContainerKind(Target) of
            tckPlainClass:
              Value := ReadClassValue(Toml, Target, Member, AConfig,
                                      AObject, Member.Key);
            tckObjectList, tckList:
              Value := ReadObjectListValue(Toml, Target, Member, AConfig,
                                           AObject, Member.Key);
            tckDictionary, tckObjectDictionary:
              Value := ReadDictionaryValue(Toml, Target, Member, AConfig,
                                           AObject, Member.Key);
          else
            raise ETomlMapperException.Create(
              'Container kind not yet supported: ' + Member.RawName,
              Member.Key);
          end;
        end
        else if Target.TypeKind = tkDynArray then
        begin
          case TRttiDynamicArrayType(Target).ElementType.TypeKind of
            tkClass:
              Value := ReadClassArrayValue(Toml, Target, Member, AConfig, Member.Key);
            tkRecord:
              Value := ReadRecordArrayValue(Toml, Target, AConfig, Member.Key);
          else
            Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
          end;
        end
        else
          Value := ReadMemberValue(Toml, Target, Member, AConfig, Member.Key);
        SetMemberValue(Member, AObject, Value);
      except
        on E: Exception do
        begin
          if AConfig.GetErrorMode = temCollect then
          begin
            if FErrors <> nil then
              FErrors.Add(Member.Key, E.Message);
            Continue;
          end
          else
            raise;
        end;
      end;
    end;
  except
    FCache := PrevCache;
    if OwnsList then
      DiscardAutoCreated;
    raise;
  end;
  FCache := PrevCache;
  if OwnsList then
  begin
    FAutoCreated.Free;
    FAutoCreated := nil;
  end;
end;

end.
