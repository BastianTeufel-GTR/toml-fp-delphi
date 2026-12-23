{*******************************************************************************
  Unit Name: TOML.Mapper.Writer
  Purpose:   Walk a Pascal class via RTTI and produce a TTOMLTable for the
             configured member set. Phase 2 covers scalars, enums, datetime,
             arrays of primitives, and flat classes. Phase 4 extends to
             nested classes and class-typed containers.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Writer;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  System.TypInfo,
  System.Variants,
  System.Generics.Collections,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.RTTI,
  TOML.Mapper.Config;

type
  /// <summary>Stateless writer; instances are cheap and reusable. The cache
  /// is supplied by the caller so the same RTTI metadata is shared with the
  /// reader and with future writer calls.</summary>
  TTomlWriter = class
  strict private
    /// <summary>Cache shared across recursive WriteObject calls so that the
    /// same RTTI metadata is reused for nested class serialization.</summary>
    FCache: TTomlRttiCache;
    /// <summary>Error collector populated during a temCollect write. Nil when
    /// ErrorMode = temRaise. Created by the outermost WriteObject call and
    /// inherited (not replaced) by recursive nested calls.</summary>
    FErrors: ITomlMapperErrors;
    /// <summary>Singleton serializer instances keyed by serializer class.
    /// Shared across all TTomlWriter instances; created/freed by class lifecycle.</summary>
    class var FSerializerInstances: TDictionary<TTomlCustomSerializerClass, TTomlCustomSerializer>;
    class constructor ClassCreate;
    class destructor  ClassDestroy;
    /// <summary>Return (or create) a singleton instance of AClass.</summary>
    class function GetSerializerInstance(
      AClass: TTomlCustomSerializerClass): TTomlCustomSerializer;
    /// <summary>Build enumeration options from the supplied config interface.</summary>
    function OptionsFromConfig(AConfig: ITomlMapperConfig): TTomlEnumerationOptions;
    /// <summary>Convert a TValue holding any integer kind to a TTOMLInteger.
    /// Raises ETomlMapperException if a UInt64 exceeds Int64.MaxValue.</summary>
    function MakeIntegerValue(const AValue: TValue;
                              const APath: string): TTOMLValue;
    /// <summary>Build a TTOMLString from a string TValue, respecting any
    /// [TomlMultiline] attribute on the member descriptor.</summary>
    function MakeStringValue(const AValue: TValue;
                             const AMember: TTomlMemberDescriptor): TTOMLValue;
    /// <summary>Convert a non-Boolean enumeration TValue to a TTOMLValue,
    /// respecting [TomlEnumAsInt], [TomlEnumNames], and the global
    /// EnumAsInt config flag.</summary>
    function MakeEnumValue(const AValue: TValue;
                           const AMember: TTomlMemberDescriptor;
                           AConfig: ITomlMapperConfig): TTOMLValue;
    /// <summary>Convert a TDateTime, TDate, or TTime TValue to a TTOMLDateTime,
    /// selecting the TOML datetime kind via attribute precedence then config
    /// default. The kind is stored for forward-compat; the DOM uses raw TDateTime.</summary>
    function MakeDateTimeValue(const AValue: TValue;
                               const AMember: TTomlMemberDescriptor;
                               AConfig: ITomlMapperConfig): TTOMLValue;
    /// <summary>Convert a Variant TValue to a TTOMLValue by inspecting the
    /// runtime VarType. Null and empty variants return nil (caller omits the
    /// key). Raises ETomlMapperException for unsupported variant types.</summary>
    function MakeVariantValue(const AValue: TValue;
                              const AMember: TTomlMemberDescriptor;
                              const APath: string): TTOMLValue;
  private
    /// <summary>Dispatch a scalar TValue to the appropriate TTOMLValue factory.
    /// Called recursively for array elements. Declared private (not strict private)
    /// so TTomlWriterContext in the same unit can call it.</summary>
    function MakeScalarValue(const AValue: TValue;
                             const AMember: TTomlMemberDescriptor;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TTOMLValue;
  strict private
    /// <summary>Convert a dynamic-array TValue to a TTOMLArray by recursing
    /// into MakeScalarValue for each element.</summary>
    function MakeArrayValue(const AValue: TValue;
                            const AMember: TTomlMemberDescriptor;
                            AConfig: ITomlMapperConfig;
                            const APath: string): TTOMLValue;
    /// <summary>Convert a set TValue to a TTOMLArray of string element names.</summary>
    function MakeSetValue(const AValue: TValue;
                          const AMember: TTomlMemberDescriptor;
                          AConfig: ITomlMapperConfig): TTOMLValue;
    /// <summary>Convert a Nullable&lt;T&gt; TValue: returns nil when null (caller
    /// omits the key), or delegates to MakeScalarValue for the inner value.</summary>
    function MakeNullableValue(const AValue: TValue;
                               const AMember: TTomlMemberDescriptor;
                               AConfig: ITomlMapperConfig;
                               const APath: string): TTOMLValue;
    /// <summary>Serialize a record-typed field as a TOML inline table.</summary>
    function MakeRecordValue(const AValue: TValue;
                             AConfig: ITomlMapperConfig;
                             const APath: string): TTOMLValue;
    /// <summary>Recursively serialize a plain class-typed field as a TOML
    /// sub-table. Returns an empty table when AObject is nil.</summary>
    function MakeClassValue(AObject: TObject;
                            const AMember: TTomlMemberDescriptor;
                            AConfig: ITomlMapperConfig;
                            const APath: string): TTOMLValue;
    /// <summary>Serialize a TArray&lt;TFoo&gt; (where TFoo is a class) as a
    /// TTOMLArray of TTOMLTable values. Respects [TomlInline] on the member.</summary>
    function MakeClassArrayValue(const AValue: TValue;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 const APath: string): TTOMLValue;
    /// <summary>Serialize a TArray&lt;TFoo&gt; (where TFoo is a record) as a
    /// TTOMLArray of inline TTOMLTable values.</summary>
    function MakeRecordArrayValue(const AValue: TValue;
                                  const AMember: TTomlMemberDescriptor;
                                  AConfig: ITomlMapperConfig;
                                  const APath: string): TTOMLValue;
    /// <summary>Serialize a TObjectList&lt;TFoo&gt; or TList&lt;TFoo&gt; as a
    /// TTOMLArray of TTOMLTable values. Respects [TomlInline] on the member.</summary>
    function MakeObjectListValue(AList: TObject;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 const APath: string): TTOMLValue;
    /// <summary>Serialize a TDictionary&lt;string,V&gt; or TObjectDictionary&lt;string,V&gt;
    /// as a nested TOML sub-table. Raises ETomlMapperException when keys are not strings.</summary>
    function MakeDictionaryValue(ADict: TObject;
                                 const AMember: TTomlMemberDescriptor;
                                 AConfig: ITomlMapperConfig;
                                 const APath: string): TTOMLValue;
    /// <summary>Return True when AValue equals the zero/default for its kind.</summary>
    function IsDefaultValue(const AValue: TValue): Boolean;
    /// <summary>Return True when AValue is an empty string, nil object, or empty array.</summary>
    function IsEmptyValue(const AValue: TValue): Boolean;
    /// <summary>Apply the include-mode gate for one member; returns True when the
    /// member should be written to the output table.</summary>
    function ShouldInclude(const AMember: TTomlMemberDescriptor;
                           const AValue: TValue;
                           AConfig: ITomlMapperConfig): Boolean;
    /// <summary>Emit [TomlComment] attributes on the class type as comment nodes
    /// prepended to ATable's body.</summary>
    procedure EmitClassComments(ATypeInfo: PTypeInfo;
                                ATable: TTOMLTable);
    /// <summary>Emit [TomlComment] attributes on AMember as comment nodes
    /// prepended to ATable's body before the member's key-value pair.</summary>
    procedure EmitMemberComments(const AMember: TTomlMemberDescriptor;
                                 ATable: TTOMLTable);
  public
    /// <summary>Build a TOML table from the public fields/properties of AObject.</summary>
    /// <param name="AObject">The instance to walk; must not be nil.</param>
    /// <param name="AConfig">Mapper configuration; must not be nil.</param>
    /// <param name="ACache">RTTI cache; must not be nil.</param>
    /// <returns>A freshly-allocated TTOMLTable owned by the caller.</returns>
    function WriteObject(AObject: TObject;
                         AConfig: ITomlMapperConfig;
                         ACache: TTomlRttiCache;
                         AInline: Boolean = False): TTOMLTable;
    /// <summary>Return the error collector populated during the most recent
    /// temCollect write. Non-nil only when WriteObject ran with
    /// ErrorMode = temCollect.</summary>
    function GetErrors: ITomlMapperErrors;
  end;

implementation

{ ---------------------------------------------------------------------------
  Unit-level helper: set-type utilities
  TValue.AsOrdinal raises EInvalidCast for tkSet. We read raw bytes instead,
  using SizeOfSet (System.TypInfo) to determine storage width.
  --------------------------------------------------------------------------- }

function TomlSetIsEmpty(ATI: PTypeInfo; ARaw: Pointer): Boolean;
var
  Sz: Integer;
  P:  PByte;
  I:  Integer;
begin
  Sz := SizeOfSet(ATI);
  P  := PByte(ARaw);
  Result := True;
  for I := 0 to Sz - 1 do
    if P[I] <> 0 then
    begin
      Result := False;
      Break;
    end;
end;

function TomlSetReadMask(ATI: PTypeInfo; ARaw: Pointer): Int64;
var
  Sz: Integer;
  P:  PByte;
  I:  Integer;
begin
  Sz     := SizeOfSet(ATI);
  P      := PByte(ARaw);
  Result := 0;
  for I := 0 to Sz - 1 do
    Result := Result or (Int64(P[I]) shl (I * 8));
end;

{ TTomlWriterContext }

type
  TTomlWriterContext = class(TInterfacedObject, ITomlSerializerContext)
  strict private
    FWriter: TTomlWriter;
    FConfig: ITomlMapperConfig;
    FMember: TTomlMemberDescriptor;
    FPath:   string;
  public
    constructor Create(AWriter: TTomlWriter; AConfig: ITomlMapperConfig;
                       const AMember: TTomlMemberDescriptor;
                       const APath: string);
    function  GetConfig: IInterface;
    function  WriteValue(const AValue: TValue): TTOMLValue;
    procedure LogError(const AMessage: string);
  end;

constructor TTomlWriterContext.Create(AWriter: TTomlWriter;
  AConfig: ITomlMapperConfig; const AMember: TTomlMemberDescriptor;
  const APath: string);
begin
  inherited Create;
  FWriter := AWriter;
  FConfig := AConfig;
  FMember := AMember;
  FPath   := APath;
end;

function TTomlWriterContext.GetConfig: IInterface;
begin
  Result := FConfig;
end;

function TTomlWriterContext.WriteValue(const AValue: TValue): TTOMLValue;
begin
  Result := FWriter.MakeScalarValue(AValue, FMember, FConfig, FPath);
end;

procedure TTomlWriterContext.LogError(const AMessage: string);
begin
  raise ETomlMapperException.Create(AMessage, FPath);
end;

{ TTomlWriter }

class constructor TTomlWriter.ClassCreate;
begin
  FSerializerInstances :=
    TDictionary<TTomlCustomSerializerClass, TTomlCustomSerializer>.Create;
end;

class destructor TTomlWriter.ClassDestroy;
var
  Pair: TPair<TTomlCustomSerializerClass, TTomlCustomSerializer>;
begin
  for Pair in FSerializerInstances do
    Pair.Value.Free;
  FSerializerInstances.Free;
end;

class function TTomlWriter.GetSerializerInstance(
  AClass: TTomlCustomSerializerClass): TTomlCustomSerializer;
begin
  if not FSerializerInstances.TryGetValue(AClass, Result) then
  begin
    Result := AClass.Create;
    FSerializerInstances.Add(AClass, Result);
  end;
end;

function TTomlWriter.OptionsFromConfig(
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

function TTomlWriter.MakeIntegerValue(const AValue: TValue;
  const APath: string): TTOMLValue;
var
  U: UInt64;
begin
  case AValue.Kind of
    tkInteger:
      Result := TTOMLInteger.Create(AValue.AsOrdinal);
    tkInt64:
      begin
        if AValue.TypeInfo = TypeInfo(UInt64) then
        begin
          U := AValue.AsType<UInt64>;
          if U > UInt64(Int64.MaxValue) then
            raise ETomlMapperException.Create(
              'UInt64 value exceeds TOML integer range (signed 64-bit)', APath);
          Result := TTOMLInteger.Create(Int64(U));
        end
        else
          Result := TTOMLInteger.Create(AValue.AsInt64);
      end;
  else
    raise ETomlMapperException.Create(
      'Unsupported integer kind ' + IntToStr(Ord(AValue.Kind)), APath);
  end;
end;

function TTomlWriter.MakeStringValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor): TTOMLValue;
var
  Attr:  TomlMultilineAttribute;
  Style: TTOMLStringStyle;
  S:     string;
begin
  S    := AValue.AsString;
  Attr := TTomlAttr.Find<TomlMultilineAttribute>(AMember.Attributes);
  if Attr <> nil then
  begin
    case Attr.Style of
      tmsBasic:   Style := tssMultilineBasic;
      tmsLiteral: Style := tssLiteral;
    else
      Style := tssBasic;
    end;
  end
  else
    Style := tssBasic;
  Result := TTOMLString.Create(S, Style);
end;

function TTomlWriter.MakeEnumValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig): TTOMLValue;
var
  AsInt:    Boolean;
  Names:    TomlEnumNamesAttribute;
  AltNames: TArray<string>;
  Ord_:     Integer;
  Name:     string;
begin
  AsInt := AConfig.GetEnumAsInt
        or (TTomlAttr.Find<TomlEnumAsIntAttribute>(AMember.Attributes) <> nil);

  Ord_ := AValue.AsOrdinal;

  if AsInt then
    Exit(TTOMLInteger.Create(Ord_));

  Names := TTomlAttr.Find<TomlEnumNamesAttribute>(AMember.Attributes);
  if Names <> nil then
  begin
    AltNames := Names.Names.Split([',']);
    if (Ord_ >= 0) and (Ord_ < Length(AltNames)) then
      Name := AltNames[Ord_]
    else
      Name := GetEnumName(AValue.TypeInfo, Ord_);
  end
  else
    Name := GetEnumName(AValue.TypeInfo, Ord_);

  Result := TTOMLString.Create(Name, tssBasic);
end;

function TTomlWriter.MakeDateTimeValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig): TTOMLValue;
{ Phase 2: kind selection currently does not change the serialized form
  because the existing TTOMLDateTime DOM type stores only a TDateTime.
  The kind is captured by attribute precedence for forward-compat with a
  future DOM extension. We still compute it so per-member overrides are
  honored on read in Phase 3. }
var
  Kind: TTomlDateTimeKind;
  TI:   PTypeInfo;
begin
  TI := AValue.TypeInfo;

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

  { Kind documents intent for Phase 3 reader; DOM uses raw TDateTime value. }
  Result := TTOMLDateTime.Create(AValue.AsExtended);
  if Ord(Kind) >= 0 then ;  { forward-compat: silence unused-variable hint }
end;

function TTomlWriter.MakeScalarValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  TI:         PTypeInfo;
  MemberType: TRttiType;
  Resolution: TTomlSerializerResolution;
  Serializer: TTomlCustomSerializer;
  Context:    ITomlSerializerContext;
begin
  { Custom-serializer dispatch: check before the built-in kind switch. }
  Resolution := ResolveCustomSerializer(AValue.TypeInfo, AMember.Attributes,
                                        AConfig, 'W');
  if Resolution.Source <> tsrNone then
  begin
    Serializer := GetSerializerInstance(Resolution.SerializerClass);
    Context    := TTomlWriterContext.Create(Self, AConfig, AMember, APath);
    Result     := Serializer.Serialize(AValue, Context);
    Exit;
  end;

  TI := AValue.TypeInfo;
  case AValue.Kind of
    tkInteger, tkInt64:
      Result := MakeIntegerValue(AValue, APath);

    tkEnumeration:
      begin
        if (TI = TypeInfo(Boolean)) or (TI = TypeInfo(ByteBool)) or
           (TI = TypeInfo(WordBool)) or (TI = TypeInfo(LongBool)) then
          Result := TTOMLBoolean.Create(AValue.AsBoolean)
        else
          Result := MakeEnumValue(AValue, AMember, AConfig);
      end;

    tkFloat:
      begin
        if (TI = TypeInfo(TDateTime)) or
           (TI = TypeInfo(TDate))     or
           (TI = TypeInfo(TTime)) then
          Result := MakeDateTimeValue(AValue, AMember, AConfig)
        else if TI = TypeInfo(Currency) then
          Result := TTOMLFloat.Create(AValue.AsCurrency)
        else
          Result := TTOMLFloat.Create(AValue.AsExtended);
      end;

    tkUString, tkLString, tkWString, tkString:
      Result := MakeStringValue(AValue, AMember);

    tkChar:
      Result := TTOMLString.Create(AValue.AsString, tssBasic);
    tkWChar:
      Result := TTOMLString.Create(
        string(AValue.AsType<WideChar>), tssBasic);

    tkDynArray:
      begin
        if AMember.RttiField <> nil then
          MemberType := AMember.RttiField.FieldType
        else
          MemberType := AMember.RttiProp.PropertyType;
        case TRttiDynamicArrayType(MemberType).ElementType.TypeKind of
          tkClass:
            Result := MakeClassArrayValue(AValue, AMember, AConfig, APath);
          tkRecord:
            Result := MakeRecordArrayValue(AValue, AMember, AConfig, APath);
        else
          Result := MakeArrayValue(AValue, AMember, AConfig, APath);
        end;
      end;

    tkSet:
      Result := MakeSetValue(AValue, AMember, AConfig);

    tkRecord, tkMRecord:
      begin
        if IsNullableType(AValue.TypeInfo) then
          Result := MakeNullableValue(AValue, AMember, AConfig, APath)
        else
          Result := MakeRecordValue(AValue, AConfig, APath);
      end;

    tkClass:
      begin
        if AMember.RttiField <> nil then
          MemberType := AMember.RttiField.FieldType
        else
          MemberType := AMember.RttiProp.PropertyType;
        case ClassContainerKind(MemberType) of
          tckPlainClass:
            Result := MakeClassValue(AValue.AsObject, AMember, AConfig, APath);
          tckObjectList, tckList:
            Result := MakeObjectListValue(AValue.AsObject, AMember, AConfig, APath);
          tckDictionary, tckObjectDictionary:
            Result := MakeDictionaryValue(AValue.AsObject, AMember, AConfig, APath);
        else
          raise ETomlMapperException.Create(
            'Container kind not yet supported: ' + AMember.RawName,
            APath);
        end;
      end;

    tkVariant:
      Result := MakeVariantValue(AValue, AMember, APath);
  else
    raise ETomlMapperException.Create(
      'Unsupported member kind for ' + AMember.RawName +
      ' (' + IntToStr(Ord(AValue.Kind)) + ')', APath);
  end;
end;

function TTomlWriter.MakeVariantValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; const APath: string): TTOMLValue;
var
  V:  Variant;
  VT: TVarType;
begin
  V  := AValue.AsVariant;
  VT := VarType(V) and varTypeMask;

  if VarIsNull(V) or VarIsEmpty(V) then
    Exit(nil);   // omit null/empty variants regardless of IncludeMode

  case VT of
    varSmallInt, varInteger, varShortInt, varByte, varWord, varLongWord,
    varInt64, varUInt64:
      Result := TTOMLInteger.Create(Int64(V));
    varSingle, varDouble, varCurrency:
      Result := TTOMLFloat.Create(Double(V));
    varBoolean:
      Result := TTOMLBoolean.Create(Boolean(V));
    varOleStr, varString, varUString:
      Result := TTOMLString.Create(VarToStr(V), tssBasic);
    varDate:
      Result := TTOMLDateTime.Create(TDateTime(V));
  else
    raise ETomlMapperException.Create(
      'Unsupported Variant type ' + IntToStr(VT) + ' for ' + AMember.RawName,
      APath);
  end;
end;

function TTomlWriter.MakeArrayValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Arr:      TTOMLArray;
  I:        Integer;
  Elt:      TValue;
  EltValue: TTOMLValue;
begin
  Arr := TTOMLArray.Create;
  try
    for I := 0 to AValue.GetArrayLength - 1 do
    begin
      Elt      := AValue.GetArrayElement(I);
      EltValue := MakeScalarValue(Elt, AMember, AConfig,
                                  APath + '[' + IntToStr(I) + ']');
      Arr.Add(EltValue);
    end;
  except
    Arr.Free;
    raise;
  end;
  Result := Arr;
end;

function TTomlWriter.MakeSetValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig): TTOMLValue;
var
  Arr:     TTOMLArray;
  TypInf:  PTypeInfo;
  TD:      PTypeData;
  EnumTI:  PTypeInfo;
  Mask:    Int64;
  MaxBit:  Integer;
  I:       Integer;
  Name:    string;
  RawPtr:  Pointer;
begin
  { TValue.AsOrdinal is not valid for tkSet; read raw bytes into a 64-bit mask. }
  Arr := TTOMLArray.Create;
  try
    TypInf  := AValue.TypeInfo;
    TD      := GetTypeData(TypInf);
    EnumTI  := TD^.CompType^;
    RawPtr  := AValue.GetReferenceToRawData;
    Mask    := TomlSetReadMask(TypInf, RawPtr);
    MaxBit  := SizeOfSet(TypInf) * 8 - 1;
    if MaxBit > 63 then
      MaxBit := 63;  { TomlSetReadMask captures only the low 64 bits; iterating
                       beyond would shift undefined. Sets > 64 elements have
                       their high bits silently dropped in this version. }
    for I := 0 to MaxBit do
      if (Mask and (Int64(1) shl I)) <> 0 then
      begin
        Name := GetEnumName(EnumTI, I);
        Arr.Add(TTOMLString.Create(Name, tssBasic));
      end;
  except
    Arr.Free;
    raise;
  end;
  Result := Arr;
  if AConfig = nil then ;  { forward-compat hook; suppress unused-parameter hint }
  if AMember.RawName = '' then ;  { suppress unused-parameter hint }
end;

function TTomlWriter.MakeNullableValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Ctx:      TRttiContext;
  RType:    TRttiType;
  HasField: TRttiField;
  ValField: TRttiField;
  HasValue: Boolean;
  InnerVal: TValue;
begin
  Result := nil;
  Ctx := TRttiContext.Create;
  try
    RType    := Ctx.GetType(AValue.TypeInfo);
    HasField := RType.GetField('FHasValue');
    ValField := RType.GetField('FValue');
    if (HasField = nil) or (ValField = nil) then
      raise ETomlMapperException.Create(
        'Nullable<T> introspection failed for ' + AMember.RawName, APath);
    HasValue := HasField.GetValue(AValue.GetReferenceToRawData).AsBoolean;
    if not HasValue then Exit;  // null → return nil (caller omits the key)
    InnerVal := ValField.GetValue(AValue.GetReferenceToRawData);
    Result   := MakeScalarValue(InnerVal, AMember, AConfig, APath);
  finally
    Ctx.Free;
  end;
end;

function TTomlWriter.MakeRecordValue(const AValue: TValue;
  AConfig: ITomlMapperConfig; const APath: string): TTOMLValue;
var
  Ctx:    TRttiContext;
  RType:  TRttiType;
  Field:  TRttiField;
  Sub:    TTOMLTable;
  FldVal: TValue;
  Desc:   TTomlMemberDescriptor;
  Opts:   TTomlEnumerationOptions;
  Raw:    string;
  Key:    string;
begin
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(AValue.TypeInfo);
    Sub   := TTOMLTable.Create({AInline=}True);
    try
      Opts := OptionsFromConfig(AConfig);
      for Field in RType.GetFields do
      begin
        FldVal := Field.GetValue(AValue.GetReferenceToRawData);
        Raw    := StripFieldPrefix(Field.Name, Opts.IgnoreFieldPrefix);
        Key    := ComputeKey(Raw, Field.GetAttributes, Opts);

        Desc := Default(TTomlMemberDescriptor);
        Desc.RawName    := Raw;
        Desc.Key        := Key;
        Desc.RttiField  := Field;
        Desc.RttiProp   := nil;
        Desc.Attributes := Field.GetAttributes;

        Sub.Add(Key,
          MakeScalarValue(FldVal, Desc, AConfig, APath + '.' + Key));
      end;
    except
      Sub.Free;
      raise;
    end;
    Result := Sub;
  finally
    Ctx.Free;
  end;
end;

function TTomlWriter.MakeClassValue(AObject: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Inline_: Boolean;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  if AObject = nil then
    Exit(TTOMLTable.Create(Inline_));
  Result := WriteObject(AObject, AConfig, FCache, Inline_);
  if APath = '' then ;
end;

function TTomlWriter.MakeClassArrayValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Arr:     TTOMLArray;
  I:       Integer;
  Item:    TObject;
  Inline_: Boolean;
  Sub:     TTOMLTable;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  Arr := TTOMLArray.Create;
  try
    for I := 0 to AValue.GetArrayLength - 1 do
    begin
      Item := AValue.GetArrayElement(I).AsObject;
      if Item = nil then
        Sub := TTOMLTable.Create(Inline_)
      else
        Sub := WriteObject(Item, AConfig, FCache, Inline_);
      Arr.Add(Sub);
    end;
  except
    Arr.Free;
    raise;
  end;
  Result := Arr;
  if APath = '' then ;
end;

function TTomlWriter.MakeRecordArrayValue(const AValue: TValue;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Arr: TTOMLArray;
  I:   Integer;
begin
  Arr := TTOMLArray.Create;
  try
    for I := 0 to AValue.GetArrayLength - 1 do
      Arr.Add(MakeRecordValue(AValue.GetArrayElement(I), AConfig,
                              APath + '[' + IntToStr(I) + ']'));
  except
    Arr.Free;
    raise;
  end;
  Result := Arr;
  if AMember.RawName = '' then ;
end;

function TTomlWriter.MakeObjectListValue(AList: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Ctx:     TRttiContext;
  RType:   TRttiType;
  CountP:  TRttiProperty;
  Items:   TRttiIndexedProperty;
  Count_:  Integer;
  I:       Integer;
  Item:    TObject;
  Inline_: Boolean;
  Arr:     TTOMLArray;
  Sub:     TTOMLTable;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  if AList = nil then
    Exit(TTOMLArray.Create);
  Ctx := TRttiContext.Create;
  try
    RType  := Ctx.GetType(AList.ClassInfo);
    CountP := RType.GetProperty('Count');
    Items  := RType.GetIndexedProperty('Items');
    if (CountP = nil) or (Items = nil) then
      raise ETomlMapperException.Create(
        'List type ' + RType.Name + ' lacks Count/Items', APath);
    Count_ := CountP.GetValue(AList).AsInteger;
    Arr := TTOMLArray.Create;
    try
      for I := 0 to Count_ - 1 do
      begin
        Item := Items.GetValue(AList, [I]).AsObject;
        if Item = nil then
          Sub := TTOMLTable.Create(Inline_)
        else
          Sub := WriteObject(Item, AConfig, FCache, Inline_);
        Arr.Add(Sub);
      end;
    except
      Arr.Free;
      raise;
    end;
    Result := Arr;
  finally
    Ctx.Free;
  end;
  if APath = '' then ;
end;

function TTomlWriter.MakeDictionaryValue(ADict: TObject;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TTOMLValue;
var
  Ctx:          TRttiContext;
  RType:        TRttiType;
  GetEnumM:     TRttiMethod;
  Enum:         TObject;
  EnumRType:    TRttiType;
  MoveNextM:    TRttiMethod;
  CurrentP:     TRttiProperty;
  Pair:         TValue;
  PairRT:       TRttiType;
  KeyFld:       TRttiField;
  ValFld:       TRttiField;
  KeyVal:       TValue;
  ValVal:       TValue;
  Sub:          TTOMLTable;
  Inline_:      Boolean;
  KStr:         string;
  PseudoMember: TTomlMemberDescriptor;
begin
  Inline_ := IsTomlInlineRequested(AMember);
  if ADict = nil then
    Exit(TTOMLTable.Create(Inline_));

  Sub := TTOMLTable.Create(Inline_);
  try
    Ctx := TRttiContext.Create;
    try
      RType    := Ctx.GetType(ADict.ClassInfo);
      GetEnumM := RType.GetMethod('GetEnumerator');
      if GetEnumM = nil then
        raise ETomlMapperException.Create(
          'Dictionary lacks GetEnumerator', APath);
      Enum := GetEnumM.Invoke(ADict, []).AsObject;
      try
        EnumRType := Ctx.GetType(Enum.ClassInfo);
        MoveNextM := EnumRType.GetMethod('MoveNext');
        CurrentP  := EnumRType.GetProperty('Current');
        if (MoveNextM = nil) or (CurrentP = nil) then
          raise ETomlMapperException.Create(
            'Dictionary enumerator lacks MoveNext/Current', APath);
        while MoveNextM.Invoke(Enum, []).AsBoolean do
        begin
          Pair   := CurrentP.GetValue(Enum);
          PairRT := Ctx.GetType(Pair.TypeInfo);
          KeyFld := PairRT.GetField('Key');
          ValFld := PairRT.GetField('Value');
          if (KeyFld = nil) or (ValFld = nil) then
            raise ETomlMapperException.Create(
              'TPair record lacks Key/Value fields', APath);
          KeyVal := KeyFld.GetValue(Pair.GetReferenceToRawData);
          ValVal := ValFld.GetValue(Pair.GetReferenceToRawData);
          if KeyVal.Kind <> tkUString then
            raise ETomlMapperException.Create(
              'Dictionary key must be string', APath);
          KStr := KeyVal.AsString;

          PseudoMember := AMember;
          PseudoMember.RawName   := KStr;
          PseudoMember.Key       := KStr;
          PseudoMember.RttiField := ValFld;
          PseudoMember.RttiProp  := nil;

          Sub.Add(KStr, MakeScalarValue(ValVal, PseudoMember, AConfig,
                                        APath + '.' + KStr));
        end;
      finally
        Enum.Free;
      end;
    finally
      Ctx.Free;
    end;
  except
    Sub.Free;
    raise;
  end;
  Result := Sub;
end;

function TTomlWriter.IsDefaultValue(const AValue: TValue): Boolean;
var
  TI: PTypeInfo;
begin
  TI := AValue.TypeInfo;
  case AValue.Kind of
    tkInteger:    Result := AValue.AsOrdinal = 0;
    tkInt64:      Result := AValue.AsInt64 = 0;
    tkFloat:      Result := AValue.AsExtended = 0;
    tkEnumeration:
      if (TI = TypeInfo(Boolean)) or (TI = TypeInfo(ByteBool)) or
         (TI = TypeInfo(WordBool)) or (TI = TypeInfo(LongBool)) then
        Result := not AValue.AsBoolean
      else
        Result := AValue.AsOrdinal = 0;
    tkUString, tkLString, tkWString, tkString, tkChar, tkWChar:
      Result := AValue.AsString = '';
    tkClass:      Result := AValue.AsObject = nil;
    tkDynArray:   Result := AValue.GetArrayLength = 0;
    tkSet:
      begin
        { TValue.AsOrdinal is not valid for tkSet; use SizeOfSet + raw bytes. }
        Result := TomlSetIsEmpty(TI, AValue.GetReferenceToRawData);
      end;
  else
    Result := False;
  end;
end;

function TTomlWriter.IsEmptyValue(const AValue: TValue): Boolean;
begin
  case AValue.Kind of
    tkUString, tkLString, tkWString, tkString:
      Result := AValue.AsString = '';
    tkDynArray:
      Result := AValue.GetArrayLength = 0;
    tkClass:
      Result := AValue.AsObject = nil;
  else
    Result := False;
  end;
end;

function TTomlWriter.ShouldInclude(const AMember: TTomlMemberDescriptor;
  const AValue: TValue; AConfig: ITomlMapperConfig): Boolean;
var
  Mode: TTomlIncludeMode;
  Attr: TomlIncludeAttribute;
begin
  Attr := TTomlAttr.Find<TomlIncludeAttribute>(AMember.Attributes);
  if Attr <> nil then
    Mode := Attr.Mode
  else
    Mode := AConfig.GetDefaultIncludeMode;

  case Mode of
    timAlways:     Result := True;
    timNotDefault: Result := not IsDefaultValue(AValue);
    timNotEmpty:   Result := not IsEmptyValue(AValue);
  else
    Result := True;
  end;
end;

procedure TTomlWriter.EmitClassComments(ATypeInfo: PTypeInfo;
  ATable: TTOMLTable);
var
  Ctx:      TRttiContext;
  RType:    TRttiType;
  Comments: TArray<TomlCommentAttribute>;
  C:        TomlCommentAttribute;
begin
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    if RType = nil then Exit;
    Comments := TTomlAttr.FindAll<TomlCommentAttribute>(RType);
    for C in Comments do
      ATable.AddComment(C.Text);
  finally
    Ctx.Free;
  end;
end;

procedure TTomlWriter.EmitMemberComments(
  const AMember: TTomlMemberDescriptor; ATable: TTOMLTable);
var
  A: TCustomAttribute;
begin
  for A in AMember.Attributes do
    if A is TomlCommentAttribute then
      ATable.AddComment(TomlCommentAttribute(A).Text);
end;

function TTomlWriter.GetErrors: ITomlMapperErrors;
begin
  Result := FErrors;
end;

function TTomlWriter.WriteObject(AObject: TObject;
  AConfig: ITomlMapperConfig; ACache: TTomlRttiCache;
  AInline: Boolean): TTOMLTable;
var
  Opts:      TTomlEnumerationOptions;
  Members:   TArray<TTomlMemberDescriptor>;
  Member:    TTomlMemberDescriptor;
  V:         TValue;
  Value:     TTOMLValue;
  PrevCache: TTomlRttiCache;
begin
  if AObject = nil then
    raise ETomlMapperException.Create('ObjectToToml: AObject is nil', '');

  PrevCache := FCache;
  FCache    := ACache;
  { Create the error collector only at the outermost WriteObject entry.
    Recursive calls (nested class members) see FErrors <> nil and reuse it,
    accumulating all errors into a single top-level collector. }
  if FErrors = nil then
    FErrors := TTomlMapperErrors.Create;
  Result    := TTOMLTable.Create(AInline);
  try
    Opts    := OptionsFromConfig(AConfig);
    Members := ACache.GetMembers(AObject.ClassInfo, Opts);

    if AConfig.GetEmitComments then
      EmitClassComments(AObject.ClassInfo, Result);

    for Member in Members do
    begin
      try
        if Member.RttiField <> nil then
          V := Member.RttiField.GetValue(AObject)
        else
          V := Member.RttiProp.GetValue(AObject);

        if not ShouldInclude(Member, V, AConfig) then Continue;

        if AConfig.GetEmitComments then
          EmitMemberComments(Member, Result);

        Value := MakeScalarValue(V, Member, AConfig, Member.Key);
        if Value = nil then Continue;   // null Nullable<T> -> omit
        Result.Add(Member.Key, Value);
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
    Result.Free;
    raise;
  end;
  FCache := PrevCache;
end;

end.
