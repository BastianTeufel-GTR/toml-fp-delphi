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
  System.TypInfo,
  System.SyncObjs,
  System.Hash,
  System.Generics.Defaults,
  System.Generics.Collections,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config;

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

/// <summary>Strip a leading 'F' if followed by an uppercase letter and prefix-stripping is enabled.</summary>
function StripFieldPrefix(const AName: string; AEnabled: Boolean): string;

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

{ ---- Member enumeration ---- }

type
  /// <summary>Kind of underlying RTTI element for a descriptor.</summary>
  TTomlMemberKind = (tmkField, tmkInstanceProperty, tmkIndexedProperty);

  /// <summary>One member of an enumerated type, with its resolved TOML key.</summary>
  TTomlMemberDescriptor = record
    Kind: TTomlMemberKind;
    Key: string;             { resolved TOML key after case + property override }
    RawName: string;         { Pascal identifier, post-prefix-strip if applied }
    RttiField: TRttiField;   { non-nil for tmkField }
    RttiProp:  TRttiProperty;{ non-nil for tmkInstanceProperty }
    Attributes: TArray<TCustomAttribute>;
  end;

  /// <summary>Filter / case options passed to EnumerateMembers.</summary>
  TTomlEnumerationOptions = record
    MembersSet:        TTomlMembersSet;
    Visibility:        TTomlVisibility;
    IgnoreFieldPrefix: Boolean;
    MemberCase:        TTomlMemberCase;
    CustomCase:        TCaseFunc;
    IgnoreMembers:     TArray<string>;
    class function Defaults: TTomlEnumerationOptions; static;
  end;

/// <summary>Compute the final TOML key from a raw Pascal identifier, applying [TomlProperty] override
/// or the configured case strategy.</summary>
function ComputeKey(const ARawName: string;
                    const AAttrs: TArray<TCustomAttribute>;
                    const AOptions: TTomlEnumerationOptions): string;

/// <summary>Enumerate the members of AType honoring AOptions and attribute overrides.</summary>
function EnumerateMembers(ATypeInfo: PTypeInfo;
                          const AOptions: TTomlEnumerationOptions)
                          : TArray<TTomlMemberDescriptor>;

{ ---- Container-kind detection ---- }

type
  /// <summary>Classifies a generic collection type for nested TOML mapping.</summary>
  TTomlContainerKind = (
    tckPlainClass,
    tckObjectList,
    tckList,
    tckDictionary,
    tckObjectDictionary
  );

/// <summary>Return the container kind for a given RTTI type, or tckPlainClass for nil / plain classes.</summary>
function ClassContainerKind(AType: TRttiType): TTomlContainerKind;

/// <summary>Return True when the member carries a [TomlInline] attribute.</summary>
function IsTomlInlineRequested(const AMember: TTomlMemberDescriptor): Boolean;

/// <summary>True when ATypeInfo is a Nullable&lt;T&gt; generic record.</summary>
function IsNullableType(ATypeInfo: PTypeInfo): Boolean;

{ ---- Serializer resolution ---- }

/// <summary>Distance in inheritance steps from AChild down to AAncestor.
///   0 = same class. -1 = AAncestor is not in AChild's hierarchy.</summary>
function ClassDistance(AChild, AAncestor: TClass): Integer;

type
  /// <summary>Outcome of a custom-serializer lookup along the resolution order.</summary>
  TTomlSerializerResolution = record
    SerializerClass: TTomlCustomSerializerClass;
    Source:          (tsrNone,
                      tsrMemberAttribute,
                      tsrClassAttribute,
                      tsrRegistry);
  end;

/// <summary>Resolve a custom serializer for the given target type. Walks
///   member-attribute -> class-attribute -> registry. Returns Source=tsrNone
///   when nothing matches. ADirection: 'W' for write ([TomlSerialize]),
///   'R' for read ([TomlDeserialize]).</summary>
function ResolveCustomSerializer(ATypeInfo: PTypeInfo;
                                 const AMemberAttrs: TArray<TCustomAttribute>;
                                 AConfig: ITomlMapperConfig;
                                 ADirection: Char): TTomlSerializerResolution;

{ ---- RTTI cache ---- }

type
  TTomlRttiCacheStats = record
    Hits:   Int64;
    Misses: Int64;
  end;

  /// <summary>
  /// Thread-safe (MRSW) cache of EnumerateMembers results keyed by
  /// (PTypeInfo, fingerprint of TTomlEnumerationOptions).
  /// </summary>
  TTomlRttiCache = class
  public
    type
      TKey = record
        Info:        Pointer;     { PTypeInfo }
        Fingerprint: Cardinal;
      end;
  private
    var
      FCtx:     TRttiContext;        { keeps the global RTTI pool alive for the cache's lifetime }
      FLock:    TLightweightMREW;
      FEntries: TDictionary<TKey, TArray<TTomlMemberDescriptor>>;
      FHits:    Int64;
      FMisses:  Int64;
    function ComputeFingerprint(const AOptions: TTomlEnumerationOptions): Cardinal;
  public
    constructor Create;
    destructor  Destroy; override;
    function    GetMembers(ATypeInfo: PTypeInfo;
                           const AOptions: TTomlEnumerationOptions)
                           : TArray<TTomlMemberDescriptor>;
    procedure   InvalidateAll;
    function    Stats: TTomlRttiCacheStats;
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

{ ---- Member enumeration ---- }

class function TTomlEnumerationOptions.Defaults: TTomlEnumerationOptions;
begin
  Result.MembersSet        := tmsStandardProperties;
  Result.Visibility        := [mvPublic, mvPublished];
  Result.IgnoreFieldPrefix := True;
  Result.MemberCase        := tmcSnake;
  Result.CustomCase        := nil;
  Result.IgnoreMembers     := nil;
end;

function VisibilityFromRtti(AVis: TMemberVisibility): TTomlVisibilityKind;
begin
  { TMemberVisibility and TTomlVisibilityKind share identical ordinal values,
    so a direct cast is safe. Avoid bare enum names to prevent ambiguity. }
  Result := TTomlVisibilityKind(Ord(AVis));
end;

function StripFieldPrefix(const AName: string; AEnabled: Boolean): string;
begin
  if AEnabled and (Length(AName) >= 2) and (AName[1] = 'F') and
     Char(AName[2]).IsUpper then
    Result := Copy(AName, 2, Length(AName) - 1)
  else
    Result := AName;
end;

function InIgnoreList(const AKey: string;
                      const AList: TArray<string>): Boolean;
var
  S: string;
begin
  for S in AList do
    if SameText(S, AKey) then Exit(True);
  Result := False;
end;

function ComputeKey(const ARawName: string;
                    const AAttrs: TArray<TCustomAttribute>;
                    const AOptions: TTomlEnumerationOptions): string;
var
  Prop: TomlPropertyAttribute;
begin
  Prop := TTomlAttr.Find<TomlPropertyAttribute>(AAttrs);
  if (Prop <> nil) and (Prop.Name <> '') then
    Exit(Prop.Name);
  Result := ApplyCase(ARawName, AOptions.MemberCase, AOptions.CustomCase);
end;

function EnumerateMembers(ATypeInfo: PTypeInfo;
                          const AOptions: TTomlEnumerationOptions)
                          : TArray<TTomlMemberDescriptor>;
var
  Ctx: TRttiContext;
  RType: TRttiType;
  Field: TRttiField;
  Prop:  TRttiProperty;
  Desc:  TTomlMemberDescriptor;
  Raw:   string;
begin
  Result := nil;
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    if RType = nil then Exit;

    if AOptions.MembersSet in [tmsFields] then
    begin
      for Field in RType.GetFields do
      begin
        if not (VisibilityFromRtti(Field.Visibility) in AOptions.Visibility) then Continue;
        if TTomlAttr.Find<TomlIgnoreAttribute>(Field) <> nil then Continue;
        Raw := StripFieldPrefix(Field.Name, AOptions.IgnoreFieldPrefix);
        Desc := Default(TTomlMemberDescriptor);
        Desc.Kind       := tmkField;
        Desc.RawName    := Raw;
        Desc.RttiField  := Field;
        Desc.Attributes := Field.GetAttributes;
        Desc.Key        := ComputeKey(Raw, Desc.Attributes, AOptions);
        if InIgnoreList(Desc.Key, AOptions.IgnoreMembers) then Continue;
        Result := Result + [Desc];
      end;
    end;

    if AOptions.MembersSet in [tmsProperties, tmsStandardProperties] then
    begin
      for Prop in RType.GetProperties do
      begin
        if not (VisibilityFromRtti(Prop.Visibility) in AOptions.Visibility) then Continue;
        if TTomlAttr.Find<TomlIgnoreAttribute>(Prop) <> nil then Continue;
        Raw := Prop.Name;
        Desc := Default(TTomlMemberDescriptor);
        Desc.Kind       := tmkInstanceProperty;
        Desc.RawName    := Raw;
        Desc.RttiProp   := Prop;
        Desc.Attributes := Prop.GetAttributes;
        Desc.Key        := ComputeKey(Raw, Desc.Attributes, AOptions);
        if InIgnoreList(Desc.Key, AOptions.IgnoreMembers) then Continue;
        Result := Result + [Desc];
      end;
    end;

    { tmsStandardProperties: also include public/published fields that have
      no matching published property. For Phase 1 the simplest interpretation
      is "fields + properties union", deduping by Pascal name. }
    if AOptions.MembersSet = tmsStandardProperties then
    begin
      for Field in RType.GetFields do
      begin
        if not (VisibilityFromRtti(Field.Visibility) in AOptions.Visibility) then Continue;
        if TTomlAttr.Find<TomlIgnoreAttribute>(Field) <> nil then Continue;
        Raw := StripFieldPrefix(Field.Name, AOptions.IgnoreFieldPrefix);
        if RType.GetProperty(Raw) <> nil then Continue;
        Desc := Default(TTomlMemberDescriptor);
        Desc.Kind       := tmkField;
        Desc.RawName    := Raw;
        Desc.RttiField  := Field;
        Desc.Attributes := Field.GetAttributes;
        Desc.Key        := ComputeKey(Raw, Desc.Attributes, AOptions);
        if InIgnoreList(Desc.Key, AOptions.IgnoreMembers) then Continue;
        Result := Result + [Desc];
      end;
    end;
  finally
    Ctx.Free;
  end;
end;

{ ---- TTomlRttiCache ---- }

type
  TKeyEqualityComparer = class(TEqualityComparer<TTomlRttiCache.TKey>)
  public
    function Equals(const Left, Right: TTomlRttiCache.TKey): Boolean; override;
    function GetHashCode(const Value: TTomlRttiCache.TKey): Integer; override;
  end;

function TKeyEqualityComparer.Equals(const Left, Right: TTomlRttiCache.TKey): Boolean;
begin
  Result := (Left.Info = Right.Info) and (Left.Fingerprint = Right.Fingerprint);
end;

function TKeyEqualityComparer.GetHashCode(const Value: TTomlRttiCache.TKey): Integer;
begin
  Result := Integer(THashBobJenkins.GetHashValue(Value, SizeOf(Value), 0));
end;

constructor TTomlRttiCache.Create;
begin
  inherited Create;
  FCtx := TRttiContext.Create;
  FEntries := TDictionary<TKey, TArray<TTomlMemberDescriptor>>.Create(
    TKeyEqualityComparer.Create);
end;

destructor TTomlRttiCache.Destroy;
begin
  FEntries.Free;
  FCtx.Free;
  inherited;
end;

function TTomlRttiCache.ComputeFingerprint(
  const AOptions: TTomlEnumerationOptions): Cardinal;
var
  Buf: array[0..7] of Cardinal;
  S: string;
begin
  Buf[0] := Cardinal(Ord(AOptions.MembersSet));
  Buf[1] := Cardinal(Byte(AOptions.Visibility));
  Buf[2] := Cardinal(Ord(AOptions.IgnoreFieldPrefix));
  Buf[3] := Cardinal(Ord(AOptions.MemberCase));
  Buf[4] := Cardinal(NativeUInt(PPointer(@AOptions.CustomCase)^) and $FFFFFFFF);
  Buf[5] := 0;
  for S in AOptions.IgnoreMembers do
    Buf[5] := Buf[5] * 31 + Cardinal(THashBobJenkins.GetHashValue(S));
  Buf[6] := 0;
  Buf[7] := 0;
  Result := Cardinal(THashBobJenkins.GetHashValue(Buf, SizeOf(Buf), 0));
end;

function TTomlRttiCache.GetMembers(ATypeInfo: PTypeInfo;
  const AOptions: TTomlEnumerationOptions): TArray<TTomlMemberDescriptor>;
var
  Key: TKey;
  Found: Boolean;
begin
  Key.Info := ATypeInfo;
  Key.Fingerprint := ComputeFingerprint(AOptions);

  FLock.BeginRead;
  try
    Found := FEntries.TryGetValue(Key, Result);
  finally
    FLock.EndRead;
  end;

  if Found then
  begin
    TInterlocked.Increment(FHits);
    Exit;
  end;

  Result := EnumerateMembers(ATypeInfo, AOptions);

  FLock.BeginWrite;
  try
    if not FEntries.ContainsKey(Key) then
      FEntries.Add(Key, Result);
  finally
    FLock.EndWrite;
  end;
  TInterlocked.Increment(FMisses);
end;

procedure TTomlRttiCache.InvalidateAll;
begin
  FLock.BeginWrite;
  try
    FEntries.Clear;
  finally
    FLock.EndWrite;
  end;
end;

function TTomlRttiCache.Stats: TTomlRttiCacheStats;
begin
  Result.Hits   := TInterlocked.Read(FHits);
  Result.Misses := TInterlocked.Read(FMisses);
end;

{ ---- Container-kind detection ---- }

function ClassContainerKind(AType: TRttiType): TTomlContainerKind;
var
  N: string;
begin
  if AType = nil then Exit(tckPlainClass);
  N := AType.Name;
  if N.StartsWith('TObjectList<')       then Exit(tckObjectList);
  if N.StartsWith('TList<')             then Exit(tckList);
  if N.StartsWith('TObjectDictionary<') then Exit(tckObjectDictionary);
  if N.StartsWith('TDictionary<')       then Exit(tckDictionary);
  Result := tckPlainClass;
end;

function IsTomlInlineRequested(const AMember: TTomlMemberDescriptor): Boolean;
begin
  Result := TTomlAttr.Find<TomlInlineAttribute>(AMember.Attributes) <> nil;
end;

function IsNullableType(ATypeInfo: PTypeInfo): Boolean;
var
  Ctx:   TRttiContext;
  RType: TRttiType;
begin
  // Nullable<T> is a custom managed record (tkMRecord) since v1.4.4
  if (ATypeInfo = nil) or not (ATypeInfo^.Kind in [tkRecord, tkMRecord]) then Exit(False);
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    Result := (RType <> nil) and RType.Name.StartsWith('Nullable<');
  finally
    Ctx.Free;
  end;
end;

{ ---- Serializer resolution ---- }

function ClassDistance(AChild, AAncestor: TClass): Integer;
var
  C: TClass;
begin
  if AChild = AAncestor then Exit(0);
  Result := 0;
  C := AChild;
  while C <> nil do
  begin
    if C = AAncestor then Exit(Result);
    C := C.ClassParent;
    Inc(Result);
  end;
  Result := -1;
end;

function ResolveCustomSerializer(ATypeInfo: PTypeInfo;
  const AMemberAttrs: TArray<TCustomAttribute>;
  AConfig: ITomlMapperConfig;
  ADirection: Char): TTomlSerializerResolution;
var
  Ctx:        TRttiContext;
  RType:      TRttiType;
  MemSer:     TomlSerializeAttribute;
  MemDeser:   TomlDeserializeAttribute;
  ClsSer:     TomlSerializeAttribute;
  ClsDeser:   TomlDeserializeAttribute;
  Registered: TArray<TClass>;
  SerClass:   TClass;
  CustSer:    TTomlCustomSerializerClass;
  BestSer:    TTomlCustomSerializerClass;
  BestDist:   Integer;
  Dist:       Integer;
  TargetCls:  TClass;
begin
  Result.SerializerClass := nil;
  Result.Source := tsrNone;

  // Step 1: member-level attribute
  if ADirection = 'W' then
  begin
    MemSer := TTomlAttr.Find<TomlSerializeAttribute>(AMemberAttrs);
    if (MemSer <> nil) and (MemSer.SerializerClass <> nil)
       and MemSer.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
    begin
      Result.SerializerClass := TTomlCustomSerializerClass(MemSer.SerializerClass);
      Result.Source := tsrMemberAttribute;
      Exit;
    end;
  end
  else
  begin
    MemDeser := TTomlAttr.Find<TomlDeserializeAttribute>(AMemberAttrs);
    if (MemDeser <> nil) and (MemDeser.SerializerClass <> nil)
       and MemDeser.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
    begin
      Result.SerializerClass := TTomlCustomSerializerClass(MemDeser.SerializerClass);
      Result.Source := tsrMemberAttribute;
      Exit;
    end;
  end;

  // Step 2: class-level attribute on the declared type
  Ctx := TRttiContext.Create;
  try
    RType := Ctx.GetType(ATypeInfo);
    if RType <> nil then
    begin
      if ADirection = 'W' then
      begin
        ClsSer := TTomlAttr.Find<TomlSerializeAttribute>(RType);
        if (ClsSer <> nil) and (ClsSer.SerializerClass <> nil)
           and ClsSer.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
        begin
          Result.SerializerClass := TTomlCustomSerializerClass(ClsSer.SerializerClass);
          Result.Source := tsrClassAttribute;
          Exit;
        end;
      end
      else
      begin
        ClsDeser := TTomlAttr.Find<TomlDeserializeAttribute>(RType);
        if (ClsDeser <> nil) and (ClsDeser.SerializerClass <> nil)
           and ClsDeser.SerializerClass.InheritsFrom(TTomlCustomSerializer) then
        begin
          Result.SerializerClass := TTomlCustomSerializerClass(ClsDeser.SerializerClass);
          Result.Source := tsrClassAttribute;
          Exit;
        end;
      end;
    end;
  finally
    Ctx.Free;
  end;

  // Step 3: registry by CanHandle, picking nearest class-distance for class types
  if AConfig = nil then Exit;
  Registered := AConfig.GetSerializers;
  BestSer  := nil;
  BestDist := MaxInt;
  for SerClass in Registered do
  begin
    if (SerClass = nil) or not SerClass.InheritsFrom(TTomlCustomSerializer) then Continue;
    CustSer := TTomlCustomSerializerClass(SerClass);
    if not CustSer.CanHandle(ATypeInfo) then Continue;

    Dist := 0;
    if ATypeInfo^.Kind = tkClass then
    begin
      TargetCls := GetTypeData(ATypeInfo)^.ClassType;
      if CustSer.GetTargetInfo <> nil then
        Dist := ClassDistance(TargetCls, GetTypeData(CustSer.GetTargetInfo)^.ClassType);
      if Dist < 0 then Dist := MaxInt - 1;
    end;

    if Dist < BestDist then
    begin
      BestSer  := CustSer;
      BestDist := Dist;
    end;
  end;
  if BestSer <> nil then
  begin
    Result.SerializerClass := BestSer;
    Result.Source := tsrRegistry;
  end;
end;

end.
