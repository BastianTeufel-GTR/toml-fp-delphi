{*******************************************************************************
  Unit Name: TOML.Mapper.Reader.Containers
  Purpose:   Container-shape readers (class, record, dictionary, list, array)
             extracted from TOML.Mapper.Reader to keep that unit under the
             1200-line soft limit. Methods here all receive a TTomlReader
             reference and operate on its FAutoCreated rollback list, FConfig,
             and FErrors collector.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Reader.Containers;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.Rtti,
  System.TypInfo,
  TOML.Types,
  TOML.Mapper.Types,
  TOML.Mapper.Attributes,
  TOML.Mapper.RTTI,
  TOML.Mapper.Config;

type
  /// <summary>Helper holding the six container-shape readers extracted from
  ///   TOML.Mapper.Reader. Each class method receives the owning TTomlReader
  ///   (typed as TObject here to avoid a circular interface-section uses
  ///   dependency) and calls back into it via the reader's protected helpers.
  ///   The implementation section casts AReader to TTomlReader.</summary>
  TTomlContainerReader = class
  public
    class function ReadClassValue(AReader: TObject; AToml: TTOMLValue;
      ATarget: TRttiType; const AMember: TTomlMemberDescriptor;
      AConfig: ITomlMapperConfig; AInstance: TObject;
      const APath: string): TValue; static;

    class function ReadObjectListValue(AReader: TObject; AToml: TTOMLValue;
      ATarget: TRttiType; const AMember: TTomlMemberDescriptor;
      AConfig: ITomlMapperConfig; AInstance: TObject;
      const APath: string): TValue; static;

    class function ReadClassArrayValue(AReader: TObject; AToml: TTOMLValue;
      ATarget: TRttiType; const AMember: TTomlMemberDescriptor;
      AConfig: ITomlMapperConfig; const APath: string): TValue; static;

    class function ReadRecordValue(AReader: TObject; AToml: TTOMLValue;
      ATarget: TRttiType; AConfig: ITomlMapperConfig;
      const APath: string): TValue; static;

    class function ReadRecordArrayValue(AReader: TObject; AToml: TTOMLValue;
      ATarget: TRttiType; AConfig: ITomlMapperConfig;
      const APath: string): TValue; static;

    class function ReadDictionaryValue(AReader: TObject; AToml: TTOMLValue;
      ATarget: TRttiType; const AMember: TTomlMemberDescriptor;
      AConfig: ITomlMapperConfig; AInstance: TObject;
      const APath: string): TValue; static;
  end;

implementation

uses
  TOML.Mapper.Reader;

type
  /// <summary>"Cracker" descendant used solely to expose the protected members
  ///   of TTomlReader to TTomlContainerReader. Required because Delphi's
  ///   protected visibility is enforced across units except for descendants.
  ///   Inside this unit we cast AReader to TReaderAccess to reach the
  ///   protected fields and helpers.</summary>
  TReaderAccess = class(TTomlReader);

{ TTomlContainerReader }

class function TTomlContainerReader.ReadRecordValue(AReader: TObject;
  AToml: TTOMLValue; ATarget: TRttiType; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  Reader:     TReaderAccess;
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
  Reader := TReaderAccess(AReader);
  if not (AToml is TTOMLTable) then
    raise ETomlMapperException.Create(
      'Expected TOML table for record at ' + APath, APath);
  ChildTable := TTOMLTable(AToml);
  TValue.Make(nil, ATarget.Handle, RecVal);
  Buf  := RecVal.GetReferenceToRawData;
  Opts := Reader.OptionsFromConfig(AConfig);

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

    FldVal := Reader.ReadMemberValue(Sub, Field.FieldType, Desc, AConfig,
                                     APath + '.' + Key);
    Field.SetValue(Buf, FldVal);
  end;
  Result := RecVal;
end;

class function TTomlContainerReader.ReadClassValue(AReader: TObject;
  AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor;
  AConfig: ITomlMapperConfig; AInstance: TObject;
  const APath: string): TValue;
var
  Reader:      TReaderAccess;
  ChildTable:  TTOMLTable;
  Existing:    TValue;
  ChildObj:    TObject;
  InstClass:   TClass;
  FactoryAttr: TomlFactoryAttribute;
  Factory:     TTomlFactory;
begin
  Reader := TReaderAccess(AReader);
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
      Factory  := TReaderAccess.GetFactoryInstance(
                    TTomlFactoryClass(FactoryAttr.FactoryClass));
      ChildObj := Factory.Build(ATarget, AToml);
      if ChildObj = nil then
        raise ETomlMapperException.Create(
          'Factory ' + FactoryAttr.FactoryClass.ClassName +
          ' returned nil for "' + AMember.RawName + '"', APath);
      if Reader.FAutoCreated <> nil then
        Reader.FAutoCreated.Add(ChildObj);
    end
    else
    begin
      if not AConfig.GetAutoCreate then
        raise ETomlMapperException.Create(
          'Nested class member "' + AMember.RawName +
          '" is nil and AutoCreate is False', APath);
      InstClass := TRttiInstanceType(ATarget).MetaclassType;
      ChildObj  := Reader.CreateAutoInstance(InstClass);
    end;
  end;

  Reader.PopulateObject(ChildObj, ChildTable, AConfig, Reader.FCache);
  Result := TValue.From<TObject>(ChildObj);
end;

class function TTomlContainerReader.ReadClassArrayValue(AReader: TObject;
  AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
var
  Reader:          TReaderAccess;
  Src:             TTOMLArray;
  ElemRT:          TRttiType;
  ElemClass:       TClass;
  Elems:           array of TValue;
  I:               Integer;
  Obj:             TObject;
  ItemTab:         TTOMLValue;
  ItemFactoryAttr: TomlItemFactoryAttribute;
  Factory:         TTomlFactory;
begin
  Reader := TReaderAccess(AReader);
  if not (AToml is TTOMLArray) then
    raise ETomlMapperException.Create('Expected array at ' + APath, APath);
  Src       := TTOMLArray(AToml);
  ElemRT    := TRttiDynamicArrayType(ATarget).ElementType;
  ElemClass := TRttiInstanceType(ElemRT).MetaclassType;

  ItemFactoryAttr := TTomlAttr.Find<TomlItemFactoryAttribute>(AMember.Attributes);
  if (ItemFactoryAttr <> nil) and (ItemFactoryAttr.FactoryClass <> nil) and
     ItemFactoryAttr.FactoryClass.InheritsFrom(TTomlFactory) then
    Factory := TReaderAccess.GetFactoryInstance(
                 TTomlFactoryClass(ItemFactoryAttr.FactoryClass))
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
      if Reader.FAutoCreated <> nil then
        Reader.FAutoCreated.Add(Obj);
    end
    else
      Obj := Reader.CreateAutoInstance(ElemClass);
    Reader.PopulateObject(Obj, TTOMLTable(ItemTab), AConfig, Reader.FCache);
    Elems[I] := TValue.From<TObject>(Obj);
  end;
  Result := TValue.FromArray(ATarget.Handle, Elems);
  if AMember.RawName = '' then ;
end;

class function TTomlContainerReader.ReadRecordArrayValue(AReader: TObject;
  AToml: TTOMLValue; ATarget: TRttiType; AConfig: ITomlMapperConfig;
  const APath: string): TValue;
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
    Elems[I] := ReadRecordValue(AReader, Src.Items[I], ElemRT, AConfig,
                                APath + '[' + IntToStr(I) + ']');
  Result := TValue.FromArray(ATarget.Handle, Elems);
end;

class function TTomlContainerReader.ReadObjectListValue(AReader: TObject;
  AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  AInstance: TObject; const APath: string): TValue;
var
  Reader:          TReaderAccess;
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
  Reader := TReaderAccess(AReader);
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
    Factory := TReaderAccess.GetFactoryInstance(
                 TTomlFactoryClass(ItemFactoryAttr.FactoryClass))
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
        if Reader.FAutoCreated <> nil then
          Reader.FAutoCreated.Add(Obj);
      end
      else
        Obj := Reader.CreateAutoInstance(ItemKind);
      Reader.PopulateObject(Obj, TTOMLTable(ItemTab), AConfig, Reader.FCache);
      AddM.Invoke(ListObj, [Obj]);
      // If the list owns its items, remove from rollback tracker to avoid
      // double-free if a subsequent member/item raises.
      if Reader.ListOwnsObjects(ListObj) and (Reader.FAutoCreated <> nil) then
      begin
        Idx := Reader.FAutoCreated.IndexOf(Obj);
        if Idx >= 0 then
          Reader.FAutoCreated.Delete(Idx);
      end;
    end;
  finally
    Ctx.Free;
  end;
  Result := TValue.From<TObject>(ListObj);
end;

class function TTomlContainerReader.ReadDictionaryValue(AReader: TObject;
  AToml: TTOMLValue; ATarget: TRttiType;
  const AMember: TTomlMemberDescriptor; AConfig: ITomlMapperConfig;
  AInstance: TObject; const APath: string): TValue;
var
  Reader:    TReaderAccess;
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
  Reader := TReaderAccess(AReader);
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
      ValTValue := Reader.ReadMemberValue(KV.Value, ValueRT, Desc, AConfig,
                                          APath + '.' + KV.Key);
      AddM.Invoke(DictObj, [KV.Key, ValTValue]);
      { Mirror list approach: if the dict owns values, remove from rollback
        tracker after a successful Add to avoid double-free on doOwnsValues. }
      if Reader.DictOwnsValues(DictObj) and ValTValue.IsObject and
         (Reader.FAutoCreated <> nil) then
      begin
        Idx := Reader.FAutoCreated.IndexOf(ValTValue.AsObject);
        if Idx >= 0 then
          Reader.FAutoCreated.Delete(Idx);
      end;
    end;
  finally
    Ctx.Free;
  end;
  Result := TValue.From<TObject>(DictObj);
end;

end.
