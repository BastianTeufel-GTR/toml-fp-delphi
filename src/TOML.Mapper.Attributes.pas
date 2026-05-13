{*******************************************************************************
  Unit Name: TOML.Mapper.Attributes
  Purpose:   Every attribute class used by the TOML object mapper. Pure
             declarations - no logic. See docs/superpowers/specs/
             2026-05-13-toml-object-mapper-design.md section 4 for semantics.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Mapper.Attributes;

interface

uses
  System.Rtti,
  TOML.Mapper.Types;

type
  { ---- Core member targeting ---- }

  /// <summary>Rename a member in the TOML output: [TomlProperty('display-name')].</summary>
  TomlPropertyAttribute = class(TCustomAttribute)
  private
    FName: string;
  public
    constructor Create(const AName: string);
    property Name: string read FName;
  end;

  /// <summary>Skip this member entirely on read and write.</summary>
  TomlIgnoreAttribute = class(TCustomAttribute);

  /// <summary>Include policy override: [TomlInclude(timAlways)].</summary>
  TomlIncludeAttribute = class(TCustomAttribute)
  private
    FMode: TTomlIncludeMode;
  public
    constructor Create(AMode: TTomlIncludeMode);
    property Mode: TTomlIncludeMode read FMode;
  end;

  /// <summary>Per-class members-set override.</summary>
  TomlMembersSetAttribute = class(TCustomAttribute)
  private
    FValue: TTomlMembersSet;
  public
    constructor Create(AValue: TTomlMembersSet);
    property Value: TTomlMembersSet read FValue;
  end;

  /// <summary>Per-class visibility override.</summary>
  TomlVisibilityAttribute = class(TCustomAttribute)
  private
    FValue: TTomlVisibility;
  public
    constructor Create(AValue: TTomlVisibility);
    property Value: TTomlVisibility read FValue;
  end;

  { ---- Naming ---- }

  /// <summary>Per-class casing override.</summary>
  TomlNamingAttribute = class(TCustomAttribute)
  private
    FCase: TTomlMemberCase;
  public
    constructor Create(ACase: TTomlMemberCase);
    property &Case: TTomlMemberCase read FCase;
  end;

  { ---- TOML-shape control ---- }

  /// <summary>Force a sub-table or array-of-table into inline form.</summary>
  TomlInlineAttribute = class(TCustomAttribute);

  /// <summary>Force a string member to multiline-basic or literal style.</summary>
  TomlMultilineAttribute = class(TCustomAttribute)
  private
    FStyle: TTomlMultilineStyle;
  public
    constructor Create(AStyle: TTomlMultilineStyle);
    property Style: TTomlMultilineStyle read FStyle;
  end;

  /// <summary>Emit a # comment line before this member or table header.</summary>
  TomlCommentAttribute = class(TCustomAttribute)
  private
    FText: string;
  public
    constructor Create(const AText: string);
    property Text: string read FText;
  end;

  /// <summary>Place a flat property into a specific dotted-path table.</summary>
  TomlSectionAttribute = class(TCustomAttribute)
  private
    FPath: string;
  public
    constructor Create(const APath: string);
    property Path: string read FPath;
  end;

  { ---- Datetime variants ---- }

  TomlDateOnlyAttribute        = class(TCustomAttribute);
  TomlTimeOnlyAttribute        = class(TCustomAttribute);
  TomlLocalDateTimeAttribute   = class(TCustomAttribute);
  TomlOffsetDateTimeAttribute  = class(TCustomAttribute);

  { ---- Enums and numbers ---- }

  /// <summary>Override identifier names for enum members.</summary>
  TomlEnumNamesAttribute = class(TCustomAttribute)
  private
    FNames: string;
  public
    constructor Create(const ANames: string);
    property Names: string read FNames;
  end;

  /// <summary>Emit enum as integer instead of string.</summary>
  TomlEnumAsIntAttribute = class(TCustomAttribute);

  /// <summary>Integer literal style.</summary>
  TomlFormatAttribute = class(TCustomAttribute)
  private
    FFormat: TTomlIntFormat;
  public
    constructor Create(AFormat: TTomlIntFormat);
    property Format: TTomlIntFormat read FFormat;
  end;

  { ---- Construction and polymorphism ---- }

  TomlAutoCreateAttribute = class(TCustomAttribute)
  private
    FValue: Boolean;
  public
    constructor Create(AValue: Boolean);
    property Value: Boolean read FValue;
  end;

  /// <summary>Build instance via a TTomlFactory. Class declared in later phase;
  ///   stored as TClass here to avoid a forward dependency.</summary>
  TomlFactoryAttribute = class(TCustomAttribute)
  private
    FFactoryClass: TClass;
  public
    constructor Create(AFactoryClass: TClass);
    property FactoryClass: TClass read FFactoryClass;
  end;

  /// <summary>Factory for items inside a TObjectList&lt;TBase&gt;.</summary>
  TomlItemFactoryAttribute = class(TCustomAttribute)
  private
    FFactoryClass: TClass;
  public
    constructor Create(AFactoryClass: TClass);
    property FactoryClass: TClass read FFactoryClass;
  end;

  /// <summary>Mark a constructor as the deserialization entry point.</summary>
  TomlCreatorAttribute = class(TCustomAttribute);

  /// <summary>Map a constructor parameter to a TOML key.</summary>
  TomlInjectAttribute = class(TCustomAttribute)
  private
    FKey: string;
  public
    constructor Create(const AKey: string);
    property Key: string read FKey;
  end;

  /// <summary>Mark a method as the deserialization setter for a TOML key.</summary>
  TomlSetterAttribute = class(TCustomAttribute);
  /// <summary>Mark a method as the serialization getter for a TOML key.</summary>
  TomlGetterAttribute = class(TCustomAttribute);

  { ---- Custom (de)serialization hooks ---- }

  /// <summary>Use a custom serializer when writing this member.</summary>
  TomlSerializeAttribute = class(TCustomAttribute)
  private
    FSerializerClass: TClass;
  public
    constructor Create(ASerializerClass: TClass);
    property SerializerClass: TClass read FSerializerClass;
  end;

  /// <summary>Use a custom serializer when reading this member.</summary>
  TomlDeserializeAttribute = class(TCustomAttribute)
  private
    FSerializerClass: TClass;
  public
    constructor Create(ASerializerClass: TClass);
    property SerializerClass: TClass read FSerializerClass;
  end;

implementation

constructor TomlPropertyAttribute.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
end;

constructor TomlIncludeAttribute.Create(AMode: TTomlIncludeMode);
begin
  inherited Create;
  FMode := AMode;
end;

constructor TomlMembersSetAttribute.Create(AValue: TTomlMembersSet);
begin
  inherited Create;
  FValue := AValue;
end;

constructor TomlVisibilityAttribute.Create(AValue: TTomlVisibility);
begin
  inherited Create;
  FValue := AValue;
end;

constructor TomlNamingAttribute.Create(ACase: TTomlMemberCase);
begin
  inherited Create;
  FCase := ACase;
end;

constructor TomlMultilineAttribute.Create(AStyle: TTomlMultilineStyle);
begin
  inherited Create;
  FStyle := AStyle;
end;

constructor TomlCommentAttribute.Create(const AText: string);
begin
  inherited Create;
  FText := AText;
end;

constructor TomlSectionAttribute.Create(const APath: string);
begin
  inherited Create;
  FPath := APath;
end;

constructor TomlEnumNamesAttribute.Create(const ANames: string);
begin
  inherited Create;
  FNames := ANames;
end;

constructor TomlFormatAttribute.Create(AFormat: TTomlIntFormat);
begin
  inherited Create;
  FFormat := AFormat;
end;

constructor TomlAutoCreateAttribute.Create(AValue: Boolean);
begin
  inherited Create;
  FValue := AValue;
end;

constructor TomlFactoryAttribute.Create(AFactoryClass: TClass);
begin
  inherited Create;
  FFactoryClass := AFactoryClass;
end;

constructor TomlItemFactoryAttribute.Create(AFactoryClass: TClass);
begin
  inherited Create;
  FFactoryClass := AFactoryClass;
end;

constructor TomlInjectAttribute.Create(const AKey: string);
begin
  inherited Create;
  FKey := AKey;
end;

constructor TomlSerializeAttribute.Create(ASerializerClass: TClass);
begin
  inherited Create;
  FSerializerClass := ASerializerClass;
end;

constructor TomlDeserializeAttribute.Create(ASerializerClass: TClass);
begin
  inherited Create;
  FSerializerClass := ASerializerClass;
end;

end.
