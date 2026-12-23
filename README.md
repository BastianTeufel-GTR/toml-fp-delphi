# TOML Parser for Delphi / Free Pascal

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Delphi 12](https://img.shields.io/badge/Delphi-12-red.svg)](https://www.embarcadero.com/products/delphi)
[![Free Pascal](https://img.shields.io/badge/Free%20Pascal-3.2.2-blue.svg)](https://www.freepascal.org/)
[![TOML](https://img.shields.io/badge/TOML-1.0.0-green.svg)](https://toml.io/)
[![Version](https://img.shields.io/badge/Version-1.4.3-blueviolet.svg)]()

A robust [TOML (Tom's Obvious, Minimal Language)](https://toml.io/) parser and serializer for Delphi and Free Pascal, fully compliant with the TOML v1.0.0 specification.

> [!NOTE]
> Primary development and testing targets **Delphi 12 (Win64)**. Free Pascal / Lazarus compatibility is maintained via compiler conditionals but is not actively tested at this time.

> [!NOTE]
>
> Our extensive test suite ensures that TOML-FP adheres to the TOML v1.0.0 specification, covering all essential data types, structures, and edge cases. The Delphi DUnitX test suite covers nested key compliance, array-of-tables serialization, comment round-trip preservation, multiline string handling, and round-trip correctness.

## Table of Contents

- [TOML Parser for Free Pascal](#toml-parser-for-free-pascal)
  - [Table of Contents](#table-of-contents)
  - [Overview](#overview)
  - [Features](#features)
  - [To Do / In Progress](#to-do--in-progress)
  - [Requirements](#requirements)
  - [Installation](#installation)
    - [Steps](#steps)
  - [Quick Start](#quick-start)
    - [Basic Usage](#basic-usage)
    - [File encoding](#file-encoding)
    - [Writing TOML Files](#writing-toml-files)
  - [Object Mapper](#object-mapper)
    - [Quick start](#quick-start-1)
    - [Supported member types](#supported-member-types)
    - [Attribute reference](#attribute-reference)
    - [Configuration](#configuration)
    - [Error handling](#error-handling)
    - [Working example](#working-example)
  - [Documentation](#documentation)
    - [Common Use Cases](#common-use-cases)
      - [Working with Arrays](#working-with-arrays)
      - [Nested Tables](#nested-tables)
      - [Working with Comments](#working-with-comments)
      - [Hierarchical Paths vs Literal Dotted Keys](#hierarchical-paths-vs-literal-dotted-keys)
      - [Serializing Complex Structures](#serializing-complex-structures)
    - [Memory Management](#memory-management)
      - [Creating Tables](#creating-tables)
      - [Adding Nested Tables or Values](#adding-nested-tables-or-values)
      - [Freeing Tables:](#freeing-tables)
      - [Avoid Explicitly Freeing Nested Objects:](#avoid-explicitly-freeing-nested-objects)
  - [API Reference](#api-reference)
    - [Types](#types)
    - [Helper Functions for Creating TOML Values](#helper-functions-for-creating-toml-values)
    - [Parsing Functions](#parsing-functions)
    - [Serialization Functions](#serialization-functions)
  - [Testing](#testing)
    - [Test Coverage Overview](#test-coverage-overview)
    - [Sample Test Output](#sample-test-output)
  - [Examples](#examples)
  - [Contributing](#contributing)
  - [License](#license)
  - [Acknowledgments](#acknowledgments)



## Overview

TOML-FP provides a complete solution for working with TOML configuration files in Free Pascal / Delphi applications. Whether you need to read configuration files or generate them, TOML-FP offers an intuitive API with comprehensive type support and robust error handling.

## Features

- **Full TOML v1.0.0 Compliance:** Supports all TOML data types and structures, including nested arrays of tables (`[[fruits.varieties]]`), sub-tables within array elements (`[fruits.physical]`), and dotted keys in key-value pairs (`physical.color = "red"`)
- **Comment Preservation:** Full round-trip comment support — standalone comments and inline comments are captured during parsing, stored in the AST, and reproduced during serialization
- **Multiline String Support:** Round-trip preservation of multiline basic strings (`"""..."""`), multiline literal strings (`'''...'''`), and literal strings (`'...'`), including the TOML v1.0.0 line-ending backslash feature
- **Type-Safe API:** Strong typing with compile-time checks
- **Memory Management:** Automatic cleanup with proper object lifecycle management
- **Error Handling:** Detailed error messages and exception handling
- **Serialization:** Convert Pascal objects to TOML and back with correct full-path headers for nested structures
- **Object Mapper:** RTTI-driven mapping between Delphi objects and TOML — supports scalars, nested objects, lists/arrays, dictionaries, `Nullable<T>`, `Variant`, and pluggable custom serializers/factories. See [Object Mapper](#object-mapper).
- **Implicit Table Merging:** Dotted keys with shared prefixes automatically merge into the correct table hierarchy
- **Documentation:** Comprehensive examples and API documentation
- **Test Suite:** DUnitX test suite for Delphi 12 (373 tests, including the object mapper) plus fpcunit suite for Free Pascal

## To Do / In Progress

- [ ] Comment preservation for table headers, end-of-file comments, and comments inside multiline arrays
- [ ] More tests for error handling: Robust testing of invalid inputs and ensuring appropriate error messages or handling mechanisms
- [ ] Performance optimization for large TOML files
- [ ] Additional examples for common use cases
- [ ] Future mapper enhancements:
  - [ ] `[TomlCreator]` / `[TomlInject]` for constructor-based deserialization
  - [ ] `[TomlSetter]` / `[TomlGetter]` for method-based property access
  - [ ] `[TomlSection]` for explicit section-name overrides on nested classes
  - [ ] Schema generation from annotated classes

## Requirements

- **Delphi 12** (primary, tested on Win64) or
- Free Pascal Compiler 3.2.2 or later with Lazarus IDE 4.0

## Installation


### Steps

1. Clone the repository:
   
   ```bash
   git clone https://github.com/BastianTeufel-GTR/toml-fp-delphi.git
   ```

2. Add to your project:
   - Copy the `src` directory to your project.
   - Add the `src` directory to your project's unit search path.
   - Add the main `TOML` unit to your `uses` clause:
     ```pascal
     uses
       TOML; 
     ```
   - For direct access to specific types like `TTOMLValueType` or if you prefer explicit qualification, you might also include `TOML.Types`:
     ```pascal
     uses
       TOML, TOML.Types; // If needing TTOMLValueType, etc.
     ```
     However, for most common operations (parsing, serializing, using helper functions like `TOMLTable`), `uses TOML;` is sufficient.

## Quick Start

### Basic Usage

```pascal
program BasicParseTOML;

{$mode objfpc}{$H+}{$J-}

uses
  TOML;

var
  Config: TTOMLTable;
  RevisionValue, ProjectValue, ProjectName: TTOMLValue;
  ProjectTable: TTOMLTable;

begin
  // Parse TOML from file
  Config := ParseTOMLFromFile('config.toml');
  try

    // Access a string value
    if (Config.TryGetValue('revision', RevisionValue)) then
      WriteLn('The value of ''revision'' is ', RevisionValue.AsString);

    // Access nested values safely
    if Config.TryGetValue('project', ProjectValue) and
      (ProjectValue is TTOMLTable) then
    begin
      ProjectTable := TTOMLTable(ProjectValue);
      if ProjectTable.TryGetValue('name', ProjectName) then
        WriteLn('Project Name: ', ProjectName.AsString)
      else
        WriteLn('Project name not found');
    end
    else
      WriteLn('Project configuration not found');
  finally
    Config.Free;
  end;
end.
```

Example `config.toml`:

```toml
# config.toml

revision = "1.2.1af"

[project]
name = "My Amazing Project"
version = "1.0.0"
```

### File encoding

`ParseTOMLFromFile` reads UTF-8 with or without byte order mark, UTF-16 LE and BE with byte order mark, and Windows-1252 (ANSI) files. It checks the byte order mark first, then whether the bytes are valid UTF-8, and falls back to Windows-1252. The result is the same on every platform and does not depend on the system code page.

`SerializeTOMLToFile` writes UTF-8 without byte order mark, as the TOML specification requires. Loading an ANSI file and saving it again converts it to UTF-8.


### Writing TOML Files
```pascal
program BasicSerializeTOML;

{$mode objfpc}{$H+}{$J-}

uses
  TOML;

var
  Config: TTOMLTable;
  Database: TTOMLTable;
begin
  Config := TOMLTable;
  try
    Database := TOMLTable;
    Database.Add('host', TOMLString('localhost'));
    Database.Add('port', TOMLInteger(5432));
    Config.Add('database', Database);

    if SerializeTOMLToFile(Config, 'config.toml') then
      WriteLn('Configuration saved successfully')
    else
      WriteLn('Error saving configuration');
  finally
    Config.Free;
  end.
end.
```

## Object Mapper

The `TTomlMapper` class converts Delphi objects to TOML and back using RTTI. No glue code per type — declare your classes, then call one function.

> [!IMPORTANT]
> The object mapper is **Delphi-only**. It relies on Delphi's extended RTTI, generic constraints, and `Variant`/`Nullable<T>` semantics that are not portable to Free Pascal. The core parser and serializer (`TOML`, `TOML.Types`, `TOML.Parser`, `TOML.Serializer`) remain compatible with both compilers — only the units under `TOML.Mapper.*` require Delphi 12.

### Quick start

```pascal
uses
  System.Generics.Collections,
  TOML.Mapper,
  TOML.Mapper.Config;

type
  TServer = class
  public
    Host: string;
    Port: Integer;
  end;

  TAppConfig = class
  public
    Name:    string;
    Servers: TObjectList<TServer>;
    constructor Create;
    destructor Destroy; override;
  end;

constructor TAppConfig.Create;
begin
  inherited;
  Servers := TObjectList<TServer>.Create(True);
end;

destructor TAppConfig.Destroy;
begin
  Servers.Free;
  inherited;
end;

var
  Cfg:  TAppConfig;
  Echo: TAppConfig;
  Toml: string;
begin
  Cfg := TAppConfig.Create;
  try
    Cfg.Name := 'demo';
    // populate Cfg.Servers …
    Toml := TTomlMapper.ObjectToTomlString(Cfg);
    Echo := TTomlMapper.TomlToObject<TAppConfig>(Toml);
    try
      // use Echo …
    finally
      Echo.Free;
    end;
  finally
    Cfg.Free;
  end;
end;
```

> [!NOTE]
> The default member-name casing is **snake_case** (`tmcSnake`). Pass `TTomlMapperConfig.Pascal` to preserve member names as-is, or build a custom `ITomlMapperConfig` with the strategy you need.

> [!NOTE]
> Nested class members (e.g. `Database: TDatabase`) and list members (e.g. `Servers: TObjectList<TServer>`) must be allocated by the destination class's own constructor. `TomlToObject<T>` calls the parameterless constructor on the root only.

### Supported member types

| Pascal type | TOML kind |
|---|---|
| `Integer`, `Int64` | integer |
| `Double`, `Single`, `Extended` | float |
| `string`, `WideString`, `UnicodeString` | string |
| `Boolean` | boolean |
| `TDateTime` | datetime (style configurable via `[TomlDateTime]`) |
| Class types | inline or `[section]` table |
| Records | inline table |
| `TObjectList<T>` | array of tables |
| `TArray<T>` for primitive T | inline array |
| `TDictionary<string, T>` | table |
| `Nullable<T>` (`TOML.Mapper.Nullables`) | omitted when null, otherwise the inner value |
| `Variant` | dispatched on `TVarData.VType` |
| `TBytes` | base64 string (built-in `TTomlBytesSerializer`) |
| `TGUID` | string (built-in `TTomlGuidSerializer`) |
| `TStrings`/`TStringList` | array of strings (built-in `TTomlStringListSerializer`) |

### Attribute reference

| Attribute | Purpose |
|---|---|
| `[TomlKey('alias')]` | Override the TOML key for one member |
| `[TomlIgnore]` | Skip a member in both directions |
| `[TomlInclude(timNotEmpty)]` | Omit empty / zero-default values from output |
| `[TomlInline]` | Force inline-table emission for a nested class/record |
| `[TomlFormat(tifHex)]` | Integer literal style (`tifDecimal`, `tifHex`, `tifOct`, `tifBin`, `tifUnderscore`) |
| `[TomlMultiline(tmsBasic)]` | Force multi-line basic / literal string style |
| `[TomlDateTime(tdkLocalDate)]` | TOML datetime variant for a `TDateTime` member |
| `[TomlSerializer(TMySer)]` | Custom serializer for the member's type |
| `[TomlFactory(TMyFactory)]` | Factory for an interface- or class-typed polymorphic member |
| `[TomlItemFactory(TMyFactory)]` | Factory for elements of a `TObjectList<T>` |

### Configuration

`TTomlMapperConfig` controls casing, member visibility, error handling, and registered serializers/factories. The default config auto-registers built-in serializers for `TGUID`, `TBytes`, `TStrings`, and pass-through `TTOMLValue`.

```pascal
uses TOML.Mapper.Config;

var
  Config: ITomlMapperConfig;
begin
  Config := TTomlMapperConfig.Default;
  Config.MemberCase := tmcSnake;       // default; tmcPascal / tmcCamel / tmcKebab / tmcScreamingSnake also available
  Config.ErrorMode  := temCollect;     // collect non-fatal errors instead of raising
  Config.RegisterSerializer(TMyTypeSerializer);
  Config.RegisterFactory(TMyPolymorphicFactory);
  TTomlMapper.ObjectToTomlString(Cfg, Config);
end;
```

Shorthand factories:

- `TTomlMapperConfig.Default` — snake_case keys, raise on error, bundled RTL serializers registered.
- `TTomlMapperConfig.Pascal` — same as Default but `MemberCase := tmcPascal`.

### Error handling

Two modes are available via `Config.ErrorMode`:

- **`temRaise` (default)** — raise `ETomlMapperException` whose `Path` carries a structured breadcrumb like `database.replicas[2].port`.
- **`temCollect`** — capture each per-member failure into an `ITomlMapperErrors` collector. The offending field is left at its zero-initialised default and processing continues. Retrieve the collector after the call:

```pascal
var
  Errs: ITomlMapperErrors;
  I:    Integer;
begin
  // … after TomlToObject<T> with temCollect …
  Errs := TTomlMapper.GetLastErrors;
  for I := 0 to Errs.Count - 1 do
    Writeln(Errs[I].Path, ': ', Errs[I].Message);
end;
```

### Working example

A runnable end-to-end console example lives in `examples/MapperDemo/`. Open `MapperDemo.dproj` in Delphi, build, and run from the project directory so `sample.toml` is found in the current directory.

## Documentation

### Common Use Cases

#### Working with Arrays
```pascal
var
  Config: TTOMLTable;
  Tags: TTOMLArray;
begin
  Config := TOMLTable;
  try
    Tags := TOMLArray;
    Tags.Add(TOMLString('pascal'));
    Tags.Add(TOMLString('toml'));
    Config.Add('tags', Tags);
    
    WriteLn(SerializeTOML(Config));
  finally
    Config.Free;
  end.
end.
```

#### Nested Tables
```pascal
var
  Config: TTOMLTable;
  Database, Server: TTOMLTable;
  SerializedTOML: string;
begin
  Config := TOMLTable;
  try
    Database := TOMLTable;
    Database.Add('host', TOMLString('localhost'));
    Database.Add('port', TOMLInteger(5432));
    
    Server := TOMLTable;
    Server.Add('database', Database); // Nest Database table under Server
    
    Config.Add('server', Server);     // Nest Server table under Config
    
    SerializedTOML := SerializeTOML(Config);
    WriteLn(SerializedTOML);
    // Expected output:
    // [server.database]
    // host = "localhost"
    // port = 5432
  finally
    Config.Free; // Frees Config, Server, and Database tables
  end.
end.
```

#### Working with Comments

TOML-FP preserves comments through parse-serialize round-trips and provides an API for adding comments programmatically.

```pascal
var
  Config: TTOMLTable;
  Resolution: TTOMLFloat;
begin
  Config := TOMLTable;
  try
    // Add standalone comments (appear on their own line before the next key)
    Config.AddComment('default STL resolution');
    Config.AddComment('this value is used for slicing a STL chipbreaker file');
    Config.AddComment('dimension in mm, smaller value = higher accuracy');

    // Add a value with an inline comment
    Resolution := TTOMLFloat.Create(0.5);
    Resolution.InlineComment := 'default value';
    Config.Add('stl_resolution', Resolution);

    WriteLn(SerializeTOML(Config));
  finally
    Config.Free;
  end;
end;
```

Output:
```toml
# default STL resolution
# this value is used for slicing a STL chipbreaker file
# dimension in mm, smaller value = higher accuracy
stl_resolution = 0.5 # default value
```

Comments in existing TOML files are automatically preserved when parsing and re-serializing:

```pascal
var
  Doc: TTOMLTable;
begin
  Doc := ParseTOMLFromFile('config.toml');
  try
    // Modify values — comments are preserved
    Doc.Items['stl_resolution'].Free;
    Doc.Add('stl_resolution', TTOMLFloat.Create(0.25));

    SerializeTOMLToFile(Doc, 'config.toml');
  finally
    Doc.Free;
  end;
end;
```

#### Hierarchical Paths vs Literal Dotted Keys

TOML-FP correctly handles the distinction between hierarchical paths and literal dotted keys as per the TOML specification:

1. **Hierarchical Table Paths**:
   ```pascal
   // This creates a nested hierarchy: [server.database]
   ServerTable := TOMLTable;
   DatabaseTable := TOMLTable;
   DatabaseTable.Add('port', TOMLInteger(5432));
   
   ServerTable.Add('database', DatabaseTable);
   Config.Add('server', ServerTable);
   ```
   Serializes to:
   ```toml
   [server.database]
   port = 5432
   ```

2. **Literal Dotted Keys**:
   ```pascal
   // This creates a literal dotted key: ["server.database"]
   LiteralTable := TOMLTable;
   LiteralTable.Add('port', TOMLInteger(5432));
   
   Config.Add('server.database', LiteralTable);
   ```
   Serializes to:
   ```toml
   ["server.database"]
   port = 5432
   ```

The serializer automatically determines whether to quote key components based on the TOML specification rules.

> [!TIP]  
> According to the TOML specification: "Quoted keys follow the exact same rules as either basic strings or literal strings and allow you to use a much broader set of key names. **Best practice is to use bare keys except when absolutely necessary.**"
>
> In practice, this means you should design your configuration to use hierarchical nesting with simple key names rather than relying on keys with dots or special characters.

#### Serializing Complex Structures
```pascal
program BasicSerializeTOML;

{$mode objfpc}{$H+}{$J-}

uses
  TOML, SysUtils;

var
  Config, ServerConfig: TTOMLTable;
  Ports: TTOMLArray;
  SerializedTOML: string;
begin
  Config := TOMLTable;
  try
    // Create a nested table
    ServerConfig := TOMLTable;
    ServerConfig.Add('host', TOMLString('127.0.0.1'));
    ServerConfig.Add('enabled', TOMLBoolean(True));

    // Create and populate an array
    Ports := TOMLArray;
    Ports.Add(TOMLInteger(80));
    Ports.Add(TOMLInteger(443));
    ServerConfig.Add('ports', Ports);

    // Add the server config to main config
    Config.Add('server', ServerConfig);

    // Add some basic metadata
    Config.Add('version', TOMLFloat(1.0));
    Config.Add('last_updated', TOMLDateTime(Now));

    // Serialize to TOML format
    SerializedTOML := SerializeTOML(Config);
    WriteLn('Generated TOML:');
    WriteLn(SerializedTOML);

    // Save to file
    if SerializeTOMLToFile(Config, 'config.toml') then
      WriteLn('Successfully saved to file')
    else
      WriteLn('Error saving to file');

  finally
    Config.Free;
  end.
end.
```

This will generate TOML like:
```toml
version = 1.0
last_updated = 2024-03-20T15:30:45Z

[server]
host = "127.0.0.1"
enabled = true
ports = [ 80, 443 ]
```

Note: All values are properly type-checked and memory-managed. The library ensures that:
- Each value has the correct TOML type
- Arrays maintain type consistency
- All objects are properly freed
- Type conversions are validated


### Memory Management

> [!NOTE]
>
> **Only free the top-level owner table** to avoid memory management issues.

- Proper memory management is essential to prevent memory leaks in your applications. TOML-FP follows a clear ownership hierarchy where parent tables own their nested tables and values. Here's how it works:

#### Creating Tables
- When you create a `TTOMLTable`, it acts as an owner for any nested tables or values you add to it.

#### Adding Nested Tables or Values
- Use the `Add` method to insert nested tables or values into a parent table.
- Example:

```pascal
var
  Config: TTOMLTable;
  Database: TTOMLTable;
begin
  Config := TOMLTable;
  Database := TOMLTable;
  Config.Add('database', Database);
  // ...
  Config.Free; // This frees all nested tables and values
end.
``` 

#### Freeing Tables:
- **Only free the top-level owner table**.
- Frees all nested tables and values automatically.
- Example:

```pascal
var
  Config: TTOMLTable;
begin
  Config := TOMLTable;
  // ... add nested tables and values ...
  Config.Free; // This frees all nested tables and values
end.
```

#### Avoid Explicitly Freeing Nested Objects:

- Do not manually free nested tables or values to prevent memory management issues.

## API Reference

### Types

- `TTOMLValue` - Base type for all TOML values (has `InlineComment` property)
- `TTOMLTable` - Represents a TOML table (has `AddComment`, `Body`, and `Items` properties)
- `TTOMLArray` - Represents a TOML array
- `TTOMLString` - Represents a TOML string value (has `Style` property for round-trip format preservation)
- `TTOMLInteger` - Represents a TOML integer value
- `TTOMLFloat` - Represents a TOML float value
- `TTOMLBoolean` - Represents a TOML boolean value
- `TTOMLDateTime` - Represents a TOML datetime value
- `TTOMLComment` - Represents a standalone comment line (has `Text` property)
- `TTOMLStringStyle` - Enum: `tssBasic`, `tssLiteral`, `tssMultilineBasic`, `tssMultilineLiteral`
- `TTOMLTableEntry` - Record with `Key` and `Value` fields, used in `TTOMLTable.Body`

### Helper Functions for Creating TOML Values

- `TOMLString`

```pascal
  function TOMLString(const AValue: string): TTOMLString;
```
Creates a TOML string value.

- `TOMLInteger`

```pascal
  function TOMLInteger(const AValue: Int64): TTOMLInteger;
```
Creates a TOML integer value.

- `TOMLFloat`

```pascal
  function TOMLFloat(const AValue: Double): TTOMLFloat;
```
Creates a TOML float value.

- `TOMLBoolean` 

```pascal
    function TOMLBoolean(const AValue: Boolean): TTOMLBoolean;
```
Creates a TOML boolean value.

- `TOMLDateTime`

```pascal
    function TOMLDateTime(const AValue: TDateTime): TTOMLDateTime;
```
Creates a TOML datetime value.

- `TOMLArray` 

```pascal
  function TOMLArray: TTOMLArray;
```
Creates a TOML array.

- `TOMLTable`

```pascal
  function TOMLTable: TTOMLTable;
```
Creates a TOML table.

- `TOMLComment`

```pascal
  function TOMLComment(const AText: string): TTOMLComment;
```
Creates a TOML comment value.

### Parsing Functions

- `ParseTOML`

```pascal
  function ParseTOML(const ATOML: string): TTOMLTable;
```
Parses a TOML-formatted string into a `TTOMLTable` object. Raises `ETOMLParserException` on error.

- `ParseTOMLFromFile`

```pascal
  function ParseTOMLFromFile(const AFileName: string): TTOMLTable;
```
Parses a TOML file into a `TTOMLTable` object. Reads the file content and then parses it. Raises `ETOMLParserException` on parsing errors or file system errors.

### Serialization Functions
- `SerializeTOML`

```pascal
  function SerializeTOML(const AValue: TTOMLValue): string;
```
Serializes a `TTOMLValue` (typically a `TTOMLTable` for a whole document) into a TOML-formatted string.

- `SerializeTOMLToFile`

```pascal
  function SerializeTOMLToFile(const AValue: TTOMLValue; const AFileName: string): Boolean;
```
Serializes a `TTOMLValue` and saves it to the specified file. Returns `True` on success, `False` on failure (e.g., file I/O error).

## Testing

The library includes a comprehensive test suite (59 fpcunit items + 373 DUnitX items, the latter covering both the core parser/serializer and the object mapper). 

To run the tests:

1. Open `tests/TestRunner.lpi` in Lazarus
2. Build and run the project

### Test Coverage Overview

See [Test-Coverage-Overview.md](docs/Test-Coverage-Overview.md) for details.

- Basic Types:
  - Strings, Integers, Floats, Booleans, DateTime
- Advanced Structures:
  - Multiline and Literal Strings
  - Homogeneous and Mixed-Type Arrays
  - Nested and Inline Tables
- Serialization:
  - Accurate conversion of Pascal objects to TOML format and vice versa
- Error Handling:
  - Robust tests for invalid inputs, duplicate keys, and other edge cases

### Sample Test Output

```bash
$ ./TestRunner.exe -a --format=plain
 Time:00.008 N:56 E:0 F:0 I:0
  TTOMLTestCase Time:00.008 N:56 E:0 F:0 I:0
    Test01_StringValue
    Test02_IntegerValue
    ...
    Test70_ComplexKeys

Number of run tests: 56
Number of errors:    0
Number of failures:  0

Heap dump by heaptrc unit of path\to\TestRunner.exe
2991 memory blocks allocated : 195551/208600
2991 memory blocks freed     : 195551/208600
0 unfreed memory blocks : 0
True heap size : 294912 (256 used in System startup)
True free heap : 294656
``` 

## Examples

Check out the `examples` directory and the test cases, `tests/TestCaseTOML.pas`, for more detailed usage examples:

- Basic Configuration Reading
- Writing Complex Data Structures
- Error Handling Patterns
- Integration Examples

## Contributing

1. Fork the repository
2. Create your feature branch (`git checkout -b feature/AmazingFeature`)
3. Commit your changes (`git commit -m 'Add some AmazingFeature'`)
4. Push to the branch (`git push origin feature/AmazingFeature`)
5. Open a Pull Request

Please ensure:

- Code follows the project's style guidelines
- All tests pass
- New features include appropriate tests
- Documentation is updated

## License

This project is licensed under the MIT License - see the [LICENSE.md](LICENSE.md) file for details.

## Acknowledgments

- TOML specification creators and maintainers
- Free Pascal and Lazarus communities
- All contributors to this project