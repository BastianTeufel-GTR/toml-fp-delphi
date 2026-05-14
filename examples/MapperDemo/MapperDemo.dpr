program MapperDemo;

{$APPTYPE CONSOLE}

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.Generics.Collections,
  TOML in '..\..\src\TOML.pas',
  TOML.Types in '..\..\src\TOML.Types.pas',
  TOML.Mapper.Config in '..\..\src\TOML.Mapper.Config.pas',
  TOML.Mapper in '..\..\src\TOML.Mapper.pas';

type
  TServer = class
  public
    Host: string;
    Port: Integer;
    Enabled: Boolean;
  end;

  TDatabase = class
  public
    Url: string;
    MaxConnections: Integer;
    ReadOnly: Boolean;
  end;

  TAppConfig = class
  public
    Name:     string;
    Version:  string;
    Database: TDatabase;
    Servers:  TObjectList<TServer>;
    constructor Create;
    destructor Destroy; override;
  end;

constructor TAppConfig.Create;
begin
  inherited;
  Database := TDatabase.Create;
  Servers  := TObjectList<TServer>.Create(True);
end;

destructor TAppConfig.Destroy;
begin
  Database.Free;
  Servers.Free;
  inherited;
end;

procedure Run;
var
  InputToml:  string;
  Cfg, Echo:  TAppConfig;
  OutputToml: string;
  Srv:        TServer;
  Config:     ITomlMapperConfig;
begin
  // sample.toml uses PascalCase keys, so preserve member names as-is.
  Config := TTomlMapperConfig.Pascal;
  InputToml := TFile.ReadAllText('sample.toml');
  Cfg := TTomlMapper.TomlToObject<TAppConfig>(InputToml, Config);
  try
    Writeln('=== Loaded ===');
    Writeln('  Name:     ', Cfg.Name);
    Writeln('  Version:  ', Cfg.Version);
    if Cfg.Database <> nil then
    begin
      Writeln('  DB URL:   ', Cfg.Database.Url);
      Writeln('  DB Conns: ', Cfg.Database.MaxConnections);
      Writeln('  DB ReadOnly: ', BoolToStr(Cfg.Database.ReadOnly, True));
    end;
    Writeln('  Servers:');
    for Srv in Cfg.Servers do
      Writeln(Format('    %s:%d (enabled=%s)',
        [Srv.Host, Srv.Port, BoolToStr(Srv.Enabled, True)]));

    OutputToml := TTomlMapper.ObjectToTomlString(Cfg, Config);
    Writeln(sLineBreak, '=== Re-serialised ===');
    Writeln(OutputToml);

    Echo := TTomlMapper.TomlToObject<TAppConfig>(OutputToml, Config);
    try
      Writeln('=== Round-trip OK ===');
      Writeln('  Echo.Name = ', Echo.Name);
      Writeln('  Echo.Servers.Count = ', Echo.Servers.Count);
    finally
      Echo.Free;
    end;
  finally
    Cfg.Free;
  end;
end;

begin
  try
    Run;
  except
    on E: Exception do
    begin
      Writeln(ErrOutput, E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
