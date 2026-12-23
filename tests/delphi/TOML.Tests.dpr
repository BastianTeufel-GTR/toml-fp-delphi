program TOML.Tests;

{$IFNDEF TESTINSIGHT}
{$APPTYPE CONSOLE}
{$ENDIF}
{$STRONGLINKTYPES ON}

uses
  System.SysUtils,
  {$IFDEF TESTINSIGHT}
  TestInsight.DUnitX,
  {$ENDIF}
  DUnitX.TestFramework,
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  TOML in '..\..\src\TOML.pas',
  TOML.Encoding in '..\..\src\TOML.Encoding.pas',
  TOML.Types in '..\..\src\TOML.Types.pas',
  TOML.Parser in '..\..\src\TOML.Parser.pas',
  TOML.Serializer in '..\..\src\TOML.Serializer.pas',
  TOML.Mapper.Types in '..\..\src\TOML.Mapper.Types.pas',
  TOML.Mapper.Attributes in '..\..\src\TOML.Mapper.Attributes.pas',
  TOML.Mapper.RTTI in '..\..\src\TOML.Mapper.RTTI.pas',
  TOML.Mapper.Config in '..\..\src\TOML.Mapper.Config.pas',
  TOML.Mapper.Writer in '..\..\src\TOML.Mapper.Writer.pas',
  TOML.Mapper.Reader in '..\..\src\TOML.Mapper.Reader.pas',
  TOML.Mapper.Reader.Containers in '..\..\src\TOML.Mapper.Reader.Containers.pas',
  TOML.Mapper.Nullables in '..\..\src\TOML.Mapper.Nullables.pas',
  TOML.Mapper.Serializers.RTL in '..\..\src\TOML.Mapper.Serializers.RTL.pas',
  TOML.Mapper in '..\..\src\TOML.Mapper.pas',
  TOML.Tests.NestedKeys in 'TOML.Tests.NestedKeys.pas',
  TOML.Tests.Comments in 'TOML.Tests.Comments.pas',
  TOML.Tests.MultilineStrings in 'TOML.Tests.MultilineStrings.pas',
  TOML.Tests.Locale in 'TOML.Tests.Locale.pas',
  TOML.Tests.FileEncoding in 'TOML.Tests.FileEncoding.pas',
  TOML.Tests.Encoding in 'TOML.Tests.Encoding.pas',
  TOML.Tests.StringLexing in 'TOML.Tests.StringLexing.pas',
  TOML.Tests.Mapper.Exceptions in 'TOML.Tests.Mapper.Exceptions.pas',
  TOML.Tests.Mapper.Errors in 'TOML.Tests.Mapper.Errors.pas',
  TOML.Tests.Mapper.FactoryClass in 'TOML.Tests.Mapper.FactoryClass.pas',
  TOML.Tests.Mapper.FactoryItem in 'TOML.Tests.Mapper.FactoryItem.pas',
  TOML.Tests.Mapper.Attributes in 'TOML.Tests.Mapper.Attributes.pas',
  TOML.Tests.Mapper.CaseConversion in 'TOML.Tests.Mapper.CaseConversion.pas',
  TOML.Tests.Mapper.ClassLists in 'TOML.Tests.Mapper.ClassLists.pas',
  TOML.Tests.Mapper.ContainerKind in 'TOML.Tests.Mapper.ContainerKind.pas',
  TOML.Tests.Mapper.InlineAttr in 'TOML.Tests.Mapper.InlineAttr.pas',
  TOML.Tests.Mapper.MemberEnumeration in 'TOML.Tests.Mapper.MemberEnumeration.pas',
  TOML.Tests.Mapper.NullableScalars in 'TOML.Tests.Mapper.NullableScalars.pas',
  TOML.Tests.Mapper.NestedRollback in 'TOML.Tests.Mapper.NestedRollback.pas',
  TOML.Tests.Mapper.Config in 'TOML.Tests.Mapper.Config.pas',
  TOML.Tests.Mapper.RttiCache in 'TOML.Tests.Mapper.RttiCache.pas',
  TOML.Tests.Mapper.Writer.Facade in 'TOML.Tests.Mapper.Writer.Facade.pas',
  TOML.Tests.Mapper.Writer.Integers in 'TOML.Tests.Mapper.Writer.Integers.pas',
  TOML.Tests.Mapper.Writer.BoolFloat in 'TOML.Tests.Mapper.Writer.BoolFloat.pas',
  TOML.Tests.Mapper.Writer.Strings in 'TOML.Tests.Mapper.Writer.Strings.pas',
  TOML.Tests.Mapper.Writer.Enums in 'TOML.Tests.Mapper.Writer.Enums.pas',
  TOML.Tests.Mapper.Writer.DateTime in 'TOML.Tests.Mapper.Writer.DateTime.pas',
  TOML.Tests.Mapper.Writer.Arrays in 'TOML.Tests.Mapper.Writer.Arrays.pas',
  TOML.Tests.Mapper.Writer.MemberAttrs in 'TOML.Tests.Mapper.Writer.MemberAttrs.pas',
  TOML.Tests.Mapper.Writer.IncludeMode in 'TOML.Tests.Mapper.Writer.IncludeMode.pas',
  TOML.Tests.Mapper.Writer.Comments in 'TOML.Tests.Mapper.Writer.Comments.pas',
  TOML.Tests.Mapper.Writer.Facade2 in 'TOML.Tests.Mapper.Writer.Facade2.pas',
  TOML.Tests.Mapper.Writer.NestedClass in 'TOML.Tests.Mapper.Writer.NestedClass.pas',
  TOML.Tests.Mapper.Reader.Facade in 'TOML.Tests.Mapper.Reader.Facade.pas',
  TOML.Tests.Mapper.Reader.Integers in 'TOML.Tests.Mapper.Reader.Integers.pas',
  TOML.Tests.Mapper.Reader.BoolFloat in 'TOML.Tests.Mapper.Reader.BoolFloat.pas',
  TOML.Tests.Mapper.Reader.Strings in 'TOML.Tests.Mapper.Reader.Strings.pas',
  TOML.Tests.Mapper.Reader.Enums in 'TOML.Tests.Mapper.Reader.Enums.pas',
  TOML.Tests.Mapper.Reader.DateTime in 'TOML.Tests.Mapper.Reader.DateTime.pas',
  TOML.Tests.Mapper.Reader.Arrays in 'TOML.Tests.Mapper.Reader.Arrays.pas',
  TOML.Tests.Mapper.Reader.MemberAttrs in 'TOML.Tests.Mapper.Reader.MemberAttrs.pas',
  TOML.Tests.Mapper.Reader.ShapeConfig in 'TOML.Tests.Mapper.Reader.ShapeConfig.pas',
  TOML.Tests.Mapper.Reader.NestedClass in 'TOML.Tests.Mapper.Reader.NestedClass.pas',
  TOML.Tests.Mapper.Reader.RequiredKey in 'TOML.Tests.Mapper.Reader.RequiredKey.pas',
  TOML.Tests.Mapper.Reader.Rollback in 'TOML.Tests.Mapper.Reader.Rollback.pas',
  TOML.Tests.Mapper.RealWorldConfig in 'TOML.Tests.Mapper.RealWorldConfig.pas',
  TOML.Tests.Mapper.Records in 'TOML.Tests.Mapper.Records.pas',
  TOML.Tests.Mapper.RecordArrays in 'TOML.Tests.Mapper.RecordArrays.pas',
  TOML.Tests.Mapper.Dictionaries in 'TOML.Tests.Mapper.Dictionaries.pas',
  TOML.Tests.Mapper.RoundTrip in 'TOML.Tests.Mapper.RoundTrip.pas',
  TOML.Tests.Mapper.RoundTrip.Nested in 'TOML.Tests.Mapper.RoundTrip.Nested.pas',
  TOML.Tests.Mapper.SerializerInfra in 'TOML.Tests.Mapper.SerializerInfra.pas',
  TOML.Tests.Mapper.SerializerWrite in 'TOML.Tests.Mapper.SerializerWrite.pas',
  TOML.Tests.Mapper.SerializerRead in 'TOML.Tests.Mapper.SerializerRead.pas',
  TOML.Tests.Mapper.RTL.StringList in 'TOML.Tests.Mapper.RTL.StringList.pas',
  TOML.Tests.Mapper.RTL.Guid in 'TOML.Tests.Mapper.RTL.Guid.pas',
  TOML.Tests.Mapper.RTL.Bytes in 'TOML.Tests.Mapper.RTL.Bytes.pas',
  TOML.Tests.Mapper.RTL.TomlValue in 'TOML.Tests.Mapper.RTL.TomlValue.pas',
  TOML.Tests.Mapper.InterfaceMember in 'TOML.Tests.Mapper.InterfaceMember.pas',
  TOML.Tests.Mapper.NullableRoundTrip in 'TOML.Tests.Mapper.NullableRoundTrip.pas',
  TOML.Tests.Mapper.Variant in 'TOML.Tests.Mapper.Variant.pas',
  TOML.Tests.Mapper.CollectMode in 'TOML.Tests.Mapper.CollectMode.pas',
  TOML.Tests.Mapper.ErrorPaths in 'TOML.Tests.Mapper.ErrorPaths.pas',
  TOML.Tests.Mapper.RoundTrip.FailureModes in 'TOML.Tests.Mapper.RoundTrip.FailureModes.pas',
  TOML.Tests.RoundTripFormat in 'TOML.Tests.RoundTripFormat.pas';

var
  Runner: ITestRunner;
  Results: IRunResults;
  Logger: ITestLogger;
  NUnitLogger: ITestLogger;
begin
  try
    TDUnitX.CheckCommandLine;
    Runner := TDUnitX.CreateRunner;

    Logger := TDUnitXConsoleLogger.Create(True);
    Runner.AddLogger(Logger);

    NUnitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    Runner.AddLogger(NUnitLogger);
    Runner.FailsOnNoAsserts := False;

    Results := Runner.Execute;
    if not Results.AllPassed then
      System.ExitCode := 1
    else
      System.ExitCode := 0;

    {$IFNDEF CI}
    if TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
    {$ENDIF}
  except
    on E: Exception do
    begin
      System.Writeln(E.ClassName, ': ', E.Message);
      System.ExitCode := 1;
    end;
  end;
end.
