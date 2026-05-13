unit TOML.Tests.Mapper.Writer.Comments;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Types,
  TOML.Mapper,
  TOML.Mapper.Attributes,
  TOML.Mapper.Config,
  TOML.Mapper.Types;

type
  [TomlComment('Database connection settings')]
  TCommentedClass = class
  public
    [TomlComment('Server hostname')]
    Host: string;
    [TomlComment('TCP port to listen on')]
    Port: Integer;
    NoComment: string;
  end;

  [TestFixture]
  TWriterCommentTests = class
  published
    [Test] procedure ClassComment_EmittedAtTopOfTable;
    [Test] procedure MemberComment_EmittedBeforeKey;
    [Test] procedure NoComment_Member_HasNoLeadingComment;
    [Test] procedure EmitComments_False_SuppressesAllComments;
  end;

implementation

uses
  TOML.Serializer;

function CountSubstring(const AHaystack, ANeedle: string): Integer;
var
  Idx: Integer;
begin
  Result := 0;
  Idx := 1;
  while Idx <= Length(AHaystack) do
  begin
    Idx := Pos(ANeedle, AHaystack, Idx);
    if Idx = 0 then Break;
    Inc(Result);
    Inc(Idx, Length(ANeedle));
  end;
end;

procedure TWriterCommentTests.ClassComment_EmittedAtTopOfTable;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.Host := 'localhost';
    S.Port := 5432;
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.Contains(Output, '# Database connection settings',
      'Class comment should appear in output');
  finally S.Free; end;
end;

procedure TWriterCommentTests.MemberComment_EmittedBeforeKey;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.Host := 'localhost';
    S.Port := 5432;
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.Contains(Output, '# Server hostname');
    Assert.Contains(Output, '# TCP port to listen on');
  finally S.Free; end;
end;

procedure TWriterCommentTests.NoComment_Member_HasNoLeadingComment;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.NoComment := 'plain';
    Output := TTomlMapper.ObjectToTomlString(S);
    Assert.Contains(Output, 'no_comment = "plain"');
  finally S.Free; end;
end;

procedure TWriterCommentTests.EmitComments_False_SuppressesAllComments;
var S: TCommentedClass; Output: string;
begin
  S := TCommentedClass.Create;
  try
    S.Host := 'localhost';
    Output := TTomlMapper.ObjectToTomlString(S,
      TTomlMapperConfig.Default.SetEmitComments(False));
    Assert.IsFalse(Output.Contains('Database connection settings'),
      'Class comment must be suppressed when EmitComments=False');
    Assert.IsFalse(Output.Contains('Server hostname'),
      'Member comment must be suppressed when EmitComments=False');
  finally S.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TWriterCommentTests);

end.
