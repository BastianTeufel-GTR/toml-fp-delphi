unit TOML.Tests.Mapper.InterfaceMember;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Rtti, System.TypInfo,
  TOML, TOML.Types,
  TOML.Mapper, TOML.Mapper.Types, TOML.Mapper.Attributes;

type
  IS5If_Greeter = interface
    ['{C0D11CE0-2222-4001-8000-DE51EE111201}']
    function Greet: string;
  end;

  TS5If_HelloGreeter = class(TInterfacedObject, IS5If_Greeter)
  public
    Message_: string;
    function Greet: string;
  end;

  TS5If_GreeterFactory = class(TTomlFactory)
  public
    class function GetTargetInfo: PTypeInfo; override;
    function Build(AType: TRttiType; AToml: TTOMLValue): TObject; override;
  end;

  TS5If_Page = class
  public
    Title: string;
    [TomlFactory(TS5If_GreeterFactory)]
    Greeter: IS5If_Greeter;
  end;

  TS5If_NoFactoryPage = class
  public
    Title:   string;
    Greeter: IS5If_Greeter;
  end;

  [TestFixture]
  TInterfaceTests = class
  public
    [Test] procedure InterfaceMember_WithFactory_Builds;
    [Test] procedure InterfaceMember_WithoutFactory_Raises;
  end;

implementation

function TS5If_HelloGreeter.Greet: string;
begin
  Result := Message_;
end;

class function TS5If_GreeterFactory.GetTargetInfo: PTypeInfo;
begin
  Result := TypeInfo(IS5If_Greeter);
end;

function TS5If_GreeterFactory.Build(AType: TRttiType;
  AToml: TTOMLValue): TObject;
begin
  Result := TS5If_HelloGreeter.Create;
end;

procedure TInterfaceTests.InterfaceMember_WithFactory_Builds;
const
  SRC = 'title = "p"' + sLineBreak +
        '[greeter]' + sLineBreak +
        'message_ = "hello"' + sLineBreak;
var
  P: TS5If_Page;
begin
  P := TTomlMapper.TomlToObject<TS5If_Page>(SRC);
  try
    Assert.IsNotNull(P.Greeter);
    Assert.AreEqual('hello', P.Greeter.Greet);
  finally
    P.Free;
  end;
end;

procedure TInterfaceTests.InterfaceMember_WithoutFactory_Raises;
const
  SRC = 'title = "p"' + sLineBreak +
        '[greeter]' + sLineBreak +
        'message_ = "hi"' + sLineBreak;
begin
  Assert.WillRaise(
    procedure
    var
      P: TS5If_NoFactoryPage;
    begin
      P := TTomlMapper.TomlToObject<TS5If_NoFactoryPage>(SRC);
      P.Free;
    end,
    ETomlMapperException);
end;

initialization
  TDUnitX.RegisterTestFixture(TInterfaceTests);

end.
