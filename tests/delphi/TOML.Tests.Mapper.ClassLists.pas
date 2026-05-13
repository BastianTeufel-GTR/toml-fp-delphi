{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.ClassLists
  Purpose:   DUnitX tests for writer-side serialization of TObjectList<T> and
             TArray<TClass> as TOML arrays-of-tables. Round-trip tests are
             marked [Ignore] until Task 7 adds the reader counterpart.

  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.ClassLists;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Generics.Collections,
  TOML, TOML.Types, TOML.Mapper, TOML.Mapper.Attributes, TOML.Mapper.Types;

type
  TServer = class
  public
    Host: string;
    Port: Integer;
  end;

  TCluster = class
  public
    Name:    string;
    Servers: TObjectList<TServer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  TInlineCluster = class
  public
    Name:    string;
    [TomlInline]
    Servers: TObjectList<TServer>;
    constructor Create;
    destructor  Destroy; override;
  end;

  TArrayHost = class
  public
    Servers: TArray<TServer>;
    destructor Destroy; override;
  end;

  TAlwaysCluster = class
  public
    Name: string;
    [TomlInclude(timAlways)]
    Servers: TObjectList<TServer>;
    // Note: NOT auto-constructed — Servers stays nil for this test
  end;

  [TestFixture]
  TClassListsTests = class
  public
    [Test]
    procedure ObjectList_EmittedAsArrayOfTables;
    [Test]
    procedure ObjectList_Inline_EmittedAsInlineArray;
    [Test]
    procedure TArrayOfClass_EmittedAsArrayOfTables;
    [Test]
    [Ignore('Read path added in Task 7')]
    procedure ObjectList_RoundTrips;
    [Test]
    [Ignore('Read path added in Task 7')]
    procedure TArrayOfClass_RoundTrips;
  end;

  [TestFixture]
  TClassListsNilGuardTests = class
  public
    [Test]
    procedure NilObjectList_WithTimAlways_EmitsEmptyArray;
  end;

implementation

constructor TCluster.Create;
begin
  inherited;
  Servers := TObjectList<TServer>.Create(True);
end;

destructor TCluster.Destroy;
begin
  Servers.Free;
  inherited;
end;

constructor TInlineCluster.Create;
begin
  inherited;
  Servers := TObjectList<TServer>.Create(True);
end;

destructor TInlineCluster.Destroy;
begin
  Servers.Free;
  inherited;
end;

destructor TArrayHost.Destroy;
var
  S: TServer;
begin
  for S in Servers do
    S.Free;
  inherited;
end;

procedure TClassListsTests.ObjectList_EmittedAsArrayOfTables;
var
  C: TCluster;
  T: TTOMLTable;
  V: TTOMLValue;
  A: TTOMLArray;
begin
  C := TCluster.Create;
  try
    C.Name := 'k';
    C.Servers.Add(TServer.Create);
    C.Servers[0].Host := 'h1';
    C.Servers[0].Port := 1;
    C.Servers.Add(TServer.Create);
    C.Servers[1].Host := 'h2';
    C.Servers[1].Port := 2;
    T := TTomlMapper.ObjectToToml(C);
    try
      Assert.IsTrue(T.TryGetValue('servers', V));
      Assert.IsTrue(V is TTOMLArray);
      A := TTOMLArray(V);
      Assert.AreEqual<Int64>(2, A.Count);
      Assert.AreEqual(Ord(tvtTable), Ord(A.Items[0].ValueType));
      Assert.AreEqual('h1',
        TTOMLString(TTOMLTable(A.Items[0]).Items['host']).Value);
    finally
      T.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TClassListsTests.ObjectList_Inline_EmittedAsInlineArray;
var
  C: TInlineCluster;
  T: TTOMLTable;
  A: TTOMLArray;
  V: TTOMLValue;
begin
  C := TInlineCluster.Create;
  try
    C.Servers.Add(TServer.Create);
    C.Servers[0].Host := 'h';
    C.Servers[0].Port := 9;
    T := TTomlMapper.ObjectToToml(C);
    try
      Assert.IsTrue(T.TryGetValue('servers', V));
      A := V as TTOMLArray;
      Assert.AreEqual(Ord(tvtInlineTable), Ord(A.Items[0].ValueType));
    finally
      T.Free;
    end;
  finally
    C.Free;
  end;
end;

procedure TClassListsTests.TArrayOfClass_EmittedAsArrayOfTables;
var
  H: TArrayHost;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  H := TArrayHost.Create;
  try
    SetLength(H.Servers, 1);
    H.Servers[0] := TServer.Create;
    H.Servers[0].Host := 'h';
    H.Servers[0].Port := 1;
    T := TTomlMapper.ObjectToToml(H);
    try
      Assert.IsTrue(T.TryGetValue('servers', V));
      Assert.IsTrue(V is TTOMLArray);
      Assert.AreEqual<Int64>(1, TTOMLArray(V).Count);
    finally
      T.Free;
    end;
  finally
    H.Free;
  end;
end;

procedure TClassListsTests.ObjectList_RoundTrips;
var
  Src, Dst: TCluster;
  Toml:     string;
begin
  Src := TCluster.Create;
  try
    Src.Name := 'k';
    Src.Servers.Add(TServer.Create);
    Src.Servers[0].Host := 'a';
    Src.Servers[0].Port := 1;
    Src.Servers.Add(TServer.Create);
    Src.Servers[1].Host := 'b';
    Src.Servers[1].Port := 2;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TCluster>(Toml);
    try
      Assert.AreEqual<Int64>(2, Dst.Servers.Count);
      Assert.AreEqual('a', Dst.Servers[0].Host);
      Assert.AreEqual('b', Dst.Servers[1].Host);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TClassListsTests.TArrayOfClass_RoundTrips;
var
  Src, Dst: TArrayHost;
  Toml:     string;
begin
  Src := TArrayHost.Create;
  try
    SetLength(Src.Servers, 2);
    Src.Servers[0] := TServer.Create;
    Src.Servers[0].Host := 'a';
    Src.Servers[0].Port := 1;
    Src.Servers[1] := TServer.Create;
    Src.Servers[1].Host := 'b';
    Src.Servers[1].Port := 2;
    Toml := TTomlMapper.ObjectToTomlString(Src);
    Dst  := TTomlMapper.TomlToObject<TArrayHost>(Toml);
    try
      Assert.AreEqual<Int64>(2, Length(Dst.Servers));
      Assert.AreEqual('b', Dst.Servers[1].Host);
    finally
      Dst.Free;
    end;
  finally
    Src.Free;
  end;
end;

procedure TClassListsNilGuardTests.NilObjectList_WithTimAlways_EmitsEmptyArray;
var
  C: TAlwaysCluster;
  T: TTOMLTable;
  V: TTOMLValue;
begin
  C := TAlwaysCluster.Create;
  try
    C.Name := 'n';
    // Servers is nil — must not crash, must emit empty array
    T := TTomlMapper.ObjectToToml(C);
    try
      Assert.IsTrue(T.TryGetValue('servers', V));
      Assert.IsTrue(V is TTOMLArray);
      Assert.AreEqual<Int64>(0, TTOMLArray(V).Count);
    finally
      T.Free;
    end;
  finally
    C.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TClassListsTests);
  TDUnitX.RegisterTestFixture(TClassListsNilGuardTests);

end.
