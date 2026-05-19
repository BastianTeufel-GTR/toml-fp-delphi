{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.Exceptions
  Purpose:   DUnitX tests for ETomlMapperException Path and inner-exception
             text propagation.

  Copyright (c) 1984-2026 GTR mbH

  Dependencies:
    - DUnitX.TestFramework
    - TOML.Mapper.Types
*******************************************************************************}
unit TOML.Tests.Mapper.Exceptions;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  TOML.Mapper.Types;

type
  [TestFixture]
  TTomlMapperExceptionTests = class
  published
    [Test]
    procedure CreateWithPath_SetsPathProperty;
    [Test]
    procedure CreateWithInner_AppendsInnerClassAndMessage;
    [Test]
    procedure CreateWithNilInner_DoesNotAppend;
    [Test]
    procedure CreateWithInner_ExposesInnerExceptionProperty;
    [Test]
    procedure JoinPath_EmptyParent_ReturnsMember;
    [Test]
    procedure JoinPath_NonEmptyParent_JoinsWithDot;
    [Test]
    procedure IndexPath_AppendsBracketedIndex;
  end;

implementation

procedure TTomlMapperExceptionTests.CreateWithPath_SetsPathProperty;
var
  E: ETomlMapperException;
begin
  E := ETomlMapperException.Create('bad value', 'server.port');
  try
    Assert.AreEqual('bad value', E.Message);
    Assert.AreEqual('server.port', E.Path);
  finally
    E.Free;
  end;
end;

procedure TTomlMapperExceptionTests.CreateWithInner_AppendsInnerClassAndMessage;
var
  Inner: Exception;
  Outer: ETomlMapperException;
begin
  Inner := EConvertError.Create('not a number');
  try
    Outer := ETomlMapperException.Create('coerce failed', 'cfg.port', Inner);
    try
      Assert.Contains(Outer.Message, 'coerce failed');
      Assert.Contains(Outer.Message, 'EConvertError');
      Assert.Contains(Outer.Message, 'not a number');
      Assert.AreEqual('cfg.port', Outer.Path);
    finally
      Outer.Free;
    end;
  finally
    Inner.Free;
  end;
end;

procedure TTomlMapperExceptionTests.CreateWithNilInner_DoesNotAppend;
var
  E: ETomlMapperException;
begin
  E := ETomlMapperException.Create('plain', 'a.b', nil);
  try
    Assert.AreEqual('plain', E.Message);
    Assert.AreEqual('a.b', E.Path);
  finally
    E.Free;
  end;
end;

procedure TTomlMapperExceptionTests.CreateWithInner_ExposesInnerExceptionProperty;
var
  Inner: Exception;
  Outer: ETomlMapperException;
begin
  Inner := EConvertError.Create('not a number');
  try
    Outer := ETomlMapperException.Create('coerce failed', 'cfg.port', Inner);
    try
      Assert.AreSame(Inner, Outer.InnerException);
    finally
      Outer.Free;
    end;
  finally
    Inner.Free;
  end;
end;

procedure TTomlMapperExceptionTests.JoinPath_EmptyParent_ReturnsMember;
begin
  Assert.AreEqual('child', JoinPath('', 'child'));
end;

procedure TTomlMapperExceptionTests.JoinPath_NonEmptyParent_JoinsWithDot;
begin
  Assert.AreEqual('a.b.c', JoinPath(JoinPath('a', 'b'), 'c'));
end;

procedure TTomlMapperExceptionTests.IndexPath_AppendsBracketedIndex;
begin
  Assert.AreEqual('items[3]', IndexPath('items', 3));
  Assert.AreEqual('a.b[0]', IndexPath('a.b', 0));
end;

initialization
  TDUnitX.RegisterTestFixture(TTomlMapperExceptionTests);

end.
