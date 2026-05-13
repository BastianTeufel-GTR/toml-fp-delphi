{*******************************************************************************
  Unit Name: TOML.Tests.Mapper.RttiCache
  Purpose:   Tests for TTomlRttiCache hit/miss/invalidation behavior.
  Copyright (c) 1984-2026 GTR mbH
*******************************************************************************}
unit TOML.Tests.Mapper.RttiCache;

interface

uses
  DUnitX.TestFramework,
  TOML.Mapper.Types,
  TOML.Mapper.RTTI;

type
  TCacheSample = class
  public
    Alpha:   Integer;
    BetaTwo: string;
  end;

  [TestFixture]
  TRttiCacheTests = class
  published
    [Test] procedure FirstGet_Misses;
    [Test] procedure SecondGet_SameOptions_Hits;
    [Test] procedure DifferentCase_Misses;
    [Test] procedure DifferentVisibility_Misses;
    [Test] procedure InvalidateAll_ForcesMiss;
    [Test] procedure Stats_HitsAndMissesCounted;
    [Test] procedure SameCustomCase_AcrossCallScopes_Hits;
    [Test] procedure DifferentIgnoreMemberOrder_Misses;
  end;

implementation

uses
  System.SysUtils;

function MakeOptions(ACase: TTomlMemberCase): TTomlEnumerationOptions;
begin
  Result := TTomlEnumerationOptions.Defaults;
  Result.MemberCase := ACase;
end;

procedure TRttiCacheTests.FirstGet_Misses;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual<Int64>(Before.Misses + 1, Cache.Stats.Misses);
    Assert.AreEqual<Int64>(Before.Hits, Cache.Stats.Hits);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.SecondGet_SameOptions_Hits;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual<Int64>(Before.Hits + 1, Cache.Stats.Hits);
    Assert.AreEqual<Int64>(Before.Misses, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.DifferentCase_Misses;
var
  Cache: TTomlRttiCache;
  OptsA, OptsB: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    OptsA := MakeOptions(tmcSnake);
    OptsB := MakeOptions(tmcCamel);
    Cache.GetMembers(TypeInfo(TCacheSample), OptsA);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), OptsB);
    Assert.AreEqual<Int64>(Before.Misses + 1, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.DifferentVisibility_Misses;
var
  Cache: TTomlRttiCache;
  OptsA, OptsB: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    OptsA := MakeOptions(tmcSnake);
    OptsB := MakeOptions(tmcSnake);
    OptsB.Visibility := [mvPrivate];
    Cache.GetMembers(TypeInfo(TCacheSample), OptsA);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), OptsB);
    Assert.AreEqual<Int64>(Before.Misses + 1, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.InvalidateAll_ForcesMiss;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Cache.InvalidateAll;
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual<Int64>(Before.Misses + 1, Cache.Stats.Misses);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.Stats_HitsAndMissesCounted;
var
  Cache: TTomlRttiCache;
  Opts: TTomlEnumerationOptions;
  I: Integer;
begin
  Cache := TTomlRttiCache.Create;
  try
    Opts := MakeOptions(tmcSnake);
    for I := 1 to 5 do
      Cache.GetMembers(TypeInfo(TCacheSample), Opts);
    Assert.AreEqual<Int64>(1, Cache.Stats.Misses);
    Assert.AreEqual<Int64>(4, Cache.Stats.Hits);
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.SameCustomCase_AcrossCallScopes_Hits;
var
  Cache: TTomlRttiCache;
  Fn: TCaseFunc;
  Before: TTomlRttiCacheStats;

  procedure CallWithLocalOpts(const ACache: TTomlRttiCache; const AFn: TCaseFunc);
  var
    Opts: TTomlEnumerationOptions;
  begin
    Opts := TTomlEnumerationOptions.Defaults;
    Opts.MemberCase := tmcCustom;
    Opts.CustomCase := AFn;
    ACache.GetMembers(TypeInfo(TCacheSample), Opts);
  end;

begin
  Cache := TTomlRttiCache.Create;
  try
    Fn := function(const N: string): string begin Result := N; end;

    { First call: caches }
    CallWithLocalOpts(Cache, Fn);
    Before := Cache.Stats;

    { Second call from a different stack frame, same Fn:
      fingerprint must match so this becomes a hit. }
    CallWithLocalOpts(Cache, Fn);

    Assert.AreEqual<Int64>(Before.Hits + 1, Cache.Stats.Hits,
      'Identical CustomCase reference must produce the same fingerprint across call scopes');
  finally
    Cache.Free;
  end;
end;

procedure TRttiCacheTests.DifferentIgnoreMemberOrder_Misses;
var
  Cache: TTomlRttiCache;
  OptsA, OptsB: TTomlEnumerationOptions;
  Before: TTomlRttiCacheStats;
begin
  Cache := TTomlRttiCache.Create;
  try
    OptsA := TTomlEnumerationOptions.Defaults;
    OptsA.IgnoreMembers := ['a', 'b'];
    OptsB := TTomlEnumerationOptions.Defaults;
    OptsB.IgnoreMembers := ['b', 'a'];
    Cache.GetMembers(TypeInfo(TCacheSample), OptsA);
    Before := Cache.Stats;
    Cache.GetMembers(TypeInfo(TCacheSample), OptsB);
    Assert.AreEqual<Int64>(Before.Misses + 1, Cache.Stats.Misses,
      'Order of IgnoreMembers must contribute to the fingerprint');
  finally
    Cache.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TRttiCacheTests);

end.
