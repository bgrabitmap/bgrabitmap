program TestDynLib;
{$mode objfpc}{$H+}{$assertions on}
{ Optionally pass the path to a loadable shared library. Validation is controlled by
  the test so it needs no particular library version or exported symbols. }
uses SysUtils, DynLibs, BGRADynLib, linuxlib;

type ETestFailure = class(Exception);
var
  handle, bound: TLibHandle;
  refs: LongWord;
  attempts, clears: integer;
  failBind, failValidate, reserved: boolean;
  lock: TRTLCriticalSection;
  libraryName: string;

function Candidates: TStringArray;
begin
  result := [libraryName, libraryName];
end;

procedure Bind(h: TLibHandle);
begin
  bound := h;
  if h = NilHandle then Inc(clears) else
  begin
    Inc(attempts);
    if failBind then raise ETestFailure.Create('bind');
  end;
end;

function Validate: boolean;
begin
  if failValidate then raise ETestFailure.Create('validate');
  result := attempts = 2;
end;

function Acquire(const name: string): boolean;
begin
  result := AcquireLibrary(handle, refs, name, '', '', @Candidates, @Bind, @Validate);
end;

function AcquireDefault: boolean;
begin
  result := Acquire(libraryName);
end;

procedure ReleaseDefault;
begin
  ReleaseLibrary(handle, refs, reserved, @Bind);
end;

procedure CheckCodecReference;
begin
  attempts := 0;
  InitCriticalSection(lock);
  try
    try
      NeedCodecReference(lock, reserved, @AcquireDefault, 'not suitable');
      Assert(false, 'Expected load failure');
    except
      on e: Exception do Assert(e.Message = 'not suitable');
    end;
    Assert(not reserved and (refs = 0));
    NeedCodecReference(lock, reserved, @AcquireDefault, 'not suitable');
    NeedCodecReference(lock, reserved, @AcquireDefault, 'not suitable');
    Assert(reserved and (refs = 1));
    Assert(Acquire('') and (refs = 2));
    FinalizeCodecReference(reserved, @ReleaseDefault);
    FinalizeCodecReference(reserved, @ReleaseDefault);
    Assert(not reserved and (refs = 1) and (bound <> NilHandle));
    ReleaseDefault;
    Assert((refs = 0) and (bound = NilHandle));
  finally
    DoneCriticalSection(lock);
  end;
end;

procedure CheckOrder(const names: array of string; defaultNames: boolean;
  const expected: array of string);
var
  list: TStringArray;
  order: TLibraryPaths;
  i: integer;
begin
  list := nil;
  for i := 0 to high(names) do Insert(names[i], list, length(list));
  order := LibrarySearchOrder(list, defaultNames);
  Assert(length(order) = length(expected), 'Unexpected number of files');
  for i := 0 to high(expected) do
    Assert(order[i] = TLibraryPath(expected[i]), 'Found ' + string(order[i]) + ' instead of ' + expected[i]);
end;

procedure CheckSearchOrder;
var exe: string;
begin
  exe := ExtractFilePath(ParamStr(0));
  {$IF defined(WINDOWS)}
  // DLLs beside the executable come before any DLL of the system
  CheckOrder(['a64.dll', 'a.dll'], true, [exe+'a64.dll', exe+'a.dll', 'a64.dll', 'a.dll']);
  CheckOrder(['a.dll'], false, [exe+'a.dll', 'a.dll']);
  CheckOrder(['sub\a.dll'], false, [exe+'sub\a.dll', 'sub\a.dll']);
  CheckOrder(['C:\sub\a.dll'], false, ['C:\sub\a.dll']);
  CheckOrder(['\\server\a.dll'], false, ['\\server\a.dll']);
  {$ELSEIF defined(LINUX)}
  CheckOrder(['a.so.2', '', 'a.so'], true, ['a.so.2', 'a.so']);
  CheckOrder(['/sub/a.so'], false, ['/sub/a.so']);
  {$ELSEIF defined(DARWIN)}
  CheckOrder(['a.2.dylib', 'a.dylib'], true,
    ['/opt/homebrew/lib/a.2.dylib', '/opt/homebrew/lib/a.dylib',
     '/usr/local/lib/a.2.dylib', '/usr/local/lib/a.dylib',
     '/opt/local/lib/a.2.dylib', '/opt/local/lib/a.dylib', 'a.2.dylib', 'a.dylib']);
  CheckOrder(['a.dylib'], false, ['a.dylib']);
  CheckOrder(['/sub/a.dylib'], false, ['/sub/a.dylib']);
  {$ELSE}
  CheckOrder(['a.so', 'a.so.2'], true, ['a.so', 'a.so.2', exe+'a.so', exe+'a.so.2']);
  CheckOrder(['/sub/a.so'], false, ['/sub/a.so']);
  {$ENDIF}
end;

procedure CheckLinuxVersions;
const
  Flags = {$IFDEF CPU64}'libc6,x86-64,AArch64,64bit,double-float,soft-float'
    {$ELSE}'libc6,hard-float,soft-float'{$ENDIF};
var cache: string;

  procedure Add(const name: string);
  begin
    cache += #9 + name + ' (' + Flags + ') => /lib/' + name + LineEnding;
  end;

  procedure Check(const name, expected: string; minimum: integer = 0);
  var found: string;
  begin
    found := FindLibraryInCache(cache, name, minimum);
    Assert(found = expected, name + ': found "' + found + '" instead of "' + expected + '"');
  end;

begin
  cache := '5 libs found in cache' + LineEnding;
  Add('libwebp.so.6');
  Add('libwebp.so.7');
  Add('libwebp.so');
  Add('libwebpmux.so.9');
  Add('libjxl.so.0.9');
  Add('libjxl.so.0.11');
  Add('libjxl.so.0.10');
  Add('libjxl_threads.so.0.12');
  cache += #9'libjxl.so.0.99 (libc6,other) => /other/libjxl.so.0.99' + LineEnding;
  Check('libwebp.so', '/lib/libwebp.so.7');
  Check('libwebp.so.5', '/lib/libwebp.so.7');
  Check('libwebp.so.7', '/lib/libwebp.so.7');
  Check('libwebp.so.8', '');
  Check('libwebp.so', '', 8);
  Check('libwebp.so.8', '/lib/libwebp.so.7', 6);
  {$IFDEF CPU64}
  Check('libjxl.so', '/lib/libjxl.so.0.11');
  Check('libjxl.so.0', '/lib/libjxl.so.0.11');
  Check('libjxl.so.0.10', '/lib/libjxl.so.0.11');
  Check('libjxl.so.0.11', '/lib/libjxl.so.0.11');
  Check('libjxl.so.0.12', '');
  Check('libjxl.so.1', '');
  {$ENDIF}
  Check('libmissing.so', '');
end;

procedure CheckVariable;
const missing = '/nonexistent-test-dir/lib';

  function AcquireWith(const name, filename: string): boolean;
  begin
    result := AcquireLibrary(handle, refs, name, filename, '', @Candidates, @Bind, @Validate);
  end;

begin
  attempts := 1; // the next library is suitable
  Assert(AcquireWith('', '') and (attempts = 2), 'Empty variable must use default names');
  ReleaseDefault;
  attempts := 1;
  Assert(not AcquireWith('', missing) and (attempts = 1), 'Changed variable must not use default names');
  Assert(not AcquireWith(missing, '') and (attempts = 1), 'Parameter must not use default names');
  Assert(AcquireWith('', libraryName) and (attempts = 2), 'Variable is not used');
  ReleaseDefault;
  attempts := 1;
  Assert(AcquireWith(libraryName, missing) and (attempts = 2), 'Parameter must replace the variable');
  Assert(AcquireWith(missing, '') and (refs = 2), 'Names must be ignored if already loaded');
  ReleaseDefault;
  ReleaseDefault;
  Assert(handle = NilHandle);
  {$IFDEF LINUX}
  // without path, the installed version is tried if the name is not suitable
  attempts := 0;
  Assert(AcquireWith('libc.so.6', '') and (attempts = 2), 'Installed version is not tried');
  ReleaseDefault;
  attempts := 0;
  Assert(AcquireWith('', 'libc.so.6') and (attempts = 2), 'Installed version is not tried');
  ReleaseDefault;
  {$ENDIF}
end;

procedure CheckException(const expected: string);
begin
  try
    Acquire('');
    Assert(false, 'Exception was swallowed');
  except
    on e: ETestFailure do Assert(e.Message = expected);
  end;
  Assert((attempts = 1) and (clears = 1));
  Assert((handle = NilHandle) and (bound = NilHandle) and (refs = 0));
  attempts := 0;
  clears := 0;
end;

begin
  if ParamCount > 0 then libraryName := ParamStr(1) else
    {$IF defined(WINDOWS)} libraryName := 'kernel32.dll';
    {$ELSEIF defined(DARWIN)} libraryName := '/usr/lib/libSystem.B.dylib';
    {$ELSEIF defined(LINUX)} libraryName := FindLinuxLibrary('libc.so.6');
    {$ELSE} libraryName := 'libc.so'; {$ENDIF}
  failBind := true;
  CheckException('bind');
  failBind := false;
  failValidate := true;
  CheckException('validate');
  failValidate := false;
  // with a full path, only this file is tried
  Assert(not Acquire('/nonexistent-test-dir/lib'), 'Missing library must not trigger fallback');
  Assert((attempts = 0) and (clears = 0) and (refs = 0));
  attempts := 0;
  clears := 0;
  Assert(Acquire(''));
  Assert((attempts = 2) and (clears = 1) and (refs = 1));
  Assert(Acquire('') and (refs = 2));
  ReleaseLibrary(handle, refs, true, @Bind);
  ReleaseLibrary(handle, refs, true, @Bind);
  Assert((refs = 1) and (bound <> NilHandle));
  ReleaseLibrary(handle, refs, false, @Bind);
  Assert((refs = 0) and (bound = NilHandle) and (handle = NilHandle) and (clears = 2));
  CheckCodecReference;
  CheckVariable;
  CheckSearchOrder;
  CheckLinuxVersions;
  WriteLn('PASS: shared loader search order, versions, rollback, fallback and reference lifetime');
end.
