// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ This unit allows to find the implementation of a library from its
  "linker name" whatever its version. }
unit linuxlib;

{$mode objfpc}{$H+}

{ Linker name
  -----------
  The linker name normally can only be used when compiling a program.
  It ends up with .so and does not have any version number. There isn't
  necessarily a file with this name though it may be provided in the
  development package (ending with -dev).
  - libwebp.so
  - libportaudio.so
  - libtiff.so
  - libpython.so


  Soname (qualified with a version number)
  ----------------------------------------
  The soname can be supplied to the LoadLibray function to load at runtime,
  without specifying any path. It is the same as the linker name, but with
  a version number. The file exists most of the time and it is generally
  a symbolic link to the implementation (or "real name").
  - libwebp.so.6
  - libportaudio.so.2
  - libtiff.so.5
  - libpython2.7.so


  Implementation or real name (with minor number)
  -----------------------------------------------
  The real name contains the implementation. It has a minor number and
  an optional release number. Most of the time, you don't need to know this
  name to use the library.
  - libwebp.so.6.0.2
  - libportaudio.so.2.0.0
  - libtiff.so.5.3.0
  - libpython2.7.so.1.0


  See: http://tldp.org/HOWTO/Program-Library-HOWTO/shared-libraries.html }

interface

uses
  BGRAClasses, SysUtils;

{* Retrieves the full path of a library on Linux.

  Note that between different versions, there may be incompatibilities
  (in the signature of the functions or the record types).
  So make sure the functions you are calling are stable or
  check the version of the library once its loaded using one of its functions. }
function FindLinuxLibrary(ALinkerName: string; AMinimumVersion: integer = 0): string;

{* Same as FindLinuxLibrary, using the text provided by _ldconfig -p_. The name may
  contain a version, which is then the minimum. Versions can have several parts, for
  example libjxl.so.0.11, which is newer than libjxl.so.0.9 }
function FindLibraryInCache(const ACacheText: string; ALinkerName: string;
  AMinimumVersion: integer = 0): string;

implementation

uses process;

function FindBinPath(AFilename: string): string;
const
  BinPaths: array[0..5] of string =
  ('/usr/local/sbin','/usr/local/bin','/usr/sbin','/usr/bin','/sbin','/bin');
var i: integer;
begin
  for i := 0 to high(BinPaths) do
    If FileExists(BinPaths[i] + '/' + AFilename) then
      exit(BinPaths[i] + '/' + AFilename);
  exit(AFilename);
end;

{ Checks the flags shown by ldconfig -p between brackets (for example
  "libc6,x86-64" or "libc6,AArch64") against the target of the program.
  The ABI flag names are the ones of glibc ldconfig. }
function IsTargetArchitecture(AFlags: TStringList): boolean;
const
  // flags of libraries that are not for the primary 32-bit ABI
  OtherABIFlags: array[0..5] of string =
    ('x86-64', 'AArch64', '64bit', 'IA-64', 'x32', 'N32');
  ExpectedFlag =
  {$if defined(CPUX86_64)}
    'x86-64'
  {$elseif defined(CPUAARCH64)}
    'AArch64'
  {$elseif defined(CPUPOWERPC64) or defined(CPUSPARC64) or defined(CPUMIPS64) or defined(CPUS390X)}
    '64bit'
  {$elseif defined(CPURISCV64) or defined(CPULOONGARCH64)}
    {$ifdef FPUSOFT}'soft-float'{$else}'double-float'{$endif}
  {$elseif defined(CPUARM)}
    {$ifdef FPC_ARMHF}'hard-float'{$else}'soft-float'{$endif}
  {$else}
    '' // i386 and other 32-bit targets: no ABI flag
  {$endif};
var
  i: integer;
begin
  if ExpectedFlag <> '' then
    exit(AFlags.IndexOf(ExpectedFlag) <> -1);
  for i := low(OtherABIFlags) to high(OtherABIFlags) do
    if AFlags.IndexOf(OtherABIFlags[i]) <> -1 then exit(false);
  result := true;
end;

{ Extracts the first number of a version like 0.11. Returns False if it is not valid }
function ExtractVersionPart(var AVersion: string; out AValue: integer): boolean;
var
  posDot, errPos: integer;
begin
  posDot := pos('.', AVersion);
  if posDot = 0 then posDot := length(AVersion)+1;
  val(copy(AVersion, 1, posDot-1), AValue, errPos);
  result := (errPos = 0) and (AValue >= 0) and (posDot <> length(AVersion));
  delete(AVersion, 1, posDot);
end;

function IsVersion(AText: string): boolean;
var
  value: integer;
begin
  if AText = '' then exit(false);
  repeat
    if not ExtractVersionPart(AText, value) then exit(false);
  until AText = '';
  result := true;
end;

{ Compares valid versions part by part. Without the last parts, a version is older }
function CompareVersions(AVersion1, AVersion2: string): integer;
var
  value1, value2: integer;
begin
  while (AVersion1 <> '') and (AVersion2 <> '') do
  begin
    ExtractVersionPart(AVersion1, value1);
    ExtractVersionPart(AVersion2, value2);
    if value1 <> value2 then exit(value1 - value2);
  end;
  result := length(AVersion1) - length(AVersion2);
end;

function FindLinuxLibrary(ALinkerName: string; AMinimumVersion: integer): string;
var
  cacheText: string;
begin
  RunCommand(FindBinPath('ldconfig'), ['-p'], cacheText, []);
  result := FindLibraryInCache(cacheText, ALinkerName, AMinimumVersion);
end;

function FindLibraryInCache(const ACacheText: string; ALinkerName: string;
  AMinimumVersion: integer): string;
const
  Extension = '.so.';
  OpenBracket = ' (';
  Arrow = ') => ';
var
  s, fileName, version, bestVersion: string;
  cache, flags: TStringList;
  openBracketPos, arrowPos, extPos: SizeInt;
  i: integer;
begin
  result := '';
  bestVersion := '';
  extPos := pos(Extension, ALinkerName);
  if extPos <> 0 then
  begin
    version := copy(ALinkerName, extPos+length(Extension));
    if IsVersion(version) then
    begin
      bestVersion := version;
      ALinkerName := copy(ALinkerName, 1, extPos+length(Extension)-2);
    end;
  end;
  if AMinimumVersion <> 0 then bestVersion := IntToStr(AMinimumVersion);

  cache := TStringList.Create;
  flags := TStringList.Create;
  try
    cache.Text := ACacheText;
    for i := 0 to cache.Count-1 do
    begin
      s := cache[i];
      openBracketPos := pos(OpenBracket, s);
      arrowPos := pos(Arrow, s);
      if (openBracketPos = 0) or (arrowPos = 0) then continue;

      fileName := trim(copy(s, 1, openBracketPos-1));
      if not fileName.StartsWith(ALinkerName+'.') then continue;
      version := copy(fileName, length(ALinkerName)+2);
      if not IsVersion(version) then continue;

      // the minimum version is accepted, then only newer ones
      if (CompareVersions(version, bestVersion) < 0) or
        ((result <> '') and (CompareVersions(version, bestVersion) = 0)) then continue;

      flags.CommaText := copy(s, openBracketPos+length(OpenBracket),
        arrowPos-openBracketPos-length(OpenBracket));
      if not IsTargetArchitecture(flags) then continue;

      bestVersion := version;
      result := copy(s, arrowPos+length(Arrow));
    end;
  finally
    flags.Free;
    cache.Free;
  end;
end;

end.
