// SPDX-License-Identifier: LGPL-3.0-linking-exception
{ Shared implementation for dynamic codec loaders. Layout of each wrapper,
  after its codec-specific declarations and convenience functions:

    Loader: candidate names  - CandidateNames: TStringArray (bare names only, by
                               preference; where to look for them is decided here)
    Loader: symbol binding   - LoadFunctions(AHandle); NilHandle clears pointers
    Loader: compatibility    - RequiredFunctionsAssigned, then IsSuitable
    Loader: status           - Lib<Name>Loaded and optional status queries
    Loader: lifetime         - InternalLoad (caller holds the lock), public
                               Lib<Name>Load, optional NeedLib<Name>, Lib<Name>Unload
    initialization/finalization - initialize and dispose of the component lock

  Keep optional components and FPU handling in the corresponding sections.
  See libwebp for a single component and libwebpmux for a reserved reference. }
unit BGRADynLib;

{$mode objfpc}{$H+}

interface

uses
  DynLibs, SysUtils, Math;

type
  { Unicode on Windows, so that any folder is supported whatever the code page }
  TLibraryPath = {$IFDEF WINDOWS}UnicodeString{$ELSE}string{$ENDIF};
  TLibraryPaths = array of TLibraryPath;

  TLibraryNames = function: TStringArray;
  TBindLibrary = procedure(AHandle: TLibHandle);
  TValidateLibrary = function: boolean;
  TAcquireDefaultLibrary = function: boolean;
  TReleaseLibrary = procedure;

function GetProc(AHandle: TLibHandle; const AName: string): Pointer;

{ Restore the returned mask after the library call, including on exceptions. }
function MaskFPUExceptions: TFPUExceptionMask;
procedure RestoreFPUMask(const AMask: TFPUExceptionMask);

{ Files to try for the given names, in order. Full paths are kept as is. On Windows,
  relative paths start from the folder of the executable, then the current folder.
  Names without path are given to the system loader, and also searched:
  - on Windows, beside the executable. All the names are tried there before using
    the search path of Windows, so that the DLLs of the application come first
  - on macOS, for default names, in the folders of Homebrew and MacPorts first
  - on BSD and other systems, beside the executable if the system has none }
function LibrarySearchOrder(const ANames: TStringArray; ADefaultNames: boolean): TLibraryPaths;

{ Common search for all the codecs. Caller holds the component lock.
  - if the library is already loaded, names are ignored
  - AName is the parameter of Lib<Name>Load. If it is empty, AFilename is used,
    which is the value of the variable Lib<Name>Filename
  - if both are empty, ACandidates are searched. ADefaultFilename is then the name
    whose installed versions are searched
  - otherwise, only the specified name is searched
  On Linux and macOS, unless a path is specified, an installed version that is the
  same or newer is finally searched.
  Bind(NilHandle) must clear all symbols without raising. }
function AcquireLibrary(var AHandle: TLibHandle; var ARefs: LongWord;
  const AName, AFilename, ADefaultFilename: string; ACandidates: TLibraryNames;
  ABind: TBindLibrary; AValidate: TValidateLibrary): boolean;
procedure ReleaseLibrary(var AHandle: TLibHandle; var ARefs: LongWord;
  AReserved: boolean; ABind: TBindLibrary);

{ AAcquire runs under the wrapper's lock and must not take it again. }
procedure NeedCodecReference(var ALock: TRTLCriticalSection; var AReserved: boolean;
  AAcquire: TAcquireDefaultLibrary; const AError: string);
{ Only at unit finalization, after codec use has ended. }
procedure FinalizeCodecReference(var AReserved: boolean; ARelease: TReleaseLibrary);

implementation

{$IF defined(LINUX)}
uses linuxlib;
{$ELSEIF defined(DARWIN)}
uses darwinlib;
{$ENDIF}

procedure NeedCodecReference(var ALock: TRTLCriticalSection; var AReserved: boolean;
  AAcquire: TAcquireDefaultLibrary; const AError: string);
begin
  EnterCriticalSection(ALock);
  try
    if AReserved then
      exit;
    if not AAcquire() then
      raise Exception.Create(AError);

    AReserved := true;
  finally
    LeaveCriticalSection(ALock);
  end;
end;

procedure FinalizeCodecReference(var AReserved: boolean; ARelease: TReleaseLibrary);
begin
  if not AReserved then
    exit;

  AReserved := false;
  ARelease();
end;

function MaskFPUExceptions: TFPUExceptionMask;
begin
  result := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide,
                    exOverflow, exUnderflow, exPrecision]);
end;

procedure RestoreFPUMask(const AMask: TFPUExceptionMask);
begin
  SetExceptionMask(AMask);
end;

function GetProc(AHandle: TLibHandle; const AName: string): Pointer;
begin
  if AHandle = NilHandle then
    exit(nil);
  result := GetProcedureAddress(AHandle, PChar(AName));
end;

{$IFDEF WINDOWS}
function GetModuleFileNameW(AModule: THandle; AFilename: PWideChar; ASize: DWord): DWord;
  stdcall; external {$IFDEF WINCE}'coredll'{$ELSE}'kernel32'{$ENDIF} name 'GetModuleFileNameW';
{$ENDIF}

{ Folder of the program, with the final separator }
function ExecutableFolder: TLibraryPath;
{$IFDEF WINDOWS}
const
  MaxPathLength = 32768;
var
  len: DWord;
begin
  // ParamStr loses the characters that are not in the code page of the program
  SetLength(result, MaxPathLength);
  len := GetModuleFileNameW(0, PWideChar(result), MaxPathLength);
  if len >= MaxPathLength then
    len := 0;
  SetLength(result, len);
  result := ExtractFilePath(result);
end;
{$ELSE}
begin
  result := ExtractFilePath(ParamStr(0));
end;
{$ENDIF}

function LibrarySearchOrder(const ANames: TStringArray; ADefaultNames: boolean): TLibraryPaths;

  { True if the name can be searched in a folder }
  function IsRelative(const AName: string): boolean;
  begin
    {$IFDEF WINDOWS}
    result := (ExtractFileDrive(AName) = '') and not (AName[1] in ['\', '/']);
    {$ELSE}
    result := ExtractFilePath(AName) = '';
    {$ENDIF}
  end;

  procedure AddNames(const AFolder: TLibraryPath);
  var
    name: string;
  begin
    for name in ANames do
      if (name <> '') and ((AFolder = '') or IsRelative(name)) then
        Insert(AFolder + TLibraryPath(name), result, length(result));
  end;

begin
  result := nil;
  {$IF defined(WINDOWS)}
  AddNames(ExecutableFolder);
  AddNames('');
  {$ELSEIF defined(LINUX)}
  AddNames('');
  {$ELSEIF defined(DARWIN)}
  if ADefaultNames then
  begin
    AddNames('/opt/homebrew/lib/');
    AddNames('/usr/local/lib/');
    AddNames('/opt/local/lib/');
  end;
  AddNames('');
  {$ELSE}
  AddNames('');
  AddNames(ExecutableFolder);
  {$ENDIF}
end;

{ Full path of an installed version, the same or newer than the one in the name }
function FindInstalledVersion(const AName: string): string;
begin
  if ExtractFilePath(AName) <> '' then
    exit('');
  {$IF defined(LINUX)}
  result := FindLinuxLibrary(AName);
  {$ELSEIF defined(DARWIN)}
  result := FindDarwinLibrary(AName);
  {$ELSE}
  result := '';
  {$ENDIF}
end;

function AcquireLibrary(var AHandle: TLibHandle; var ARefs: LongWord;
  const AName, AFilename, ADefaultFilename: string; ACandidates: TLibraryNames;
  ABind: TBindLibrary; AValidate: TValidateLibrary): boolean;
var
  names: TStringArray;
  requested, installed: string;
  path: TLibraryPath;
  useDefault: boolean;

  function TryCandidate(const APath: TLibraryPath): boolean;
  var
    h: TLibHandle;
  begin
    // the function of SysUtils with the same name does not support Unicode
    h := DynLibs.SafeLoadLibrary(APath);
    if h = NilHandle then
      exit(false);

    try
      ABind(h);
      result := AValidate();
    except
      ABind(NilHandle);
      UnloadLibrary(h);
      raise;
    end;

    if result then
    begin
      AHandle := h;
      ARefs := 1;
    end
    else
    begin
      ABind(NilHandle);
      UnloadLibrary(h);
    end;
  end;

begin
  if AHandle <> NilHandle then
  begin
    Inc(ARefs);
    exit(true);
  end;

  requested := AName;
  if requested = '' then
    requested := AFilename;
  useDefault := requested = '';
  if useDefault then
  begin
    names := ACandidates();
    requested := ADefaultFilename;
  end
  else
    names := [requested];

  for path in LibrarySearchOrder(names, useDefault) do
    if TryCandidate(path) then
      exit(true);

  installed := FindInstalledVersion(requested);
  result := (installed <> '') and TryCandidate(TLibraryPath(installed));
end;

procedure ReleaseLibrary(var AHandle: TLibHandle; var ARefs: LongWord;
  AReserved: boolean; ABind: TBindLibrary);
begin
  if ARefs <= Ord(AReserved) then
    exit;

  Dec(ARefs);
  if ARefs <> 0 then
    exit;

  ABind(NilHandle);
  UnloadLibrary(AHandle);
  AHandle := NilHandle;
end;

end.
