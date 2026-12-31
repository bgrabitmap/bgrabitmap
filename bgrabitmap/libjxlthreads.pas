// SPDX-License-Identifier: LGPL-3.0-linking-exception
{ Thread runner of libjxl. This library is separate from libjxl, except in the DLL
  provided with BGRABitmap. It is optional: without it, JPEG XL images are
  processed on a single thread. }

unit libjxlthreads;

{$mode objfpc}{$H+}

interface

uses
  libjxl;

const
  {** Usual name of the library, searched if LibJxlThreadsFilename is empty }
  LibJxlThreadsDefaultFilename =
  {$IF defined(WINDOWS)}
    LibJxlDefaultFilename // the DLL provided with BGRABitmap contains both libraries
  {$ELSEIF defined(DARWIN)}
    'libjxl_threads.dylib'
  {$ELSE}
    'libjxl_threads.so'
  {$ENDIF};

var
  {** Name or full path of the threads library to load, used by the reader, the writer and
    LibJxlThreadsLoad without parameter. If it is empty, the usual names are
    searched (on Windows: libjxl64.dll or libjxl32.dll, then libjxl.dll, first
    beside the executable, then in the search path of Windows). Otherwise, only
    this name is tried, except on Linux and macOS: if it has no path and is not
    suitable, an installed version that is the same or newer is searched.
    It does not depend on LibJxlFilename: if a single DLL contains both libraries,
    set both names }
  LibJxlThreadsFilename: string = '';

  JxlThreadParallelRunner: JxlParallelRunner;
  JxlThreadParallelRunnerCreate: function(const memory_manager: Pointer;
    num_worker_threads: SizeUInt): Pointer; cdecl;
  JxlThreadParallelRunnerDestroy: procedure(runner_opaque: Pointer); cdecl;
  JxlThreadParallelRunnerDefaultNumWorkerThreads: function: SizeUInt; cdecl;

function LibJxlThreadsLoaded: boolean;
{** Loads the library. If libfilename is specified, it is used instead of
    LibJxlThreadsFilename, with the same rules, and the variable is not changed.
    If the library is already loaded, the parameter is ignored.
    Each successful call must be balanced by a call to LibJxlThreadsUnload }

function LibJxlThreadsLoad(const libfilename: string = ''): boolean;
{** Releases a reference. The one of the reader/writer is not affected }

procedure LibJxlThreadsUnload;

{** Acquires a single shared reader/writer reference until unit finalization.
    Returns False if the library is not available. In this case, it is not searched
    again until LibJxlThreadsFilename is changed }
function NeedLibJxlThreads: boolean;

implementation

uses
  SysUtils, DynLibs, Math, BGRADynLib;

var
  LoaderLock: TRTLCriticalSection;
  LibJxlThreadsHandle: TLibHandle = NilHandle;
  LibJxlThreadsRefCount: LongWord = 0;
  CodecReference: boolean;
  // name in effect when the last search by NeedLibJxlThreads failed
  SearchFailed: boolean;
  FailedFilename: string;
  JxlDecoderVersion: function: LongWord; cdecl;

{ Loader: candidate names }
function CandidateNames: TStringArray;
{$IFNDEF WINDOWS}
var
  version: integer;
{$ENDIF}
begin
  {$IF defined(WINDOWS)}
  // the DLL provided in the libjxl folder of the repository contains libjxl
  // and libjxl_threads, then the name without 32/64 suffix
  result := [LibJxlDefaultFilename, 'libjxl.dll'];
  {$ELSEIF defined(DARWIN)}
  result := nil;
  for version := 30 downto 7 do
    Insert('libjxl_threads.0.' + IntToStr(version) + '.dylib', result, length(result));
  Insert('libjxl_threads.dylib', result, length(result));
  {$ELSEIF defined(LINUX)}
  result := nil;
  for version := 30 downto 7 do
    Insert('libjxl_threads.so.0.' + IntToStr(version), result, length(result));
  Insert('libjxl_threads.so', result, length(result));
  {$ELSE}
  // sonames depend on the system, so the name without version comes first
  result := ['libjxl_threads.so'];
  for version := 30 downto 7 do
    Insert('libjxl_threads.so.0.' + IntToStr(version), result, length(result));
  {$ENDIF}
end;

{ Loader: symbol binding }
procedure LoadFunctions(AHandle: TLibHandle);
begin
  Pointer(JxlDecoderVersion) := GetProc(AHandle, 'JxlDecoderVersion');
  JxlThreadParallelRunner := GetProc(AHandle, 'JxlThreadParallelRunner');
  Pointer(JxlThreadParallelRunnerCreate) :=
    GetProc(AHandle, 'JxlThreadParallelRunnerCreate');
  Pointer(JxlThreadParallelRunnerDestroy) :=
    GetProc(AHandle, 'JxlThreadParallelRunnerDestroy');
  Pointer(JxlThreadParallelRunnerDefaultNumWorkerThreads) :=
    GetProc(AHandle, 'JxlThreadParallelRunnerDefaultNumWorkerThreads');
end;

{ Loader: compatibility }
function RequiredFunctionsAssigned: boolean;
begin
  result := Assigned(JxlThreadParallelRunner)
    and Assigned(JxlThreadParallelRunnerCreate)
    and Assigned(JxlThreadParallelRunnerDestroy)
    and Assigned(JxlThreadParallelRunnerDefaultNumWorkerThreads);
end;

function IsSuitable: boolean;
begin
  if not RequiredFunctionsAssigned then
    exit(false);

  // Only a combined library exports a decoder version.
  if not Assigned(JxlDecoderVersion) then
    exit(true);
  result := JxlDecoderVersion() >= LibJxlMinimumVersion;
end;

{ Loader: status }
function LibJxlThreadsLoaded: boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := LibJxlThreadsHandle <> NilHandle;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

{ Loader: lifetime }
function InternalLoad(const libfilename: string): boolean;
var
  mask: TFPUExceptionMask;
begin
  mask := MaskFPUExceptions;
  try
    result := AcquireLibrary(LibJxlThreadsHandle, LibJxlThreadsRefCount, libfilename,
      LibJxlThreadsFilename, LibJxlThreadsDefaultFilename, @CandidateNames, @LoadFunctions, @IsSuitable);
  except
    RestoreFPUMask(mask);
    raise;
  end;
  RestoreFPUMask(mask);
end;

function LibJxlThreadsLoad(const libfilename: string): boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := InternalLoad(libfilename);
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

procedure LibJxlThreadsUnload;
var
  mask: TFPUExceptionMask;
begin
  EnterCriticalSection(LoaderLock);
  try
    mask := MaskFPUExceptions;
    try
      ReleaseLibrary(LibJxlThreadsHandle, LibJxlThreadsRefCount, CodecReference, @LoadFunctions);
    except
      RestoreFPUMask(mask);
      raise;
    end;
    RestoreFPUMask(mask);
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

function NeedLibJxlThreads: boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    if CodecReference then exit(true);
    if SearchFailed and (LibJxlThreadsHandle = NilHandle) and
      (FailedFilename = LibJxlThreadsFilename) then exit(false);

    CodecReference := InternalLoad('');
    SearchFailed := not CodecReference;
    if SearchFailed then FailedFilename := LibJxlThreadsFilename;
    result := CodecReference;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

initialization
  InitCriticalSection(LoaderLock);

finalization
  FinalizeCodecReference(CodecReference, @LibJxlThreadsUnload);
  DoneCriticalSection(LoaderLock);

end.
