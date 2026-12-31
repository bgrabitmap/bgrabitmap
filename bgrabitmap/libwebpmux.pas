// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Dynamic loader for libwebpmux library that encodes animated WebP images.

  Translated from the C header webp/mux.h of libwebp
  (https://chromium.googlesource.com/webm/libwebp), Copyright 2011 Google Inc.
  All rights reserved, distributed under a BSD-style license. Only the subset
  of the API needed to encode animations (WebPAnimEncoder) is declared here.

  Requires libwebpmux 0.3 or later (libwebp 0.5 or later). This library is separate from libwebp:
  it is only needed to write animated WebP files. Frames are provided as
  TWebPPicture and encoded with TWebPConfig, both from the libwebp unit. }

unit libwebpmux;

{$mode objfpc}{$H+}
{$PACKRECORDS C}
{$MINENUMSIZE 4}

interface

uses
  dynlibs, libwebp;

const
  {** Usual name of the library, searched if LibWebPMuxFilename is empty }
  LibWebPMuxDefaultFilename =
  {$IF defined(WINDOWS)}
    LibWebPDefaultFilename // the DLL provided with BGRABitmap contains all the libraries
  {$ELSEIF defined(DARWIN)}
    'libwebpmux.3.dylib'
  {$ELSEIF defined(BSD)}
    'libwebpmux.so'
  {$ELSE}
    'libwebpmux.so.3'
  {$ENDIF};

var
  {** Name or full path of the library to load, used by the reader, the writer and
    LibWebPMuxLoad without parameter. If it is empty, the usual names are
    searched (on Windows: libwebp64.dll or libwebp32.dll, then libwebp.dll, first
    beside the executable, then in the search path of Windows). Otherwise, only
    this name is tried, except on Linux and macOS: if it has no path and is not
    suitable, an installed version that is the same or newer is searched.
    It does not depend on LibWebPFilename: if a single DLL contains all the
    libraries, set all the names }
  LibWebPMuxFilename: string = '';

const
  {** Version of the mux ABI the declarations below correspond to (MAJOR(8b) + MINOR(8b)) }
  WEBP_MUX_ABI_VERSION = $0109;

  {** Minimum version supported (encoded as (major shl 16) or (minor shl 8) or revision).
      libwebpmux has its own numbering before 1.0: libwebp 0.5.0 provides version 0.3.0 }
  LibWebPMuxMinimumVersion = $000300;

type
  {** Opaque animation encoder }
  PWebPAnimEncoder = Pointer;

  {** Animation parameters }
  WebPMuxAnimParams = record
    bgcolor: LongWord;      // Background color of the canvas (bits 0-7: alpha, 8-15: red, 16-23: green, 24-31: blue)
    loop_count: LongInt;    // Number of times to repeat the animation (0 = infinite)
  end;

  {** Global options of the animation encoder }
  PWebPAnimEncoderOptions = ^WebPAnimEncoderOptions;
  WebPAnimEncoderOptions = record
    anim_params: WebPMuxAnimParams;
    minimize_size: LongInt;            // If true, minimize the output size (slow)
    kmin, kmax: LongInt;               // Minimum and maximum distance between key frames
    allow_mixed: LongInt;              // If true, may choose lossy or lossless for each frame
    verbose: LongInt;                  // If true, print info and warning messages to stderr
    padding: array[0..3] of LongWord;  // Padding for later use
  end;

var
  {** Version of the library (encoded as (major shl 16) or (minor shl 8) or revision) }
  WebPGetMuxVersion: function: LongInt; cdecl;

  WebPAnimEncoderOptionsInitInternal: function(enc_options: PWebPAnimEncoderOptions;
    abi_version: LongInt): LongInt; cdecl;

  WebPAnimEncoderNewInternal: function(width, height: LongInt;
    const enc_options: PWebPAnimEncoderOptions; abi_version: LongInt): PWebPAnimEncoder; cdecl;

  {** Encodes a frame of the size of the canvas and adds it to the animation.
      The duration of a frame is the timestamp of the next frame minus its timestamp.
      The last call must be with _frame_ = nil to set the duration of the last frame.
      Returns non-zero on success (otherwise frame^.error_code is set) }
  WebPAnimEncoderAdd: function(enc: PWebPAnimEncoder; frame: PWebPPicture;
    timestamp_ms: LongInt; const config: PWebPConfig): LongInt; cdecl;

  {** Assembles the frames into a WebP bitstream, to be freed with WebPDataClear.
      Returns non-zero on success }
  WebPAnimEncoderAssemble: function(enc: PWebPAnimEncoder; webp_data: PWebPData): LongInt; cdecl;

  {** Error message of the last call, owned by the encoder }
  WebPAnimEncoderGetError: function(enc: PWebPAnimEncoder): PAnsiChar; cdecl;

  {** Frees the encoder }
  WebPAnimEncoderDelete: procedure(enc: PWebPAnimEncoder); cdecl;

  LibWebPMuxHandle: TLibHandle = dynlibs.NilHandle;
  LibWebPMuxRefCount: LongWord = 0;

{** Initializes the options before modification. Returns 0 in case of version mismatch }
function WebPAnimEncoderOptionsInit(enc_options: PWebPAnimEncoderOptions): LongInt;

{** Creates an encoder for a canvas of the given size. _enc_options_ can be nil
    (default options). Returns nil on error }
function WebPAnimEncoderNew(width, height: LongInt;
  const enc_options: PWebPAnimEncoderOptions): PWebPAnimEncoder;

{** Frees the data returned by WebPAnimEncoderAssemble }
procedure WebPDataClear(var webp_data: WebPData);

function LibWebPMuxLoaded: boolean;

{** Acquires a single shared writer reference until unit finalization.
    Raises an exception if the library cannot be loaded }
procedure NeedLibWebPMux;

{** Loads the library. Returns True if loaded and all required functions are present.
    If libfilename is specified, it is used instead of
    LibWebPMuxFilename, with the same rules, and the variable is not changed.
    If the library is already loaded, the parameter is ignored }
function LibWebPMuxLoad(const libfilename: string = ''): boolean;

{** Unloads the library when the reference count reaches zero }
procedure LibWebPMuxUnload;

{** Version as a string (major.minor.revision) }
function LibWebPMuxVersionString: string;

implementation

uses SysUtils, BGRADynLib;

var
  LoaderLock: TRTLCriticalSection;
  CodecReference: boolean;
  { WebPFree of the libwebp used by libwebpmux }
  MuxWebPFree: procedure(const data: PByte); cdecl;

function WebPAnimEncoderOptionsInit(enc_options: PWebPAnimEncoderOptions): LongInt;
begin
  result := WebPAnimEncoderOptionsInitInternal(enc_options, WEBP_MUX_ABI_VERSION);
end;

function WebPAnimEncoderNew(width, height: LongInt;
  const enc_options: PWebPAnimEncoderOptions): PWebPAnimEncoder;
begin
  result := WebPAnimEncoderNewInternal(width, height, enc_options, WEBP_MUX_ABI_VERSION);
end;

procedure WebPDataClear(var webp_data: WebPData);
begin
  if webp_data.bytes <> nil then
  begin
    // the data must be freed by the libwebp used by libwebpmux
    if Assigned(MuxWebPFree) then MuxWebPFree(webp_data.bytes)
    else if Assigned(libwebp.WebPFree) then libwebp.WebPFree(webp_data.bytes)
    else raise Exception.Create('WebPFree function not available');
  end;
  webp_data.bytes := nil;
  webp_data.size := 0;
end;

{ Loader: candidate names }
function CandidateNames: TStringArray;
begin
  {$IF defined(WINDOWS)}
  // the DLL provided in the libwebp folder of the repository contains libwebp,
  // libwebpdemux and libwebpmux, then the name without 32/64 suffix
  result := [LibWebPDefaultFilename, AlternateLibWebPFilename];
  {$ELSEIF defined(DARWIN)}
  result := ['libwebpmux.3.dylib', 'libwebpmux.dylib'];
  {$ELSEIF defined(LINUX)}
  result := ['libwebpmux.so.3', 'libwebpmux.so'];
  {$ELSE}
  // sonames depend on the system, so the name without version comes first
  result := ['libwebpmux.so', 'libwebpmux.so.3'];
  {$ENDIF}
end;

{ Loader: symbol binding }
procedure LoadFunctions(AHandle: TLibHandle);
begin
  Pointer(WebPGetMuxVersion) := GetProc(AHandle, 'WebPGetMuxVersion');
  Pointer(WebPAnimEncoderOptionsInitInternal) := GetProc(AHandle, 'WebPAnimEncoderOptionsInitInternal');
  Pointer(WebPAnimEncoderNewInternal) := GetProc(AHandle, 'WebPAnimEncoderNewInternal');
  Pointer(WebPAnimEncoderAdd) := GetProc(AHandle, 'WebPAnimEncoderAdd');
  Pointer(WebPAnimEncoderAssemble) := GetProc(AHandle, 'WebPAnimEncoderAssemble');
  Pointer(WebPAnimEncoderGetError) := GetProc(AHandle, 'WebPAnimEncoderGetError');
  Pointer(WebPAnimEncoderDelete) := GetProc(AHandle, 'WebPAnimEncoderDelete');
  // found on Unix in the libwebp dependency, on Windows if the DLL contains libwebp
  Pointer(MuxWebPFree) := GetProc(AHandle, 'WebPFree');
end;

{ Loader: compatibility }
function RequiredFunctionsAssigned: boolean;
begin
  result := Assigned(WebPGetMuxVersion) and
    Assigned(WebPAnimEncoderOptionsInitInternal) and Assigned(WebPAnimEncoderNewInternal) and
    Assigned(WebPAnimEncoderAdd) and Assigned(WebPAnimEncoderAssemble) and
    Assigned(WebPAnimEncoderGetError) and Assigned(WebPAnimEncoderDelete);
end;

{ Checks the functions, then the version }
function IsSuitable: boolean;
begin
  if not RequiredFunctionsAssigned then exit(false);
  result := WebPGetMuxVersion() >= LibWebPMuxMinimumVersion;
end;

{ Loader: status }
function LibWebPMuxLoaded: boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := LibWebPMuxHandle <> dynlibs.NilHandle;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

function LibWebPMuxVersionString: string;
var
  v: LongInt;
begin
  EnterCriticalSection(LoaderLock);
  try
    if not Assigned(WebPGetMuxVersion) then exit('');
    v := WebPGetMuxVersion();
  finally
    LeaveCriticalSection(LoaderLock);
  end;
  result := IntToStr((v shr 16) and $ff) + '.' + IntToStr((v shr 8) and $ff) + '.' + IntToStr(v and $ff);
end;

{ Loader: lifetime }
function InternalLoad(const libfilename: string): boolean;
begin
  result := AcquireLibrary(LibWebPMuxHandle, LibWebPMuxRefCount, libfilename,
    LibWebPMuxFilename, LibWebPMuxDefaultFilename, @CandidateNames, @LoadFunctions, @IsSuitable);
end;

function LibWebPMuxLoad(const libfilename: string): boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := InternalLoad(libfilename);
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

function AcquireDefault: boolean;
begin
  result := InternalLoad('');
end;

procedure NeedLibWebPMux;
begin
  NeedCodecReference(LoaderLock, CodecReference, @AcquireDefault,
    'Cannot load libwebpmux (libwebp 0.5 or later required)');
end;

procedure LibWebPMuxUnload;
begin
  EnterCriticalSection(LoaderLock);
  try
    ReleaseLibrary(LibWebPMuxHandle, LibWebPMuxRefCount, CodecReference, @LoadFunctions);
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

initialization
  InitCriticalSection(LoaderLock);

finalization
  FinalizeCodecReference(CodecReference, @LibWebPMuxUnload);
  DoneCriticalSection(LoaderLock);
end.
