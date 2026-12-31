// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Dynamic loader for libwebpdemux library that decodes animated WebP images.

  Translated from the C header webp/demux.h of libwebp
  (https://chromium.googlesource.com/webm/libwebp), Copyright 2012 Google Inc.
  All rights reserved, distributed under a BSD-style license. Only the subset
  of the API needed to decode animations (WebPAnimDecoder) is declared here.

  Requires libwebpdemux 0.3 or later (libwebp 0.5 or later). This library is
  separate from libwebp: it is only needed to read animated WebP files. }

unit libwebpdemux;

{$mode objfpc}{$H+}
{$PACKRECORDS C}
{$MINENUMSIZE 4}

interface

uses
  dynlibs, libwebp;

const
  {** Usual name of the library, searched if LibWebPDemuxFilename is empty }
  LibWebPDemuxDefaultFilename =
  {$IF defined(WINDOWS)}
    LibWebPDefaultFilename // the DLL provided with BGRABitmap contains all the libraries
  {$ELSEIF defined(DARWIN)}
    'libwebpdemux.2.dylib'
  {$ELSEIF defined(BSD)}
    'libwebpdemux.so'
  {$ELSE}
    'libwebpdemux.so.2'
  {$ENDIF};

var
  {** Name or full path of the library to load, used by the reader, the writer and
    LibWebPDemuxLoad without parameter. If it is empty, the usual names are
    searched (on Windows: libwebp64.dll or libwebp32.dll, then libwebp.dll, first
    beside the executable, then in the search path of Windows). Otherwise, only
    this name is tried, except on Linux and macOS: if it has no path and is not
    suitable, an installed version that is the same or newer is searched.
    It does not depend on LibWebPFilename: if a single DLL contains all the
    libraries, set all the names }
  LibWebPDemuxFilename: string = '';

const
  {** Version of the demux ABI the declarations below correspond to (MAJOR(8b) + MINOR(8b)) }
  WEBP_DEMUX_ABI_VERSION = $0107;

  {** Minimum version supported (encoded as (major shl 16) or (minor shl 8) or revision).
      libwebpdemux has its own numbering before 1.0: libwebp 0.5.0 provides version 0.3.0 }
  LibWebPDemuxMinimumVersion = $000300;

type
  {** Opaque animation decoder }
  PWebPAnimDecoder = Pointer;

  {** Global options of the animation decoder }
  PWebPAnimDecoderOptions = ^WebPAnimDecoderOptions;
  WebPAnimDecoderOptions = record
    // Output colorspace. Only MODE_RGBA, MODE_BGRA, MODE_rgbA and MODE_bgrA are supported
    color_mode: WEBP_CSP_MODE;
    use_threads: LongInt;              // If true, use multi-threaded decoding
    padding: array[0..6] of LongWord;  // Padding for later use
  end;

  {** Global information about the animation }
  PWebPAnimInfo = ^WebPAnimInfo;
  WebPAnimInfo = record
    canvas_width: LongWord;
    canvas_height: LongWord;
    loop_count: LongWord;              // 0 means infinite
    bgcolor: LongWord;
    frame_count: LongWord;
    pad: array[0..3] of LongWord;      // Padding for later use
  end;

var
  {** Version of the library (encoded as (major shl 16) or (minor shl 8) or revision) }
  WebPGetDemuxVersion: function: LongInt; cdecl;

  WebPAnimDecoderOptionsInitInternal: function(dec_options: PWebPAnimDecoderOptions;
    abi_version: LongInt): LongInt; cdecl;

  WebPAnimDecoderNewInternal: function(const webp_data: PWebPData;
    const dec_options: PWebPAnimDecoderOptions; abi_version: LongInt): PWebPAnimDecoder; cdecl;

  {** Gets global information about the animation. Returns non-zero on success }
  WebPAnimDecoderGetInfo: function(const dec: PWebPAnimDecoder; info: PWebPAnimInfo): LongInt; cdecl;

  {** Fetches the next frame, fully reconstructed on the whole canvas
      (canvas_width * 4 * canvas_height bytes). The buffer is owned by the decoder
      and is valid until the next call to GetNext, Reset or Delete. The timestamp
      is the end time of the frame in milliseconds. Returns non-zero on success }
  WebPAnimDecoderGetNext: function(dec: PWebPAnimDecoder; buf: PPByte;
    timestamp: PLongInt): LongInt; cdecl;

  {** Returns non-zero if some frames are yet to be decoded }
  WebPAnimDecoderHasMoreFrames: function(const dec: PWebPAnimDecoder): LongInt; cdecl;

  {** Restarts decoding from the first frame }
  WebPAnimDecoderReset: procedure(dec: PWebPAnimDecoder); cdecl;

  {** Frees the decoder }
  WebPAnimDecoderDelete: procedure(dec: PWebPAnimDecoder); cdecl;

  LibWebPDemuxHandle: TLibHandle = dynlibs.NilHandle;
  LibWebPDemuxRefCount: LongWord = 0;

{** Initializes the options before modification. Returns 0 in case of version mismatch }
function WebPAnimDecoderOptionsInit(dec_options: PWebPAnimDecoderOptions): LongInt;

{** Creates a decoder. The data must remain unchanged during the lifetime of the
    decoder. _dec_options_ can be nil (MODE_RGBA). Returns nil on error }
function WebPAnimDecoderNew(const webp_data: PWebPData;
  const dec_options: PWebPAnimDecoderOptions): PWebPAnimDecoder;

function LibWebPDemuxLoaded: boolean;

{** Acquires a single shared reader reference until unit finalization.
    Raises an exception if the library cannot be loaded }
procedure NeedLibWebPDemux;

{** Loads the library. Returns True if loaded and all required functions are present.
    If libfilename is specified, it is used instead of
    LibWebPDemuxFilename, with the same rules, and the variable is not changed.
    If the library is already loaded, the parameter is ignored }
function LibWebPDemuxLoad(const libfilename: string = ''): boolean;

{** Unloads the library when the reference count reaches zero }
procedure LibWebPDemuxUnload;

{** Version as a string (major.minor.revision) }
function LibWebPDemuxVersionString: string;

{** Checks whether the data is a WebP file with the animation flag
    (extended format with a VP8X chunk) }
function IsAnimatedWebP(const ABuffer; ACount: SizeUInt): boolean;

implementation

uses SysUtils, BGRADynLib;

var
  LoaderLock: TRTLCriticalSection;
  CodecReference: boolean;

function WebPAnimDecoderOptionsInit(dec_options: PWebPAnimDecoderOptions): LongInt;
begin
  result := WebPAnimDecoderOptionsInitInternal(dec_options, WEBP_DEMUX_ABI_VERSION);
end;

function WebPAnimDecoderNew(const webp_data: PWebPData;
  const dec_options: PWebPAnimDecoderOptions): PWebPAnimDecoder;
begin
  result := WebPAnimDecoderNewInternal(webp_data, dec_options, WEBP_DEMUX_ABI_VERSION);
end;

function IsAnimatedWebP(const ABuffer; ACount: SizeUInt): boolean;
const
  ANIMATION_FLAG = $02;
var
  p: PByte;
begin
  // RIFF header (12 bytes), then VP8X chunk header (8 bytes) and flags (4 bytes)
  p := @ABuffer;
  result := (ACount >= 24) and CompareMem(p, PAnsiChar('RIFF'), 4) and
    CompareMem(p+8, PAnsiChar('WEBP'), 4) and CompareMem(p+12, PAnsiChar('VP8X'), 4) and
    (p[20] and ANIMATION_FLAG <> 0);
end;

{ Loader: candidate names }
function CandidateNames: TStringArray;
begin
  {$IF defined(WINDOWS)}
  // the DLL provided in the libwebp folder of the repository contains libwebp,
  // libwebpdemux and libwebpmux, then the name without 32/64 suffix
  result := [LibWebPDefaultFilename, AlternateLibWebPFilename];
  {$ELSEIF defined(DARWIN)}
  result := ['libwebpdemux.2.dylib', 'libwebpdemux.dylib'];
  {$ELSEIF defined(LINUX)}
  result := ['libwebpdemux.so.2', 'libwebpdemux.so'];
  {$ELSE}
  // sonames depend on the system, so the name without version comes first
  result := ['libwebpdemux.so', 'libwebpdemux.so.2'];
  {$ENDIF}
end;

{ Loader: symbol binding }
procedure LoadFunctions(AHandle: TLibHandle);
begin
  Pointer(WebPGetDemuxVersion) := GetProc(AHandle, 'WebPGetDemuxVersion');
  Pointer(WebPAnimDecoderOptionsInitInternal) := GetProc(AHandle, 'WebPAnimDecoderOptionsInitInternal');
  Pointer(WebPAnimDecoderNewInternal) := GetProc(AHandle, 'WebPAnimDecoderNewInternal');
  Pointer(WebPAnimDecoderGetInfo) := GetProc(AHandle, 'WebPAnimDecoderGetInfo');
  Pointer(WebPAnimDecoderGetNext) := GetProc(AHandle, 'WebPAnimDecoderGetNext');
  Pointer(WebPAnimDecoderHasMoreFrames) := GetProc(AHandle, 'WebPAnimDecoderHasMoreFrames');
  Pointer(WebPAnimDecoderReset) := GetProc(AHandle, 'WebPAnimDecoderReset');
  Pointer(WebPAnimDecoderDelete) := GetProc(AHandle, 'WebPAnimDecoderDelete');
end;

{ Loader: compatibility }
function RequiredFunctionsAssigned: boolean;
begin
  result := Assigned(WebPGetDemuxVersion) and
    Assigned(WebPAnimDecoderOptionsInitInternal) and Assigned(WebPAnimDecoderNewInternal) and
    Assigned(WebPAnimDecoderGetInfo) and Assigned(WebPAnimDecoderGetNext) and
    Assigned(WebPAnimDecoderHasMoreFrames) and Assigned(WebPAnimDecoderReset) and
    Assigned(WebPAnimDecoderDelete);
end;

{ Checks the functions, then the version }
function IsSuitable: boolean;
begin
  if not RequiredFunctionsAssigned then exit(false);
  result := WebPGetDemuxVersion() >= LibWebPDemuxMinimumVersion;
end;

{ Loader: status }
function LibWebPDemuxLoaded: boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := LibWebPDemuxHandle <> dynlibs.NilHandle;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

function LibWebPDemuxVersionString: string;
var
  v: LongInt;
begin
  EnterCriticalSection(LoaderLock);
  try
    if not Assigned(WebPGetDemuxVersion) then exit('');
    v := WebPGetDemuxVersion();
  finally
    LeaveCriticalSection(LoaderLock);
  end;
  result := IntToStr((v shr 16) and $ff) + '.' + IntToStr((v shr 8) and $ff) + '.' + IntToStr(v and $ff);
end;

{ Loader: lifetime }
function InternalLoad(const libfilename: string): boolean;
begin
  result := AcquireLibrary(LibWebPDemuxHandle, LibWebPDemuxRefCount, libfilename,
    LibWebPDemuxFilename, LibWebPDemuxDefaultFilename, @CandidateNames, @LoadFunctions, @IsSuitable);
end;

function LibWebPDemuxLoad(const libfilename: string): boolean;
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

procedure NeedLibWebPDemux;
begin
  NeedCodecReference(LoaderLock, CodecReference, @AcquireDefault,
    'Cannot load libwebpdemux (libwebp 0.5 or later required)');
end;

procedure LibWebPDemuxUnload;
begin
  EnterCriticalSection(LoaderLock);
  try
    ReleaseLibrary(LibWebPDemuxHandle, LibWebPDemuxRefCount, CodecReference, @LoadFunctions);
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

initialization
  InitCriticalSection(LoaderLock);

finalization
  FinalizeCodecReference(CodecReference, @LibWebPDemuxUnload);
  DoneCriticalSection(LoaderLock);
end.
