// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Dynamic loader for libwebpdemux library that decodes animated WebP images.

  Translated from the C header webp/demux.h of libwebp
  (https://chromium.googlesource.com/webm/libwebp), Copyright 2012 Google Inc.
  All rights reserved, distributed under a BSD-style license. Only the subset
  of the API needed to decode animations (WebPAnimDecoder) is declared here.

  Requires libwebpdemux 0.5 or later. This library is separate from libwebp:
  it is only needed to read animated WebP files. }
unit libwebpdemux;

{$mode objfpc}{$H+}
{$PACKRECORDS C}
{$MINENUMSIZE 4}

interface

uses
  dynlibs, libwebp;

var
  {** Name of the library to load. If empty, a list of usual names is tried
    (on Windows, only LibWebPFilename, as the DLL provided with BGRABitmap
    contains all the libraries) }
  LibWebPDemuxFilename: string = '';

const
  {** Version of the demux ABI the declarations below correspond to (MAJOR(8b) + MINOR(8b)) }
  WEBP_DEMUX_ABI_VERSION = $0107;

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
{** Loads the library. Returns True if loaded and all required functions are present }
function LibWebPDemuxLoad(const libfilename: string = ''): boolean;
{** Unloads the library when the reference count reaches zero }
procedure LibWebPDemuxUnload;
{** Version as a string (major.minor.revision) }
function LibWebPDemuxVersionString: string;

{** Checks whether the data is a WebP file with the animation flag
    (extended format with a VP8X chunk) }
function IsAnimatedWebP(const ABuffer; ACount: SizeUInt): boolean;

implementation

uses SysUtils;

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

function TryLoad(const AName: string): TLibHandle;
begin
  result := dynlibs.NilHandle;
  if AName = '' then exit;
  {$IFDEF WINDOWS}
  if (Pos(PathDelim, AName) = 0) then
  begin
    result := DynLibs.SafeLoadLibrary(ExtractFilePath(ParamStr(0)) + AName);
    if result <> dynlibs.NilHandle then exit;
  end;
  {$ENDIF}
  result := DynLibs.SafeLoadLibrary(AName);
end;

{ Returns the list of library names to try }
function CandidateNames: TStringArray;
begin
  {$IF defined(WINDOWS)}
  // the DLL provided in the libwebp folder of the repository contains libwebp,
  // libwebpdemux and libwebpmux
  result := [LibWebPFilename, AlternateLibWebPFilename];
  {$ELSEIF defined(DARWIN)}
  result := ['/opt/homebrew/lib/libwebpdemux.dylib',
             '/usr/local/lib/libwebpdemux.dylib',
             '/opt/local/lib/libwebpdemux.dylib',
             'libwebpdemux.2.dylib', 'libwebpdemux.dylib'];
  {$ELSEIF defined(BSD)}
  result := ['libwebpdemux.so', 'libwebpdemux.so.2'];
  {$ELSE}
  result := ['libwebpdemux.so.2', 'libwebpdemux.so'];
  {$ENDIF}
end;

function GetProc(AHandle: TLibHandle; const AName: string): Pointer;
begin
  if AHandle = dynlibs.NilHandle then exit(nil);
  result := DynLibs.GetProcedureAddress(AHandle, PChar(AName));
end;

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

function RequiredFunctionsAssigned: boolean;
begin
  result := Assigned(WebPGetDemuxVersion) and
    Assigned(WebPAnimDecoderOptionsInitInternal) and Assigned(WebPAnimDecoderNewInternal) and
    Assigned(WebPAnimDecoderGetInfo) and Assigned(WebPAnimDecoderGetNext) and
    Assigned(WebPAnimDecoderHasMoreFrames) and Assigned(WebPAnimDecoderReset) and
    Assigned(WebPAnimDecoderDelete);
end;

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

procedure InternalUnload;
begin
  if LibWebPDemuxHandle <> dynlibs.NilHandle then
  begin
    DynLibs.UnloadLibrary(LibWebPDemuxHandle);
    LibWebPDemuxHandle := dynlibs.NilHandle;
  end;
  LoadFunctions(dynlibs.NilHandle);
end;

function InternalLoad(const libfilename: string): boolean;
var
  names: TStringArray;
  i: integer;
begin
  if LibWebPDemuxHandle <> dynlibs.NilHandle then
  begin
    Inc(LibWebPDemuxRefCount);
    exit(true);
  end;

  if libfilename <> '' then
    LibWebPDemuxHandle := TryLoad(libfilename)
  else if LibWebPDemuxFilename <> '' then
    LibWebPDemuxHandle := TryLoad(LibWebPDemuxFilename)
  else
  begin
    names := CandidateNames;
    for i := 0 to high(names) do
    begin
      LibWebPDemuxHandle := TryLoad(names[i]);
      if LibWebPDemuxHandle <> dynlibs.NilHandle then break;
    end;
  end;
  if LibWebPDemuxHandle = dynlibs.NilHandle then exit(false);

  LoadFunctions(LibWebPDemuxHandle);
  if not RequiredFunctionsAssigned then
  begin
    InternalUnload;
    exit(false);
  end;

  LibWebPDemuxRefCount := 1;
  result := true;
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

procedure NeedLibWebPDemux;
begin
  EnterCriticalSection(LoaderLock);
  try
    if CodecReference then exit;
    if not InternalLoad('') then
      raise Exception.Create('Cannot load libwebpdemux library, needed for animated WebP (version 0.5 or later)');
    CodecReference := true;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

procedure LibWebPDemuxUnload;
begin
  EnterCriticalSection(LoaderLock);
  try
    if LibWebPDemuxRefCount <= Ord(CodecReference) then exit;
    dec(LibWebPDemuxRefCount);
    if LibWebPDemuxRefCount = 0 then InternalUnload;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

initialization
  InitCriticalSection(LoaderLock);
finalization
  if CodecReference then
  begin
    CodecReference := false;
    LibWebPDemuxUnload;
  end;
  DoneCriticalSection(LoaderLock);
end.
