// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Dynamic loader for libwebpmux library that encodes animated WebP images.

  Translated from the C header webp/mux.h of libwebp
  (https://chromium.googlesource.com/webm/libwebp), Copyright 2011 Google Inc.
  All rights reserved, distributed under a BSD-style license. Only the subset
  of the API needed to encode animations (WebPAnimEncoder) is declared here.

  Requires libwebpmux 0.5 or later. This library is separate from libwebp:
  it is only needed to write animated WebP files. Frames are provided as
  TWebPPicture and encoded with TWebPConfig, both from the libwebp unit. }
unit libwebpmux;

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
  LibWebPMuxFilename: string = '';

const
  {** Version of the mux ABI the declarations below correspond to (MAJOR(8b) + MINOR(8b)) }
  WEBP_MUX_ABI_VERSION = $0109;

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
{** Loads the library. Returns True if loaded and all required functions are present }
function LibWebPMuxLoad(const libfilename: string = ''): boolean;
{** Unloads the library when the reference count reaches zero }
procedure LibWebPMuxUnload;
{** Version as a string (major.minor.revision) }
function LibWebPMuxVersionString: string;

implementation

uses SysUtils;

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
  result := ['/opt/homebrew/lib/libwebpmux.dylib',
             '/usr/local/lib/libwebpmux.dylib',
             '/opt/local/lib/libwebpmux.dylib',
             'libwebpmux.3.dylib', 'libwebpmux.dylib'];
  {$ELSEIF defined(BSD)}
  result := ['libwebpmux.so', 'libwebpmux.so.3'];
  {$ELSE}
  result := ['libwebpmux.so.3', 'libwebpmux.so'];
  {$ENDIF}
end;

function GetProc(AHandle: TLibHandle; const AName: string): Pointer;
begin
  if AHandle = dynlibs.NilHandle then exit(nil);
  result := DynLibs.GetProcedureAddress(AHandle, PChar(AName));
end;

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

function RequiredFunctionsAssigned: boolean;
begin
  result := Assigned(WebPGetMuxVersion) and
    Assigned(WebPAnimEncoderOptionsInitInternal) and Assigned(WebPAnimEncoderNewInternal) and
    Assigned(WebPAnimEncoderAdd) and Assigned(WebPAnimEncoderAssemble) and
    Assigned(WebPAnimEncoderGetError) and Assigned(WebPAnimEncoderDelete);
end;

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

procedure InternalUnload;
begin
  if LibWebPMuxHandle <> dynlibs.NilHandle then
  begin
    DynLibs.UnloadLibrary(LibWebPMuxHandle);
    LibWebPMuxHandle := dynlibs.NilHandle;
  end;
  LoadFunctions(dynlibs.NilHandle);
end;

function InternalLoad(const libfilename: string): boolean;
var
  names: TStringArray;
  i: integer;
begin
  if LibWebPMuxHandle <> dynlibs.NilHandle then
  begin
    Inc(LibWebPMuxRefCount);
    exit(true);
  end;

  if libfilename <> '' then
    LibWebPMuxHandle := TryLoad(libfilename)
  else if LibWebPMuxFilename <> '' then
    LibWebPMuxHandle := TryLoad(LibWebPMuxFilename)
  else
  begin
    names := CandidateNames;
    for i := 0 to high(names) do
    begin
      LibWebPMuxHandle := TryLoad(names[i]);
      if LibWebPMuxHandle <> dynlibs.NilHandle then break;
    end;
  end;
  if LibWebPMuxHandle = dynlibs.NilHandle then exit(false);

  LoadFunctions(LibWebPMuxHandle);
  if not RequiredFunctionsAssigned then
  begin
    InternalUnload;
    exit(false);
  end;

  LibWebPMuxRefCount := 1;
  result := true;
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

procedure NeedLibWebPMux;
begin
  EnterCriticalSection(LoaderLock);
  try
    if CodecReference then exit;
    if not InternalLoad('') then
      raise Exception.Create('Cannot load libwebpmux library, needed for animated WebP (version 0.5 or later)');
    CodecReference := true;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

procedure LibWebPMuxUnload;
begin
  EnterCriticalSection(LoaderLock);
  try
    if LibWebPMuxRefCount <= Ord(CodecReference) then exit;
    dec(LibWebPMuxRefCount);
    if LibWebPMuxRefCount = 0 then InternalUnload;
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
    LibWebPMuxUnload;
  end;
  DoneCriticalSection(LoaderLock);
end.
