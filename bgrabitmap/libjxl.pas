// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Dynamic loader for libjxl library that reads and writes the JPEG XL format.

  Translated from the C headers of libjxl (https://github.com/libjxl/libjxl),
  Copyright (c) the JPEG XL Project Authors. All rights reserved.
  The upstream license is reproduced in libjxl/LICENSE.libjxl.txt. Only the subset of the API
  needed to decode and encode images and animations is declared here.

  Requires libjxl 0.7 or later. The optional threads library (libjxl_threads)
  is loaded when available to speed up encoding and decoding. }
unit libjxl;

{$mode objfpc}{$H+}
{$PACKRECORDS C}
{$MINENUMSIZE 4}

interface

uses
  dynlibs;

var
  {** Name of the library to load. If empty, a list of usual names is tried
    (on Windows: jxl64.dll or jxl32.dll, jxl.dll, libjxl.dll) }
  LibJxlFilename: string = '';
  {** Name of the threads library to load. If empty, a list of usual names is tried.
      It is optional. On Windows, the functions may also be included in the main DLL. }
  LibJxlThreadsFilename: string = '';

const
  JXL_TRUE = 1;
  JXL_FALSE = 0;

type
  JXL_BOOL = LongInt;
  PJxlDecoder = Pointer;
  PJxlEncoder = Pointer;
  PJxlEncoderFrameSettings = Pointer;

  { types.h }

  JxlDataType = (
    JXL_TYPE_FLOAT = 0,
    JXL_TYPE_UINT8 = 2,
    JXL_TYPE_UINT16 = 3,
    JXL_TYPE_FLOAT16 = 5);

  JxlEndianness = (
    JXL_NATIVE_ENDIAN = 0,
    JXL_LITTLE_ENDIAN = 1,
    JXL_BIG_ENDIAN = 2);

  PJxlPixelFormat = ^JxlPixelFormat;
  JxlPixelFormat = record
    num_channels: LongWord;
    data_type: JxlDataType;
    endianness: JxlEndianness;
    align: SizeUInt;
  end;

  { codestream_header.h }

  JxlOrientation = (
    JXL_ORIENT_IDENTITY = 1,
    JXL_ORIENT_FLIP_HORIZONTAL = 2,
    JXL_ORIENT_ROTATE_180 = 3,
    JXL_ORIENT_FLIP_VERTICAL = 4,
    JXL_ORIENT_TRANSPOSE = 5,
    JXL_ORIENT_ROTATE_90_CW = 6,
    JXL_ORIENT_ANTI_TRANSPOSE = 7,
    JXL_ORIENT_ROTATE_90_CCW = 8);

  JxlPreviewHeader = record
    xsize: LongWord;
    ysize: LongWord;
  end;

  JxlAnimationHeader = record
    tps_numerator: LongWord;
    tps_denominator: LongWord;
    num_loops: LongWord;
    have_timecodes: JXL_BOOL;
  end;

  PJxlBasicInfo = ^JxlBasicInfo;
  JxlBasicInfo = record
    have_container: JXL_BOOL;
    xsize: LongWord;
    ysize: LongWord;
    bits_per_sample: LongWord;
    exponent_bits_per_sample: LongWord;
    intensity_target: single;
    min_nits: single;
    relative_to_max_display: JXL_BOOL;
    linear_below: single;
    uses_original_profile: JXL_BOOL;
    have_preview: JXL_BOOL;
    have_animation: JXL_BOOL;
    orientation: JxlOrientation;
    num_color_channels: LongWord;
    num_extra_channels: LongWord;
    alpha_bits: LongWord;
    alpha_exponent_bits: LongWord;
    alpha_premultiplied: JXL_BOOL;
    preview: JxlPreviewHeader;
    animation: JxlAnimationHeader;
    intrinsic_xsize: LongWord;
    intrinsic_ysize: LongWord;
    padding: array[0..99] of byte;
  end;

  JxlBlendMode = (
    JXL_BLEND_REPLACE = 0,
    JXL_BLEND_ADD = 1,
    JXL_BLEND_BLEND = 2,
    JXL_BLEND_MULADD = 3,
    JXL_BLEND_MUL = 4);

  JxlBlendInfo = record
    blendmode: JxlBlendMode;
    source: LongWord;
    alpha: LongWord;
    clamp: JXL_BOOL;
  end;

  JxlLayerInfo = record
    have_crop: JXL_BOOL;
    crop_x0: LongInt;
    crop_y0: LongInt;
    xsize: LongWord;
    ysize: LongWord;
    blend_info: JxlBlendInfo;
    save_as_reference: LongWord;
  end;

  PJxlFrameHeader = ^JxlFrameHeader;
  JxlFrameHeader = record
    duration: LongWord;
    timecode: LongWord;
    name_length: LongWord;
    is_last: JXL_BOOL;
    layer_info: JxlLayerInfo;
  end;

  { color_encoding.h }

  JxlColorSpace = (
    JXL_COLOR_SPACE_RGB,
    JXL_COLOR_SPACE_GRAY,
    JXL_COLOR_SPACE_XYB,
    JXL_COLOR_SPACE_UNKNOWN);

  PJxlColorEncoding = ^JxlColorEncoding;
  JxlColorEncoding = record
    color_space: JxlColorSpace;
    white_point: LongInt;
    white_point_xy: array[0..1] of double;
    primaries: LongInt;
    primaries_red_xy: array[0..1] of double;
    primaries_green_xy: array[0..1] of double;
    primaries_blue_xy: array[0..1] of double;
    transfer_function: LongInt;
    gamma: double;
    rendering_intent: LongInt;
  end;

  JxlColorProfileTarget = (
    JXL_COLOR_PROFILE_TARGET_ORIGINAL = 0,
    JXL_COLOR_PROFILE_TARGET_DATA = 1);

  { decode.h }

  JxlSignature = (
    JXL_SIG_NOT_ENOUGH_BYTES = 0,
    JXL_SIG_INVALID = 1,
    JXL_SIG_CODESTREAM = 2,
    JXL_SIG_CONTAINER = 3);

  JxlDecoderStatus = LongInt;

const
  JXL_DEC_SUCCESS = 0;
  JXL_DEC_ERROR = 1;
  JXL_DEC_NEED_MORE_INPUT = 2;
  JXL_DEC_NEED_PREVIEW_OUT_BUFFER = 3;
  JXL_DEC_NEED_IMAGE_OUT_BUFFER = 5;
  JXL_DEC_JPEG_NEED_MORE_OUTPUT = 6;
  JXL_DEC_BOX_NEED_MORE_OUTPUT = 7;
  JXL_DEC_BASIC_INFO = $40;
  JXL_DEC_COLOR_ENCODING = $100;
  JXL_DEC_PREVIEW_IMAGE = $200;
  JXL_DEC_FRAME = $400;
  JXL_DEC_FULL_IMAGE = $1000;
  JXL_DEC_JPEG_RECONSTRUCTION = $2000;
  JXL_DEC_BOX = $4000;
  JXL_DEC_FRAME_PROGRESSION = $8000;
  JXL_DEC_BOX_COMPLETE = $10000;

  { encode.h }

type
  JxlEncoderStatus = LongInt;

const
  JXL_ENC_SUCCESS = 0;
  JXL_ENC_ERROR = 1;
  JXL_ENC_NEED_MORE_OUTPUT = 2;

type
  JxlEncoderError = LongInt;

const
  JXL_ENC_ERR_OK = 0;
  JXL_ENC_ERR_GENERIC = 1;
  JXL_ENC_ERR_OOM = 2;
  JXL_ENC_ERR_JBRD = 3;
  JXL_ENC_ERR_BAD_INPUT = 4;
  JXL_ENC_ERR_NOT_SUPPORTED = $80;
  JXL_ENC_ERR_API_USAGE = $81;

type
  JxlEncoderFrameSettingId = LongInt;

const
  JXL_ENC_FRAME_SETTING_EFFORT = 0;
  JXL_ENC_FRAME_SETTING_DECODING_SPEED = 1;
  JXL_ENC_FRAME_SETTING_MODULAR = 11;
  JXL_ENC_FRAME_SETTING_KEEP_INVISIBLE = 12;
  JXL_ENC_FRAME_SETTING_BROTLI_EFFORT = 32;

type
  { parallel_runner.h }
  JxlParallelRetCode = LongInt;
  JxlParallelRunner = Pointer;

var
  { Decoder }
  JxlDecoderVersion: function: LongWord; cdecl;
  JxlSignatureCheck: function(const buf: PByte; len: SizeUInt): JxlSignature; cdecl;
  JxlDecoderCreate: function(const memory_manager: Pointer): PJxlDecoder; cdecl;
  JxlDecoderReset: procedure(dec: PJxlDecoder); cdecl;
  JxlDecoderDestroy: procedure(dec: PJxlDecoder); cdecl;
  JxlDecoderSetParallelRunner: function(dec: PJxlDecoder; parallel_runner: JxlParallelRunner;
    parallel_runner_opaque: Pointer): JxlDecoderStatus; cdecl;
  JxlDecoderSubscribeEvents: function(dec: PJxlDecoder; events_wanted: LongInt): JxlDecoderStatus; cdecl;
  JxlDecoderSetKeepOrientation: function(dec: PJxlDecoder; skip_reorientation: JXL_BOOL): JxlDecoderStatus; cdecl;
  JxlDecoderSetUnpremultiplyAlpha: function(dec: PJxlDecoder; unpremul_alpha: JXL_BOOL): JxlDecoderStatus; cdecl;
  JxlDecoderSetCoalescing: function(dec: PJxlDecoder; coalescing: JXL_BOOL): JxlDecoderStatus; cdecl;
  JxlDecoderProcessInput: function(dec: PJxlDecoder): JxlDecoderStatus; cdecl;
  JxlDecoderSetInput: function(dec: PJxlDecoder; const data: PByte; size: SizeUInt): JxlDecoderStatus; cdecl;
  JxlDecoderReleaseInput: function(dec: PJxlDecoder): SizeUInt; cdecl;
  JxlDecoderCloseInput: procedure(dec: PJxlDecoder); cdecl;
  JxlDecoderGetBasicInfo: function(const dec: PJxlDecoder; info: PJxlBasicInfo): JxlDecoderStatus; cdecl;
  JxlDecoderSetPreferredColorProfile: function(dec: PJxlDecoder;
    const color_encoding: PJxlColorEncoding): JxlDecoderStatus; cdecl;
  JxlDecoderGetFrameHeader: function(const dec: PJxlDecoder; header: PJxlFrameHeader): JxlDecoderStatus; cdecl;
  JxlDecoderImageOutBufferSize: function(const dec: PJxlDecoder; const format: PJxlPixelFormat;
    size: PSizeUInt): JxlDecoderStatus; cdecl;
  JxlDecoderSetImageOutBuffer: function(dec: PJxlDecoder; const format: PJxlPixelFormat;
    buffer: Pointer; size: SizeUInt): JxlDecoderStatus; cdecl;

  { Encoder }
  JxlEncoderVersion: function: LongWord; cdecl;
  JxlEncoderCreate: function(const memory_manager: Pointer): PJxlEncoder; cdecl;
  JxlEncoderReset: procedure(enc: PJxlEncoder); cdecl;
  JxlEncoderDestroy: procedure(enc: PJxlEncoder); cdecl;
  JxlEncoderSetParallelRunner: function(enc: PJxlEncoder; parallel_runner: JxlParallelRunner;
    parallel_runner_opaque: Pointer): JxlEncoderStatus; cdecl;
  JxlEncoderGetError: function(enc: PJxlEncoder): JxlEncoderError; cdecl;
  JxlEncoderProcessOutput: function(enc: PJxlEncoder; next_out: PPByte; avail_out: PSizeUInt): JxlEncoderStatus; cdecl;
  JxlEncoderSetFrameHeader: function(frame_settings: PJxlEncoderFrameSettings;
    const frame_header: PJxlFrameHeader): JxlEncoderStatus; cdecl;
  JxlEncoderAddImageFrame: function(const frame_settings: PJxlEncoderFrameSettings;
    const pixel_format: PJxlPixelFormat; const buffer: Pointer; size: SizeUInt): JxlEncoderStatus; cdecl;
  JxlEncoderCloseFrames: procedure(enc: PJxlEncoder); cdecl;
  JxlEncoderCloseInput: procedure(enc: PJxlEncoder); cdecl;
  JxlEncoderSetColorEncoding: function(enc: PJxlEncoder; const color: PJxlColorEncoding): JxlEncoderStatus; cdecl;
  JxlEncoderInitBasicInfo: procedure(info: PJxlBasicInfo); cdecl;
  JxlEncoderInitFrameHeader: procedure(frame_header: PJxlFrameHeader); cdecl;
  JxlEncoderSetBasicInfo: function(enc: PJxlEncoder; const info: PJxlBasicInfo): JxlEncoderStatus; cdecl;
  JxlEncoderFrameSettingsSetOption: function(frame_settings: PJxlEncoderFrameSettings;
    option: JxlEncoderFrameSettingId; value: Int64): JxlEncoderStatus; cdecl;
  JxlEncoderUseContainer: function(enc: PJxlEncoder; use_container: JXL_BOOL): JxlEncoderStatus; cdecl;
  JxlEncoderSetFrameLossless: function(frame_settings: PJxlEncoderFrameSettings;
    lossless: JXL_BOOL): JxlEncoderStatus; cdecl;
  JxlEncoderSetFrameDistance: function(frame_settings: PJxlEncoderFrameSettings;
    distance: single): JxlEncoderStatus; cdecl;
  { Available since libjxl 0.9, may be nil }
  JxlEncoderDistanceFromQuality: function(quality: single): single; cdecl;
  JxlEncoderFrameSettingsCreate: function(enc: PJxlEncoder;
    const source: PJxlEncoderFrameSettings): PJxlEncoderFrameSettings; cdecl;
  JxlColorEncodingSetToSRGB: procedure(color_encoding: PJxlColorEncoding; is_gray: JXL_BOOL); cdecl;

  { Threads (optional, may be nil) }
  JxlThreadParallelRunner: JxlParallelRunner;
  JxlThreadParallelRunnerCreate: function(const memory_manager: Pointer;
    num_worker_threads: SizeUInt): Pointer; cdecl;
  JxlThreadParallelRunnerDestroy: procedure(runner_opaque: Pointer); cdecl;
  JxlThreadParallelRunnerDefaultNumWorkerThreads: function: SizeUInt; cdecl;

var
  LibJxlHandle: TLibHandle = dynlibs.NilHandle;
  LibJxlThreadsHandle: TLibHandle = dynlibs.NilHandle;
  LibJxlRefCount: LongWord = 0;

{** Minimum version of libjxl supported (encoded as major*1000000 + minor*1000 + patch) }
const
  LibJxlMinimumVersion = 7000;

function LibJxlLoaded: boolean;
{** Acquires a single shared reader/writer reference until unit finalization. }
procedure NeedLibJxl;
{** Loads the library. Returns True if loaded and all required functions are present }
function LibJxlLoad(const libfilename: string = ''): boolean;
{** Unloads the library when the reference count reaches zero }
procedure LibJxlUnload;
{** Returns True if the thread functions are available }
function LibJxlThreadsAvailable: boolean;
{** Version as a string (major.minor.patch) }
function LibJxlVersionString: string;

implementation

uses SysUtils;

var
  LoaderLock: TRTLCriticalSection;
  CodecReference: boolean;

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

{ Returns the list of library names to try for the given base name
  (for example 'jxl' or 'jxl_threads') }
function CandidateNames(const ABase: string): TStringArray;
var
  minor: integer;
begin
  result := nil;
  {$IF defined(WINDOWS)}
  // name with architecture as provided in the libjxl folder of the repository,
  // then names of official and MSYS2 builds
  result := [ABase + {$IFDEF WIN64}'64'{$ELSE}'32'{$ENDIF} + '.dll',
             ABase + '.dll', 'lib' + ABase + '.dll'];
  {$ELSEIF defined(DARWIN)}
  result := ['/opt/homebrew/lib/lib' + ABase + '.dylib',
             '/usr/local/lib/lib' + ABase + '.dylib',
             'lib' + ABase + '.dylib'];
  {$ELSE}
  // the soname of libjxl contains the minor version (libjxl.so.0.11)
  for minor := 30 downto 7 do
    Insert('lib' + ABase + '.so.0.' + IntToStr(minor), result, length(result));
  Insert('lib' + ABase + '.so', result, length(result));
  {$ENDIF}
end;

function GetProc(AHandle: TLibHandle; const AName: string): Pointer;
begin
  if AHandle = dynlibs.NilHandle then exit(nil);
  result := DynLibs.GetProcedureAddress(AHandle, PChar(AName));
end;

procedure ClearPointers;
begin
  JxlDecoderVersion := nil;
  JxlSignatureCheck := nil;
  JxlDecoderCreate := nil;
  JxlDecoderReset := nil;
  JxlDecoderDestroy := nil;
  JxlDecoderSetParallelRunner := nil;
  JxlDecoderSubscribeEvents := nil;
  JxlDecoderSetKeepOrientation := nil;
  JxlDecoderSetUnpremultiplyAlpha := nil;
  JxlDecoderSetCoalescing := nil;
  JxlDecoderProcessInput := nil;
  JxlDecoderSetInput := nil;
  JxlDecoderReleaseInput := nil;
  JxlDecoderCloseInput := nil;
  JxlDecoderGetBasicInfo := nil;
  JxlDecoderSetPreferredColorProfile := nil;
  JxlDecoderGetFrameHeader := nil;
  JxlDecoderImageOutBufferSize := nil;
  JxlDecoderSetImageOutBuffer := nil;
  JxlEncoderVersion := nil;
  JxlEncoderCreate := nil;
  JxlEncoderReset := nil;
  JxlEncoderDestroy := nil;
  JxlEncoderSetParallelRunner := nil;
  JxlEncoderGetError := nil;
  JxlEncoderProcessOutput := nil;
  JxlEncoderSetFrameHeader := nil;
  JxlEncoderAddImageFrame := nil;
  JxlEncoderCloseFrames := nil;
  JxlEncoderCloseInput := nil;
  JxlEncoderSetColorEncoding := nil;
  JxlEncoderInitBasicInfo := nil;
  JxlEncoderInitFrameHeader := nil;
  JxlEncoderSetBasicInfo := nil;
  JxlEncoderFrameSettingsSetOption := nil;
  JxlEncoderUseContainer := nil;
  JxlEncoderSetFrameLossless := nil;
  JxlEncoderSetFrameDistance := nil;
  JxlEncoderDistanceFromQuality := nil;
  JxlEncoderFrameSettingsCreate := nil;
  JxlColorEncodingSetToSRGB := nil;
  JxlThreadParallelRunner := nil;
  JxlThreadParallelRunnerCreate := nil;
  JxlThreadParallelRunnerDestroy := nil;
  JxlThreadParallelRunnerDefaultNumWorkerThreads := nil;
end;

procedure LoadThreadFunctions(AHandle: TLibHandle);
begin
  JxlThreadParallelRunner := GetProc(AHandle, 'JxlThreadParallelRunner');
  Pointer(JxlThreadParallelRunnerCreate) := GetProc(AHandle, 'JxlThreadParallelRunnerCreate');
  Pointer(JxlThreadParallelRunnerDestroy) := GetProc(AHandle, 'JxlThreadParallelRunnerDestroy');
  Pointer(JxlThreadParallelRunnerDefaultNumWorkerThreads) :=
    GetProc(AHandle, 'JxlThreadParallelRunnerDefaultNumWorkerThreads');
end;

function RequiredFunctionsAssigned: boolean;
begin
  result := Assigned(JxlDecoderVersion) and Assigned(JxlSignatureCheck) and
    Assigned(JxlDecoderCreate) and Assigned(JxlDecoderDestroy) and
    Assigned(JxlDecoderSubscribeEvents) and Assigned(JxlDecoderSetUnpremultiplyAlpha) and
    Assigned(JxlDecoderSetCoalescing) and Assigned(JxlDecoderProcessInput) and
    Assigned(JxlDecoderSetInput) and Assigned(JxlDecoderCloseInput) and
    Assigned(JxlDecoderGetBasicInfo) and Assigned(JxlDecoderSetPreferredColorProfile) and
    Assigned(JxlDecoderGetFrameHeader) and Assigned(JxlDecoderImageOutBufferSize) and
    Assigned(JxlDecoderSetImageOutBuffer) and
    Assigned(JxlEncoderCreate) and Assigned(JxlEncoderDestroy) and
    Assigned(JxlEncoderGetError) and Assigned(JxlEncoderProcessOutput) and
    Assigned(JxlEncoderSetFrameHeader) and Assigned(JxlEncoderAddImageFrame) and
    Assigned(JxlEncoderCloseInput) and Assigned(JxlEncoderSetColorEncoding) and
    Assigned(JxlEncoderInitBasicInfo) and Assigned(JxlEncoderInitFrameHeader) and
    Assigned(JxlEncoderSetBasicInfo) and Assigned(JxlEncoderFrameSettingsSetOption) and
    Assigned(JxlEncoderSetFrameLossless) and Assigned(JxlEncoderSetFrameDistance) and
    Assigned(JxlEncoderFrameSettingsCreate) and Assigned(JxlColorEncodingSetToSRGB);
end;

function LibJxlLoaded: boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := LibJxlHandle <> dynlibs.NilHandle;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

function ThreadFunctionsAssigned: boolean;
begin
  result := Assigned(JxlThreadParallelRunner) and Assigned(JxlThreadParallelRunnerCreate)
    and Assigned(JxlThreadParallelRunnerDestroy)
    and Assigned(JxlThreadParallelRunnerDefaultNumWorkerThreads);
end;

function LibJxlThreadsAvailable: boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := ThreadFunctionsAssigned;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

function LibJxlVersionString: string;
var
  v: LongWord;
begin
  EnterCriticalSection(LoaderLock);
  try
    if not Assigned(JxlDecoderVersion) then exit('');
    v := JxlDecoderVersion();
  finally
    LeaveCriticalSection(LoaderLock);
  end;
  result := IntToStr(v div 1000000) + '.' + IntToStr((v div 1000) mod 1000) + '.' + IntToStr(v mod 1000);
end;

procedure InternalUnload;
begin
  if LibJxlThreadsHandle <> dynlibs.NilHandle then
  begin
    DynLibs.UnloadLibrary(LibJxlThreadsHandle);
    LibJxlThreadsHandle := dynlibs.NilHandle;
  end;
  if LibJxlHandle <> dynlibs.NilHandle then
  begin
    DynLibs.UnloadLibrary(LibJxlHandle);
    LibJxlHandle := dynlibs.NilHandle;
  end;
  ClearPointers;
end;

function InternalLoad(const libfilename: string): boolean;
var
  names: TStringArray;
  i: integer;
begin
  if LibJxlHandle <> dynlibs.NilHandle then
  begin
    Inc(LibJxlRefCount);
    exit(true);
  end;

  if libfilename <> '' then
    LibJxlHandle := TryLoad(libfilename)
  else if LibJxlFilename <> '' then
    LibJxlHandle := TryLoad(LibJxlFilename)
  else
  begin
    names := CandidateNames('jxl');
    for i := 0 to high(names) do
    begin
      LibJxlHandle := TryLoad(names[i]);
      if LibJxlHandle <> dynlibs.NilHandle then break;
    end;
  end;
  if LibJxlHandle = dynlibs.NilHandle then exit(false);

  Pointer(JxlDecoderVersion) := GetProc(LibJxlHandle, 'JxlDecoderVersion');
  Pointer(JxlSignatureCheck) := GetProc(LibJxlHandle, 'JxlSignatureCheck');
  Pointer(JxlDecoderCreate) := GetProc(LibJxlHandle, 'JxlDecoderCreate');
  Pointer(JxlDecoderReset) := GetProc(LibJxlHandle, 'JxlDecoderReset');
  Pointer(JxlDecoderDestroy) := GetProc(LibJxlHandle, 'JxlDecoderDestroy');
  Pointer(JxlDecoderSetParallelRunner) := GetProc(LibJxlHandle, 'JxlDecoderSetParallelRunner');
  Pointer(JxlDecoderSubscribeEvents) := GetProc(LibJxlHandle, 'JxlDecoderSubscribeEvents');
  Pointer(JxlDecoderSetKeepOrientation) := GetProc(LibJxlHandle, 'JxlDecoderSetKeepOrientation');
  Pointer(JxlDecoderSetUnpremultiplyAlpha) := GetProc(LibJxlHandle, 'JxlDecoderSetUnpremultiplyAlpha');
  Pointer(JxlDecoderSetCoalescing) := GetProc(LibJxlHandle, 'JxlDecoderSetCoalescing');
  Pointer(JxlDecoderProcessInput) := GetProc(LibJxlHandle, 'JxlDecoderProcessInput');
  Pointer(JxlDecoderSetInput) := GetProc(LibJxlHandle, 'JxlDecoderSetInput');
  Pointer(JxlDecoderReleaseInput) := GetProc(LibJxlHandle, 'JxlDecoderReleaseInput');
  Pointer(JxlDecoderCloseInput) := GetProc(LibJxlHandle, 'JxlDecoderCloseInput');
  Pointer(JxlDecoderGetBasicInfo) := GetProc(LibJxlHandle, 'JxlDecoderGetBasicInfo');
  Pointer(JxlDecoderSetPreferredColorProfile) := GetProc(LibJxlHandle, 'JxlDecoderSetPreferredColorProfile');
  Pointer(JxlDecoderGetFrameHeader) := GetProc(LibJxlHandle, 'JxlDecoderGetFrameHeader');
  Pointer(JxlDecoderImageOutBufferSize) := GetProc(LibJxlHandle, 'JxlDecoderImageOutBufferSize');
  Pointer(JxlDecoderSetImageOutBuffer) := GetProc(LibJxlHandle, 'JxlDecoderSetImageOutBuffer');

  Pointer(JxlEncoderVersion) := GetProc(LibJxlHandle, 'JxlEncoderVersion');
  Pointer(JxlEncoderCreate) := GetProc(LibJxlHandle, 'JxlEncoderCreate');
  Pointer(JxlEncoderReset) := GetProc(LibJxlHandle, 'JxlEncoderReset');
  Pointer(JxlEncoderDestroy) := GetProc(LibJxlHandle, 'JxlEncoderDestroy');
  Pointer(JxlEncoderSetParallelRunner) := GetProc(LibJxlHandle, 'JxlEncoderSetParallelRunner');
  Pointer(JxlEncoderGetError) := GetProc(LibJxlHandle, 'JxlEncoderGetError');
  Pointer(JxlEncoderProcessOutput) := GetProc(LibJxlHandle, 'JxlEncoderProcessOutput');
  Pointer(JxlEncoderSetFrameHeader) := GetProc(LibJxlHandle, 'JxlEncoderSetFrameHeader');
  Pointer(JxlEncoderAddImageFrame) := GetProc(LibJxlHandle, 'JxlEncoderAddImageFrame');
  Pointer(JxlEncoderCloseFrames) := GetProc(LibJxlHandle, 'JxlEncoderCloseFrames');
  Pointer(JxlEncoderCloseInput) := GetProc(LibJxlHandle, 'JxlEncoderCloseInput');
  Pointer(JxlEncoderSetColorEncoding) := GetProc(LibJxlHandle, 'JxlEncoderSetColorEncoding');
  Pointer(JxlEncoderInitBasicInfo) := GetProc(LibJxlHandle, 'JxlEncoderInitBasicInfo');
  Pointer(JxlEncoderInitFrameHeader) := GetProc(LibJxlHandle, 'JxlEncoderInitFrameHeader');
  Pointer(JxlEncoderSetBasicInfo) := GetProc(LibJxlHandle, 'JxlEncoderSetBasicInfo');
  Pointer(JxlEncoderFrameSettingsSetOption) := GetProc(LibJxlHandle, 'JxlEncoderFrameSettingsSetOption');
  Pointer(JxlEncoderUseContainer) := GetProc(LibJxlHandle, 'JxlEncoderUseContainer');
  Pointer(JxlEncoderSetFrameLossless) := GetProc(LibJxlHandle, 'JxlEncoderSetFrameLossless');
  Pointer(JxlEncoderSetFrameDistance) := GetProc(LibJxlHandle, 'JxlEncoderSetFrameDistance');
  Pointer(JxlEncoderDistanceFromQuality) := GetProc(LibJxlHandle, 'JxlEncoderDistanceFromQuality');
  Pointer(JxlEncoderFrameSettingsCreate) := GetProc(LibJxlHandle, 'JxlEncoderFrameSettingsCreate');
  Pointer(JxlColorEncodingSetToSRGB) := GetProc(LibJxlHandle, 'JxlColorEncodingSetToSRGB');

  if not RequiredFunctionsAssigned or (JxlDecoderVersion() < LibJxlMinimumVersion) then
  begin
    InternalUnload;
    exit(false);
  end;

  // threads: some builds (e.g. single DLL) include them in the main library
  LoadThreadFunctions(LibJxlHandle);
  if not ThreadFunctionsAssigned then
  begin
    if LibJxlThreadsFilename <> '' then
      LibJxlThreadsHandle := TryLoad(LibJxlThreadsFilename)
    else
    begin
      names := CandidateNames('jxl_threads');
      for i := 0 to high(names) do
      begin
        LibJxlThreadsHandle := TryLoad(names[i]);
        if LibJxlThreadsHandle <> dynlibs.NilHandle then break;
      end;
    end;
    LoadThreadFunctions(LibJxlThreadsHandle);
    if not ThreadFunctionsAssigned then
    begin
      if LibJxlThreadsHandle <> dynlibs.NilHandle then
      begin
        DynLibs.UnloadLibrary(LibJxlThreadsHandle);
        LibJxlThreadsHandle := dynlibs.NilHandle;
      end;
      LoadThreadFunctions(dynlibs.NilHandle);
    end;
  end;

  LibJxlRefCount := 1;
  result := true;
end;

function LibJxlLoad(const libfilename: string): boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := InternalLoad(libfilename);
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

procedure NeedLibJxl;
begin
  EnterCriticalSection(LoaderLock);
  try
    if CodecReference then exit;
    if not InternalLoad('') then
      raise Exception.Create('Cannot load libjxl library (version 0.7 or later)');
    CodecReference := true;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

procedure LibJxlUnload;
begin
  EnterCriticalSection(LoaderLock);
  try
    if LibJxlRefCount <= Ord(CodecReference) then exit;
    dec(LibJxlRefCount);
    if LibJxlRefCount = 0 then InternalUnload;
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
    LibJxlUnload;
  end;
  DoneCriticalSection(LoaderLock);
end.
