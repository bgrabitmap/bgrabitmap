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
  dynlibs, Math;

const
  {** Usual name of the library, searched if LibJxlFilename is empty }
  LibJxlDefaultFilename =
  {$IF defined(WINDOWS)}
    {$IFDEF WIN64}'libjxl64.dll'{$ELSE}'libjxl32.dll'{$ENDIF}
  {$ELSEIF defined(DARWIN)}
    'libjxl.dylib'
  {$ELSE}
    'libjxl.so'
  {$ENDIF};

var
  {** Name or full path of the library to load, used by the reader, the writer and
    LibJxlLoad without parameter. If it is empty, the usual names are
    searched (on Windows: libjxl64.dll or libjxl32.dll, then libjxl.dll, first
    beside the executable, then in the search path of Windows). Otherwise, only
    this name is tried, except on Linux and macOS: if it has no path and is not
    suitable, an installed version that is the same or newer is searched. }
  LibJxlFilename: string = '';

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

var
  LibJxlHandle: TLibHandle = dynlibs.NilHandle;
  LibJxlRefCount: LongWord = 0;

const
  {** Minimum version supported (encoded as major*1000000 + minor*1000 + patch) }
  LibJxlMinimumVersion = 7000;

function LibJxlLoaded: boolean;
{** Acquires a single shared reader/writer reference until unit finalization. }
procedure NeedLibJxl;
{** Loads the library. Returns True if loaded and all required functions are present.
  If libfilename is specified, it is used instead of LibJxlFilename, with the same
  rules, and the variable is not changed. If the library is already loaded,
  the parameter is ignored. The threads are in another unit: see LibJxlThreadsLoad }
function LibJxlLoad(const libfilename: string = ''): boolean;
{** Unloads the library when the reference count reaches zero }
procedure LibJxlUnload;
{** Masks all floating point exceptions for libjxl and returns the mask in effect before }
function JxlEnterLibrary: TFPUExceptionMask;
{** Restores the floating point exception mask returned by JxlEnterLibrary }
procedure JxlLeaveLibrary(const AMask: TFPUExceptionMask);
{** Version as a string (major.minor.patch) }
function LibJxlVersionString: string;

implementation

uses SysUtils, BGRADynLib;

var
  LoaderLock: TRTLCriticalSection;
  CodecReference: boolean;

function JxlEnterLibrary: TFPUExceptionMask;
begin
  result := MaskFPUExceptions;
end;

procedure JxlLeaveLibrary(const AMask: TFPUExceptionMask);
begin
  RestoreFPUMask(AMask);
end;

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
    Insert('libjxl.0.' + IntToStr(version) + '.dylib', result, length(result));
  Insert('libjxl.dylib', result, length(result));
  {$ELSEIF defined(LINUX)}
  result := nil;
  for version := 30 downto 7 do
    Insert('libjxl.so.0.' + IntToStr(version), result, length(result));
  Insert('libjxl.so', result, length(result));
  {$ELSE}
  // sonames depend on the system, so the name without version comes first
  result := ['libjxl.so'];
  for version := 30 downto 7 do
    Insert('libjxl.so.0.' + IntToStr(version), result, length(result));
  {$ENDIF}
end;

{ Loader: symbol binding }
procedure LoadFunctions(AHandle: TLibHandle);
begin
  Pointer(JxlDecoderVersion) := GetProc(AHandle, 'JxlDecoderVersion');
  Pointer(JxlSignatureCheck) := GetProc(AHandle, 'JxlSignatureCheck');
  Pointer(JxlDecoderCreate) := GetProc(AHandle, 'JxlDecoderCreate');
  Pointer(JxlDecoderReset) := GetProc(AHandle, 'JxlDecoderReset');
  Pointer(JxlDecoderDestroy) := GetProc(AHandle, 'JxlDecoderDestroy');
  Pointer(JxlDecoderSetParallelRunner) := GetProc(AHandle, 'JxlDecoderSetParallelRunner');
  Pointer(JxlDecoderSubscribeEvents) := GetProc(AHandle, 'JxlDecoderSubscribeEvents');
  Pointer(JxlDecoderSetKeepOrientation) := GetProc(AHandle, 'JxlDecoderSetKeepOrientation');
  Pointer(JxlDecoderSetUnpremultiplyAlpha) := GetProc(AHandle, 'JxlDecoderSetUnpremultiplyAlpha');
  Pointer(JxlDecoderSetCoalescing) := GetProc(AHandle, 'JxlDecoderSetCoalescing');
  Pointer(JxlDecoderProcessInput) := GetProc(AHandle, 'JxlDecoderProcessInput');
  Pointer(JxlDecoderSetInput) := GetProc(AHandle, 'JxlDecoderSetInput');
  Pointer(JxlDecoderReleaseInput) := GetProc(AHandle, 'JxlDecoderReleaseInput');
  Pointer(JxlDecoderCloseInput) := GetProc(AHandle, 'JxlDecoderCloseInput');
  Pointer(JxlDecoderGetBasicInfo) := GetProc(AHandle, 'JxlDecoderGetBasicInfo');
  Pointer(JxlDecoderSetPreferredColorProfile) := GetProc(AHandle, 'JxlDecoderSetPreferredColorProfile');
  Pointer(JxlDecoderGetFrameHeader) := GetProc(AHandle, 'JxlDecoderGetFrameHeader');
  Pointer(JxlDecoderImageOutBufferSize) := GetProc(AHandle, 'JxlDecoderImageOutBufferSize');
  Pointer(JxlDecoderSetImageOutBuffer) := GetProc(AHandle, 'JxlDecoderSetImageOutBuffer');

  Pointer(JxlEncoderVersion) := GetProc(AHandle, 'JxlEncoderVersion');
  Pointer(JxlEncoderCreate) := GetProc(AHandle, 'JxlEncoderCreate');
  Pointer(JxlEncoderReset) := GetProc(AHandle, 'JxlEncoderReset');
  Pointer(JxlEncoderDestroy) := GetProc(AHandle, 'JxlEncoderDestroy');
  Pointer(JxlEncoderSetParallelRunner) := GetProc(AHandle, 'JxlEncoderSetParallelRunner');
  Pointer(JxlEncoderGetError) := GetProc(AHandle, 'JxlEncoderGetError');
  Pointer(JxlEncoderProcessOutput) := GetProc(AHandle, 'JxlEncoderProcessOutput');
  Pointer(JxlEncoderSetFrameHeader) := GetProc(AHandle, 'JxlEncoderSetFrameHeader');
  Pointer(JxlEncoderAddImageFrame) := GetProc(AHandle, 'JxlEncoderAddImageFrame');
  Pointer(JxlEncoderCloseFrames) := GetProc(AHandle, 'JxlEncoderCloseFrames');
  Pointer(JxlEncoderCloseInput) := GetProc(AHandle, 'JxlEncoderCloseInput');
  Pointer(JxlEncoderSetColorEncoding) := GetProc(AHandle, 'JxlEncoderSetColorEncoding');
  Pointer(JxlEncoderInitBasicInfo) := GetProc(AHandle, 'JxlEncoderInitBasicInfo');
  Pointer(JxlEncoderInitFrameHeader) := GetProc(AHandle, 'JxlEncoderInitFrameHeader');
  Pointer(JxlEncoderSetBasicInfo) := GetProc(AHandle, 'JxlEncoderSetBasicInfo');
  Pointer(JxlEncoderFrameSettingsSetOption) := GetProc(AHandle, 'JxlEncoderFrameSettingsSetOption');
  Pointer(JxlEncoderUseContainer) := GetProc(AHandle, 'JxlEncoderUseContainer');
  Pointer(JxlEncoderSetFrameLossless) := GetProc(AHandle, 'JxlEncoderSetFrameLossless');
  Pointer(JxlEncoderSetFrameDistance) := GetProc(AHandle, 'JxlEncoderSetFrameDistance');
  Pointer(JxlEncoderDistanceFromQuality) := GetProc(AHandle, 'JxlEncoderDistanceFromQuality');
  Pointer(JxlEncoderFrameSettingsCreate) := GetProc(AHandle, 'JxlEncoderFrameSettingsCreate');
  Pointer(JxlColorEncodingSetToSRGB) := GetProc(AHandle, 'JxlColorEncodingSetToSRGB');
end;

{ Loader: compatibility }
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

function IsSuitable: boolean;
begin
  if not RequiredFunctionsAssigned then exit(false);
  result := JxlDecoderVersion() >= LibJxlMinimumVersion;
end;

{ Loader: status }
function LibJxlLoaded: boolean;
begin
  EnterCriticalSection(LoaderLock);
  try
    result := LibJxlHandle <> dynlibs.NilHandle;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

function LibJxlVersionString: string;
var
  v: LongWord;
  oldMask: TFPUExceptionMask;
begin
  EnterCriticalSection(LoaderLock);
  try
    if not Assigned(JxlDecoderVersion) then exit('');
    oldMask := JxlEnterLibrary;
    try
      v := JxlDecoderVersion();
    finally
      JxlLeaveLibrary(oldMask);
    end;
  finally
    LeaveCriticalSection(LoaderLock);
  end;
  result := IntToStr(v div 1000000) + '.' + IntToStr((v div 1000) mod 1000) + '.' + IntToStr(v mod 1000);
end;

{ Loader: lifetime }
{ Loading runs the static initializers of the library, which can raise
  floating point exceptions when they are not masked }
function InternalLoad(const libfilename: string): boolean;
var
  oldMask: TFPUExceptionMask;
begin
  oldMask := JxlEnterLibrary;
  try
    result := AcquireLibrary(LibJxlHandle, LibJxlRefCount, libfilename,
      LibJxlFilename, LibJxlDefaultFilename, @CandidateNames, @LoadFunctions, @IsSuitable);
  except
    JxlLeaveLibrary(oldMask);
    raise;
  end;
  JxlLeaveLibrary(oldMask);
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

function AcquireDefault: boolean;
begin
  result := InternalLoad('');
end;

procedure NeedLibJxl;
begin
  NeedCodecReference(LoaderLock, CodecReference, @AcquireDefault,
    'Cannot load libjxl (version 0.7 or later required)');
end;

{ Unloading runs the static destructors of the library }
procedure LibJxlUnload;
var
  oldMask: TFPUExceptionMask;
begin
  EnterCriticalSection(LoaderLock);
  try
    oldMask := JxlEnterLibrary;
    try
      ReleaseLibrary(LibJxlHandle, LibJxlRefCount, CodecReference, @LoadFunctions);
    except
      JxlLeaveLibrary(oldMask);
      raise;
    end;
    JxlLeaveLibrary(oldMask);
  finally
    LeaveCriticalSection(LoaderLock);
  end;
end;

initialization
  InitCriticalSection(LoaderLock);

finalization
  FinalizeCodecReference(CodecReference, @LibJxlUnload);
  DoneCriticalSection(LoaderLock);
end.
