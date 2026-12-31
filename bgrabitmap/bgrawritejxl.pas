// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Implements the writer for the JPEG XL format (relies on external libjxl library).
  Static images are written with the standard writer interface and animations
  can be written with AnimationWrite (see also BGRAAnimatedGif). }

unit BGRAWriteJxl;

{$mode objfpc}{$H+}

interface

uses
  BGRAClasses, SysUtils, FPImage, BGRABitmapTypes, libjxl, libjxlthreads;

type
  {* Provides the frame of the given index to the writer. The image must
     have the size of the canvas and must remain valid until the next call }
  TJxlGetFrameEvent = procedure(AIndex: integer; out AImage: TBGRACustomBitmap;
    out ADelayMs: integer) of object;

  {* Extends the TFPCustomImageWriter to write the JPEG XL image format }
  TBGRAWriterJxl = class(TFPCustomImageWriter)
  protected
    FLossless: boolean;
    FQualityPercent: single;
    FCompressionEffort: integer;
    FSingleImage: TBGRACustomBitmap;
    procedure SetCompressionEffort(AValue: integer);
    procedure SetQualityPercent(AValue: single);
    function GetEffectiveLossless: boolean;
    {** Configures the frame settings of the encoder. Override and optionally
        call inherited to set other options }
    procedure ConfigureFrameSettings({%H-}AEncoder: PJxlEncoder;
      ASettings: PJxlEncoderFrameSettings); virtual;
    procedure GetSingleFrame({%H-}AIndex: integer; out AImage: TBGRACustomBitmap;
      out ADelayMs: integer);
    procedure Encode(Str: TStream; AWidth, AHeight, AFrameCount, ALoopCount: integer;
      AHasAlpha, AAnimated: boolean; AGetFrame: TJxlGetFrameEvent);
    procedure InternalWrite(Str: TStream; Img: TFPCustomImage); override;
  public
    constructor Create; override;
    {** Writes an animation of _AFrameCount_ frames. Each frame is provided by
        _AGetFrame_ and must be composed on the whole canvas. _ALoopCount_ is
        the number of times the animation is played (0 for infinite).
        _AHasAlpha_ specifies if an alpha channel is stored.
        A frame with a zero duration is a layer of the next frame, so it is
        not a separate frame when reading the file }
    procedure AnimationWrite(Str: TStream; AWidth, AHeight, AFrameCount,
      ALoopCount: integer; AHasAlpha: boolean; AGetFrame: TJxlGetFrameEvent);
  published
    {** Defines the quality when saving the file, 100 being lossless. Ignored
        if _Lossless_ is set to True }
    property QualityPercent: single read FQualityPercent write SetQualityPercent;
    {** If Lossless is set to True, the _QualityPercent_ property is ignored }
    property Lossless: boolean read FLossless write FLossless;
    {** Encoding effort from 1 (fastest) to 9 (highest supported across all runtime versions), default 7 }
    property CompressionEffort: integer read FCompressionEffort write SetCompressionEffort default 7;
  end;

implementation

uses Math,
  BGRABitmap; // Initializes BGRABitmapFactory for standalone FPImage use.

{ Same mapping as JxlEncoderDistanceFromQuality (libjxl 0.9+) }
function DistanceFromQuality(AQuality: single): single;
var
  Mask: TFPUExceptionMask;
begin
  if Assigned(JxlEncoderDistanceFromQuality) then
  begin
    Mask := JxlEnterLibrary;
    try
      result := JxlEncoderDistanceFromQuality(AQuality);
    except
      JxlLeaveLibrary(Mask);
      raise;
    end;
    JxlLeaveLibrary(Mask);
    Exit;
  end;
  if AQuality >= 100 then result := 0
  else if AQuality >= 30 then result := 0.1 + (100 - AQuality) * 0.09
  else result := 53/3000 * AQuality * AQuality - 23/20 * AQuality + 25;
end;

{ TBGRAWriterJxl }

procedure TBGRAWriterJxl.SetCompressionEffort(AValue: integer);
begin
  if (AValue < 1) or (AValue > 9) then
    raise ERangeError.Create('JPEG XL compression effort must be between 1 and 9');
  FCompressionEffort := AValue;
end;

procedure TBGRAWriterJxl.SetQualityPercent(AValue: single);
begin
  if (AValue < 0) or (AValue > 100) then
    raise ERangeError.Create('JPEG XL quality must be between 0 and 100');
  FQualityPercent := AValue;
end;

function TBGRAWriterJxl.GetEffectiveLossless: boolean;
begin
  result := Lossless or (DistanceFromQuality(QualityPercent) < 0.01);
end;

procedure TBGRAWriterJxl.ConfigureFrameSettings(AEncoder: PJxlEncoder;
  ASettings: PJxlEncoderFrameSettings);
begin
  if JxlEncoderFrameSettingsSetOption(ASettings, JXL_ENC_FRAME_SETTING_EFFORT,
    CompressionEffort) <> JXL_ENC_SUCCESS then
    raise exception.Create('Invalid JPEG XL compression effort');
  if GetEffectiveLossless then
  begin
    if JxlEncoderSetFrameLossless(ASettings, JXL_TRUE) <> JXL_ENC_SUCCESS then
      raise exception.Create('Cannot set JPEG XL lossless mode');
  end else
  begin
    if JxlEncoderSetFrameDistance(ASettings,
      EnsureRange(DistanceFromQuality(QualityPercent), 0.01, 25)) <> JXL_ENC_SUCCESS then
      raise exception.Create('Cannot set JPEG XL quality');
  end;
end;

procedure TBGRAWriterJxl.GetSingleFrame(AIndex: integer; out
  AImage: TBGRACustomBitmap; out ADelayMs: integer);
begin
  AImage := FSingleImage;
  ADelayMs := 0;
end;

procedure TBGRAWriterJxl.Encode(Str: TStream; AWidth, AHeight, AFrameCount,
  ALoopCount: integer; AHasAlpha, AAnimated: boolean; AGetFrame: TJxlGetFrameEvent);
const
  OutputChunkSize = 65536;
var
  enc: PJxlEncoder;
  runner: Pointer;
  info: JxlBasicInfo;
  colorEncoding: JxlColorEncoding;
  settings: PJxlEncoderFrameSettings;
  frameHeader: JxlFrameHeader;
  pixelFormat: JxlPixelFormat;
  buffer: TBytes;
  output: array of byte;
  nextOut: PByte;
  availOut: SizeUInt;
  status: JxlEncoderStatus;
  Mask: TFPUExceptionMask;
  i, x, y, delayMs: integer;
  image: TBGRACustomBitmap;
  psrc: PBGRAPixel;
  pdest: PByte;

  procedure RaiseEncoderError(AMessage: string);
  begin
    raise exception.Create(AMessage + ' (error ' + IntToStr(JxlEncoderGetError(enc)) + ')');
  end;

begin
  if (AWidth <= 0) or (AHeight <= 0) then
    raise exception.Create('Image of zero size');
  if AFrameCount <= 0 then
    raise exception.Create('No frame defined');
  NeedLibJxl;

  Mask := JxlEnterLibrary;
  enc := nil;
  runner := nil;
  try
    try
      enc := JxlEncoderCreate(nil);
      if enc = nil then raise exception.Create('Cannot create JPEG XL encoder');
      if Assigned(JxlEncoderSetParallelRunner) and NeedLibJxlThreads then
      begin
        runner := JxlThreadParallelRunnerCreate(nil, JxlThreadParallelRunnerDefaultNumWorkerThreads());
        if runner <> nil then
          JxlEncoderSetParallelRunner(enc, JxlThreadParallelRunner, runner);
      end;

      JxlEncoderInitBasicInfo(@info);
      info.xsize := AWidth;
      info.ysize := AHeight;
      info.bits_per_sample := 8;
      info.exponent_bits_per_sample := 0;
      info.num_color_channels := 3;
      if AHasAlpha then
      begin
        info.num_extra_channels := 1;
        info.alpha_bits := 8;
        info.alpha_exponent_bits := 0;
      end else
      begin
        info.num_extra_channels := 0;
        info.alpha_bits := 0;
      end;
      // lossless requires to keep the original color space
      if GetEffectiveLossless then
        info.uses_original_profile := JXL_TRUE
      else
        info.uses_original_profile := JXL_FALSE;
      if AAnimated then
      begin
        info.have_animation := JXL_TRUE;
        info.animation.tps_numerator := 1000; // ticks are milliseconds
        info.animation.tps_denominator := 1;
        info.animation.num_loops := max(ALoopCount, 0);
        info.animation.have_timecodes := JXL_FALSE;
      end;
      if JxlEncoderSetBasicInfo(enc, @info) <> JXL_ENC_SUCCESS then
        RaiseEncoderError('Cannot set JPEG XL header');

      JxlColorEncodingSetToSRGB(@colorEncoding, JXL_FALSE);
      if JxlEncoderSetColorEncoding(enc, @colorEncoding) <> JXL_ENC_SUCCESS then
        RaiseEncoderError('Cannot set JPEG XL color encoding');

      settings := JxlEncoderFrameSettingsCreate(enc, nil);
      if settings = nil then RaiseEncoderError('Cannot create JPEG XL frame settings');
      ConfigureFrameSettings(enc, settings);

      if AHasAlpha then pixelFormat.num_channels := 4
      else pixelFormat.num_channels := 3;
      pixelFormat.data_type := JXL_TYPE_UINT8;
      pixelFormat.endianness := JXL_NATIVE_ENDIAN;
      pixelFormat.align := 0;
      if SizeUInt(AWidth) > SizeUInt(High(SizeInt)) div pixelFormat.num_channels div SizeUInt(AHeight) then
        raise ERangeError.Create('JPEG XL frame buffer too large');
      SetLength({%H-}buffer, SizeInt(AWidth) * AHeight * SizeInt(pixelFormat.num_channels));

      for i := 0 to AFrameCount-1 do
      begin
        AGetFrame(i, image, delayMs);
        if (image = nil) or (image.Width <> AWidth) or (image.Height <> AHeight) then
          raise exception.Create('Frames must have the size of the image');

        if AAnimated then
        begin
          JxlEncoderInitFrameHeader(@frameHeader);
          frameHeader.duration := max(delayMs, 0);
          if JxlEncoderSetFrameHeader(settings, @frameHeader) <> JXL_ENC_SUCCESS then
            RaiseEncoderError('Cannot set JPEG XL frame header');
        end;

        // convert to RGB(A) from top to bottom
        pdest := @buffer[0];
        for y := 0 to AHeight-1 do
        begin
          psrc := image.ScanLine[y];
          if AHasAlpha then
            for x := 0 to AWidth-1 do
            begin
              pdest[0] := psrc^.red;
              pdest[1] := psrc^.green;
              pdest[2] := psrc^.blue;
              pdest[3] := psrc^.alpha;
              inc(pdest, 4);
              inc(psrc);
            end
          else
            for x := 0 to AWidth-1 do
            begin
              pdest[0] := psrc^.red;
              pdest[1] := psrc^.green;
              pdest[2] := psrc^.blue;
              inc(pdest, 3);
              inc(psrc);
            end;
        end;

        if JxlEncoderAddImageFrame(settings, @pixelFormat, @buffer[0], length(buffer)) <> JXL_ENC_SUCCESS then
          RaiseEncoderError('Cannot add JPEG XL frame');
      end;
      buffer := nil;
      JxlEncoderCloseInput(enc);

      SetLength({%H-}output, OutputChunkSize);
      repeat
        nextOut := @output[0];
        availOut := length(output);
        status := JxlEncoderProcessOutput(enc, @nextOut, @availOut);
        if availOut < SizeUInt(length(output)) then
          Str.WriteBuffer(output[0], SizeUInt(length(output)) - availOut);
      until status <> JXL_ENC_NEED_MORE_OUTPUT;
      if status <> JXL_ENC_SUCCESS then
        RaiseEncoderError('Error encoding JPEG XL');
    finally
      if enc <> nil then JxlEncoderDestroy(enc);
      if runner <> nil then JxlThreadParallelRunnerDestroy(runner);
    end;
  except
    JxlLeaveLibrary(Mask);
    raise;
  end;
  JxlLeaveLibrary(Mask);
end;

procedure TBGRAWriterJxl.InternalWrite(Str: TStream; Img: TFPCustomImage);
var
  ownImage: boolean;
begin
  ownImage := not (Img is TBGRACustomBitmap);
  if ownImage then
    FSingleImage := BGRABitmapFactory.Create(Img)
  else
    FSingleImage := TBGRACustomBitmap(Img);
  try
    Encode(Str, FSingleImage.Width, FSingleImage.Height, 1, 0,
      FSingleImage.HasTransparentPixels, false, @GetSingleFrame);
  finally
    if ownImage then FSingleImage.Free;
    FSingleImage := nil;
  end;
end;

constructor TBGRAWriterJxl.Create;
begin
  inherited Create;
  FLossless := True;
  FQualityPercent := 90;
  FCompressionEffort := 7;
end;

procedure TBGRAWriterJxl.AnimationWrite(Str: TStream; AWidth, AHeight,
  AFrameCount, ALoopCount: integer; AHasAlpha: boolean; AGetFrame: TJxlGetFrameEvent);
begin
  Encode(Str, AWidth, AHeight, AFrameCount, ALoopCount, AHasAlpha, true, AGetFrame);
end;

initialization
  BGRARegisterImageWriter(ifJxl, TBGRAWriterJxl, True, 'JPEG XL Image Format', 'jxl');

end.
