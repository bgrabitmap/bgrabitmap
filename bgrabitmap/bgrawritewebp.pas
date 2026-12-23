// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Implements the writer for the WebP format (relies on external libwebp library).
  Static images are written with the standard writer interface and animations
  can be written with AnimationWrite (see also BGRAAnimatedGif), which requires
  the libwebpmux library in addition to libwebp. }
unit BGRAWriteWebP;

{$mode objfpc}{$H+}

interface

uses
  BGRAClasses, SysUtils, FPimage, BGRABitmapTypes, libwebp, libwebpmux;

type
  {* Provides the frame of the given index to the writer. The image must
     have the size of the canvas and must remain valid until the next call }
  TWebPGetFrameEvent = procedure(AIndex: integer; out AImage: TBGRACustomBitmap;
    out ADelayMs: integer) of object;

  {* Extends the TFPCustomImageWriter to write the WebP image format }
  TBGRAWriterWebP = class(TFPCustomImageWriter)
  protected
    FLossless: boolean;
    FQualityPercent: Single;
    FCompressionEffort: Integer;
    procedure SetCompressionEffort(AValue: Integer);
    {** Configure an initialized libwebp encoder. Override and optionally call
        inherited before setting exact method, quality or other WebP options.
        The resulting configuration is validated before importing pixels.
        It also applies to each frame of an animation. }
    procedure ConfigureEncoder(var AConfig: TWebPConfig); virtual;
    {** Configure the initialized options of the animation encoder (loop count
        is already set). Override to set key frames or mixed compression }
    procedure ConfigureAnimEncoder(var {%H-}AOptions: WebPAnimEncoderOptions); virtual;
    procedure InitConfig(out AConfig: TWebPConfig);
    procedure ImportPicture(var APicture: TWebPPicture; AImage: TBGRACustomBitmap);
    procedure WriteData(Stream: TStream; AData: PByte; ASize: SizeUInt);
    procedure InternalWrite(Stream: TStream; Img: TFPCustomImage); override;

  public
    constructor Create; override;
    {** Writes an animation of _AFrameCount_ frames. Each frame is provided by
        _AGetFrame_ and must be composed on the whole canvas. _ALoopCount_ is
        the number of times the animation is played (0 for infinite).
        Consecutive identical frames may be merged by the encoder. If only one
        frame remains, a still image is written, without duration nor loop count.
        The duration of a frame is limited to 16777215 ms (about 4.6 hours) }
    procedure AnimationWrite(Stream: TStream; AWidth, AHeight, AFrameCount,
      ALoopCount: integer; AGetFrame: TWebPGetFrameEvent);

  published
    {** Defines the quality when saving the file, 100 being the maximum but not
        necessarily lossless }
    property QualityPercent: single read FQualityPercent write FQualityPercent;
    {** If Lossless is set to True, the _QualityPercent_ property is ignored }
    property Lossless: boolean read FLossless write FLossless;
    {** Encoding effort from 0 (fastest) to 9 (most compression), default 6.
        In lossless mode, selects libwebp's lossless preset. In lossy mode,
        selects method (CompressionEffort*2+1) div 3 without changing quality. }
    property CompressionEffort: Integer read FCompressionEffort write SetCompressionEffort default 6;
  end;

implementation

uses Math,
  BGRABitmap; // Ensures BGRABitmapFactory is initialized.

var
  MyLibWebPLoaded: boolean;

procedure NeedLibWebP;
begin
  if not MyLibWebPLoaded then
  begin
    if not LibWebPLoad then
      raise exception.Create('Cannot find libwebp library ('+LibWebPFilename+')');
    MyLibWebPLoaded:= true;
  end;
  if not (Assigned(WebPConfigInitInternal) and Assigned(WebPConfigLosslessPreset)
    and Assigned(WebPValidateConfig) and Assigned(WebPPictureInitInternal)
    and Assigned(WebPPictureImportRGBA) and Assigned(WebPPictureImportBGRA)
    and Assigned(WebPPictureFree) and Assigned(WebPEncode)
    and Assigned(WebPMemoryWriterInit) and Assigned(WebPMemoryWriterClear)
    and Assigned(WebPMemoryWrite)) then
    raise exception.Create('libwebp does not provide the required encoder API');
end;

{ TBGRAWriterWebP }

procedure TBGRAWriterWebP.SetCompressionEffort(AValue: Integer);
begin
  if (AValue < 0) or (AValue > 9) then
    raise ERangeError.Create('WebP compression effort must be between 0 and 9');
  FCompressionEffort := AValue;
end;

procedure TBGRAWriterWebP.ConfigureEncoder(var AConfig: TWebPConfig);
begin
  if Lossless then
  begin
    if WebPConfigLosslessPreset(@AConfig, CompressionEffort) = 0 then
      raise exception.Create('Invalid WebP lossless compression effort');
  end else
  begin
    AConfig.lossless := 0;
    AConfig.quality := QualityPercent;
    AConfig.method := (CompressionEffort * 2 + 1) div 3;
  end;
end;

procedure TBGRAWriterWebP.ConfigureAnimEncoder(var AOptions: WebPAnimEncoderOptions);
begin
  // default options
end;

procedure TBGRAWriterWebP.InitConfig(out AConfig: TWebPConfig);
begin
  FillChar({%H-}AConfig, SizeOf(AConfig), 0);
  if WebPConfigInit(@AConfig) = 0 then
    raise exception.Create('Incompatible libwebp encoder ABI');
  // Old versions of libwebp (like 1.0.3, formerly provided for Windows) do not
  // set qmin and qmax, which were padding. An animation can be encoded by
  // another, more recent build of libwebp (the one used by libwebpmux), for
  // which qmax = 0 would force the lowest quality.
  if AConfig.qmax = 0 then AConfig.qmax := 100;
  ConfigureEncoder(AConfig);
  if WebPValidateConfig(@AConfig) = 0 then
    raise exception.Create('Invalid WebP encoder configuration');
end;

{ Imports the pixels of an image with top-down line order into an initialized picture }
procedure TBGRAWriterWebP.ImportPicture(var APicture: TWebPPicture;
  AImage: TBGRACustomBitmap);
var
  imported: Integer;
begin
  APicture.width := AImage.Width;
  APicture.height := AImage.Height;
  {$PUSH}{$WARNINGS OFF}
  if TBGRAPixel_RGBAOrder then
    imported := WebPPictureImportRGBA(@APicture, AImage.DataByte, AImage.RowSize)
  else
    imported := WebPPictureImportBGRA(@APicture, AImage.DataByte, AImage.RowSize);
  {$POP}
  if imported = 0 then
    raise exception.CreateFmt('Error importing WebP pixels (code %d)', [APicture.error_code]);
end;

procedure TBGRAWriterWebP.WriteData(Stream: TStream; AData: PByte; ASize: SizeUInt);
const
  CopySize = 65536;
var
  remain, toWrite: SizeUInt;
begin
  remain := ASize;
  while remain > 0 do
  begin
    if remain > CopySize then toWrite := CopySize
    else toWrite := remain;
    Stream.WriteBuffer(AData^, toWrite);
    inc(AData, toWrite);
    dec(remain, toWrite);
  end;
end;

procedure TBGRAWriterWebP.InternalWrite(Stream: TStream; Img: TFPCustomImage);
var
  saveFrom: TBGRACustomBitmap;
  config: TWebPConfig;
  picture: TWebPPicture;
  output: TWebPMemoryWriter;
  oldMask: TFPUExceptionMask;
begin
  NeedLibWebP;
  InitConfig(config);
  if WebPPictureInit(@picture) = 0 then
    raise exception.Create('Incompatible libwebp picture ABI');
  WebPMemoryWriterInit(@output);
  saveFrom := nil;
  oldMask := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide,
                    exOverflow, exUnderflow, exPrecision]);
  try
    try
      saveFrom := BGRABitmapFactory.Create(Img);
      if saveFrom.LineOrder = riloBottomToTop then
        saveFrom.VerticalFlip;

      picture.use_argb := config.lossless;
      picture.writer := WebPMemoryWrite;
      picture.custom_ptr := @output;
      ImportPicture(picture, saveFrom);
      if WebPEncode(@config, @picture) = 0 then
        raise exception.CreateFmt('Error encoding WebP (code %d)', [picture.error_code]);

      WriteData(Stream, output.mem, output.size);
    finally
      WebPMemoryWriterClear(@output);
      WebPPictureFree(@picture);
      saveFrom.Free;
    end;
  except
    // not in the finally block: on Win64, the unwinding would discard the change
    SetExceptionMask(oldMask);
    raise;
  end;
  SetExceptionMask(oldMask);
end;

procedure TBGRAWriterWebP.AnimationWrite(Stream: TStream; AWidth, AHeight,
  AFrameCount, ALoopCount: integer; AGetFrame: TWebPGetFrameEvent);
const
  MaxDurationMs = 1 shl 24 - 1; // stored in 24 bits
var
  config: TWebPConfig;
  options: WebPAnimEncoderOptions;
  enc: PWebPAnimEncoder;
  picture: TWebPPicture;
  data: WebPData;
  image, flipped: TBGRACustomBitmap;
  i, delayMs: integer;
  timestamp: Int64;
  oldMask: TFPUExceptionMask;

  procedure RaiseEncoderError(const AMessage: string);
  var
    details: string;
  begin
    details := string(WebPAnimEncoderGetError(enc));
    if details <> '' then
      raise exception.Create(AMessage + ': ' + details)
    else
      raise exception.Create(AMessage);
  end;

begin
  if (AWidth < 1) or (AHeight < 1) then
    raise exception.Create('Invalid WebP animation size');
  if AFrameCount < 1 then
    raise exception.Create('No frame to write');
  if (ALoopCount < 0) or (ALoopCount > 65535) then
    raise ERangeError.Create('WebP loop count must be between 0 and 65535');
  if not Assigned(AGetFrame) then
    raise exception.Create('No frame provider');
  NeedLibWebP;
  NeedLibWebPMux;
  InitConfig(config);

  FillChar({%H-}options, SizeOf(options), 0);
  if WebPAnimEncoderOptionsInit(@options) = 0 then
    raise exception.Create('Incompatible libwebpmux version');
  options.anim_params.loop_count := ALoopCount;
  options.anim_params.bgcolor := 0; // frames are composed on a transparent canvas
  ConfigureAnimEncoder(options);

  data.bytes := nil;
  data.size := 0;
  enc := nil;
  oldMask := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide,
                    exOverflow, exUnderflow, exPrecision]);
  try
    try
      enc := WebPAnimEncoderNew(AWidth, AHeight, @options);
      if enc = nil then
        raise exception.Create('Error creating WebP animation encoder');
      timestamp := 0;
      for i := 0 to AFrameCount-1 do
      begin
        image := nil;
        delayMs := 0;
        AGetFrame(i, image, delayMs);
        if (image = nil) or (image.Width <> AWidth) or (image.Height <> AHeight) then
          raise exception.Create('Frame must have the size of the canvas');
        if delayMs > MaxDurationMs then
          raise ERangeError.CreateFmt('WebP frame duration cannot exceed %d ms', [MaxDurationMs]);
        if timestamp > High(LongInt) then
          raise ERangeError.Create('WebP animation too long');

        if WebPPictureInit(@picture) = 0 then
          raise exception.Create('Incompatible libwebp picture ABI');
        flipped := nil;
        try
          if image.LineOrder = riloBottomToTop then
          begin
            flipped := image.Duplicate;
            flipped.VerticalFlip;
            image := flipped;
          end;
          // the animation encoder works on ARGB pictures
          picture.use_argb := 1;
          ImportPicture(picture, image);
          if WebPAnimEncoderAdd(enc, @picture, timestamp, @config) = 0 then
            RaiseEncoderError('Error encoding WebP animation frame');
        finally
          WebPPictureFree(@picture);
          flipped.Free;
        end;
        if delayMs > 0 then inc(timestamp, delayMs);
      end;
      // the last timestamp determines the duration of the last frame
      if timestamp > High(LongInt) then
        raise ERangeError.Create('WebP animation too long');
      if WebPAnimEncoderAdd(enc, nil, timestamp, nil) = 0 then
        RaiseEncoderError('Error ending WebP animation');
      if WebPAnimEncoderAssemble(enc, @data) = 0 then
        RaiseEncoderError('Error assembling WebP animation');

      WriteData(Stream, data.bytes, data.size);
    finally
      WebPDataClear(data);
      if enc <> nil then WebPAnimEncoderDelete(enc);
    end;
  except
    // not in the finally block: on Win64, the unwinding would discard the change
    SetExceptionMask(oldMask);
    raise;
  end;
  SetExceptionMask(oldMask);
end;

constructor TBGRAWriterWebP.Create;
begin
  inherited Create;
  FQualityPercent := 100;
  FLossless:= True;
  FCompressionEffort := 6;
end;

initialization
  BGRARegisterImageWriter(ifWebP, TBGRAWriterWebP, True, 'WebP Image Format', 'webp');

finalization

  if MyLibWebPLoaded then
  begin
    LibWebPUnload;
    MyLibWebPLoaded:= false;
  end;

end.
