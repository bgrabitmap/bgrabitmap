// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Provides a reader for JPEG XL format using libjxl. Static images
  are read with the standard reader interface and animations can be read
  frame by frame with ReadFrames (see also BGRAAnimatedGif).

  Color space: lossy images (XYB-encoded) are converted to sRGB by the decoder.
  Lossless images are returned in their original color space without
  conversion, so an image with another profile (Display P3, ICC profile, HDR)
  is not displayed with the right colors. }
unit BGRAReadJxl;

{$mode objfpc}{$H+}

interface

uses
  BGRAClasses, SysUtils, FPImage, BGRABitmapTypes;

type
  {* Frame of a JPEG XL animation, already composed on the whole canvas }
  TJxlFrame = record
    Image: TBGRACustomBitmap;
    DelayMs: integer;
  end;
  TJxlFrameArray = array of TJxlFrame;

  {* Reader for JPEG XL image format }
  TBGRAReaderJxl = class(TFPCustomImageReader)
  protected
    FWidth, FHeight: integer;
    FAnimated: boolean;
    FLoopCount: integer;
    function Decode(Str: TStream; AFirstTarget: TBGRACustomBitmap;
      AMaxFrameCount: integer): TJxlFrameArray;
    procedure InternalRead(Str: TStream; Img: TFPCustomImage); override;
    function InternalCheck(Str: TStream): boolean; override;
    class function InternalSize(Str: TStream): TPoint; override;
  public
    {** Reads all the frames of the image (or of the animation). Each frame is
        composed on the whole canvas. Images must be freed by the caller }
    function ReadFrames(Str: TStream; AMaxFrameCount: integer = MaxInt): TJxlFrameArray;
    {** Width of the image after the last read }
    property Width: integer read FWidth;
    {** Height of the image after the last read }
    property Height: integer read FHeight;
    {** Whether the last image read was an animation }
    property Animated: boolean read FAnimated;
    {** Number of times the animation is played (0 for infinite) }
    property LoopCount: integer read FLoopCount;
  end;

{** Checks the signature of a JPEG XL file (bare codestream or container) }
function IsJxlSignature(const ABuffer; ACount: integer): boolean;

implementation

uses Classes, Math, libjxl,
  BGRABitmap; // Initializes BGRABitmapFactory for standalone FPImage use.

function IsJxlSignature(const ABuffer; ACount: integer): boolean;
const
  ContainerSignature: array[0..11] of byte =
    ($00, $00, $00, $0C, $4A, $58, $4C, $20, $0D, $0A, $87, $0A);
var
  p: PByte;
begin
  p := @ABuffer;
  result := ((ACount >= 2) and (p[0] = $FF) and (p[1] = $0A)) or
    ((ACount >= 12) and CompareMem(p, @ContainerSignature, 12));
end;

function ReadRemaining(Str: TStream): TBytes;
const
  ChunkSize = 65536;
var
  total, capacity: SizeInt;
  bytesRead: LongInt;
begin
  result := nil;
  total := 0;
  capacity := 0;
  repeat
    if total = capacity then
    begin
      if capacity > High(SizeInt) div 2 then
        raise EStreamError.Create('JPEG XL input too large');
      if capacity = 0 then capacity := ChunkSize else capacity := capacity * 2;
      SetLength(result, capacity);
    end;
    bytesRead := Str.Read(result[total], Min(capacity - total, ChunkSize));
    if bytesRead < 0 then raise EStreamError.Create('Cannot read JPEG XL input');
    inc(total, bytesRead);
  until bytesRead = 0;
  SetLength(result, total);
end;

{ TBGRAReaderJxl }

function TBGRAReaderJxl.Decode(Str: TStream; AFirstTarget: TBGRACustomBitmap;
  AMaxFrameCount: integer): TJxlFrameArray;
var
  data: TBytes;
  dec: PJxlDecoder;
  runner: Pointer;
  status: JxlDecoderStatus;
  info: JxlBasicInfo;
  frameHeader: JxlFrameHeader;
  colorEncoding: JxlColorEncoding;
  pixelFormat: JxlPixelFormat;
  bufferSize: SizeUInt;
  frameCount, delayMs: integer;
  delayFloat: double;
  target: TBGRACustomBitmap;
  oldMask: TFPUExceptionMask;

  procedure AddFrame(AImage: TBGRACustomBitmap; ADelayMs: integer);
  begin
    if frameCount >= length(result) then
      SetLength(result, frameCount*2 + 1);
    result[frameCount].Image := AImage;
    result[frameCount].DelayMs := ADelayMs;
    inc(frameCount);
  end;

  procedure FreeFrames;
  var
    i: integer;
  begin
    for i := 0 to frameCount-1 do
      if result[i].Image <> AFirstTarget then
        FreeAndNil(result[i].Image);
    frameCount := 0;
    result := nil;
  end;

begin
  result := nil;
  frameCount := 0;
  target := nil;
  FWidth := 0;
  FHeight := 0;
  FAnimated := false;
  FLoopCount := 0;
  if AMaxFrameCount < 1 then exit;
  NeedLibJxl;

  data := ReadRemaining(Str);
  if (length(data) = 0) or not IsJxlSignature(data[0], Min(length(data), 12)) then
    raise exception.Create('Invalid JPEG XL header');

  pixelFormat.num_channels := 4;
  pixelFormat.data_type := JXL_TYPE_UINT8;
  pixelFormat.endianness := JXL_NATIVE_ENDIAN;
  pixelFormat.align := 0;
  delayMs := 0;
  FillChar({%H-}info, sizeof(info), 0);

  oldMask := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide,
                    exOverflow, exUnderflow, exPrecision]);
  dec := nil;
  runner := nil;
  try
    try
      try
        dec := JxlDecoderCreate(nil);
        if dec = nil then raise exception.Create('Cannot create JPEG XL decoder');
        if LibJxlThreadsAvailable and Assigned(JxlDecoderSetParallelRunner) then
        begin
          runner := JxlThreadParallelRunnerCreate(nil, JxlThreadParallelRunnerDefaultNumWorkerThreads());
          if runner <> nil then
            JxlDecoderSetParallelRunner(dec, JxlThreadParallelRunner, runner);
        end;
        if JxlDecoderSubscribeEvents(dec, JXL_DEC_BASIC_INFO or JXL_DEC_COLOR_ENCODING or
          JXL_DEC_FRAME or JXL_DEC_FULL_IMAGE) <> JXL_DEC_SUCCESS then
          raise exception.Create('Cannot subscribe to JPEG XL decoder events');
        JxlDecoderSetUnpremultiplyAlpha(dec, JXL_TRUE);
        // frames are composed on the whole canvas
        JxlDecoderSetCoalescing(dec, JXL_TRUE);
        if JxlDecoderSetInput(dec, @data[0], length(data)) <> JXL_DEC_SUCCESS then
          raise exception.Create('Cannot set JPEG XL decoder input');
        // the input is not closed: when the data is truncated, the decoder then
        // returns JXL_DEC_NEED_MORE_INPUT instead of JXL_DEC_ERROR, so that the
        // frames already decoded can be kept

        repeat
          status := JxlDecoderProcessInput(dec);
          case status of
            JXL_DEC_BASIC_INFO:
              begin
                if JxlDecoderGetBasicInfo(dec, @info) <> JXL_DEC_SUCCESS then
                  raise exception.Create('Cannot read JPEG XL header');
                // orientation is applied by the decoder, which gives the oriented size
                FWidth := info.xsize;
                FHeight := info.ysize;
                FAnimated := info.have_animation <> JXL_FALSE;
                if FAnimated then
                  FLoopCount := min(info.animation.num_loops, MaxInt);
              end;

            JXL_DEC_COLOR_ENCODING:
              begin
                // ask for sRGB output (only effective for XYB-encoded images)
                JxlColorEncodingSetToSRGB(@colorEncoding, JXL_FALSE);
                JxlDecoderSetPreferredColorProfile(dec, @colorEncoding);
              end;

            JXL_DEC_FRAME:
              begin
                if JxlDecoderGetFrameHeader(dec, @frameHeader) <> JXL_DEC_SUCCESS then
                  raise exception.Create('Cannot read JPEG XL frame header');
                if FAnimated and (info.animation.tps_numerator <> 0) then
                begin
                  // computed as a float and limited, a very long duration cannot overflow
                  delayFloat := frameHeader.duration * 1000.0 *
                    info.animation.tps_denominator / info.animation.tps_numerator;
                  if delayFloat >= MaxInt then delayMs := MaxInt
                  else delayMs := round(delayFloat);
                end
                else
                  delayMs := 0;
              end;

            JXL_DEC_NEED_IMAGE_OUT_BUFFER:
              begin
                if JxlDecoderImageOutBufferSize(dec, @pixelFormat, @bufferSize) <> JXL_DEC_SUCCESS then
                  raise exception.Create('Cannot determine JPEG XL output buffer size');
                if (frameCount = 0) and Assigned(AFirstTarget) then
                  target := AFirstTarget
                else
                  target := BGRABitmapFactory.Create;
                target.SetSize(FWidth, FHeight);
                if (target.RowSize <> FWidth * sizeof(TBGRAPixel)) or
                   (bufferSize <> SizeUInt(target.RowSize) * SizeUInt(FHeight)) then
                  raise exception.Create('Unexpected JPEG XL output buffer size');
                if JxlDecoderSetImageOutBuffer(dec, @pixelFormat, target.DataByte, bufferSize) <> JXL_DEC_SUCCESS then
                  raise exception.Create('Cannot set JPEG XL output buffer');
              end;

            JXL_DEC_FULL_IMAGE:
              if Assigned(target) then
              begin
                // output is RGBA from top to bottom
                {$PUSH}{$WARNINGS OFF}
                if not TBGRAPixel_RGBAOrder then target.SwapRedBlue;
                {$POP}
                if target.LineOrder = riloBottomToTop then target.VerticalFlip;
                target.InvalidateBitmap;
                AddFrame(target, delayMs);
                target := nil;
                if frameCount >= AMaxFrameCount then break;
              end;

            JXL_DEC_SUCCESS: break;

            JXL_DEC_NEED_MORE_INPUT:
              if frameCount > 0 then break // truncated file, keep the frames read so far
              else raise exception.Create('Unexpected end of JPEG XL data');

            else
              raise exception.Create('Error decoding JPEG XL (status ' + IntToStr(status) + ')');
          end;
        until false;
        if frameCount = 0 then
          raise exception.Create('No frame found in JPEG XL data');
        SetLength(result, frameCount);
      except
        FreeFrames;
        raise;
      end;
    finally
      if dec <> nil then JxlDecoderDestroy(dec);
      // An incomplete frame has not been transferred to the result array.
      if target <> AFirstTarget then target.Free;
      if runner <> nil then JxlThreadParallelRunnerDestroy(runner);
    end;
  except
    // not in the finally block: on Win64, the unwinding would discard the change
    SetExceptionMask(oldMask);
    raise;
  end;
  SetExceptionMask(oldMask);
end;

procedure TBGRAReaderJxl.InternalRead(Str: TStream; Img: TFPCustomImage);
var
  frames: TJxlFrameArray;
  temp: TBGRACustomBitmap;
  pbgra: PBGRAPixel;
  x, y: integer;
begin
  if Img is TBGRACustomBitmap then
    Decode(Str, TBGRACustomBitmap(Img), 1)
  else
  begin
    frames := Decode(Str, nil, 1);
    temp := frames[0].Image;
    try
      Img.SetSize(temp.Width, temp.Height);
      for y := 0 to temp.Height-1 do
      begin
        pbgra := temp.ScanLine[y];
        for x := 0 to temp.Width-1 do
        begin
          Img.Colors[x,y] := pbgra^.ToFPColor;
          inc(pbgra);
        end;
      end;
    finally
      temp.Free;
    end;
  end;
end;

function TBGRAReaderJxl.InternalCheck(Str: TStream): boolean;
var
  oldPos: Int64;
  buffer: array[0..11] of byte;
  total, bytesRead: integer;
begin
  oldPos := Str.Position;
  try
    total := 0;
    while total < sizeof(buffer) do
    begin
      bytesRead := Str.Read({%H-}buffer[total], sizeof(buffer) - total);
      if bytesRead <= 0 then break;
      inc(total, bytesRead);
    end;
    result := IsJxlSignature(buffer, total);
  finally
    Str.Position := oldPos;
  end;
end;

class function TBGRAReaderJxl.InternalSize(Str: TStream): TPoint;
var
  data: TBytes;
  dec: PJxlDecoder;
  info: JxlBasicInfo;
  oldMask: TFPUExceptionMask;
begin
  result := Point(0, 0);
  NeedLibJxl;
  data := ReadRemaining(Str);
  if length(data) = 0 then exit;
  oldMask := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide,
                    exOverflow, exUnderflow, exPrecision]);
  dec := JxlDecoderCreate(nil);
  try
    try
      if (dec <> nil) and
         (JxlDecoderSubscribeEvents(dec, JXL_DEC_BASIC_INFO) = JXL_DEC_SUCCESS) and
         (JxlDecoderSetInput(dec, @data[0], length(data)) = JXL_DEC_SUCCESS) then
      begin
        JxlDecoderCloseInput(dec);
        if (JxlDecoderProcessInput(dec) = JXL_DEC_BASIC_INFO) and
           (JxlDecoderGetBasicInfo(dec, @info) = JXL_DEC_SUCCESS) then
          // oriented size
          result := Point(info.xsize, info.ysize);
      end;
    finally
      if dec <> nil then JxlDecoderDestroy(dec);
    end;
  except
    // not in the finally block: on Win64, the unwinding would discard the change
    SetExceptionMask(oldMask);
    raise;
  end;
  SetExceptionMask(oldMask);
end;

function TBGRAReaderJxl.ReadFrames(Str: TStream; AMaxFrameCount: integer): TJxlFrameArray;
begin
  result := Decode(Str, nil, AMaxFrameCount);
end;

initialization
  BGRARegisterImageReader(ifJxl, TBGRAReaderJxl, True, 'JPEG XL Image Format', 'jxl');

end.
