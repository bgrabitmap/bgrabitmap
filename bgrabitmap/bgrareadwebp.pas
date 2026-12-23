// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ Provides a reader for WebP format using libwebp. Static images are read
  with the standard reader interface and animations can be read frame by
  frame with ReadFrames (see also BGRAAnimatedGif).

  Animated images require the libwebpdemux library in addition to libwebp.
  When read with the standard reader interface, only the first frame of an
  animation is loaded. A truncated animation cannot be read, even partially,
  as libwebpdemux rejects the whole file. }
unit BGRAReadWebP;

{$mode objfpc}{$H+}

interface

uses
  BGRAClasses, SysUtils, FPImage, BGRABitmapTypes;

type
  { Header for WebP files }
  TWebPHeader = record
    RIFFCode: array[1..4] of char;
    FileSize: LongWord;
    WebPCode: array[1..4] of char;
  end;

  {* Frame of a WebP animation, already composed on the whole canvas }
  TWebPFrame = record
    Image: TBGRACustomBitmap;
    DelayMs: integer;
  end;
  TWebPFrameArray = array of TWebPFrame;

  { Reader for WebP image format }
  TBGRAReaderWebP = class(TFPCustomImageReader)
  protected
    FWidth, FHeight: integer;
    FAnimated: boolean;
    FLoopCount: integer;
    procedure ResetInfo;
    function ReadHeader(Str: TStream): TWebPHeader;
    function ReadData(Str: TStream): TBytes;
    procedure DecodeStill(AData: PByte; ASize: SizeUInt; Img: TFPCustomImage);
    function DecodeAnimation(AData: PByte; ASize: SizeUInt;
      AFirstTarget: TBGRACustomBitmap; AMaxFrameCount: integer): TWebPFrameArray;
    procedure InternalRead(Str: TStream; Img: TFPCustomImage); override;
    function InternalCheck(Str: TStream): boolean; override;
    class function InternalSize(Str: TStream): TPoint; override;
  public
    {** Reads all the frames of the image (or of the animation). Each frame is
        composed on the whole canvas. Images must be freed by the caller.
        A static image is returned as a single frame. An exception is raised
        if the data is truncated }
    function ReadFrames(Str: TStream; AMaxFrameCount: integer = MaxInt): TWebPFrameArray;
    {** Width of the image after the last read }
    property Width: integer read FWidth;
    {** Height of the image after the last read }
    property Height: integer read FHeight;
    {** Whether the last image read was an animation }
    property Animated: boolean read FAnimated;
    {** Number of times the animation is played (0 for infinite) }
    property LoopCount: integer read FLoopCount;
  end;

implementation

uses Math, libwebp, libwebpdemux,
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
end;

{ Copies a bitmap into a generic image }
procedure CopyToImage(ASource: TBGRACustomBitmap; Img: TFPCustomImage);
var
  x, y: integer;
  pbgra: PBGRAPixel;
begin
  Img.SetSize(ASource.Width, ASource.Height);
  for y := 0 to ASource.Height-1 do
  begin
    pbgra := ASource.ScanLine[y];
    for x := 0 to ASource.Width-1 do
    begin
      Img.Colors[x,y] := pbgra^.ToFPColor;
      inc(pbgra);
    end;
  end;
end;

{ TBGRAReaderWebP }

procedure TBGRAReaderWebP.ResetInfo;
begin
  FWidth := 0;
  FHeight := 0;
  FAnimated := false;
  FLoopCount := 0;
end;

function TBGRAReaderWebP.ReadHeader(Str: TStream): TWebPHeader;
var
  p: PByte;
  remain, bytesRead: integer;
begin
  {$PUSH}{$HINTS OFF}fillchar({%H-}result, sizeof(result), 0);{$POP}
  // a short read does not necessarily mean the end of the stream
  p := @result;
  remain := sizeof(result);
  while remain > 0 do
  begin
    bytesRead := Str.Read(p^, remain);
    if bytesRead <= 0 then break;
    inc(p, bytesRead);
    dec(remain, bytesRead);
  end;
  result.FileSize:= LEtoN(result.FileSize);
end;

{ Reads the whole RIFF container }
function TBGRAReaderWebP.ReadData(Str: TStream): TBytes;
const
  CopySize = 65536;
var
  header: TWebPHeader;
  oldPos, physicalSize, totalSize, done: Int64;
  toRead: integer;
begin
  oldPos := Str.Position;
  header := ReadHeader(Str);
  if (header.RIFFCode <> 'RIFF') or (header.WebPCode <> 'WEBP') then
    raise exception.Create('Invalid header');
  Str.Position:= OldPos;
  totalSize := Int64(header.FileSize)+8;
  physicalSize := Str.Size - Str.Position;
  if physicalSize < totalSize then
    totalSize := physicalSize;
  result := nil;
  SetLength(result, totalSize);
  done := 0;
  while done < totalSize do
  begin
    if totalSize - done > CopySize then toRead := CopySize else
      toRead := totalSize - done;
    Str.ReadBuffer(result[done], toRead);
    inc(done, toRead);
  end;
end;

procedure TBGRAReaderWebP.DecodeStill(AData: PByte; ASize: SizeUInt;
  Img: TFPCustomImage);
var
  w, h: integer;
  loadInto: TBGRACustomBitmap;
  ok: Boolean;
  oldMask: TFPUExceptionMask;
begin
  NeedLibWebP;
  if WebPGetInfo(AData, ASize, @w, @h) = 0 then
    raise exception.Create('Invalid WebP header');
  FWidth := w;
  FHeight := h;

  Img.SetSize(w, h);
  if Img is TBGRACustomBitmap then
    loadInto := TBGRACustomBitmap(Img)
  else
    loadInto := BGRABitmapFactory.Create(w,h);
  oldMask := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide,
                    exOverflow, exUnderflow, exPrecision]);
  try
    try
      {$PUSH}{$WARNINGS OFF}
      if TBGRAPixel_RGBAOrder then
        ok := WebPDecodeRGBAInto(AData, ASize, loadInto.DataByte, loadInto.RowSize*h, loadInto.RowSize)<>nil
      else
        ok := WebPDecodeBGRAInto(AData, ASize, loadInto.DataByte, loadInto.RowSize*h, loadInto.RowSize)<>nil;
      {$POP}
      loadInto.InvalidateBitmap;
      if not ok then raise exception.Create('Error decoding WebP');
      if loadInto.LineOrder = riloBottomToTop then loadInto.VerticalFlip;
      if Img <> loadInto then CopyToImage(loadInto, Img);
    finally
      if loadInto <> Img then loadInto.Free;
    end;
  except
    // not in the finally block: on Win64, the unwinding would discard the change
    SetExceptionMask(oldMask);
    raise;
  end;
  SetExceptionMask(oldMask);
end;

function TBGRAReaderWebP.DecodeAnimation(AData: PByte; ASize: SizeUInt;
  AFirstTarget: TBGRACustomBitmap; AMaxFrameCount: integer): TWebPFrameArray;
var
  input: WebPData;
  options: WebPAnimDecoderOptions;
  info: WebPAnimInfo;
  dec: PWebPAnimDecoder;
  buf, src: PByte;
  timestamp, prevTimestamp: LongInt;
  frameCount, y: integer;
  rowSize: SizeUInt;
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
  NeedLibWebPDemux;

  if WebPAnimDecoderOptionsInit(@options) = 0 then
    raise exception.Create('Incompatible libwebpdemux version');
  {$PUSH}{$WARNINGS OFF}
  if TBGRAPixel_RGBAOrder then
    options.color_mode := MODE_RGBA
  else
    options.color_mode := MODE_BGRA;
  {$POP}
  options.use_threads := 0;
  input.bytes := AData;
  input.size := ASize;
  oldMask := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide,
                    exOverflow, exUnderflow, exPrecision]);
  dec := nil;
  try
    try
      try
        dec := WebPAnimDecoderNew(@input, @options);
        if dec = nil then
          raise exception.Create('Error decoding animated WebP (invalid or truncated data)');
        {$PUSH}{$HINTS OFF}fillchar({%H-}info, sizeof(info), 0);{$POP}
        if (WebPAnimDecoderGetInfo(dec, @info) = 0) or (info.canvas_width = 0) or
          (info.canvas_height = 0) or (info.canvas_width > MaxInt div 4) or
          (info.canvas_height > MaxInt) then
          raise exception.Create('Invalid animated WebP header');
        FWidth := info.canvas_width;
        FHeight := info.canvas_height;
        FAnimated := true;
        if info.loop_count > MaxInt then FLoopCount := MaxInt
          else FLoopCount := info.loop_count;
        rowSize := SizeUInt(FWidth)*4;

        prevTimestamp := 0;
        while (frameCount < AMaxFrameCount) and (WebPAnimDecoderHasMoreFrames(dec) <> 0) do
        begin
          buf := nil;
          timestamp := 0;
          if WebPAnimDecoderGetNext(dec, @buf, @timestamp) = 0 then
            raise exception.Create('Error decoding WebP animation frame');
          if (frameCount = 0) and Assigned(AFirstTarget) then
          begin
            target := AFirstTarget;
            target.SetSize(FWidth, FHeight);
          end else
            target := BGRABitmapFactory.Create(FWidth, FHeight);
          // the timestamp is the end time of the frame
          if timestamp > prevTimestamp then
            AddFrame(target, timestamp - prevTimestamp)
          else
            AddFrame(target, 0);
          prevTimestamp := timestamp;
          src := buf;
          for y := 0 to FHeight-1 do
          begin
            move(src^, target.ScanLine[y]^, rowSize);
            inc(src, rowSize);
          end;
          target.InvalidateBitmap;
        end;
        if frameCount = 0 then
          raise exception.Create('Animated WebP without frames');
        SetLength(result, frameCount);
      except
        FreeFrames;
        raise;
      end;
    finally
      if dec <> nil then WebPAnimDecoderDelete(dec);
    end;
  except
    // not in the finally block: on Win64, the unwinding would discard the change
    SetExceptionMask(oldMask);
    raise;
  end;
  SetExceptionMask(oldMask);
end;

procedure TBGRAReaderWebP.InternalRead(Str: TStream; Img: TFPCustomImage);
var
  data: TBytes;
  frames: TWebPFrameArray;
begin
  ResetInfo;
  data := ReadData(Str);
  if IsAnimatedWebP(data[0], length(data)) then
  begin
    // only the first frame
    if Img is TBGRACustomBitmap then
      DecodeAnimation(@data[0], length(data), TBGRACustomBitmap(Img), 1)
    else
    begin
      frames := DecodeAnimation(@data[0], length(data), nil, 1);
      try
        CopyToImage(frames[0].Image, Img);
      finally
        frames[0].Image.Free;
      end;
    end;
  end else
    DecodeStill(@data[0], length(data), Img);
end;

function TBGRAReaderWebP.ReadFrames(Str: TStream; AMaxFrameCount: integer): TWebPFrameArray;
var
  data: TBytes;
  bmp: TBGRACustomBitmap;
begin
  result := nil;
  ResetInfo;
  if AMaxFrameCount < 1 then exit;
  data := ReadData(Str);
  if IsAnimatedWebP(data[0], length(data)) then
    result := DecodeAnimation(@data[0], length(data), nil, AMaxFrameCount)
  else
  begin
    bmp := BGRABitmapFactory.Create;
    try
      DecodeStill(@data[0], length(data), bmp);
    except
      bmp.Free;
      raise;
    end;
    SetLength(result, 1);
    result[0].Image := bmp;
    result[0].DelayMs := 0;
  end;
end;

function TBGRAReaderWebP.InternalCheck(Str: TStream): boolean;
var
  oldPos: Int64;
  header: TWebPHeader;
begin
  oldPos := Str.Position;
  try
    header := ReadHeader(Str);
    result := (header.RIFFCode = 'RIFF') and (header.WebPCode = 'WEBP') and
       (header.FileSize <= $FFFFFFF6) and (header.FileSize <= Str.Size-Str.Position+4);
  finally
    Str.Position:= OldPos;
  end;
end;

class function TBGRAReaderWebP.InternalSize(Str: TStream): TPoint;
var
  buffer: array[0..1023] of byte;
  bytesRead: LongInt;
  w, h: integer;
begin
  result := Point(0, 0);
  NeedLibWebP;
  bytesRead:= Str.Read({%H-}buffer, sizeof(buffer));
  // for an animation, the size of the canvas is returned
  if WebPGetInfo(@buffer, bytesRead, @w, @h) <> 0 then
    result := Point(w, h);
end;

initialization
  BGRARegisterImageReader(ifWebP, TBGRAReaderWebP, True, 'WebP Image Format', 'webp');

finalization

  if MyLibWebPLoaded then
  begin
    LibWebPUnload;
    MyLibWebPLoaded:= false;
  end;

end.
