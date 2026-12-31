program TestWebPAnim;
{ Regression test for animated WebP reading and writing (#334). Requires the
  libwebp, libwebpdemux and libwebpmux runtimes.

  The animation used to test reading is built in memory: each frame is encoded
  losslessly with libwebp and its VP8L chunk is wrapped in ANMF chunks, after
  VP8X and ANIM chunks. This avoids binary test data and keeps the reading test
  independent from the writer. }
{$mode objfpc}{$H+}
uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, Math, FPImage, BGRABitmap, BGRABitmapTypes, BGRAGraphics,
  BGRAAnimatedGif, BGRAGifFormat, BGRAReadWebP, BGRAWriteWebP, libwebp, libwebpdemux,
  libwebpmux;

type
  TShortReadStream = class(TMemoryStream)
    function Read(var Buffer; Count: LongInt): LongInt; override;
  end;

  TLoadThread = class(TThread)
    procedure Execute; override;
  end;

  { Provides frames to TBGRAWriterWebP.AnimationWrite }
  TFrameProvider = class
    Images: array of TBGRABitmap;
    DelaysMs: array of integer;
    destructor Destroy; override;
    procedure Add(AImage: TBGRABitmap; ADelayMs: integer);
    procedure GetFrame(AIndex: integer; out AImage: TBGRACustomBitmap; out ADelayMs: integer);
  end;

const
  CanvasW = 4;
  CanvasH = 3;
  Loops = 3;
  Delays: array[0..2] of integer = (100, 50, 200);

var
  Checks: integer = 0;
  Red, HalfRed, Green, Blue: TBGRAPixel;

function TShortReadStream.Read(var Buffer; Count: LongInt): LongInt;
begin
  result := inherited Read(Buffer, Min(Count, 7));
end;

procedure TLoadThread.Execute;
var
  i: integer;
begin
  for i := 1 to 12 do
  begin
    if not LibWebPDemuxLoad then raise Exception.Create('Concurrent demux load failed');
    try
      if not LibWebPMuxLoad then raise Exception.Create('Concurrent mux load failed');
      try
        if (WebPGetDemuxVersion() = 0) or (WebPGetMuxVersion() = 0) then
          raise Exception.Create('Concurrent version check failed');
      finally
        LibWebPMuxUnload;
      end;
    finally
      LibWebPDemuxUnload;
    end;
  end;
end;

destructor TFrameProvider.Destroy;
var
  i: integer;
begin
  for i := 0 to high(Images) do Images[i].Free;
  inherited Destroy;
end;

procedure TFrameProvider.Add(AImage: TBGRABitmap; ADelayMs: integer);
begin
  SetLength(Images, length(Images)+1);
  Images[high(Images)] := AImage;
  SetLength(DelaysMs, length(DelaysMs)+1);
  DelaysMs[high(DelaysMs)] := ADelayMs;
end;

procedure TFrameProvider.GetFrame(AIndex: integer; out AImage: TBGRACustomBitmap;
  out ADelayMs: integer);
begin
  AImage := Images[AIndex];
  ADelayMs := DelaysMs[AIndex];
end;

procedure Require(AValue: boolean; const AMessage: string);
begin
  if not AValue then raise Exception.Create(AMessage);
  Inc(Checks);
end;

{ Maximum difference of channels, ignoring the color of fully transparent pixels }
function MaxDiff(A, B: TBGRACustomBitmap): integer;
var
  x, y: integer;
  pa, pb: PBGRAPixel;
begin
  if (A.Width <> B.Width) or (A.Height <> B.Height) then exit(MaxInt);
  result := 0;
  for y := 0 to A.Height-1 do
  begin
    pa := A.ScanLine[y];
    pb := B.ScanLine[y];
    for x := 0 to A.Width-1 do
    begin
      if (pa^.alpha <> 0) or (pb^.alpha <> 0) then
        result := Max(result, Max(Max(abs(pa^.red - pb^.red), abs(pa^.green - pb^.green)),
          Max(abs(pa^.blue - pb^.blue), abs(pa^.alpha - pb^.alpha))));
      inc(pa);
      inc(pb);
    end;
  end;
end;

procedure WriteTag(AStream: TStream; const ATag: string);
begin
  AStream.WriteBuffer(ATag[1], 4);
end;

procedure WriteLE32(AStream: TStream; AValue: LongWord);
begin
  AValue := NtoLE(AValue);
  AStream.WriteBuffer(AValue, 4);
end;

procedure WriteLE24(AStream: TStream; AValue: LongWord);
var
  b: array[0..2] of byte;
begin
  b[0] := AValue and $ff;
  b[1] := (AValue shr 8) and $ff;
  b[2] := (AValue shr 16) and $ff;
  AStream.WriteBuffer(b, 3);
end;

procedure WriteLE16(AStream: TStream; AValue: Word);
begin
  AValue := NtoLE(AValue);
  AStream.WriteBuffer(AValue, 2);
end;

{ Encodes the bitmap losslessly and returns the VP8L chunk (without RIFF header) }
function EncodeChunk(ABitmap: TBGRABitmap): TBytes;
var
  rgba: array of byte;
  encoded: PByte;
  encodedSize: SizeUInt;
  x, y, i: integer;
  p: PBGRAPixel;
begin
  setlength(rgba, ABitmap.Width*ABitmap.Height*4);
  i := 0;
  for y := 0 to ABitmap.Height-1 do
  begin
    p := ABitmap.ScanLine[y];
    for x := 0 to ABitmap.Width-1 do
    begin
      rgba[i] := p^.red;
      rgba[i+1] := p^.green;
      rgba[i+2] := p^.blue;
      rgba[i+3] := p^.alpha;
      inc(i, 4);
      inc(p);
    end;
  end;
  encoded := nil;
  encodedSize := WebPEncodeLosslessRGBA(@rgba[0], ABitmap.Width, ABitmap.Height,
    ABitmap.Width*4, encoded);
  Require((encodedSize > 12) and Assigned(encoded), 'Lossless encoding failed');
  try
    Require(CompareMem(encoded+12, PAnsiChar('VP8L'), 4), 'Unexpected chunk in encoded frame');
    result := nil;
    setlength(result, encodedSize-12);
    move((encoded+12)^, result[0], encodedSize-12);
  finally
    WebPFree(encoded);
  end;
end;

procedure WriteFrame(AStream: TStream; ABitmap: TBGRABitmap; X, Y, ADuration: integer;
  ABlend, ADisposeToBackground: boolean);
var
  chunk: TBytes;
  flags: byte;
begin
  chunk := EncodeChunk(ABitmap);
  WriteTag(AStream, 'ANMF');
  WriteLE32(AStream, 16 + length(chunk));
  WriteLE24(AStream, X div 2);
  WriteLE24(AStream, Y div 2);
  WriteLE24(AStream, ABitmap.Width-1);
  WriteLE24(AStream, ABitmap.Height-1);
  WriteLE24(AStream, ADuration);
  flags := 0;
  if not ABlend then flags := flags or 2;
  if ADisposeToBackground then flags := flags or 1;
  AStream.WriteBuffer(flags, 1);
  AStream.WriteBuffer(chunk[0], length(chunk));
  if odd(length(chunk)) then
  begin
    flags := 0;
    AStream.WriteBuffer(flags, 1);
  end;
end;

{ Animation of 3 frames:
  - frame 0: whole canvas red, with a semi-transparent pixel at (0,0)
  - frame 1: green 2x2 square at (2,0), disposed to background afterwards
  - frame 2: blue 2x1 rectangle at (0,2) }
function MakeAnimation: TMemoryStream;
var
  body: TMemoryStream;
  bmp: TBGRABitmap;
begin
  body := TMemoryStream.Create;
  result := TMemoryStream.Create;
  try
    WriteTag(body, 'WEBP');
    WriteTag(body, 'VP8X');
    WriteLE32(body, 10);
    WriteLE32(body, $02 or $10); // animation and alpha flags
    WriteLE24(body, CanvasW-1);
    WriteLE24(body, CanvasH-1);
    WriteTag(body, 'ANIM');
    WriteLE32(body, 6);
    WriteLE32(body, $FFFFFFFF); // background color (ignored by the decoder)
    WriteLE16(body, Loops);

    bmp := TBGRABitmap.Create(CanvasW, CanvasH, Red);
    bmp.SetPixel(0, 0, HalfRed);
    WriteFrame(body, bmp, 0, 0, Delays[0], false, false);
    bmp.Free;
    bmp := TBGRABitmap.Create(2, 2, Green);
    WriteFrame(body, bmp, 2, 0, Delays[1], true, true);
    bmp.Free;
    bmp := TBGRABitmap.Create(2, 1, Blue);
    WriteFrame(body, bmp, 0, 2, Delays[2], true, false);
    bmp.Free;

    WriteTag(result, 'RIFF');
    WriteLE32(result, body.Size);
    body.Position := 0;
    result.CopyFrom(body, body.Size);
    result.Position := 0;
  finally
    body.Free;
  end;
end;

function MakeStill: TMemoryStream;
var
  bmp: TBGRABitmap;
begin
  result := TMemoryStream.Create;
  bmp := TBGRABitmap.Create(CanvasW, CanvasH, Blue);
  try
    bmp.SaveToStreamAs(result, ifWebP);
  finally
    bmp.Free;
  end;
  result.Position := 0;
end;

function ExpectedPixel(AFrame, X, Y: integer): TBGRAPixel;
begin
  if (X = 0) and (Y = 0) then result := HalfRed
  else result := Red;
  case AFrame of
  1: if (X >= 2) and (Y <= 1) then result := Green;
  2: begin
       if (X >= 2) and (Y <= 1) then result := BGRAPixelTransparent;
       if (Y = 2) and (X <= 1) then result := Blue;
     end;
  end;
end;

procedure CheckFrame(AImage: TBGRACustomBitmap; AFrame: integer; const AContext: string);
var
  x, y: integer;
  p, e: TBGRAPixel;
begin
  Require((AImage.Width = CanvasW) and (AImage.Height = CanvasH),
    Format('%s: frame %d has size %dx%d', [AContext, AFrame, AImage.Width, AImage.Height]));
  for y := 0 to CanvasH-1 do
    for x := 0 to CanvasW-1 do
    begin
      p := AImage.GetPixel(x, y);
      e := ExpectedPixel(AFrame, x, y);
      if e.alpha = 0 then
        Require(p.alpha = 0, Format('%s: frame %d pixel (%d,%d) not transparent', [AContext, AFrame, x, y]))
      else
        Require(p = e, Format('%s: frame %d pixel (%d,%d) is %s instead of %s',
          [AContext, AFrame, x, y, BGRAToStr(p), BGRAToStr(e)]));
    end;
end;

procedure FreeFrames(var AFrames: TWebPFrameArray);
var
  i: integer;
begin
  for i := 0 to high(AFrames) do
    FreeAndNil(AFrames[i].Image);
  AFrames := nil;
end;

procedure CheckLoader;
begin
  LibWebPDemuxFilename := 'missing-libwebpdemux-for-test.so';
  Require(not LibWebPDemuxLoad, 'Missing chosen demux must not trigger a search');
  LibWebPDemuxFilename := '';
  Require(LibWebPDemuxLoad, 'libwebpdemux could not be found');
  Require(LibWebPDemuxLoaded, 'libwebpdemux not reported as loaded');
  Require(LibWebPDemuxVersionString <> '', 'Empty libwebpdemux version');
  WriteLn('libwebpdemux ', LibWebPDemuxVersionString);
  Require(LibWebPDemuxLoad, 'Second load failed');
  LibWebPDemuxUnload;
  Require(LibWebPDemuxLoaded, 'Unloaded while still referenced');
  LibWebPDemuxUnload;
  Require(not LibWebPDemuxLoaded, 'Not unloaded');
  Require(not LibWebPDemuxLoad('missing-libwebpdemux-for-test.so'), 'Missing library loaded');
  Require(not LibWebPDemuxLoaded, 'Missing library reported as loaded');

  LibWebPMuxFilename := 'missing-libwebpmux-for-test.so';
  Require(not LibWebPMuxLoad, 'Missing chosen mux must not trigger a search');
  LibWebPMuxFilename := '';
  Require(LibWebPMuxLoad, 'libwebpmux could not be found');
  Require(LibWebPMuxLoaded, 'libwebpmux not reported as loaded');
  Require(LibWebPMuxVersionString <> '', 'Empty libwebpmux version');
  WriteLn('libwebpmux ', LibWebPMuxVersionString);
  Require(LibWebPMuxLoad and (LibWebPMuxRefCount = 2), 'Second mux load failed');
  LibWebPMuxUnload;
  Require(LibWebPMuxLoaded and (LibWebPMuxRefCount = 1), 'Mux unloaded while still referenced');
  LibWebPMuxUnload;
  Require(not LibWebPMuxLoaded, 'Mux not unloaded');
  Require(not LibWebPMuxLoad('missing-libwebpmux-for-test.so'), 'Missing mux library loaded');
  Require(not LibWebPMuxLoaded, 'Missing mux library reported as loaded');
end;

{ Both libraries are loaded and unloaded from several threads at the same time }
procedure CheckConcurrentLoad;
var
  workers: array[0..3] of TLoadThread;
  i: integer;
begin
  for i := Low(workers) to High(workers) do workers[i] := TLoadThread.Create(true);
  try
    for i := Low(workers) to High(workers) do workers[i].Start;
    for i := Low(workers) to High(workers) do
    begin
      workers[i].WaitFor;
      Require(workers[i].FatalException = nil, 'Concurrent loader failed');
    end;
  finally
    for i := Low(workers) to High(workers) do workers[i].Free;
  end;
  Require(not LibWebPDemuxLoaded and (LibWebPDemuxRefCount = 0), 'Concurrent demux unload leaked a reference');
  Require(not LibWebPMuxLoaded and (LibWebPMuxRefCount = 0), 'Concurrent mux unload leaked a reference');
end;

procedure CheckDetection(AAnim, AStill: TMemoryStream);
begin
  Require(IsAnimatedWebP(AAnim.Memory^, AAnim.Size), 'Animation not detected');
  Require(not IsAnimatedWebP(AStill.Memory^, AStill.Size), 'Still image detected as animation');
  Require(not IsAnimatedWebP(AAnim.Memory^, 20), 'Truncated header detected as animation');
  AAnim.Position := 0;
  Require(DetectFileFormat(AAnim) = ifWebP, 'Animation not detected as WebP');
  AAnim.Position := 0;
  Require(TBGRAReaderWebP.ImageSize(AAnim) = Point(CanvasW, CanvasH), 'Wrong animation size');
end;

procedure CheckReadFrames(AAnim: TMemoryStream);
var
  reader: TBGRAReaderWebP;
  frames: TWebPFrameArray;
  short: TShortReadStream;
  i: integer;
begin
  reader := TBGRAReaderWebP.Create;
  frames := nil;
  short := TShortReadStream.Create;
  try
    AAnim.Position := 0;
    frames := reader.ReadFrames(AAnim);
    Require(length(frames) = 3, Format('ReadFrames: %d frames', [length(frames)]));
    Require(reader.Animated, 'ReadFrames: not animated');
    Require(reader.LoopCount = Loops, Format('ReadFrames: loop count %d', [reader.LoopCount]));
    Require((reader.Width = CanvasW) and (reader.Height = CanvasH), 'ReadFrames: wrong size');
    for i := 0 to high(frames) do
    begin
      Require(frames[i].DelayMs = Delays[i], Format('ReadFrames: delay %d of frame %d',
        [frames[i].DelayMs, i]));
      CheckFrame(frames[i].Image, i, 'ReadFrames');
    end;
    FreeFrames(frames);

    AAnim.Position := 0;
    frames := reader.ReadFrames(AAnim, 2);
    Require(length(frames) = 2, Format('ReadFrames limited: %d frames', [length(frames)]));
    CheckFrame(frames[1].Image, 1, 'ReadFrames limited');
    FreeFrames(frames);

    // no frame requested: nothing is read and properties are reset
    AAnim.Position := 0;
    frames := reader.ReadFrames(AAnim, 0);
    Require(length(frames) = 0, 'ReadFrames with a limit of 0');
    Require((reader.Width = 0) and (reader.Height = 0) and not reader.Animated and
      (reader.LoopCount = 0), 'ReadFrames with a limit of 0: properties not reset');

    // short reads
    AAnim.Position := 0;
    short.CopyFrom(AAnim, AAnim.Size);
    short.Position := 0;
    frames := reader.ReadFrames(short);
    Require(length(frames) = 3, 'ReadFrames with short reads');
    CheckFrame(frames[2].Image, 2, 'Short reads');
    FreeFrames(frames);
  finally
    FreeFrames(frames);
    short.Free;
    reader.Free;
  end;
end;

{ Reading with the standard interface gives the first frame (it used to raise an exception) }
procedure CheckFirstFrame(AAnim: TMemoryStream);
var
  bmp: TBGRABitmap;
  img: TFPMemoryImage;
  reader: TBGRAReaderWebP;
  x, y: integer;
  c: TFPColor;
  e: TBGRAPixel;
begin
  AAnim.Position := 0;
  bmp := TBGRABitmap.Create(AAnim);
  try
    CheckFrame(bmp, 0, 'TBGRABitmap');
  finally
    bmp.Free;
  end;

  img := TFPMemoryImage.Create(0, 0);
  reader := TBGRAReaderWebP.Create;
  try
    AAnim.Position := 0;
    img.LoadFromStream(AAnim, reader);
    Require((img.Width = CanvasW) and (img.Height = CanvasH), 'TFPMemoryImage: wrong size');
    for y := 0 to CanvasH-1 do
      for x := 0 to CanvasW-1 do
      begin
        c := img.Colors[x, y];
        e := ExpectedPixel(0, x, y);
        Require((c.red shr 8 = e.red) and (c.green shr 8 = e.green) and
          (c.blue shr 8 = e.blue) and (c.alpha shr 8 = e.alpha),
          Format('TFPMemoryImage: pixel (%d,%d) differs', [x, y]));
      end;
  finally
    reader.Free;
    img.Free;
  end;
end;

procedure CheckAnimatedGif(AAnim, AStill: TMemoryStream);
var
  anim: TBGRAAnimatedGif;
  i: integer;
begin
  anim := TBGRAAnimatedGif.Create;
  try
    AAnim.Position := 0;
    anim.LoadFromStream(AAnim);
    Require(anim.Count = 3, Format('TBGRAAnimatedGif: %d frames', [anim.Count]));
    Require(anim.LoopCount = Loops, Format('TBGRAAnimatedGif: loop count %d', [anim.LoopCount]));
    Require((anim.Width = CanvasW) and (anim.Height = CanvasH), 'TBGRAAnimatedGif: wrong size');
    Require(anim.TotalAnimationTimeMs = Delays[0]+Delays[1]+Delays[2], 'TBGRAAnimatedGif: total time');
    for i := 0 to anim.Count-1 do
    begin
      Require(anim.FrameDelayMs[i] = Delays[i], Format('TBGRAAnimatedGif: delay of frame %d', [i]));
      Require(anim.FrameDisposeMode[i] = dmKeep, 'TBGRAAnimatedGif: dispose mode');
      CheckFrame(anim.FrameImage[i], i, 'TBGRAAnimatedGif');
    end;
    anim.CurrentImage := 2;
    CheckFrame(anim.MemBitmap, 2, 'TBGRAAnimatedGif.MemBitmap');

    AStill.Position := 0;
    anim.LoadFromStream(AStill);
    Require(anim.Count = 1, 'Still: frame count');
    Require(anim.LoopCount = 0, 'Still: loop count');
    Require(anim.FrameDelayMs[0] = 100, 'Still: delay');
    Require(anim.FrameImage[0].GetPixel(1, 1) = Blue, 'Still: pixel');
  finally
    anim.Free;
  end;
end;

procedure CheckInvalid(AAnim: TMemoryStream);
var
  truncated: TMemoryStream;
  reader: TBGRAReaderWebP;
  frames: TWebPFrameArray;
  raised: boolean;
  mask: TFPUExceptionMask;
begin
  truncated := TMemoryStream.Create;
  reader := TBGRAReaderWebP.Create;
  frames := nil;
  try
    AAnim.Position := 0;
    frames := reader.ReadFrames(AAnim);
    FreeFrames(frames);
    mask := GetExceptionMask;
    // the last frame is cut
    truncated.WriteBuffer(AAnim.Memory^, AAnim.Size - 8);
    truncated.Position := 0;
    raised := false;
    try
      frames := reader.ReadFrames(truncated);
    except
      on E: Exception do raised := true;
    end;
    Require(raised, 'Truncated animation accepted');
    Require((reader.Width = 0) and (reader.Height = 0) and not reader.Animated and
      (reader.LoopCount = 0), 'Properties of the previous image kept after an error');
    Require(GetExceptionMask = mask, 'FPU exception mask not restored after an error');
  finally
    FreeFrames(frames);
    reader.Free;
    truncated.Free;
  end;
end;

{ Frames of the test animation, composed on the whole canvas }
function MakeComposedFrames: TFrameProvider;
var
  i, x, y: integer;
  bmp: TBGRABitmap;
begin
  result := TFrameProvider.Create;
  for i := 0 to 2 do
  begin
    bmp := TBGRABitmap.Create(CanvasW, CanvasH);
    for y := 0 to CanvasH-1 do
      for x := 0 to CanvasW-1 do
        bmp.SetPixel(x, y, ExpectedPixel(i, x, y));
    result.Add(bmp, Delays[i]);
  end;
end;

function RaisesException(AProc: TProcedure): boolean;
begin
  result := false;
  try
    AProc();
  except
    on E: Exception do result := true;
  end;
end;

procedure WriteWrongFrameSize;
var
  provider: TFrameProvider;
  writer: TBGRAWriterWebP;
  stream: TMemoryStream;
begin
  provider := MakeComposedFrames;
  writer := TBGRAWriterWebP.Create;
  stream := TMemoryStream.Create;
  try
    provider.Images[1].SetSize(CanvasW+1, CanvasH);
    writer.AnimationWrite(stream, CanvasW, CanvasH, 3, Loops, @provider.GetFrame);
  finally
    stream.Free;
    writer.Free;
    provider.Free;
  end;
end;

procedure WriteWrongLoopCount;
var
  provider: TFrameProvider;
  writer: TBGRAWriterWebP;
  stream: TMemoryStream;
begin
  provider := MakeComposedFrames;
  writer := TBGRAWriterWebP.Create;
  stream := TMemoryStream.Create;
  try
    writer.AnimationWrite(stream, CanvasW, CanvasH, 3, 65536, @provider.GetFrame);
  finally
    stream.Free;
    writer.Free;
    provider.Free;
  end;
end;

procedure WriteLongDuration;
var
  provider: TFrameProvider;
  writer: TBGRAWriterWebP;
  stream: TMemoryStream;
begin
  provider := MakeComposedFrames;
  writer := TBGRAWriterWebP.Create;
  stream := TMemoryStream.Create;
  try
    provider.DelaysMs[1] := 1 shl 24;
    writer.AnimationWrite(stream, CanvasW, CanvasH, 3, Loops, @provider.GetFrame);
  finally
    stream.Free;
    writer.Free;
    provider.Free;
  end;
end;

{ Longest duration, and identical frames which are merged into a still image }
procedure CheckDurationAndMerge;
var
  provider: TFrameProvider;
  writer: TBGRAWriterWebP;
  reader: TBGRAReaderWebP;
  stream: TMemoryStream;
  frames: TWebPFrameArray;
  mask: TFPUExceptionMask;
  i: integer;
begin
  provider := MakeComposedFrames;
  writer := TBGRAWriterWebP.Create;
  reader := TBGRAReaderWebP.Create;
  stream := TMemoryStream.Create;
  frames := nil;
  mask := GetExceptionMask;
  try
    provider.DelaysMs[1] := 1 shl 24 - 1;
    writer.AnimationWrite(stream, CanvasW, CanvasH, 3, Loops, @provider.GetFrame);
    stream.Position := 0;
    frames := reader.ReadFrames(stream);
    Require((length(frames) = 3) and (frames[1].DelayMs = 1 shl 24 - 1), 'Longest duration');
    FreeFrames(frames);

    for i := 0 to 2 do
    begin
      provider.Images[i].Fill(Red);
      provider.DelaysMs[i] := 100;
    end;
    stream.Clear;
    writer.AnimationWrite(stream, CanvasW, CanvasH, 3, Loops, @provider.GetFrame);
    stream.Position := 0;
    frames := reader.ReadFrames(stream);
    Require(length(frames) >= 1, 'Identical frames: no frame');
    Require(frames[0].Image.GetPixel(1, 1) = Red, 'Identical frames: pixel');
    Require(GetExceptionMask = mask, 'FPU exception mask not restored');
  finally
    FreeFrames(frames);
    stream.Free;
    reader.Free;
    writer.Free;
    provider.Free;
  end;
end;

procedure CheckAnimationWrite;
var
  provider: TFrameProvider;
  writer: TBGRAWriterWebP;
  reader: TBGRAReaderWebP;
  stream: TMemoryStream;
  frames: TWebPFrameArray;
  i: integer;
begin
  provider := MakeComposedFrames;
  writer := TBGRAWriterWebP.Create;
  reader := TBGRAReaderWebP.Create;
  stream := TMemoryStream.Create;
  frames := nil;
  try
    // lossless (default)
    writer.AnimationWrite(stream, CanvasW, CanvasH, 3, Loops, @provider.GetFrame);
    Require(IsAnimatedWebP(stream.Memory^, stream.Size), 'AnimationWrite: not an animation');
    stream.Position := 0;
    frames := reader.ReadFrames(stream);
    Require(length(frames) = 3, Format('AnimationWrite: %d frames', [length(frames)]));
    Require(reader.Animated and (reader.LoopCount = Loops), 'AnimationWrite: loop count');
    for i := 0 to high(frames) do
    begin
      Require(frames[i].DelayMs = Delays[i], Format('AnimationWrite: delay of frame %d', [i]));
      CheckFrame(frames[i].Image, i, 'AnimationWrite');
    end;
    FreeFrames(frames);

    // infinite loop
    stream.Clear;
    writer.AnimationWrite(stream, CanvasW, CanvasH, 3, 0, @provider.GetFrame);
    stream.Position := 0;
    frames := reader.ReadFrames(stream);
    Require(reader.Animated and (reader.LoopCount = 0), 'AnimationWrite: infinite loop');
    FreeFrames(frames);

    // lossy, with frames of uniform color to avoid chroma subsampling artifacts
    for i := 0 to 2 do
    begin
      provider.Images[i].SetSize(16, 16);
      provider.Images[i].Fill(BGRA(60 + i*70, 200 - i*60, 40 + i*50));
    end;
    writer.Lossless := false;
    writer.QualityPercent := 90;
    stream.Clear;
    writer.AnimationWrite(stream, 16, 16, 3, Loops, @provider.GetFrame);
    stream.Position := 0;
    frames := reader.ReadFrames(stream);
    Require(length(frames) = 3, Format('Lossy AnimationWrite: %d frames', [length(frames)]));
    for i := 0 to high(frames) do
      Require(MaxDiff(frames[i].Image, provider.Images[i]) <= 8,
        Format('Lossy AnimationWrite: frame %d too different (%d)',
          [i, MaxDiff(frames[i].Image, provider.Images[i])]));
    FreeFrames(frames);
  finally
    FreeFrames(frames);
    stream.Free;
    reader.Free;
    writer.Free;
    provider.Free;
  end;
  Require(RaisesException(@WriteWrongFrameSize), 'Frame of wrong size accepted');
  Require(RaisesException(@WriteWrongLoopCount), 'Loop count out of range accepted');
  Require(RaisesException(@WriteLongDuration), 'Frame duration out of range accepted');
  CheckDurationAndMerge;
end;

var
  OriginalConfigInit: function(const config: PWebPConfig; preset: TWebPPreset;
    quality: Single; version: Integer): Integer; cdecl;

{ Behaves as libwebp 1.0.3, where qmin and qmax are unused padding }
function OldConfigInit(const config: PWebPConfig; preset: TWebPPreset;
  quality: Single; version: Integer): Integer; cdecl;
begin
  result := OriginalConfigInit(config, preset, quality, version);
  config^.qmin := 0;
  config^.qmax := 0;
end;

{ The quality must be taken into account even if the configuration is
  initialized by an older libwebp than the one used by libwebpmux }
procedure CheckLossyQuality;
var
  provider: TFrameProvider;
  writer: TBGRAWriterWebP;
  low, high: TMemoryStream;
  bmp: TBGRABitmap;
  i, x, y: integer;
begin
  provider := TFrameProvider.Create;
  writer := TBGRAWriterWebP.Create;
  low := TMemoryStream.Create;
  high := TMemoryStream.Create;
  Pointer(OriginalConfigInit) := Pointer(WebPConfigInitInternal);
  Pointer(WebPConfigInitInternal) := @OldConfigInit;
  try
    for i := 0 to 1 do
    begin
      bmp := TBGRABitmap.Create(64, 64);
      for y := 0 to 63 do
        for x := 0 to 63 do
          bmp.SetPixel(x, y, BGRA((x*4 + i*40) and 255, y*4, (x*y div 4) and 255));
      provider.Add(bmp, 50);
    end;
    writer.Lossless := false;
    writer.QualityPercent := 10;
    writer.AnimationWrite(low, 64, 64, 2, 0, @provider.GetFrame);
    writer.QualityPercent := 95;
    writer.AnimationWrite(high, 64, 64, 2, 0, @provider.GetFrame);
    Require(high.Size > low.Size, Format('Lossy quality ignored (%d and %d bytes)',
      [low.Size, high.Size]));
  finally
    Pointer(WebPConfigInitInternal) := Pointer(OriginalConfigInit);
    high.Free;
    low.Free;
    writer.Free;
    provider.Free;
  end;
end;

procedure CheckAnimatedGifWrite;
var
  anim, reloaded: TBGRAAnimatedGif;
  bmp: TBGRABitmap;
  stream: TMemoryStream;
  writer: TBGRAWriterWebP;
  i: integer;
begin
  anim := TBGRAAnimatedGif.Create;
  reloaded := TBGRAAnimatedGif.Create;
  stream := TMemoryStream.Create;
  writer := TBGRAWriterWebP.Create;
  try
    // frames with offsets, blending and disposal, as in the test animation
    anim.SetSize(CanvasW, CanvasH);
    anim.LoopCount := Loops;
    bmp := TBGRABitmap.Create(CanvasW, CanvasH, Red);
    bmp.SetPixel(0, 0, HalfRed);
    anim.AddFrame(bmp, 0, 0, Delays[0], dmKeep, false, dmSet, true);
    anim.AddFrame(TBGRABitmap.Create(2, 2, Green), 2, 0, Delays[1], dmEraseArea, false, dmLinearBlend, true);
    anim.AddFrame(TBGRABitmap.Create(2, 1, Blue), 0, 2, Delays[2], dmKeep, false, dmLinearBlend, true);

    anim.SaveToStreamAsWebP(stream);
    Require(IsAnimatedWebP(stream.Memory^, stream.Size), 'SaveToStreamAsWebP: not an animation');
    stream.Position := 0;
    reloaded.LoadFromStream(stream);
    Require(reloaded.Count = 3, Format('SaveToStreamAsWebP: %d frames', [reloaded.Count]));
    Require(reloaded.LoopCount = Loops, 'SaveToStreamAsWebP: loop count');
    for i := 0 to reloaded.Count-1 do
    begin
      Require(reloaded.FrameDelayMs[i] = Delays[i], Format('SaveToStreamAsWebP: delay of frame %d', [i]));
      CheckFrame(reloaded.FrameImage[i], i, 'SaveToStreamAsWebP');
    end;

    // through the generic function
    stream.Clear;
    anim.SaveToStream(stream, ifWebP);
    stream.Position := 0;
    reloaded.LoadFromStream(stream);
    Require(reloaded.Count = 3, 'SaveToStream(ifWebP): frame count');
    CheckFrame(reloaded.FrameImage[2], 2, 'SaveToStream(ifWebP)');

    // with compression options
    writer.Lossless := false;
    writer.QualityPercent := 50;
    stream.Clear;
    anim.SaveToStreamAsWebP(stream, writer);
    stream.Position := 0;
    reloaded.LoadFromStream(stream);
    Require(reloaded.Count = 3, 'SaveToStreamAsWebP with writer: frame count');

    // a single frame is saved as a still image
    anim.DeleteFrame(2, false);
    anim.DeleteFrame(1, false);
    stream.Clear;
    anim.SaveToStreamAsWebP(stream);
    Require(not IsAnimatedWebP(stream.Memory^, stream.Size), 'Single frame saved as animation');
    stream.Position := 0;
    reloaded.LoadFromStream(stream);
    Require(reloaded.Count = 1, 'Single frame: frame count');
    CheckFrame(reloaded.FrameImage[0], 0, 'Single frame');
  finally
    writer.Free;
    stream.Free;
    reloaded.Free;
    anim.Free;
  end;
end;

var
  anim, still: TMemoryStream;

begin
  anim := nil;
  still := nil;
  try
    Red := BGRA(255, 0, 0);
    HalfRed := BGRA(255, 0, 0, 128);
    Green := BGRA(0, 255, 0);
    Blue := BGRA(0, 0, 255);
    Require(LibWebPLoad, 'libwebp could not be found');
    try
      CheckLoader;
      CheckConcurrentLoad;
      anim := MakeAnimation;
      still := MakeStill;
      CheckDetection(anim, still);
      CheckReadFrames(anim);
      CheckFirstFrame(anim);
      CheckAnimatedGif(anim, still);
      CheckInvalid(anim);
      CheckAnimationWrite;
      CheckLossyQuality;
      CheckAnimatedGifWrite;
      WriteLn('PASS: ', Checks, ' checks');
    finally
      still.Free;
      anim.Free;
      LibWebPUnload;
    end;
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.ClassName, ': ', E.Message);
      Halt(1);
    end;
  end;
end.
