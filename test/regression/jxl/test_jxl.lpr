program TestJxl;
{ Regression test for JPEG XL support (#387). Requires a libjxl runtime (0.7 or later). }
{$mode objfpc}{$H+}
uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, Math, FPImage, BGRABitmap, BGRABitmapTypes, BGRAGraphics,
  BGRAAnimatedGif, BGRAGifFormat, BGRAReadJxl, BGRAWriteJxl, libjxl, libjxlthreads;

type
  TShortReadStream = class(TMemoryStream)
    function Read(var Buffer; Count: LongInt): LongInt; override;
  end;

  TLoadThread = class(TThread)
    procedure Execute; override;
  end;

var
  Checks: integer = 0;
  InitialMask: TFPUExceptionMask;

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
    if not LibJxlLoad then raise Exception.Create('Concurrent load failed');
    try
      if JxlDecoderVersion() < LibJxlMinimumVersion then
        raise Exception.Create('Concurrent version check failed');
    finally
      LibJxlUnload;
    end;
  end;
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

function MakeGradient(AWidth, AHeight: integer; AAlpha: boolean): TBGRABitmap;
var
  x, y: integer;
  p: PBGRAPixel;
begin
  result := TBGRABitmap.Create(AWidth, AHeight);
  for y := 0 to AHeight-1 do
  begin
    p := result.ScanLine[y];
    for x := 0 to AWidth-1 do
    begin
      p^.red := x * 255 div (AWidth-1);
      p^.green := y * 255 div (AHeight-1);
      p^.blue := (x + y) * 255 div (AWidth + AHeight - 2);
      if AAlpha then p^.alpha := 255 - (x * 200 div (AWidth-1)) else p^.alpha := 255;
      inc(p);
    end;
  end;
  result.InvalidateBitmap;
end;

{ Encodes directly with libjxl, to test files that the writer does not produce }
function EncodeRaw(AGray: boolean; AOrientation: JxlOrientation;
  ALoops: LongWord = 0): TMemoryStream;
const
  W = 6; H = 4;
var
  enc: PJxlEncoder;
  info: JxlBasicInfo;
  colorEncoding: JxlColorEncoding;
  settings: PJxlEncoderFrameSettings;
  pixelFormat: JxlPixelFormat;
  pixels: array of byte;
  output: array[0..4095] of byte;
  nextOut: PByte;
  availOut: SizeUInt;
  status, x, y, channels: integer;
  oldMask: TFPUExceptionMask;
begin
  result := TMemoryStream.Create;
  if AGray then channels := 1 else channels := 3;
  SetLength(pixels, W * H * channels);
  for y := 0 to H-1 do
    for x := 0 to W-1 do
    begin
      pixels[(y*W + x)*channels] := 10 + x*40;
      if not AGray then
      begin
        pixels[(y*W + x)*channels + 1] := 20 + y*60;
        pixels[(y*W + x)*channels + 2] := 5;
      end;
    end;
  oldMask := JxlEnterLibrary;
  enc := JxlEncoderCreate(nil);
  try
    JxlEncoderInitBasicInfo(@info);
    info.xsize := W;
    info.ysize := H;
    info.bits_per_sample := 8;
    info.num_color_channels := channels;
    info.uses_original_profile := JXL_TRUE;
    info.orientation := AOrientation;
    if ALoops <> 0 then
    begin
      info.have_animation := JXL_TRUE;
      info.animation.num_loops := ALoops;
      info.animation.tps_numerator := 1000;
      info.animation.tps_denominator := 1;
    end;
    Require(JxlEncoderSetBasicInfo(enc, @info) = JXL_ENC_SUCCESS, 'Raw encoder: basic info');
    JxlColorEncodingSetToSRGB(@colorEncoding, ord(AGray));
    Require(JxlEncoderSetColorEncoding(enc, @colorEncoding) = JXL_ENC_SUCCESS, 'Raw encoder: color');
    settings := JxlEncoderFrameSettingsCreate(enc, nil);
    Require(JxlEncoderSetFrameLossless(settings, JXL_TRUE) = JXL_ENC_SUCCESS, 'Raw encoder: lossless');
    pixelFormat.num_channels := channels;
    pixelFormat.data_type := JXL_TYPE_UINT8;
    pixelFormat.endianness := JXL_NATIVE_ENDIAN;
    pixelFormat.align := 0;
    Require(JxlEncoderAddImageFrame(settings, @pixelFormat, @pixels[0], length(pixels)) = JXL_ENC_SUCCESS,
      'Raw encoder: add frame');
    JxlEncoderCloseInput(enc);
    repeat
      nextOut := @output[0];
      availOut := sizeof(output);
      status := JxlEncoderProcessOutput(enc, @nextOut, @availOut);
      result.WriteBuffer(output[0], sizeof(output) - availOut);
    until status <> JXL_ENC_NEED_MORE_OUTPUT;
    Require(status = JXL_ENC_SUCCESS, 'Raw encoder: output');
  finally
    JxlEncoderDestroy(enc);
    JxlLeaveLibrary(oldMask);
  end;
  result.Position := 0;
end;

procedure TestShortReadsAndLargeLoopCount;
var
  source: TMemoryStream;
  stream: TShortReadStream;
  anim: TBGRAAnimatedGif;
  reader: TBGRAReaderJxl;
  frames: TJxlFrameArray;
  i: integer;
begin
  source := EncodeRaw(false, JXL_ORIENT_IDENTITY, 70000);
  stream := TShortReadStream.Create;
  reader := TBGRAReaderJxl.Create;
  try
    stream.WriteBuffer(source.Memory^, source.Size);
    stream.Position := 0;
    frames := reader.ReadFrames(stream);
    try
      Require((Length(frames) = 1) and (reader.LoopCount = 70000), 'Short stream reads truncated input');
    finally
      for i := 0 to High(frames) do frames[i].Image.Free;
    end;
    anim := TBGRAAnimatedGif.Create(source);
    try
      Require(anim.LoopCount = High(Word), 'Large finite loop count not saturated');
    finally
      anim.Free;
    end;
  finally
    reader.Free;
    stream.Free;
    source.Free;
  end;
end;

procedure TestLoader;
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
  Require(not LibJxlLoaded, 'Concurrent unload leaked a reference');
  Require(LibJxlLoad, 'Default libjxl (0.7 or later) could not be found');
  try
    Require(LibJxlLoad and (LibJxlRefCount = 2), 'Repeated load reference count failed');
    LibJxlUnload;
    Require(LibJxlLoaded and (LibJxlRefCount = 1), 'Premature unload');
    WriteLn('libjxl ', LibJxlVersionString);
    Require(not LibJxlThreadsLoaded, 'Loading the core also loaded the threads');
  finally
    LibJxlUnload;
  end;
  Require(not LibJxlLoaded, 'Final unload failed');
  Require(not Assigned(JxlDecoderVersion), 'Final unload left component symbols assigned');
  Require(not LibJxlLoad('/nonexistent-test-dir/libjxl.so'), 'Explicit missing path unexpectedly loaded');
  // the threads are optional: a failed search is not an error
  Require(not LibJxlThreadsLoad('/nonexistent-test-dir/jxl_threads'), 'Missing threads library loaded');
  LibJxlThreadsFilename := '/nonexistent-test-dir/jxl_threads';
  Require(not NeedLibJxlThreads and not NeedLibJxlThreads, 'Missing chosen threads must not trigger a search');
  LibJxlThreadsFilename := '';
  LibJxlFilename := '/nonexistent-test-dir/libjxl.so';
  Require(not LibJxlLoad, 'Missing chosen library must not trigger a search');
  LibJxlFilename := '';
  // both libraries are loaded and unloaded independently
  if LibJxlThreadsLoad then
  begin
    WriteLn('libjxl_threads available');
    Require(not LibJxlLoaded, 'Loading threads also loaded the core');
    Require(LibJxlLoad, 'Core load failed');
    LibJxlUnload;
    Require(LibJxlThreadsLoaded and Assigned(JxlThreadParallelRunnerCreate),
      'Core unload released the threads');
    LibJxlThreadsUnload;
    Require(not LibJxlThreadsLoaded and not Assigned(JxlThreadParallelRunnerCreate),
      'Final threads unload left the runner bound');
    // a changed name allows a new search after a failure
    Require(NeedLibJxlThreads and NeedLibJxlThreads, 'Threads not found after a failed search');
    LibJxlThreadsUnload;
    LibJxlThreadsUnload;
    Require(LibJxlThreadsLoaded and Assigned(JxlThreadParallelRunnerCreate),
      'Extra unload consumed the reader/writer reference');
  end else
    WriteLn('libjxl_threads not available');
  // keep the library loaded for the raw encoder
  Require(LibJxlLoad, 'Reload failed');
end;

{ Loads libjxl again and uses it with floating point exceptions enabled:
  loading runs the static initializers of the library, which must not raise
  them, and the mask must be the same after each call. }
procedure TestUnmaskedExceptions;
const
  // default of FPC on x86, set explicitly because other targets mask all
  UnmaskedMask: TFPUExceptionMask = [exDenormalized, exUnderflow, exPrecision];
var
  source, decoded: TBGRABitmap;
  stream: TMemoryStream;
  writer: TBGRAWriterJxl;
  raised: boolean;
  i: integer;
begin
  // the library is loaded once by TestLoader
  LibJxlUnload;
  Require(not LibJxlLoaded, 'Unload before the unmasked test failed');
  SetExceptionMask(UnmaskedMask);
  try
    Require(GetExceptionMask = UnmaskedMask, 'Cannot enable FPU exceptions');
    // remains loaded for the other tests
    Require(LibJxlLoad, 'Load with FPU exceptions enabled failed');
    Require(GetExceptionMask = UnmaskedMask, 'FPU exception mask changed by loading');
    Require(LibJxlVersionString <> '', 'Version with FPU exceptions enabled');
    Require(GetExceptionMask = UnmaskedMask, 'FPU exception mask changed by version');

    source := MakeGradient(17, 11, true);
    stream := TMemoryStream.Create;
    writer := TBGRAWriterJxl.Create;
    try
      source.SaveToStreamAs(stream, ifJxl);
      Require(GetExceptionMask = UnmaskedMask, 'FPU exception mask changed by lossless writer');
      stream.Position := 0;
      decoded := TBGRABitmap.Create(stream);
      try
        Require(MaxDiff(source, decoded) = 0, 'Lossless round trip with FPU exceptions enabled');
      finally
        decoded.Free;
      end;
      Require(GetExceptionMask = UnmaskedMask, 'FPU exception mask changed by reader');

      // lossy encoding computes the distance from the quality
      writer.Lossless := false;
      writer.QualityPercent := 80;
      stream.Clear;
      source.SaveToStream(stream, writer);
      Require(GetExceptionMask = UnmaskedMask, 'FPU exception mask changed by lossy writer');
      stream.Position := 0;
      decoded := TBGRABitmap.Create(stream);
      try
        Require((decoded.Width = source.Width) and (decoded.Height = source.Height),
          'Lossy round trip with FPU exceptions enabled');
      finally
        decoded.Free;
      end;

      // an invalid codestream raises a decoding error, not a floating point one
      stream.Clear;
      stream.WriteByte($FF);
      stream.WriteByte($0A);
      for i := 1 to 30 do stream.WriteByte(i);
      stream.Position := 0;
      raised := false;
      try
        decoded := TBGRABitmap.Create(stream);
        decoded.Free;
      except
        on E: Exception do
        begin
          Require(not (E is EMathError), 'Floating point exception from libjxl: ' + E.Message);
          raised := true;
        end;
      end;
      Require(raised, 'Invalid data accepted with FPU exceptions enabled');
      Require(GetExceptionMask = UnmaskedMask, 'FPU exception mask not restored after an error');
    finally
      writer.Free;
      stream.Free;
      source.Free;
    end;
  finally
    SetExceptionMask(InitialMask);
  end;
  WriteLn('PASS: load and use with FPU exceptions enabled');
end;

procedure TestFormatRegistration;
var
  stream: TMemoryStream;
  reader: TBGRAReaderJxl;
const
  Codestream: array[0..3] of byte = ($FF, $0A, $00, $00);
  Container: array[0..11] of byte = ($00, $00, $00, $0C, $4A, $58, $4C, $20, $0D, $0A, $87, $0A);
begin
  Require(SuggestImageFormat('a.JXL') = ifJxl, 'Extension not recognized');
  Require(SuggestImageExtension(ifJxl) = 'jxl', 'Wrong suggested extension');
  Require((DefaultBGRAImageReader[ifJxl] = TBGRAReaderJxl) and
    (DefaultBGRAImageWriter[ifJxl] = TBGRAWriterJxl), 'Reader/writer not registered');
  Require(IsJxlSignature(Codestream, sizeof(Codestream)) and
    IsJxlSignature(Container, sizeof(Container)) and
    not IsJxlSignature(Container, 4), 'Signature check failed');
  stream := TMemoryStream.Create;
  try
    stream.WriteBuffer(Container, sizeof(Container));
    stream.WriteBuffer(Container, sizeof(Container));
    stream.Position := 0;
    Require(DetectFileFormat(stream) = ifJxl, 'Container not detected');
    stream.Clear;
    stream.WriteBuffer(Codestream, sizeof(Codestream));
    stream.WriteBuffer(Container, sizeof(Container));
    stream.Position := 0;
    Require(DetectFileFormat(stream) = ifJxl, 'Codestream not detected');
  finally
    stream.Free;
  end;
  stream := TShortReadStream.Create;
  reader := TBGRAReaderJxl.Create;
  try
    stream.WriteBuffer(Codestream, sizeof(Codestream));
    stream.WriteBuffer(Container, sizeof(Container));
    stream.Position := sizeof(Codestream);
    Require(reader.CheckContents(stream), 'Container not recognized after short read');
    Require(stream.Position = sizeof(Codestream), 'Signature check consumed input');
    stream.Size := stream.Size - 1;
    stream.Position := sizeof(Codestream);
    Require(not reader.CheckContents(stream), 'Incomplete container signature accepted');
    Require(stream.Position = sizeof(Codestream), 'Failed signature check consumed input');
  finally
    reader.Free;
    stream.Free;
  end;
  WriteLn('PASS: format registration and detection');
end;

procedure TestStatic;
var
  source, decoded: TBGRABitmap;
  stream: TMemoryStream;
  writer: TBGRAWriterJxl;
  img: TFPMemoryImage;
  reader: TBGRAReaderJxl;
  size: TPoint;
  alpha: boolean;
  c: TFPColor;
begin
  for alpha in boolean do
  begin
    source := MakeGradient(37, 23, alpha);
    stream := TMemoryStream.Create;
    try
      // lossless by default
      source.SaveToStreamAs(stream, ifJxl);
      stream.Position := 0;
      Require(DetectFileFormat(stream) = ifJxl, 'Written file not detected');
      size := GetImageSizeInStream(stream);
      Require((size.X = 37) and (size.Y = 23), 'Wrong image size in stream');
      stream.Position := 0;
      decoded := TBGRABitmap.Create(stream);
      try
        Require(MaxDiff(source, decoded) = 0, 'Lossless static round trip changed pixels');
      finally
        decoded.Free;
      end;

      // reading into a non-BGRA image
      stream.Position := 0;
      img := TFPMemoryImage.Create(0, 0);
      reader := TBGRAReaderJxl.Create;
      try
        img.LoadFromStream(stream, reader);
        Require((img.Width = 37) and (img.Height = 23), 'TFPMemoryImage size');
        c := img.Colors[36, 22];
        Require((c.red shr 8 = source.GetPixel(36, 22).red) and
          (c.green shr 8 = source.GetPixel(36, 22).green) and
          (c.alpha shr 8 = source.GetPixel(36, 22).alpha), 'TFPMemoryImage pixels');
      finally
        reader.Free;
        img.Free;
      end;

      // lossy
      stream.Clear;
      writer := TBGRAWriterJxl.Create;
      try
        writer.Lossless := false;
        writer.QualityPercent := 90;
        writer.CompressionEffort := 3;
        source.SaveToStream(stream, writer);
      finally
        writer.Free;
      end;
      stream.Position := 0;
      decoded := TBGRABitmap.Create(stream);
      try
        Require((decoded.Width = 37) and (decoded.Height = 23), 'Lossy size changed');
        Require(MaxDiff(source, decoded) <= 32, 'Lossy image too different: ' +
          IntToStr(MaxDiff(source, decoded)));
      finally
        decoded.Free;
      end;
    finally
      stream.Free;
      source.Free;
    end;
  end;
  WriteLn('PASS: static lossless/lossy, opaque/transparent, TFPMemoryImage');
end;

{ libjxl before 0.9 does not provide JxlEncoderDistanceFromQuality }
procedure TestQualityFallback;
var
  saved: function(quality: single): single; cdecl;
  source, decoded: TBGRABitmap;
  stream, reference: TMemoryStream;
  writer: TBGRAWriterJxl;
  quality: integer;
begin
  saved := JxlEncoderDistanceFromQuality;
  source := MakeGradient(37, 23, false);
  stream := TMemoryStream.Create;
  reference := TMemoryStream.Create;
  writer := TBGRAWriterJxl.Create;
  try
    writer.Lossless := false;
    writer.CompressionEffort := 3;
    for quality in [10, 50, 90] do
    begin
      writer.QualityPercent := quality;
      stream.Clear;
      reference.Clear;
      // same distance as libjxl (0.9+) gives the same file
      JxlEncoderDistanceFromQuality := saved;
      if Assigned(saved) then source.SaveToStream(reference, writer);
      JxlEncoderDistanceFromQuality := nil;
      source.SaveToStream(stream, writer);
      if Assigned(saved) then
        Require((stream.Size = reference.Size) and
          CompareMem(stream.Memory, reference.Memory, stream.Size),
          'Fallback quality mapping differs from libjxl at quality ' + IntToStr(quality));
      stream.Position := 0;
      decoded := TBGRABitmap.Create(stream);
      try
        Require((decoded.Width = 37) and (decoded.Height = 23), 'Lossy size without DistanceFromQuality');
        if quality = 90 then
          Require(MaxDiff(source, decoded) <= 32, 'Lossy image too different without DistanceFromQuality');
      finally
        decoded.Free;
      end;
    end;
    // quality 100 without Lossless is lossless
    writer.QualityPercent := 100;
    stream.Clear;
    source.SaveToStream(stream, writer);
    stream.Position := 0;
    decoded := TBGRABitmap.Create(stream);
    try
      Require(MaxDiff(source, decoded) = 0, 'Quality 100 is not lossless');
    finally
      decoded.Free;
    end;
  finally
    JxlEncoderDistanceFromQuality := saved;
    writer.Free;
    reference.Free;
    stream.Free;
    source.Free;
  end;
  WriteLn('PASS: quality without JxlEncoderDistanceFromQuality');
end;

procedure TestRawFiles;
var
  stream: TMemoryStream;
  bmp: TBGRABitmap;
  size: TPoint;
  c: TBGRAPixel;
begin
  // grayscale is expanded to RGB
  stream := EncodeRaw(true, JXL_ORIENT_IDENTITY);
  try
    bmp := TBGRABitmap.Create(stream);
    try
      c := bmp.GetPixel(2, 1);
      Require((bmp.Width = 6) and (bmp.Height = 4) and (c.red = 90) and (c.green = 90) and
        (c.blue = 90) and (c.alpha = 255), 'Grayscale decoding');
    finally
      bmp.Free;
    end;
  finally
    stream.Free;
  end;

  // orientation is applied (rotation 90 degrees clockwise)
  stream := EncodeRaw(false, JXL_ORIENT_ROTATE_90_CW);
  try
    size := GetImageSizeInStream(stream);
    Require((size.X = 4) and (size.Y = 6), 'Rotated size in stream');
    stream.Position := 0;
    bmp := TBGRABitmap.Create(stream);
    try
      Require((bmp.Width = 4) and (bmp.Height = 6), 'Rotated size');
      // original pixel (x=2, y=0) goes to (H-1-y, x) = (3, 2)
      c := bmp.GetPixel(3, 2);
      Require((c.red = 90) and (c.green = 20) and (c.blue = 5), 'Rotated pixels');
    finally
      bmp.Free;
    end;
  finally
    stream.Free;
  end;
  WriteLn('PASS: grayscale and orientation');
end;

function MakeAnimation: TBGRAAnimatedGif;
var
  frame: TBGRABitmap;
begin
  result := TBGRAAnimatedGif.Create;
  result.SetSize(64, 48);
  result.LoopCount := 3;
  frame := MakeGradient(64, 48, true);
  result.AddFrame(frame, 0, 0, 100, dmKeep, false, dmSet);
  frame.Free;
  frame := TBGRABitmap.Create(20, 10, BGRA(0, 255, 0, 128));
  result.AddFrame(frame, 5, 5, 50, dmRestore, false, dmLinearBlend);
  frame.Free;
  frame := TBGRABitmap.Create(10, 10, BGRA(255, 255, 0, 255));
  result.AddFrame(frame, 40, 30, 70, dmEraseArea, false, dmSet);
  frame.Free;
  frame := TBGRABitmap.Create(16, 16, BGRA(0, 0, 0, 255));
  frame.SetPixel(3, 3, BGRAPixelTransparent);
  result.AddFrame(frame, 2, 30, 30, dmErase, false, dmSetExceptTransparent);
  frame.Free;
  frame := TBGRABitmap.Create(8, 8, BGRA(255, 0, 255, 200));
  result.AddFrame(frame, 50, 2, 40, dmKeep, false, dmDrawWithTransparency);
  frame.Free;
end;

procedure TestAnimation;
var
  anim, loaded: TBGRAAnimatedGif;
  stream: TMemoryStream;
  expected, first: TBGRABitmap;
  writer: TBGRAWriterJxl;
  i: integer;
  fileName: string;
begin
  anim := MakeAnimation;
  stream := TMemoryStream.Create;
  try
    // lossless: each frame must match the rendering of the animation
    anim.SaveToStream(stream, ifJxl);
    stream.Position := 0;
    Require(DetectFileFormat(stream) = ifJxl, 'Animation not detected');
    stream.Position := 0;
    loaded := TBGRAAnimatedGif.Create(stream);
    try
      Require((loaded.Width = 64) and (loaded.Height = 48), 'Animation size');
      Require(loaded.Count = anim.Count, 'Frame count: ' + IntToStr(loaded.Count));
      Require(loaded.LoopCount = 3, 'Loop count');
      Require(loaded.TotalAnimationTimeMs = anim.TotalAnimationTimeMs, 'Total animation time');
      for i := 0 to anim.Count-1 do
      begin
        Require(loaded.FrameDelayMs[i] = anim.FrameDelayMs[i], 'Delay of frame ' + IntToStr(i));
        anim.CurrentImage := i;
        expected := anim.MemBitmap;
        Require(MaxDiff(expected, loaded.FrameImage[i]) = 0,
          'Pixels of frame ' + IntToStr(i) + ' differ from rendering');
      end;
      anim.CurrentImage := 0;
      first := anim.MemBitmap.Duplicate;
    finally
      loaded.Free;
    end;

    // a static load gives the first frame
    stream.Position := 0;
    expected := TBGRABitmap.Create(stream);
    try
      Require(MaxDiff(expected, first) = 0, 'Static load of animation is not the first frame');
    finally
      expected.Free;
      first.Free;
    end;

    // maximum number of frames
    stream.Position := 0;
    loaded := TBGRAAnimatedGif.Create(stream, 2);
    try
      Require(loaded.Count = 2, 'Maximum frame count not respected');
    finally
      loaded.Free;
    end;

    // lossy with custom writer, infinite loop
    anim.LoopCount := 0;
    stream.Clear;
    writer := TBGRAWriterJxl.Create;
    try
      writer.Lossless := false;
      writer.QualityPercent := 70;
      writer.CompressionEffort := 1;
      anim.SaveToStreamAsJxl(stream, writer);
    finally
      writer.Free;
    end;
    stream.Position := 0;
    loaded := TBGRAAnimatedGif.Create(stream);
    try
      Require((loaded.Count = anim.Count) and (loaded.LoopCount = 0), 'Lossy animation count/loop');
      for i := 0 to anim.Count-1 do
        Require(loaded.FrameDelayMs[i] = anim.FrameDelayMs[i], 'Lossy delay of frame ' + IntToStr(i));
    finally
      loaded.Free;
    end;

    // file name extension selects the format
    fileName := ExpandFileName('test_jxl_animation.jxl');
    anim.SaveToFile(fileName);
    try
      Require(DetectFileFormat(fileName) = ifJxl, 'SaveToFile did not use JPEG XL');
      loaded := TBGRAAnimatedGif.Create(fileName);
      try
        Require(loaded.Count = anim.Count, 'SaveToFile frame count');
      finally
        loaded.Free;
      end;
    finally
      DeleteFile(fileName);
    end;
  finally
    stream.Free;
    anim.Free;
  end;
  WriteLn('PASS: animation lossless/lossy, dispose and draw modes, delays, loop count');
end;

procedure TestStaticAsAnimation;
var
  source: TBGRABitmap;
  stream: TMemoryStream;
  anim: TBGRAAnimatedGif;
  reader: TBGRAReaderJxl;
  frames: TJxlFrameArray;
  i: integer;
begin
  source := MakeGradient(10, 7, true);
  stream := TMemoryStream.Create;
  try
    source.SaveToStreamAs(stream, ifJxl);
    stream.Position := 0;
    anim := TBGRAAnimatedGif.Create(stream);
    try
      Require((anim.Count = 1) and (anim.Width = 10) and (anim.Height = 7) and
        (MaxDiff(anim.FrameImage[0], source) = 0), 'Static image in TBGRAAnimatedGif');

      // a single frame is saved back as a still image
      stream.Clear;
      anim.SaveToStream(stream, ifJxl);
      stream.Position := 0;
      reader := TBGRAReaderJxl.Create;
      try
        frames := reader.ReadFrames(stream);
        try
          Require(not reader.Animated, 'Single frame saved as an animation');
          Require((length(frames) = 1) and (MaxDiff(frames[0].Image, source) = 0),
            'Single frame saved as still image');
        finally
          for i := 0 to high(frames) do frames[i].Image.Free;
        end;
      finally
        reader.Free;
      end;
    finally
      anim.Free;
    end;
  finally
    stream.Free;
    source.Free;
  end;
  WriteLn('PASS: static image loaded as animation and saved as still image');
end;

{ A truncated animation keeps the frames fully decoded, a file truncated
  before the end of the first frame raises an exception }
procedure TestTruncated;
var
  anim: TBGRAAnimatedGif;
  stream, part: TMemoryStream;
  reader: TBGRAReaderJxl;
  full, frames: TJxlFrameArray;
  cut, step, partialCut: Int64;
  i: integer;
  raised: boolean;

  procedure FreeFrameArray(var AFrames: TJxlFrameArray);
  var
    j: integer;
  begin
    for j := 0 to high(AFrames) do FreeAndNil(AFrames[j].Image);
    AFrames := nil;
  end;

begin
  anim := MakeAnimation;
  stream := TMemoryStream.Create;
  reader := TBGRAReaderJxl.Create;
  full := nil;
  frames := nil;
  try
    anim.SaveToStream(stream, ifJxl);
    stream.Position := 0;
    full := reader.ReadFrames(stream);
    Require(length(full) = anim.Count, 'Frame count of full animation');

    partialCut := 0;
    step := Max(1, stream.Size div 200);
    cut := stream.Size - 1;
    while cut > 0 do
    begin
      part := TMemoryStream.Create;
      try
        part.Write(stream.Memory^, cut);
        part.Position := 0;
        raised := false;
        try
          frames := reader.ReadFrames(part);
        except
          on Exception do raised := true;
        end;
        if not raised then
        begin
          Require(length(frames) < length(full),
            'All frames read from data truncated at ' + IntToStr(cut));
          for i := 0 to high(frames) do
          begin
            Require(MaxDiff(frames[i].Image, full[i].Image) = 0,
              'Frame ' + IntToStr(i) + ' differs when truncated at ' + IntToStr(cut));
            Require(frames[i].DelayMs = full[i].DelayMs,
              'Delay of frame ' + IntToStr(i) + ' differs when truncated at ' + IntToStr(cut));
          end;
          if (partialCut = 0) and (length(frames) > 0) then partialCut := cut;
          FreeFrameArray(frames);
        end;
      finally
        part.Free;
      end;
      dec(cut, step);
    end;
    Require(partialCut > 0, 'No frame kept from truncated animation');

    // truncated within the first frame
    part := TMemoryStream.Create;
    try
      part.Write(stream.Memory^, 20);
      part.Position := 0;
      raised := false;
      try
        frames := reader.ReadFrames(part);
      except
        on Exception do raised := true;
      end;
      FreeFrameArray(frames);
      Require(raised, 'Truncated first frame accepted');
    finally
      part.Free;
    end;

    // truncated animation in TBGRAAnimatedGif
    part := TMemoryStream.Create;
    try
      part.Write(stream.Memory^, partialCut);
      part.Position := 0;
      FreeAndNil(anim);
      anim := TBGRAAnimatedGif.Create(part);
      Require((anim.Count > 0) and (anim.Count < length(full)),
        'Truncated animation in TBGRAAnimatedGif: ' + IntToStr(anim.Count) + ' frames');
    finally
      part.Free;
    end;
  finally
    FreeFrameArray(full);
    FreeFrameArray(frames);
    reader.Free;
    stream.Free;
    anim.Free;
  end;
  WriteLn('PASS: truncated data');
end;

procedure TestErrors;
var
  stream: TMemoryStream;
  writer: TBGRAWriterJxl;
  bmp: TBGRABitmap;
  anim: TBGRAAnimatedGif;
  raised: boolean;
  i: integer;
begin
  writer := TBGRAWriterJxl.Create;
  try
    Require(writer.Lossless and (writer.CompressionEffort = 7), 'Default writer options');
    raised := false;
    try writer.CompressionEffort := 0; except on ERangeError do raised := true; end;
    Require(raised, 'Invalid effort accepted');
    raised := false;
    try writer.CompressionEffort := 10; except on ERangeError do raised := true; end;
    Require(raised, 'Effort above portable range accepted');
    raised := false;
    try writer.QualityPercent := 101; except on ERangeError do raised := true; end;
    Require(raised, 'Invalid quality accepted');
  finally
    writer.Free;
  end;

  // invalid codestream
  stream := TMemoryStream.Create;
  try
    stream.WriteByte($FF);
    stream.WriteByte($0A);
    for i := 1 to 30 do stream.WriteByte(i);
    stream.Position := 0;
    raised := false;
    try
      bmp := TBGRABitmap.Create(stream);
      bmp.Free;
    except
      on Exception do raised := true;
    end;
    Require(raised, 'Invalid data accepted');
    Require(GetExceptionMask = InitialMask, 'FPU exception mask not restored after an error');
  finally
    stream.Free;
  end;

  // empty animation cannot be saved
  anim := TBGRAAnimatedGif.Create;
  stream := TMemoryStream.Create;
  try
    raised := false;
    try anim.SaveToStream(stream, ifJxl); except on Exception do raised := true; end;
    Require(raised, 'Empty animation saved');
  finally
    stream.Free;
    anim.Free;
  end;
  WriteLn('PASS: errors');
end;

begin
  InitialMask := GetExceptionMask;
  try
    TestLoader;
    try
      TestUnmaskedExceptions;
      TestFormatRegistration;
      TestStatic;
      TestQualityFallback;
      TestRawFiles;
      TestShortReadsAndLargeLoopCount;
      TestAnimation;
      TestStaticAsAnimation;
      TestTruncated;
      TestErrors;
    finally
      LibJxlUnload;
    end;
    WriteLn('PASS: ', Checks, ' checks');
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      Halt(1);
    end;
  end;
end.
