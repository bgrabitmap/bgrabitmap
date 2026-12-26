program TestAPNG;
{$mode objfpc}{$H+}
uses {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, FPImage, BGRAPNGComn, BGRAWritePNG, BGRAReadPNG,
  BGRABitmap, BGRABitmapTypes, BGRAAnimatedGif, BGRAGifFormat, BGRAColorQuantization;

{ Saves with TBGRAAnimatedGif as APNG: the loop count and the frames must be
  the same when reading the file, and the source must not be modified.
  The first frame is smaller than the canvas when AMargin is not zero. }
procedure TestAnimatedGif(AQuantized: boolean; AMargin: integer);
const
  Delays: array[0..2] of integer = (100, 200, 50);
var
  Source, Loaded: TBGRAAnimatedGif;
  Image: TBGRABitmap;
  Data: TMemoryStream;
  FrameColors: array[0..2] of TBGRAPixel;
  i: integer;
begin
  FrameColors[0] := BGRA(255, 0, 0);
  FrameColors[1] := BGRA(0, 255, 0);
  FrameColors[2] := BGRA(0, 0, 255);
  Source := TBGRAAnimatedGif.Create;
  Loaded := TBGRAAnimatedGif.Create;
  Data := TMemoryStream.Create;
  try
    Source.SetSize(8 + AMargin, 8);
    Source.LoopCount := 3;
    for i := 0 to 2 do
    begin
      Image := TBGRABitmap.Create(8, 8, FrameColors[i]);
      Source.AddFrame(Image, 0, 0, Delays[i], dmErase, false, dmSetExceptTransparent, true);
    end;
    if AQuantized then
      Source.SaveToStream(Data, TBGRAColorQuantizer, daNearestNeighbor, ifPng)
    else
      Source.SaveToStream(Data, ifPng);
    for i := 0 to 2 do
      if Source.FrameImage[i].GetPixel(1, 1) <> FrameColors[i] then
        raise Exception.Create('Source frame changed by saving as APNG');
    Data.Position := 0;
    Loaded.LoadFromStream(Data);
    if Loaded.LoopCount <> 3 then
      raise Exception.Create('Animation loop count not saved in APNG');
    if Loaded.Count <> 3 then
      raise Exception.Create('Animation frame count changed');
    for i := 0 to 2 do
      if (Loaded.FrameDelayMs[i] <> Delays[i]) or
         (Loaded.FrameImage[i].GetPixel(1, 1) <> FrameColors[i]) then
        raise Exception.Create('Animation frame changed');
  finally
    Data.Free;
    Loaded.Free;
    Source.Free;
  end;
end;

var
  First, Second, Decoded: TFPMemoryImage;
  Writer: TBGRAWriterPNG;
  Reader: TBGRAReaderPNG;
  Stream: TMemoryStream;
  Frames: TPNGArrayOfFrameToWrite;
  Color: TFPColor;
  x, y, i: Integer;
begin
  if (GetChunkType('acTL') <> TChunkTypes(ctacTL)) or
     (GetChunkType('fcTL') <> TChunkTypes(ctfcTL)) or
     (GetChunkType('fdAT') <> TChunkTypes(ctfdAT)) or
     (GetChunkCode(TChunkTypes(ctfdAT)) <> 'fdAT') or
     not IsAnimatedChunkType(TChunkTypes(ctacTL)) or
     IsAnimatedChunkType(ctIDAT) then
    raise Exception.Create('APNG chunk mapping failed');
  First := TFPMemoryImage.Create(2, 2);
  Second := TFPMemoryImage.Create(2, 2);
  Decoded := TFPMemoryImage.Create(0, 0);
  Writer := TBGRAWriterPNG.Create;
  Reader := TBGRAReaderPNG.Create;
  Stream := TMemoryStream.Create;
  try
    Color.Red := 65535; Color.Green := 0; Color.Blue := 0; Color.Alpha := 65535;
    for y := 0 to 1 do for x := 0 to 1 do First.Colors[x, y] := Color;
    Color.Red := 0; Color.Blue := 65535;
    for y := 0 to 1 do for x := 0 to 1 do Second.Colors[x, y] := Color;
    SetLength(Frames, 2);
    Frames[0].Image := First;
    Frames[1].Image := Second;
    for i := 0 to 1 do
    begin
      Frames[i].FrameControl.Width := 2;
      Frames[i].FrameControl.Height := 2;
      Frames[i].FrameControl.DelayNum := 1;
      Frames[i].FrameControl.DelayDenom := 10;
    end;
    Writer.AnimationWrite(Stream, First, Frames, 3);
    // PNG requires an IHDR payload of exactly 13 bytes, without record padding.
    if (Stream.Size < 33) or (PByte(Stream.Memory)[11] <> 13) then
      raise Exception.Create('Invalid IHDR length');
    Stream.Position := 0;
    Reader.ImageRead(Stream, Decoded);
    if (Reader.FrameCount <> 2) or (Reader.LoopCount <> 3) then
      raise Exception.Create('APNG frame or loop count changed');
    for i := 0 to 1 do
    begin
      Reader.LoadFrame(i, Decoded);
      for y := 0 to 1 do for x := 0 to 1 do
      begin
        Color := Decoded.Colors[x, y];
        if ((i = 0) and ((Color.Red <> 65535) or (Color.Blue <> 0))) or
           ((i = 1) and ((Color.Red <> 0) or (Color.Blue <> 65535))) or
           (Color.Green <> 0) or (Color.Alpha <> 65535) then
          raise Exception.Create('APNG frame pixels changed');
      end;
    end;
    WriteLn('PASS: APNG two frames, pixels, loop count');
    TestAnimatedGif(false, 0);
    TestAnimatedGif(false, 4);
    TestAnimatedGif(true, 0);
    TestAnimatedGif(true, 4);
    WriteLn('PASS: APNG saved with TBGRAAnimatedGif');
  finally
    Stream.Free;
    Reader.Free;
    Writer.Free;
    Decoded.Free;
    Second.Free;
    First.Free;
  end;
end.
