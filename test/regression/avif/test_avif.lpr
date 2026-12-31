// SPDX-License-Identifier: LGPL-3.0-linking-exception
program test_avif;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, Math, BGRABitmapTypes, BGRABitmap, LibAvif, AvifBGRA,
  BGRAReadAvif, BGRAWriteAvif;

var
  ExpectedMask: TFPUExceptionMask;

procedure Check(AOK: boolean; const AMessage: string);
begin
  if not AOK then raise Exception.Create(AMessage);
  if GetExceptionMask <> ExpectedMask then
    raise Exception.Create('FPU mask changed: ' + AMessage);
end;

procedure CheckPixels(A, B: TBGRABitmap);
begin
  Check((A.Width = B.Width) and (A.Height = B.Height), 'Image dimensions');
  Check(CompareMem(A.Data, B.Data, A.Width * A.Height * SizeOf(TBGRAPixel)),
    'Lossless RGBA round trip');
end;

procedure TestStill(A, B: TBGRABitmap; S: TMemoryStream);
var
  size: TPoint;
begin
  S.Clear;
  Check(AvifSaveToStream(A, S, 100, 8) > 0, 'Lossless encoding');
  S.Position := 0;
  size := AvifGetSizeFromStream(S);
  Check((size.X = A.Width) and (size.Y = A.Height), 'Size from stream');
  S.Position := 0;
  AvifLoadFromStream(S, B);
  CheckPixels(A, B);

  S.Clear;
  Check(AvifSaveToStream(A, S, 65, 8) > 0, 'Lossy encoding');
  AvifLoadFromMemory(S.Memory, S.Size, B);
  Check((B.Width = A.Width) and (B.Height = A.Height) and
    (B.GetPixel(0, 0).alpha < 64) and (B.GetPixel(16, 12).alpha > 190),
    'Lossy decoding with alpha');
end;

procedure TestAnimation(A, B: TBGRABitmap; S: TMemoryStream);
var
  writer: TAvifWriter;
  reader: TAvifReader;
  second: TBGRABitmap;
begin
  S.Clear;
  second := TBGRABitmap.Create(A.Width, A.Height, BGRA(10, 20, 30, 255));
  try
    writer := TAvifWriter.Create(100, 8);
    try
      writer.Timescale := 1000;
      writer.AddImage(A, 100);
      writer.AddImage(second, 200);
      Check(writer.SaveToStream(S) > 0, 'Animation encoding');
    finally
      writer.Free;
    end;
    S.Position := 0;
    reader := TAvifReader.Create(S);
    try
      Check((reader.ImageCount = 2) and (reader.Timescale = 1000), 'Animation header');
      Check(reader.GetNextImage(B) and (reader.ImageDurationTimescales = 100), 'First frame');
      CheckPixels(A, B);
      Check(reader.GetNextImage(B) and (reader.ImageDurationTimescales = 200), 'Second frame');
      CheckPixels(second, B);
      Check(not reader.GetNextImage(B), 'End of animation');
      Check(reader.GetNthImage(B, 0), 'Seek to first frame');
      CheckPixels(A, B);
    finally
      reader.Free;
    end;
  finally
    second.Free;
  end;
end;

procedure TestErrors(A, B: TBGRABitmap; S: TMemoryStream);
var
  writer: TAvifWriter;
  bad: array[0..31] of byte;
  raised: boolean;
begin
  FillChar(bad, SizeOf(bad), 0);
  S.Clear;
  S.WriteBuffer(bad, SizeOf(bad));
  S.Position := 0;
  raised := False;
  try
    AvifLoadFromStream(S, B);
  except
    on E: EAvifException do raised := True;
  end;
  Check(raised, 'Invalid stream must fail');

  writer := TAvifWriter.Create(65, 8);
  try
    writer.OnlyOneImage := True;
    writer.AddImage(A);
    raised := False;
    try
      writer.AddImage(A);
    except
      on E: EAvifException do raised := True;
    end;
    Check(raised, 'Single-image writer must reject a second frame');
  finally
    writer.Free;
  end;
end;

procedure TestStandalone;
var
  s: TMemoryStream;
  image: TBGRABitmap;
  writer: TAvifWriter;
  bad: array[0..31] of byte;
  raised: boolean;
  size: NativeUInt;
begin
  Check(not LibAvifLoaded, 'Standalone test requires an unloaded library');
  s := TMemoryStream.Create;
  try
    FillChar(bad, SizeOf(bad), 0);
    s.WriteBuffer(bad, SizeOf(bad));
    s.Position := 0;
    raised := False;
    try
      TAvifReader.Create(s).Free;
    except
      on E: EAvifException do raised := True;
    end;
    Check(raised, 'Standalone reader must reject invalid input');
    Check(not LibAvifLoaded, 'Failed reader must release libavif');

    s.Clear;
    image := TBGRABitmap.Create(19, 17, BGRA(55, 30, 120, 190));
    try
      writer := TAvifWriter.Create(65, 8);
      try
        writer.OnlyOneImage := True;
        writer.AddImage(image);
        size := writer.GetOutputSize;
        Check(size > 0, 'Standalone writer output');
        Check(LibAvifLoaded, 'Output buffer must keep libavif loaded');
        Check(writer.SaveToStream(s) = size, 'Save after finalizing the encoder');
      finally
        writer.Free;
      end;
      Check(not LibAvifLoaded, 'Writer must release libavif after freeing its output');
    finally
      image.Free;
    end;
  finally
    s.Free;
  end;
end;

procedure Run;
var
  a, b: TBGRABitmap;
  s: TMemoryStream;
  x, y: integer;
begin
  {$IFDEF LINUX}
  // a former soname set by the program selects a newer installed version
  LibAvifFilename := 'libavif.so.8';
  Check(LibAvifLoad, 'Newer version from a former soname');
  LibAvifUnload;
  LibAvifFilename := '';
  {$ENDIF}
  Check(LibAvifLoad, 'Automatic libavif loading');
  try
    WriteLn('libavif ', avifVersion());
    a := TBGRABitmap.Create(17, 13);
    b := TBGRABitmap.Create;
    s := TMemoryStream.Create;
    try
      for y := 0 to a.Height - 1 do
        for x := 0 to a.Width - 1 do
          a.SetPixel(x, y, BGRA(x * 15, y * 20, (x + y) * 8, 15 + x * 15));
      TestErrors(a, b, s);
      TestStill(a, b, s);
      TestAnimation(a, b, s);
    finally
      s.Free;
      b.Free;
      a.Free;
    end;
  finally
    LibAvifUnload;
  end;
  Check(not LibAvifLoaded, 'Unloading libavif');
end;

var
  oldMask: TFPUExceptionMask;
begin
  oldMask := GetExceptionMask;
  try
    SetExceptionMask([exDenormalized, exUnderflow, exPrecision]);
    ExpectedMask := GetExceptionMask;
    {$IF DEFINED(CPUI386) OR DEFINED(CPUX86_64)}
    Check(not (exInvalidOp in ExpectedMask), 'Cannot enable invalid operation exceptions');
    {$ENDIF}
    TestStandalone;
    Run;
    NeedLibAvif;
    NeedLibAvif;
    LibAvifUnload;
    LibAvifUnload;
    Check(LibAvifLoaded, 'Extra unload consumed the reader/writer reference');
  finally
    SetExceptionMask(oldMask);
  end;
  WriteLn('AVIF tests passed');
end.
