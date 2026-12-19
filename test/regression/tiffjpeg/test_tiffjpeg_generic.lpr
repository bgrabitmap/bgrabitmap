program TestTIFFJPEGGeneric;
{$mode objfpc}{$H+}

// Deliberately do not use BGRABitmap: the TIFF reader must also work as an
// FPImage reader when no bitmap factory has been registered.
uses Classes, SysUtils, FPImage, FPWriteJPEG, BGRAReadJPEG, BGRAReadTiff,
  BGRABitmapTypes;

const
  W = 8; H = 4;
  EntryCount = 9;
  BitsOffset = 8+2+12*EntryCount+4;
  JPEGOffset = BitsOffset+6;

procedure Entry(S: TStream; Tag, Kind: Word; Count, Value: LongWord);
begin
  S.WriteWord(NtoLE(Tag));
  S.WriteWord(NtoLE(Kind));
  S.WriteDWord(NtoLE(Count));
  // Inline SHORTs occupy the low two bytes in little-endian TIFF.
  S.WriteDWord(NtoLE(Value));
end;

var
  Source, Reference, Dest: TFPMemoryImage;
  JPEG, TIFF: TMemoryStream;
  Writer: TFPWriterJPEG;
  JPEGReader: TBGRAReaderJPEG;
  TIFFReader: TBGRAReaderTiff;
  X, Y: Integer;
begin
  if Assigned(BGRABitmapFactory) then
    raise Exception.Create('Test requires an unregistered bitmap factory');
  Source := TFPMemoryImage.Create(W, H);
  Reference := TFPMemoryImage.Create(0, 0);
  Dest := TFPMemoryImage.Create(0, 0);
  JPEG := TMemoryStream.Create;
  TIFF := TMemoryStream.Create;
  Writer := TFPWriterJPEG.Create;
  JPEGReader := TBGRAReaderJPEG.Create;
  TIFFReader := TBGRAReaderTiff.Create;
  try
    for Y := 0 to H-1 do
      for X := 0 to W-1 do
        Source.Colors[X,Y] := FPColor(X*8000, Y*20000, (X+Y)*6000, $ffff);
    Source.SaveToStream(JPEG, Writer);
    JPEG.Position := 0;
    Reference.LoadFromStream(JPEG, JPEGReader);
    TIFF.WriteWord($4949);
    TIFF.WriteWord(NtoLE(Word(42)));
    TIFF.WriteDWord(NtoLE(LongWord(8)));
    TIFF.WriteWord(NtoLE(Word(EntryCount)));
    Entry(TIFF, 256, 4, 1, W);
    Entry(TIFF, 257, 4, 1, H);
    Entry(TIFF, 258, 3, 3, BitsOffset);
    Entry(TIFF, 259, 3, 1, 7);
    Entry(TIFF, 262, 3, 1, 6);
    Entry(TIFF, 273, 4, 1, JPEGOffset);
    Entry(TIFF, 277, 3, 1, 3);
    Entry(TIFF, 278, 4, 1, H);
    Entry(TIFF, 279, 4, 1, JPEG.Size);
    TIFF.WriteDWord(0);
    for X := 1 to 3 do TIFF.WriteWord(NtoLE(Word(8)));
    TIFF.WriteBuffer(JPEG.Memory^, JPEG.Size);
    TIFF.Position := 0;
    Dest.LoadFromStream(TIFF, TIFFReader);
    if (Dest.Width <> W) or (Dest.Height <> H) then
      raise Exception.Create('Unexpected TIFF dimensions');
    for Y := 0 to H-1 do
      for X := 0 to W-1 do
        if Dest.Colors[X,Y] <> Reference.Colors[X,Y] then
          raise Exception.CreateFmt('TIFF/JPEG pixel mismatch at %d,%d', [X,Y]);
  finally
    TIFFReader.Free; JPEGReader.Free; Writer.Free;
    TIFF.Free; JPEG.Free;
    Dest.Free; Reference.Free; Source.Free;
  end;
end.
