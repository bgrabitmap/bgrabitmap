program TestTiffJPEG;
{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, Math, FPImage, FPWriteJPEG, BGRABitmap,
  BGRABitmapTypes, BGRAReadJPEG, BGRAReadTiff, BGRAWriteTiff;

const
  ImageWidth = 37;
  ImageHeight = 23;
  BlockSize = 16;

type
  TStreams = array of TMemoryStream;

procedure Check(Condition: Boolean; const MessageText: string);
begin
  if not Condition then raise Exception.Create(MessageText);
end;

procedure PutWord(S: TStream; Value: Word; BigEndian: Boolean);
var B: array[0..1] of Byte;
begin
  if BigEndian then begin B[0] := Value shr 8; B[1] := Byte(Value); end
  else begin B[0] := Byte(Value); B[1] := Value shr 8; end;
  S.WriteBuffer(B, SizeOf(B));
end;

procedure PutLong(S: TStream; Value: LongWord; BigEndian: Boolean);
begin
  if BigEndian then
  begin PutWord(S, Value shr 16, True); PutWord(S, Word(Value), True); end
  else
  begin PutWord(S, Word(Value), False); PutWord(S, Value shr 16, False); end;
end;

procedure Entry(S: TStream; Tag, Kind: Word; Count, Value: LongWord;
  BigEndian: Boolean);
begin
  PutWord(S, Tag, BigEndian);
  PutWord(S, Kind, BigEndian);
  PutLong(S, Count, BigEndian);
  if (Kind = 3) and (Count = 1) then
  begin PutWord(S, Value, BigEndian); PutWord(S, 0, BigEndian); end
  else PutLong(S, Value, BigEndian);
end;

// Generate independent JPEG chunks and retain their decoded pixels as the
// reference, so JPEG's lossy encoding does not require approximate comparisons.
procedure MakeTIFF(S: TMemoryStream; Reference: TFPCustomImage;
  Tiled, BigEndian, Gray, TooSmall: Boolean; Orientation: Integer);
var
  Chunks: TStreams;
  Source, Decoded: TBGRABitmap;
  Writer: TFPWriterJPEG;
  Reader: TBGRAReaderJPEG;
  Across, Down, N, I, X, Y, Left, Top, W, H, Samples: Integer;
  EntryCount, BitsOffset, OffsetsOffset, CountsOffset, DataOffset: LongWord;
  OffsetTag, SizeTag: Word;
begin
  Source := nil;
  Decoded := nil;
  Writer := nil;
  Reader := nil;
  Across := 1;
  if Tiled then Across := (ImageWidth+BlockSize-1) div BlockSize;
  Down := (ImageHeight+BlockSize-1) div BlockSize;
  N := Across*Down;
  SetLength(Chunks, N);
  Reference.SetSize(ImageWidth, ImageHeight);
  try
    Source := TBGRABitmap.Create;
    Decoded := TBGRABitmap.Create;
    Writer := TFPWriterJPEG.Create;
    Writer.CompressionQuality := 90;
    Writer.GrayScale := Gray;
    Reader := TBGRAReaderJPEG.Create;
    for I := 0 to N-1 do
    begin
      Left := (I mod Across)*BlockSize;
      Top := (I div Across)*BlockSize;
      W := ImageWidth;
      H := Min(BlockSize, ImageHeight-Top);
      if Tiled then begin W := BlockSize; H := BlockSize; end;
      if TooSmall then W := 1;
      Source.SetSize(W, H);
      for Y := 0 to H-1 do
        for X := 0 to W-1 do
          Source.SetPixel(X, Y, BGRA(((Left+X)*5) mod 256,
            ((Top+Y)*9) mod 256, (X+Y+I)*3));
      Chunks[I] := TMemoryStream.Create;
      Source.SaveToStream(Chunks[I], Writer);
      Chunks[I].Position := 0;
      Decoded.LoadFromStream(Chunks[I], Reader);
      for Y := 0 to Min(H, ImageHeight-Top)-1 do
        for X := 0 to Min(W, ImageWidth-Left)-1 do
          Reference.Colors[Left+X, Top+Y] := Decoded.Colors[X, Y];
    end;

    Samples := 3;
    if Gray then Samples := 1;
    EntryCount := 11;
    if Tiled then Inc(EntryCount);
    BitsOffset := 8+2+EntryCount*12+4;
    OffsetsOffset := BitsOffset+Samples*2;
    CountsOffset := OffsetsOffset+N*4;
    DataOffset := CountsOffset+N*4;
    S.Size := 0;
    if BigEndian then PutWord(S, $4d4d, True) else PutWord(S, $4949, False);
    PutWord(S, 42, BigEndian);
    PutLong(S, 8, BigEndian);
    PutWord(S, EntryCount, BigEndian);
    Entry(S, 256, 4, 1, ImageWidth, BigEndian);
    Entry(S, 257, 4, 1, ImageHeight, BigEndian);
    if Gray then Entry(S, 258, 3, 1, 8, BigEndian)
    else Entry(S, 258, 3, Samples, BitsOffset, BigEndian);
    Entry(S, 259, 3, 1, 7, BigEndian);
    if Gray then Entry(S, 262, 3, 1, 1, BigEndian)
    else Entry(S, 262, 3, 1, 6, BigEndian);
    OffsetTag := 273;
    SizeTag := 279;
    if Tiled then begin OffsetTag := 324; SizeTag := 325; end;
    if not Tiled then Entry(S, OffsetTag, 4, N, OffsetsOffset, BigEndian);
    Entry(S, 274, 3, 1, Orientation, BigEndian);
    Entry(S, 277, 3, 1, Samples, BigEndian);
    if not Tiled then
    begin
      Entry(S, 278, 4, 1, BlockSize, BigEndian);
      Entry(S, SizeTag, 4, N, CountsOffset, BigEndian);
    end;
    Entry(S, 284, 3, 1, 1, BigEndian);
    if Tiled then
    begin
      Entry(S, 322, 4, 1, BlockSize, BigEndian);
      Entry(S, 323, 4, 1, BlockSize, BigEndian);
      Entry(S, OffsetTag, 4, N, OffsetsOffset, BigEndian);
      Entry(S, SizeTag, 4, N, CountsOffset, BigEndian);
    end;
    PutLong(S, 0, BigEndian);
    Check(S.Position = BitsOffset, 'Wrong generated IFD size');
    for I := 1 to Samples do PutWord(S, 8, BigEndian);
    for I := 0 to N-1 do
    begin
      PutLong(S, DataOffset, BigEndian);
      Inc(DataOffset, Chunks[I].Size);
    end;
    for I := 0 to N-1 do PutLong(S, Chunks[I].Size, BigEndian);
    for I := 0 to N-1 do S.WriteBuffer(Chunks[I].Memory^, Chunks[I].Size);
    S.Position := 0;
  finally
    for I := 0 to High(Chunks) do Chunks[I].Free;
    Reader.Free;
    Writer.Free;
    Decoded.Free;
    Source.Free;
  end;
end;

procedure CheckImage(Actual, Reference: TFPCustomImage; Orientation: Integer);
var X, Y, SX, SY, W, H: Integer; A, B: TFPColor;
begin
  W := ImageWidth; H := ImageHeight;
  if Orientation >= 5 then begin W := ImageHeight; H := ImageWidth; end;
  Check((Actual.Width = W) and (Actual.Height = H), 'Wrong TIFF dimensions');
  for Y := 0 to H-1 do
    for X := 0 to W-1 do
    begin
      // Inverse mapping from output coordinates to the unrotated reference.
      case Orientation of
        2: begin SX := ImageWidth-1-X; SY := Y; end;
        3: begin SX := ImageWidth-1-X; SY := ImageHeight-1-Y; end;
        4: begin SX := X; SY := ImageHeight-1-Y; end;
        5: begin SX := Y; SY := X; end;
        6: begin SX := Y; SY := ImageHeight-1-X; end;
        7: begin SX := ImageWidth-1-Y; SY := ImageHeight-1-X; end;
        8: begin SX := ImageWidth-1-Y; SY := X; end;
        else begin SX := X; SY := Y; end;
      end;
      A := Actual.Colors[X, Y]; B := Reference.Colors[SX, SY];
      Check((A.Red = B.Red) and (A.Green = B.Green) and
        (A.Blue = B.Blue) and (A.Alpha = B.Alpha),
        Format('Pixel mismatch at %d,%d, orientation %d', [X, Y, Orientation]));
    end;
end;

procedure CheckSynthetic;
var
  S: TMemoryStream;
  Reference, Generic: TFPMemoryImage;
  Bitmap: TBGRABitmap;
  Reader: TBGRAReaderTiff;
  Tiled, BigEndian, Gray: Boolean;
  Orientation, Count: Integer;
  FirstChunkOffset: LongWord;
  InvalidMagic: LongWord;
  Rejected: Boolean;
begin
  S := TMemoryStream.Create;
  Reference := TFPMemoryImage.Create(0, 0);
  Generic := TFPMemoryImage.Create(0, 0);
  Bitmap := TBGRABitmap.Create;
  Reader := TBGRAReaderTiff.Create;
  try
    Count := 0;
    for Tiled := False to True do
      for BigEndian := False to True do
        for Gray := False to True do
          for Orientation := 1 to 8 do
          begin
            MakeTIFF(S, Reference, Tiled, BigEndian, Gray, False, Orientation);
            Generic.LoadFromStream(S, Reader);
            CheckImage(Generic, Reference, Orientation);
            S.Position := 0;
            Bitmap.LoadFromStream(S, Reader);
            CheckImage(Bitmap, Reference, Orientation);
            Inc(Count, 2);
          end;
    MakeTIFF(S, Reference, False, False, False, True, 1);
    Rejected := False;
    try Generic.LoadFromStream(S, Reader);
    except on E: Exception do Rejected := True; end;
    Check(Rejected, 'Undersized JPEG should be rejected');
    MakeTIFF(S, Reference, False, False, False, False, 1);
    S.Size := S.Size-100;
    S.Position := 0;
    Rejected := False;
    try Generic.LoadFromStream(S, Reader);
    except on E: Exception do Rejected := True; end;
    Check(Rejected, 'Truncated TIFF should be rejected');
    MakeTIFF(S, Reference, False, False, False, False, 1);
    // First strip offset array follows the IFD and the three BitsPerSample.
    S.Position := 8+2+11*12+4+6;
    FirstChunkOffset := LEtoN(S.ReadDWord);
    S.Position := FirstChunkOffset;
    InvalidMagic := 0;
    S.WriteBuffer(InvalidMagic, SizeOf(InvalidMagic));
    S.Position := 0;
    Rejected := False;
    try Generic.LoadFromStream(S, Reader);
    except on E: Exception do Rejected := True; end;
    Check(Rejected, 'Invalid JPEG should be rejected');
    Writeln(Count, ' synthetic TIFF/JPEG checks passed; malformed chunks rejected');
  finally
    Reader.Free;
    Bitmap.Free;
    Generic.Free;
    Reference.Free;
    S.Free;
  end;
end;

procedure CheckExistingCompression;
var
  Source, Loaded: TBGRABitmap;
  Stream: TMemoryStream;
  Writer: TBGRAWriterTiff;
  Reader: TBGRAReaderTiff;
  Compressed: Boolean;
  X, Y: Integer;
begin
  Source := TBGRABitmap.Create(ImageWidth, ImageHeight);
  Loaded := TBGRABitmap.Create;
  Stream := TMemoryStream.Create;
  Writer := TBGRAWriterTiff.Create;
  Reader := TBGRAReaderTiff.Create;
  try
    for Y := 0 to ImageHeight-1 do
      for X := 0 to ImageWidth-1 do
        Source.SetPixel(X, Y, BGRA(X*5, Y*9, (X+Y)*3));
    for Compressed := False to True do
    begin
      Writer.Compression := Compressed;
      Stream.Size := 0;
      Source.SaveToStream(Stream, Writer);
      Stream.Position := 0;
      Loaded.LoadFromStream(Stream, Reader);
      CheckImage(Loaded, Source, 1);
    end;
    Writeln('Uncompressed and Deflate TIFF round trips passed');
  finally
    Reader.Free;
    Writer.Free;
    Stream.Free;
    Loaded.Free;
    Source.Free;
  end;
end;

// Optional external sample: check every page, not only the biggest/first one.
procedure CheckSample(const FileName: string);
var S: TFileStream; Reader: TBGRAReaderTiff; I: Integer;
begin
  S := TFileStream.Create(FileName, fmOpenRead);
  Reader := TBGRAReaderTiff.Create;
  try
    Reader.LoadFromStream(S, False);
    Check(Reader.ImageCount = 11, 'Expected 11 pages in issue #264 sample');
    for I := 0 to Reader.ImageCount-1 do
      Check((Reader.Images[I].Img.Width = 256) and
        (Reader.Images[I].Img.Height = 256), 'Wrong sample page dimensions');
    Writeln('Issue #264 sample: all 11 pages loaded');
  finally
    Reader.Free;
    S.Free;
  end;
end;

begin
  try
    CheckSynthetic;
    CheckExistingCompression;
    if (ParamCount = 2) and (ParamStr(1) = '--sample') then
      CheckSample(ParamStr(2));
  except
    on E: Exception do
    begin Writeln(StdErr, E.ClassName, ': ', E.Message); Halt(1); end;
  end;
end.
