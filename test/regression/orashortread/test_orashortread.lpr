program TestOraShortRead;
{$mode objfpc}{$H+}

{ Regression test: the OpenRaster content check must handle short reads and
  restore the stream position. TFPReaderOpenRaster.InternalCheck used a single
  Read for its 4-byte signature, so a stream returning fewer bytes per call was
  rejected, and DetectFileFormat returned ifUnknown for a valid ORA file. }

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, Math, zipper,
  BGRABitmap, BGRABitmapTypes, BGRAOpenRaster;

type
  { Seekable stream returning at most MaxChunk bytes per Read. If RaiseOnReadAt
    is positive, Read raises once Position reaches it. }
  TChunkedStream = class(TMemoryStream)
    MaxChunk: integer;
    RaiseOnReadAt: Int64;
    function Read(var Buffer; Count: LongInt): LongInt; override;
  end;

  EReadFailure = class(Exception);

const
  Chunks: array[0..4] of integer = (1, 2, 3, 4, MaxInt);

var
  Checks: integer = 0;

function TChunkedStream.Read(var Buffer; Count: LongInt): LongInt;
begin
  if (RaiseOnReadAt > 0) and (Position >= RaiseOnReadAt) then
    raise EReadFailure.Create('Simulated read failure');
  result := inherited Read(Buffer, Min(Count, MaxChunk));
end;

procedure Require(AValue: boolean; const AMessage: string);
begin
  if not AValue then raise Exception.Create(AMessage);
  Inc(Checks);
end;

{ Small valid OpenRaster document }
procedure MakeOra(AStream: TStream);
var
  doc: TBGRAOpenRasterDocument;
begin
  doc := TBGRAOpenRasterDocument.Create(4, 4);
  try
    doc.AddOwnedLayer(TBGRABitmap.Create(4, 4, BGRA(255, 0, 0)));
    doc.SaveToStream(AStream);
  finally
    doc.Free;
  end;
end;

{ ZIP archive with a mimetype entry that is not OpenRaster }
procedure MakeOtherZip(AStream: TStream);
var
  zip: TZipper;
  content: TStringStream;
begin
  zip := TZipper.Create;
  content := TStringStream.Create('text/plain');
  try
    zip.Entries.AddFileEntry(content, 'mimetype');
    zip.SaveToStream(AStream);
  finally
    content.Free;
    zip.Free;
  end;
end;

{ Checks the reader directly and through DetectFileFormat, without extension }
procedure CheckStream(const AName: string; AData: TMemoryStream; AExpectOra: boolean);
var
  stream: TChunkedStream;
  reader: TFPReaderOpenRaster;
  chunk: integer;
  detected: TBGRAImageFormat;
begin
  stream := TChunkedStream.Create;
  reader := TFPReaderOpenRaster.Create;
  try
    stream.LoadFromStream(AData);
    for chunk in Chunks do
    begin
      stream.MaxChunk := chunk;
      stream.Position := 0;
      Require(reader.CheckContents(stream) = AExpectOra,
        Format('%s: CheckContents returned %s (chunk %d)',
          [AName, BoolToStr(not AExpectOra, true), chunk]));
      Require(stream.Position = 0, Format('%s: CheckContents moved position to %d (chunk %d)',
        [AName, stream.Position, chunk]));

      stream.Position := 0;
      detected := DetectFileFormat(stream);
      Require((detected = ifOpenRaster) = AExpectOra,
        Format('%s: DetectFileFormat returned %d (chunk %d)', [AName, ord(detected), chunk]));
      Require(stream.Position = 0, Format('%s: DetectFileFormat moved position to %d (chunk %d)',
        [AName, stream.Position, chunk]));
    end;
  finally
    reader.Free;
    stream.Free;
  end;
end;

{ A stream shorter than the signature is not OpenRaster }
procedure CheckTruncated;
const
  ZipSig: array[0..3] of byte = ($50, $4B, $03, $04);
var
  stream: TChunkedStream;
  reader: TFPReaderOpenRaster;
  len: integer;
begin
  stream := TChunkedStream.Create;
  reader := TFPReaderOpenRaster.Create;
  try
    stream.MaxChunk := 1;
    for len := 0 to 3 do
    begin
      stream.Clear;
      if len > 0 then stream.WriteBuffer(ZipSig, len);
      stream.Position := 0;
      Require(not reader.CheckContents(stream), Format('Truncated (%d bytes) accepted', [len]));
      Require(stream.Position = 0, Format('Truncated (%d bytes): position not restored', [len]));
    end;
  finally
    reader.Free;
    stream.Free;
  end;
end;

{ A read exception must propagate and the position must still be restored }
procedure CheckReadException;
const
  Data: array[0..5] of byte = (0, 0, $50, $4B, $03, $04);
  StartPos = 2;
var
  stream: TChunkedStream;
  reader: TFPReaderOpenRaster;
  raised: boolean;
begin
  stream := TChunkedStream.Create;
  reader := TFPReaderOpenRaster.Create;
  try
    stream.WriteBuffer(Data, SizeOf(Data));
    stream.Position := StartPos;
    stream.MaxChunk := 1;
    stream.RaiseOnReadAt := StartPos + 1;
    raised := false;
    try
      reader.CheckContents(stream);
    except
      on EReadFailure do raised := true;
    end;
    Require(raised, 'CheckContents did not propagate the read exception');
    Require(stream.Position = StartPos,
      Format('After read exception: position %d instead of %d', [stream.Position, StartPos]));
  finally
    reader.Free;
    stream.Free;
  end;
end;

var
  data: TMemoryStream;

begin
  try
    // DetectFileFormat only uses CheckContents when the format is registered
    RegisterOpenRasterFormat;
    Require(DefaultBGRAImageReader[ifOpenRaster] <> nil, 'OpenRaster reader not registered');
    data := TMemoryStream.Create;
    try
      MakeOra(data);
      CheckStream('ORA', data, true);
      data.Clear;
      MakeOtherZip(data);
      CheckStream('Other ZIP', data, false);
    finally
      data.Free;
    end;
    CheckTruncated;
    CheckReadException;
    WriteLn('PASS: ', Checks, ' checks');
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      Halt(1);
    end;
  end;
end.
