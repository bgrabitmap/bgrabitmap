program TestDetectFormat;
{$mode objfpc}{$H+}

{ Regression test for #402: DetectFileFormat must handle short reads and
  restore the initial stream position, including on truncated input and when
  the stream raises an exception. }

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, Math, BGRABitmapTypes;

type
  { Seekable stream returning at most MaxChunk bytes per Read. ExtraSize makes
    it report more bytes than available, as with a stream being truncated.
    If RaiseAt is nonnegative, Read raises once Position reaches it. }
  TChunkedStream = class(TMemoryStream)
  protected
    function GetSize: Int64; override;
  public
    MaxChunk: integer;
    ExtraSize: Int64;
    RaiseAt: Int64;
    constructor Create;
    function Read(var Buffer; Count: LongInt): LongInt; override;
  end;

  EReadFailure = class(Exception);

const
  Prefix: array[0..4] of byte = (1, 2, 3, 4, 5);
  PngSig: array[0..15] of byte = ($89, $50, $4E, $47, $0D, $0A, $1A, $0A,
    0, 0, 0, 13, $49, $48, $44, $52);
  GifSig: array[0..11] of byte = (ord('G'), ord('I'), ord('F'), ord('8'), ord('9'), ord('a'),
    1, 0, 1, 0, 0, 0);
  WebPSig: array[0..15] of byte = (ord('R'), ord('I'), ord('F'), ord('F'), 8, 0, 0, 0,
    ord('W'), ord('E'), ord('B'), ord('P'), ord('V'), ord('P'), ord('8'), ord('L'));
  AvifSig: array[0..15] of byte = (0, 0, 0, 24, ord('f'), ord('t'), ord('y'), ord('p'),
    ord('a'), ord('v'), ord('i'), ord('f'), 0, 0, 0, 0);
  HeaderlessLazPaintSig: array[0..36] of byte = (
    4,0,0,0, 3,0,0,0,       // width, height
    1,0,0,0, ord('A'),       // one byte before the six layer fields
    0,0,0,0, 0,0,0,0, 4,0,0,0, 3,0,0,0, 0,0,0,0, 1,0,0,0);
  JxlSig: array[0..15] of byte = (0, 0, 0, $0C, ord('J'), ord('X'), ord('L'), ord(' '),
    $0D, $0A, $87, $0A, 0, 0, 0, 0);

var
  Checks: integer = 0;

constructor TChunkedStream.Create;
begin
  inherited Create;
  MaxChunk := 1;
  ExtraSize := 0;
  RaiseAt := -1;
end;

function TChunkedStream.GetSize: Int64;
begin
  result := inherited GetSize + ExtraSize;
end;

function TChunkedStream.Read(var Buffer; Count: LongInt): LongInt;
begin
  if (RaiseAt >= 0) and (Position >= RaiseAt) then
    raise EReadFailure.Create('Simulated read failure');
  result := inherited Read(Buffer, Min(Count, MaxChunk));
end;

procedure Require(AValue: boolean; const AMessage: string);
begin
  if not AValue then raise Exception.Create(AMessage);
  Inc(Checks);
end;

procedure Fill(AStream: TMemoryStream; const AData: array of byte; ACount: integer; AWithPrefix: boolean);
begin
  AStream.Clear;
  if AWithPrefix then AStream.WriteBuffer(Prefix, sizeof(Prefix));
  if ACount > 0 then AStream.WriteBuffer(AData[0], ACount);
  if AWithPrefix then AStream.Position := sizeof(Prefix)
  else AStream.Position := 0;
end;

procedure CheckFormat(const AName: string; const AData: array of byte;
  AExpected: TBGRAImageFormat);
var
  stream: TChunkedStream;
  chunk: integer;
  withPrefix: boolean;
  startPos: Int64;
  detected: TBGRAImageFormat;
begin
  stream := TChunkedStream.Create;
  try
    for chunk := 1 to 3 do
      for withPrefix := false to true do
      begin
        stream.MaxChunk := chunk;
        Fill(stream, AData, length(AData), withPrefix);
        startPos := stream.Position;
        detected := DetectFileFormat(stream);
        Require(detected = AExpected, Format('%s: detected %d instead of %d (chunk %d, prefix %s)',
          [AName, ord(detected), ord(AExpected), chunk, BoolToStr(withPrefix, true)]));
        Require(stream.Position = startPos, Format('%s: position %d instead of %d (chunk %d)',
          [AName, stream.Position, startPos, chunk]));
      end;
  finally
    stream.Free;
  end;
end;

procedure CheckTruncated;
var
  stream: TChunkedStream;
  len: integer;
  withPrefix: boolean;
  startPos: Int64;
begin
  stream := TChunkedStream.Create;
  try
    stream.MaxChunk := 3;
    for withPrefix := false to true do
    begin
      // shorter than the 8-byte signature
      for len := 0 to 7 do
      begin
        Fill(stream, PngSig, len, withPrefix);
        startPos := stream.Position;
        Require(DetectFileFormat(stream) = ifUnknown, Format('Truncated (%d bytes) not unknown', [len]));
        Require(stream.Position = startPos, Format('Truncated (%d bytes): position not restored', [len]));
      end;
      // signature shorter than reported by Size, so reading it fails
      for len := 0 to 7 do
      begin
        Fill(stream, PngSig, len, withPrefix);
        stream.ExtraSize := 16;
        startPos := stream.Position;
        Require(DetectFileFormat(stream) = ifUnknown, Format('Short signature (%d bytes) not unknown', [len]));
        Require(stream.Position = startPos, Format('Short signature (%d bytes): position not restored', [len]));
        stream.ExtraSize := 0;
      end;
      // One byte short of the six layer fields in a headerless LazPaint stream
      Fill(stream, HeaderlessLazPaintSig, Length(HeaderlessLazPaintSig)-1, withPrefix);
      startPos := stream.Position;
      Require(DetectFileFormat(stream) <> ifLazPaint, 'Truncated layer fields detected as LazPaint');
      Require(stream.Position = startPos, 'Truncated layer fields: position not restored');
      // RIFF signature without the WEBP code
      Fill(stream, WebPSig, 10, withPrefix);
      startPos := stream.Position;
      Require(DetectFileFormat(stream) <> ifWebP, 'Truncated RIFF detected as WebP');
      Require(stream.Position = startPos, 'Truncated RIFF: position not restored');
    end;
  finally
    stream.Free;
  end;
end;

procedure CheckException;
var
  stream: TChunkedStream;
  withPrefix, raised: boolean;
  startPos: Int64;
begin
  stream := TChunkedStream.Create;
  try
    stream.MaxChunk := 3;
    for withPrefix := false to true do
    begin
      Fill(stream, PngSig, length(PngSig), withPrefix);
      startPos := stream.Position;
      // the first Read succeeds and moves the position, the next one raises
      stream.RaiseAt := startPos + 3;
      raised := false;
      try
        DetectFileFormat(stream);
      except
        on EReadFailure do raised := true;
      end;
      stream.RaiseAt := -1;
      Require(raised, 'Read exception not propagated');
      Require(stream.Position = startPos, Format('After exception: position %d instead of %d',
        [stream.Position, startPos]));
    end;
  finally
    stream.Free;
  end;
end;

begin
  try
    CheckFormat('PNG', PngSig, ifPng);
    CheckFormat('GIF', GifSig, ifGif);
    CheckFormat('WebP', WebPSig, ifWebP);
    CheckFormat('AVIF', AvifSig, ifAvif);
    CheckFormat('JPEG XL', JxlSig, ifJxl);
    CheckFormat('Headerless LazPaint', HeaderlessLazPaintSig, ifLazPaint);
    CheckTruncated;
    CheckException;
    WriteLn('PASS: ', Checks, ' checks');
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      Halt(1);
    end;
  end;
end.
