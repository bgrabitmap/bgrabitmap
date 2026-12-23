program TestWebPWriteFactory;
{$mode objfpc}{$H+}

{ Regression test for #402: BGRAWriteWebP must initialize BGRABitmapFactory
  itself. This program must NOT import BGRABitmap or BGRAReadWebP (which
  imports BGRABitmap), otherwise the missing initialization would be masked. }

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, FPImage, libwebp, BGRAWriteWebP;

const
  W = 2;
  H = 2;

var
  Pixels: array[0..W*H*4-1] of Byte;

procedure Require(Value: Boolean; const Message: string);
begin
  if not Value then raise Exception.Create(Message);
end;

{ Saves a generic TFPMemoryImage and decodes the result with libwebp }
procedure CheckWriter;
var
  Stream: TMemoryStream;
  Image: TFPMemoryImage;
  Writer: TBGRAWriterWebP;
  Decoded: PByte;
  DecodedWidth, DecodedHeight: Integer;
  i, x, y: Integer;
begin
  Stream := TMemoryStream.Create;
  Image := TFPMemoryImage.Create(W, H);
  Writer := TBGRAWriterWebP.Create;
  Decoded := nil;
  try
    for y := 0 to H-1 do
      for x := 0 to W-1 do
      begin
        i := (y*W + x)*4;
        Image.Colors[x, y] := FPColor(Pixels[i]*257, Pixels[i+1]*257,
          Pixels[i+2]*257, Pixels[i+3]*257);
      end;
    Writer.Lossless := true;
    Image.SaveToStream(Stream, Writer);
    Require(Stream.Size > 0, 'Writer: empty output');
    DecodedWidth := 0;
    DecodedHeight := 0;
    Decoded := WebPDecodeRGBA(Stream.Memory, Stream.Size, @DecodedWidth, @DecodedHeight);
    Require(Assigned(Decoded), 'Writer: output could not be decoded');
    Require((DecodedWidth = W) and (DecodedHeight = H), 'Writer: dimensions changed');
    for i := 0 to W*H*4-1 do
      Require(Decoded[i] = Pixels[i], Format('Writer: byte %d differs', [i]));
  finally
    if Assigned(Decoded) then WebPFree(Decoded);
    Writer.Free;
    Image.Free;
    Stream.Free;
  end;
end;

var
  i: Integer;

begin
  try
    Require(LibWebPLoad, 'Default libwebp could not be found');
    try
      for i := 0 to W*H-1 do
      begin
        Pixels[i*4] := 40 + i*30;
        Pixels[i*4+1] := 20 + i*10;
        Pixels[i*4+2] := 200 - i*20;
        Pixels[i*4+3] := 255 - i*50;
      end;
      CheckWriter;
      WriteLn('PASS: WebP saved from TFPMemoryImage without importing BGRABitmap');
    finally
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
