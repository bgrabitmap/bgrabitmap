program TestWebPFactory;
{$mode objfpc}{$H+}

{ Regression test for #402: BGRAReadWebP must initialize BGRABitmapFactory
  itself. This program must NOT import BGRABitmap or BGRAWriteWebP (which
  imports BGRABitmap), otherwise the missing initialization would be masked. }

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, FPImage, libwebp, BGRAReadWebP;

const
  W = 2;
  H = 2;

var
  Pixels: array[0..W*H*4-1] of Byte;

procedure Require(Value: Boolean; const Message: string);
begin
  if not Value then raise Exception.Create(Message);
end;

{ Loads a WebP encoded by libwebp into a generic TFPMemoryImage }
procedure CheckReader;
var
  Encoded: PByte;
  EncodedSize: NativeUInt;
  Stream: TMemoryStream;
  Image: TFPMemoryImage;
  Reader: TBGRAReaderWebP;
  c: TFPColor;
  i, x, y: Integer;
begin
  Encoded := nil;
  EncodedSize := WebPEncodeLosslessRGBA(@Pixels[0], W, H, W*4, Encoded);
  Require((EncodedSize > 0) and Assigned(Encoded), 'Lossless encoding failed');
  Stream := TMemoryStream.Create;
  Image := TFPMemoryImage.Create(0, 0);
  Reader := TBGRAReaderWebP.Create;
  try
    Stream.WriteBuffer(Encoded^, EncodedSize);
    Stream.Position := 0;
    Image.LoadFromStream(Stream, Reader);
    Require((Image.Width = W) and (Image.Height = H), 'Reader: dimensions changed');
    for y := 0 to H-1 do
      for x := 0 to W-1 do
      begin
        i := (y*W + x)*4;
        c := Image.Colors[x, y];
        Require((c.Red shr 8 = Pixels[i]) and (c.Green shr 8 = Pixels[i+1]) and
          (c.Blue shr 8 = Pixels[i+2]) and (c.Alpha shr 8 = Pixels[i+3]),
          Format('Reader: pixel (%d,%d) differs', [x, y]));
      end;
  finally
    Reader.Free;
    Image.Free;
    Stream.Free;
    WebPFree(Encoded);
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
      CheckReader;
      WriteLn('PASS: WebP loaded into TFPMemoryImage without importing BGRABitmap');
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
