# WebP reader and writer without BGRABitmap (#402)

`BGRAReadWebP` and `BGRAWriteWebP` allocate an intermediate bitmap with
`BGRABitmapFactory` when loading into or saving from a generic
`TFPCustomImage`. Their implementations import `BGRABitmap` so that the factory
is initialized even if the caller does not.

Each program checks one unit in isolation and must not import `BGRABitmap` nor
the other WebP unit: as both units now import `BGRABitmap`, either one would
initialize the factory and hide a missing import in the other.

- `test_webpfactory.lpr` imports `BGRAReadWebP` only. It encodes a small
  lossless WebP with libwebp, loads it into a `TFPMemoryImage` and checks size
  and pixels.
- `test_webpwritefactory.lpr` imports `BGRAWriteWebP` only. It saves a
  `TFPMemoryImage` losslessly with `TBGRAWriterWebP`, decodes the result with
  libwebp and checks size and pixels.

They require a libwebp runtime and are registered with the `webp` mode.
