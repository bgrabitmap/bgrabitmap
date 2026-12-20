# Embedded JPEG in TIFF (#264)

The reader supports compression 7 when each strip/tile contains a self-contained
JPEG. This does not add support for shared `JPEGTables` (tag 347), old-style JPEG
compression 6, or planar configuration 2.

`test_tiffjpeg.lpr` generates its own fixtures in memory. It checks:

- multiple strips, including a partial final strip;
- multiple tiles, including right/bottom padding;
- all eight orientations on a non-square image;
- little- and big-endian TIFF;
- grayscale and color JPEG;
- both `TFPMemoryImage` and BGRABitmap destinations (128 combinations);
- undersized JPEG dimensions, invalid JPEG headers and truncated TIFF chunks;
- existing uncompressed and Deflate TIFF round trips.

Expected pixels come from standalone decoding of the same JPEG chunks, avoiding
assumptions about JPEG's lossy encoding. No external fixtures, display or LCL are
required.

`test_tiffjpeg_generic.lpr` is a separate executable that deliberately does not
import `BGRABitmap`. It verifies that the bitmap factory is unassigned and that
loading a TIFF/JPEG into `TFPMemoryImage` matches standalone JPEG decoding.

Each project is registered as `nogui` to use per-project compiler options: unlike
normal core tests, this test needs `BGRABITMAP_EXTENDED_COLORSPACE`. Its `.lpi`
compiles the library directly with core + extended colorspaces in an isolated
unit directory, with no package dependencies.

Run from the repository root:

```sh
instantfpc .github/workflows/regression.pas --only=tiffjpeg/
```

Or compile directly (use a separate output directory for each FPC version):

```sh
mkdir -p /tmp/tiffjpeg/units
fpc -dBGRABITMAP_CORE -dBGRABITMAP_EXTENDED_COLORSPACE \
  -Fubgrabitmap -FU/tmp/tiffjpeg/units -FE/tmp/tiffjpeg \
  test/regression/tiffjpeg/test_tiffjpeg.lpr
/tmp/tiffjpeg/test_tiffjpeg
```

Optionally download and extract the sample linked in issue #264, then pass it:

```sh
/tmp/tiffjpeg/test_tiffjpeg --sample /path/to/2025-01-21_113853.tif
```

This additionally checks that all 11 pages load with dimensions 256 x 256.
