# JPEG XL (#387)

`test_jxl.lpr` checks the JPEG XL reader/writer and animated JPEG XL in
`TBGRAAnimatedGif`. Fixtures are generated in memory; files not produced by the
writer (grayscale, EXIF-like orientation) are encoded directly with libjxl. It
checks:

- concurrent dynamic loading and unloading of libjxl, reference counting and
  missing explicit path;
- format registration, extension and detection of bare codestream and container;
- static lossless round trip (opaque and transparent), lossy quality, reading
  into `TFPMemoryImage`, `GetImageSizeInStream`;
- quality mapping without `JxlEncoderDistanceFromQuality` (libjxl < 0.9) gives
  the same file as with it, quality 100 is lossless;
- grayscale expanded to RGB, orientation applied (size and pixels);
- animation: each decoded frame equals the rendering of `TBGRAAnimatedGif`
  with frames smaller than the canvas, all dispose modes (`dmKeep`, `dmRestore`,
  `dmEraseArea`, `dmErase`) and draw modes, plus delays, loop count, maximum
  frame count, lossy writer options and `SaveToFile` by extension;
- first frame loaded as a static image, static image loaded as animation and
  saved back as a still image (single frame);
- truncated animation: the frames fully decoded are kept (identical to the
  complete file), data truncated within the first frame raises an exception;
- streams returning short reads, and saturation of large finite loop counts
  at the `Word` limit in `TBGRAAnimatedGif`;
- invalid options (including effort outside the portable range 1–9), invalid
  data and empty animation raise exceptions;
- the FPU exception mask, restored after an error.
- loading libjxl again and using it (lossless and lossy writer, reader,
  invalid data) with FPU exceptions explicitly enabled: no floating point
  exception must be raised and the mask must be unchanged after each call.

It requires a libjxl runtime (0.7 or later) and is registered with the `jxl`
mode. Linux CI installs `libjxl-dev` (libjxl 0.7 on Ubuntu, the minimum
supported version). On Windows, the runner copies the bundled
`libjxl/libjxl64.dll` or `libjxl/libjxl32.dll` (libjxl 0.13) beside the
executable, according to the target CPU of the compiler given by `--fpc`
(`fpc -iTP`). macOS needs libjxl in its standard library search path (for example from Homebrew).

Run from the repository root:

```sh
instantfpc .github/workflows/regression.pas --only=jxl/
```

Or compile directly:

```sh
mkdir -p /tmp/jxl/units
fpc -dBGRABITMAP_CORE -Fubgrabitmap -FU/tmp/jxl/units -FE/tmp/jxl \
  test/regression/jxl/test_jxl.lpr
/tmp/jxl/test_jxl
```
