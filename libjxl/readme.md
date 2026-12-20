# JPEG XL DLL for BGRABitmap

This folder provides a precompiled DLL to read and write JPEG XL images on
Windows. It is a third-party build of the [libjxl](https://github.com/libjxl/libjxl) C library. The JPEG XL reader/writer integration is handled by
[BGRABitmap](https://github.com/bgrabitmap/bgrabitmap) (units `libjxl`,
`BGRAReadJxl`, `BGRAWriteJxl` and `BGRAAnimatedGif` for animations).

## 📦 Included files

- `jxl64.dll`: libjxl 0.12.0, 64-bit, renamed from `jxl.dll` of
  [libjxl-0.12.0-single-dll-x64.zip](https://github.com/ijbranch/libjxl-delphi/releases/download/v1.0.0/libjxl-0.12.0-single-dll-x64.zip)
  (suggested in [issue #387](https://github.com/bgrabitmap/bgrabitmap/issues/387)).
  It is a single self-contained DLL: `jxl`, `jxl_cms` and `jxl_threads` are
  linked together. `BUILD-INFO.txt` records a static C runtime and lists
  `KERNEL32.dll` as the only import.
- `BUILD-INFO.txt`: source commit, toolchain and options of the build.
- Upstream license and patent files are listed below.

SHA-256 of `jxl64.dll` (same as `jxl.dll` in the original archive):
`a45cb3551dd4ec7a1881741476cf6f240f76ca8a3be23f50603e15674d61a560`

There is no self-contained 32-bit DLL in this folder for now.

## 💡 Usage

Put `jxl64.dll` beside your executable. BGRABitmap loads it automatically when
reading or writing a JPEG XL image. The following names are tried in this order,
in the folder of the executable and then in the system search path:

1. `jxl64.dll` (or `jxl32.dll` for a 32-bit program)
2. `jxl.dll` (official builds, which also need `jxl_threads.dll` for
   multithreading, and their other dependencies)
3. `libjxl.dll` (MSYS2 builds)

You can also set `LibJxlFilename` (unit `libjxl`) before loading any JPEG XL
image to specify another name or path.

## ⚠️ Color space

Lossy images are converted to sRGB when read. Lossless images are read in their
original color space without conversion: an image with another profile
(Display P3, ICC profile, HDR) is not displayed with the right colors.

## Upstream notices

- libjxl: [LICENSE](LICENSE.libjxl.txt), [PATENTS](PATENTS.libjxl.txt)
- Brotli: [LICENSE](LICENSE.brotli.txt)
- Highway: [LICENSE](LICENSE.highway.txt)
- skcms: [LICENSE](LICENSE.skcms.txt)

## 🐧 Other systems

On Linux and macOS, the system library is used instead (packages `libjxl` /
`libjxl-dev` on Linux, `jpeg-xl` on Homebrew). Version 0.7 or later is required.
