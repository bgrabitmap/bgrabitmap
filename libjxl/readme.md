# JPEG XL DLLs for BGRABitmap

This folder provides precompiled DLLs to read and write JPEG XL images on
Windows. They are builds of the [libjxl](https://github.com/libjxl/libjxl) C library. The JPEG XL reader/writer integration is handled by
[BGRABitmap](https://github.com/bgrabitmap/bgrabitmap) (units `libjxl`,
`BGRAReadJxl`, `BGRAWriteJxl` and `BGRAAnimatedGif` for animations).

## 📦 Included files

- `libjxl32.dll`: libjxl 0.13.0 for 32-bit programs
- `libjxl64.dll`: libjxl 0.13.0 for 64-bit programs
- `BUILD-INFO.txt`: source commits, toolchain, options and SHA-256 of the build.
- `LICENSE.*.txt` and `PATENTS.libjxl.txt`: licenses, listed below.

Each DLL is self-contained: `jxl`, `jxl_cms` and `jxl_threads` are linked
together with their dependencies (Brotli, Highway, skcms). The Visual C++
Redistributable is not needed. The only requirement is the Universal C Runtime
(UCRT), included in Windows 10 and later.

The architecture is the one of the program, not of Windows: a 32-bit program
needs `libjxl32.dll` even on 64-bit Windows.

## 💡 Usage

Put `libjxl64.dll` (or `libjxl32.dll` for a 32-bit program) beside your executable,
without renaming it. BGRABitmap loads it automatically when reading or writing a
JPEG XL image. For each DLL name, it checks the executable folder before
using the Windows DLL search path.

To use another build of libjxl, set `LibJxlFilename` (unit `libjxl`) to its name
or path before loading any JPEG XL image. If its threads library is a separate
DLL, as in official builds, set `LibJxlThreadsFilename` as well, otherwise
multithreading is not available:

```pascal
LibJxlFilename := 'jxl.dll';
LibJxlThreadsFilename := 'jxl_threads.dll';
```

## ⚠️ Color space

Lossy images are converted to sRGB when read. Lossless images are read in their
original color space without conversion: an image with another profile
(Display P3, ICC profile, HDR) is not displayed with the right colors. This is
the behavior of libjxl when no color management system is set. Lossy HDR images
are converted to sRGB but without tone mapping, so they can look dark.

## 📄 Licenses

Keep these files with the DLLs when you distribute them:

- libjxl: [LICENSE](LICENSE.libjxl.txt), [PATENTS](PATENTS.libjxl.txt)
- Brotli: [LICENSE](LICENSE.brotli.txt)
- Highway: [Apache 2.0](LICENSE.highway.txt), with [BSD 3-Clause](LICENSE.highway-bsd3.txt) also supplied for dual-licensed files
- skcms: [LICENSE](LICENSE.skcms.txt)
- mingw-w64 runtime: [LICENSE](LICENSE.mingw-w64-runtime.txt)
- LLVM: [project license](LICENSE.llvm.txt) and the component notices for [compiler-rt](LICENSE.llvm-compiler-rt.txt), [libc++](LICENSE.llvm-libcxx.txt), [libc++abi](LICENSE.llvm-libcxxabi.txt) and [libunwind](LICENSE.llvm-libunwind.txt)

## 🐧 Other systems

On Linux and macOS, the system library is used instead (packages `libjxl` /
`libjxl-dev` on Linux, `jpeg-xl` on Homebrew). Version 0.7 or later is required.
