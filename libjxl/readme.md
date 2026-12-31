# JPEG XL DLLs for BGRABitmap

This folder provides precompiled DLLs of the official [libjxl](https://github.com/libjxl/libjxl) C library to read and write JPEG XL images, still or animated. The JPEG XL reader/writer integration is handled by [BGRABitmap](https://github.com/bgrabitmap/bgrabitmap) (units `libjxl`, `BGRAReadJxl`, `BGRAWriteJxl` and `BGRAAnimatedGif` for animations).

## 📦 Included files

- `libjxl32.dll`: for 32-bit programs
- `libjxl64.dll`: for 64-bit programs

The architecture is the one of the program, not of Windows: a 32-bit program needs `libjxl32.dll` even on 64-bit Windows.

Each DLL is self-contained: `jxl`, `jxl_cms` and `jxl_threads` are linked together with their dependencies (Brotli, Highway, skcms).

## 💡 Usage

Put `libjxl64.dll` (or `libjxl32.dll` for a 32-bit program) beside your executable,
without renaming it. BGRABitmap loads it automatically when reading or writing a
JPEG XL image.

If it cannot be loaded, is older than version 0.7 or lacks required functions,
`libjxl.dll` is tried in the same folder. If neither is suitable, both names are
searched in the Windows DLL search path, which includes `PATH`. An error is raised if no suitable DLL is found. The thread
functions are searched in the same DLLs and are optional: without them, a single
thread is used.

To use another build of libjxl, set `LibJxlFilename` (unit `libjxl`) and
`LibJxlThreadsFilename` (unit `libjxlthreads`) to their names or paths before
loading any JPEG XL image. Each library only uses its own variable: if a single
DLL contains both, set both variables to the same name. Only these names
are tried. A name without path is searched beside the executable, then in the
Windows DLL search path: use a full path to load a DLL from a specific folder.

```pascal
LibJxlFilename := 'jxl.dll';
LibJxlThreadsFilename := 'jxl_threads.dll';
```

If only `LibJxlFilename` is set, the thread functions are still searched in the
default DLLs, and a single thread is used if they are not found.

The DLLs can also be loaded explicitly, for example to check them when the
program starts. Each one has its own function, which returns `False` if the DLL
cannot be used. Without the second call, BGRABitmap searches the thread
functions by itself, using `LibJxlThreadsFilename`:

```pascal
if not LibJxlLoad('jxl.dll') then
  ShowMessage('Cannot load libjxl');
if not LibJxlThreadsLoad('jxl_threads.dll') then
  ShowMessage('JPEG XL images will be processed on a single thread');
```

Each successful call must be balanced by a call to `LibJxlUnload` or
`LibJxlThreadsUnload` when the program ends.

## ⚠️ Color space

Lossy images are converted to sRGB when read. Lossless images are read in their
original color space without conversion: an image with another profile
(Display P3, ICC profile, HDR) is not displayed with the right colors. This is
the behavior of libjxl when no color management system is set. Lossy HDR images
are converted to sRGB but without tone mapping, so they can look dark.

## 🔧 How the DLLs are built

See the [JPEG XL build instructions](../dev/makeDLLs/README-jxl.md) to build the DLLs from source.

- **Source**: official [libjxl releases](https://github.com/libjxl/libjxl/releases), with the versions of Brotli, Highway and skcms required by libjxl, unmodified.
- **Compiler**: [llvm-mingw](https://github.com/mstorsjo/llvm-mingw) (Clang/LLD and mingw-w64, UCRT variant).
- **Options**: CMake Release build. The static libraries are linked into one DLL, without the command-line tools. Color management uses skcms.
- **Exports**: every function of the official `jxl.dll`, `jxl_cms.dll` and `jxl_threads.dll`.
- **Requirements**: only `KERNEL32.dll` and the Universal C Runtime (UCRT), included in Windows 10 and later. On Windows 7, 8 and 8.1 the UCRT comes with [update KB2999226](https://support.microsoft.com/help/2999226). The Visual C++ Redistributable is not needed.
- **Signature**: the DLLs are not signed (Authenticode).

## 📄 Licenses

The `.txt` files are the licenses and patent notices of the components linked into the DLLs: libjxl, Brotli, Highway (Apache 2.0, or BSD 3-Clause for dual-licensed files), skcms, the mingw-w64 runtime and LLVM. Keep them with the DLLs when you distribute them.

## 🐧 Other systems

On Linux and macOS, the system library is used instead (packages `libjxl` /
`libjxl-dev` on Linux, `jpeg-xl` on Homebrew). Version 0.7 or later is required.
