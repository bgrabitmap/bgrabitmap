# AVIF DLLs for BGRABitmap

This folder provides precompiled DLLs of the official [libavif](https://github.com/AOMediaCodec/libavif) C library to read and write AVIF images. The AVIF reader/writer integration is handled by [BGRABitmap](https://github.com/bgrabitmap/bgrabitmap) (units `libavif`, `avifbgra`, `BGRAReadAvif` and `BGRAWriteAvif`).

## 📦 Included files

- `libavif32.dll`: for 32-bit programs
- `libavif64.dll`: for 64-bit programs

The architecture is the one of the program, not of Windows: a 32-bit program needs `libavif32.dll` even on 64-bit Windows.

Each DLL is self-contained: `libavif` is linked together with the AV1 codecs, `libaom` (encoding) and `dav1d` (decoding).

## 💡 Usage

Put `libavif64.dll` (or `libavif32.dll` for a 32-bit program) beside your executable without renaming it.
BGRABitmap tries that file first when reading or writing AVIF images. If it cannot be loaded, is older than version 0.8.4 or lacks required functions, BGRABitmap tries `libavif.dll` in the same folder for compatibility with existing applications. If neither is suitable, both names are searched in the Windows DLL search path, which includes `PATH`. An error is raised if no suitable DLL is found.

To use a different build, set `LibAvifFilename` (unit `libavif`) to its name or full path before reading or writing any AVIF image. Only that name is tried. A name without path is searched beside the executable, then in the Windows DLL search path: use a full path to load a DLL from a specific folder.

```pascal
LibAvifFilename := 'C:\MyApp\codecs\libavif.dll';
```

## 🔧 How the DLLs are built

See the [AVIF build instructions](../dev/makeDLLs/README-avif.md) to build the DLLs from source.

- **Source**: official releases of [libavif](https://github.com/AOMediaCodec/libavif/releases), [libaom](https://aomedia.googlesource.com/aom/) and [dav1d](https://downloads.videolan.org/pub/videolan/dav1d/), unmodified.
- **Compiler**: [llvm-mingw](https://github.com/mstorsjo/llvm-mingw) (Clang/LLD and mingw-w64, UCRT variant).
- **Options**: CMake Release build. The static libraries are linked into one DLL, without the command-line tools. dav1d is built with Meson.
- **Exports**: every public function of libavif. The functions of libaom and dav1d are not exported.
- **Requirements**: only `KERNEL32.dll` and the Universal C Runtime (UCRT), included in Windows 10 and later. On Windows 7, 8 and 8.1 the UCRT comes with [update KB2999226](https://support.microsoft.com/help/2999226). The Visual C++ Redistributable is not needed.
- **Signature**: the DLLs are not signed (Authenticode).

## 📄 Licenses

The `.txt` files are the licenses and patent notices of the components linked into the DLLs: libavif, libaom and the third-party code it includes (fastfeat, vector, x86inc), dav1d, the mingw-w64 runtime, winpthreads and LLVM. Keep them with the DLLs when you distribute them.

## 🐧 Other systems

On Linux and macOS, the libavif library of the system is used instead.
