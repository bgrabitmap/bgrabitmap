# WebP DLLs for BGRABitmap

This folder provides precompiled DLLs of the official [libwebp](https://chromium.googlesource.com/webm/libwebp) C library to read and write WebP images, still or animated. The WebP reader/writer integration is handled by [BGRABitmap](https://github.com/bgrabitmap/bgrabitmap).

## 📦 Included files

- `libwebp32.dll`: for 32-bit programs
- `libwebp64.dll`: for 64-bit programs

The architecture is the one of the program, not of Windows: a 32-bit program needs `libwebp32.dll` even on 64-bit Windows.

Each DLL is self-contained: `libwebp`, `libwebpdemux` (reading animations), `libwebpmux` (writing animations) and `libsharpyuv` are linked together.

## 💡 Usage

Put `libwebp64.dll` (or `libwebp32.dll` for a 32-bit program) beside your executable, without renaming it.

BGRABitmap loads it automatically when reading or writing a WebP image, still or animated. If it cannot be loaded, is older than version 0.5 or lacks required functions, `libwebp.dll` is tried in the same folder. If neither is suitable, both names are searched in the Windows DLL search path, which includes `PATH`. The demux and mux functions are only required for animations: a DLL without them, such as version 1.0.3, can still be used for still images. An error is raised if no suitable DLL is found.

To use another build of libwebp, set `LibWebPFilename` (unit `libwebp`) to its name or full path before loading or saving any WebP image. Only that name is tried. A name without path is searched beside the executable, then in the Windows DLL search path: use a full path to load a DLL from a specific folder. Each library only uses its own variable: to read and write animations, set `LibWebPDemuxFilename` and `LibWebPMuxFilename` as well, to the same name if a single DLL contains everything. If the build is made of separate DLLs, take the three DLLs from the same build:

```pascal
LibWebPFilename := 'libwebp.dll';
LibWebPDemuxFilename := 'libwebpdemux.dll'; // unit libwebpdemux, to read animations
LibWebPMuxFilename := 'libwebpmux.dll';     // unit libwebpmux, to write animations
```

## 🔄 Upgrading from version 1.0.3

The DLLs formerly provided here, with the same names, were version 1.0.3 of libwebp. Replace them in your programs: versions before 1.3.2 are affected by [CVE-2023-4863](https://nvd.nist.gov/vuln/detail/CVE-2023-4863), a heap buffer overflow when reading a malicious WebP image. The former DLLs do not support animations either.

## 🧪 Error handling example (Free Pascal / Lazarus)

An exception is raised if the DLL is missing or if the image cannot be read:

```pascal
uses SysUtils, Dialogs, BGRABitmap;

var
  bmp: TBGRABitmap;
begin
  try
    bmp := TBGRABitmap.Create('image.webp');
    try
      // do something with the image
    finally
      bmp.Free;
    end;
  except
    on E: Exception do
      ShowMessage('Failed to load image: ' + E.Message);
  end;
end;
```

## 🔧 How the DLLs are built

See the [WebP build instructions](../dev/makeDLLs/README-webp.md) to build the DLLs from source.

- **Source**: official [libwebp releases](https://storage.googleapis.com/downloads.webmproject.org/releases/webp/index.html), unmodified.
- **Compiler**: [llvm-mingw](https://github.com/mstorsjo/llvm-mingw) (Clang/LLD and mingw-w64, UCRT variant).
- **Options**: CMake Release build. The static libraries are linked into one DLL, without the command-line tools.
- **Exports**: every public function of libwebp, libwebpdemux, libwebpmux and libsharpyuv.
- **Requirements**: only `KERNEL32.dll` and the Universal C Runtime (UCRT), included in Windows 10 and later. On Windows 7, 8 and 8.1 the UCRT comes with [update KB2999226](https://support.microsoft.com/help/2999226). The Visual C++ Redistributable is not needed.
- **Signature**: the DLLs are not signed (Authenticode).

## 📄 Licenses

The `.txt` files are the licenses and patent notices of the components linked into the DLLs: libwebp, the mingw-w64 runtime and LLVM. Keep them with the DLLs when you distribute them.

## 🐧 Other systems

On Linux and macOS, the libwebp, libwebpdemux and libwebpmux libraries of the system are used instead.
