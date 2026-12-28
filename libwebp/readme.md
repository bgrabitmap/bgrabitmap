# WebP DLLs for BGRABitmap

This folder provides precompiled DLLs of the official [libwebp](https://chromium.googlesource.com/webm/libwebp) C library (version 1.6.0) to read and write WebP images, still or animated. The actual WebP reader/writer integration is handled by [BGRABitmap](https://github.com/bgrabitmap/bgrabitmap).

## 📦 Included files

- `libwebp32.dll`: libwebp 1.6.0 for 32-bit programs
- `libwebp64.dll`: libwebp 1.6.0 for 64-bit programs
- `BUILD-INFO.txt`: source, toolchain, options and SHA-256 of the build.
- `LICENSE.*.txt` and `PATENTS.libwebp.txt`: licenses, listed below.

Each DLL is self-contained: `libwebp`, `libwebpdemux` (reading animations), `libwebpmux` (writing animations) and `libsharpyuv` are linked together.

The architecture is the one of the program, not of Windows: a 32-bit program needs `libwebp32.dll` even on 64-bit Windows.

## 💡 Usage

Put `libwebp64.dll` (or `libwebp32.dll` for a 32-bit program) beside your executable, without renaming it.

BGRABitmap loads it automatically when reading or writing a WebP image, still or animated. If the bundled DLL cannot be loaded, `libwebp.dll` is tried for both still and animated images.

To use another build of libwebp, set `LibWebPFilename` (unit `libwebp`) before loading or saving any WebP image. It is used for animations as well. If the build is made of separate DLLs, set the three names, and take the three DLLs from the same build:

```pascal
LibWebPFilename := 'libwebp.dll';
LibWebPDemuxFilename := 'libwebpdemux.dll'; // unit libwebpdemux, to read animations
LibWebPMuxFilename := 'libwebpmux.dll';     // unit libwebpmux, to write animations
```

## 🔄 Upgrading from version 1.0.3

The DLLs formerly provided here, with the same names, were version 1.0.3 of libwebp. Replace them in your programs: versions before 1.3.2 are affected by [CVE-2023-4863](https://nvd.nist.gov/vuln/detail/CVE-2023-4863), a heap buffer overflow when reading a malicious WebP image. The former DLLs do not support animations either.

## 🔧 Dependencies

The only requirement is the Universal C Runtime (UCRT), included in Windows 10 and later. The Visual C++ Redistributable is not needed.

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

## 📄 Licenses

Keep these files with the DLLs when you distribute them:

- libwebp, libwebpdemux, libwebpmux and libsharpyuv: [LICENSE](LICENSE.libwebp.txt), [PATENTS](PATENTS.libwebp.txt)
- mingw-w64 runtime: [LICENSE](LICENSE.mingw-w64-runtime.txt)
- LLVM: [project license](LICENSE.llvm.txt) and the [compiler-rt notice](LICENSE.llvm-compiler-rt.txt)

## 🐧 Other systems

On Linux and macOS, the libwebp, libwebpdemux and libwebpmux libraries of the system are used instead.
