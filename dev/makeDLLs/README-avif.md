# AVIF: `libavif32.dll` and `libavif64.dll`

The `avif.cmake` script builds the 32-bit and 64-bit DLLs **for Windows** from the official sources.
It runs on **Windows, Linux or macOS**. It does not download or install anything: you download the sources yourself.
The `common.cmake` file must be in the same folder.

Each DLL is a single file that contains libavif, libaom (encoding) and dav1d (decoding), with support for animations.

## 1. Prerequisites

| Program | Purpose |
|---|---|
| [CMake](https://cmake.org/download/) 3.22 or later | runs the script |
| [Ninja](https://github.com/ninja-build/ninja/releases) | runs the build |
| [NASM](https://www.nasm.us/) 2.14 or later | assembles the assembly code in libaom and dav1d |
| [Perl](https://www.perl.org/get.html) | used by libaom during the build |
| [Meson](https://mesonbuild.com/Getting-meson.html) 0.54.0 or later | configures the dav1d build |

The compiler does not need to be installed: it is one of the archives in step 2. Allow 2 GB of free disk space.

**Windows 10 and 11** (PowerShell; close and reopen the terminal when done):

```powershell
winget install Kitware.CMake
winget install Ninja-build.Ninja
winget install NASM.NASM
winget install StrawberryPerl.StrawberryPerl
winget install mesonbuild.meson
```

**Debian and Ubuntu** (Debian 12, Ubuntu 22.04 or later):

```bash
sudo apt install cmake ninja-build nasm perl meson
```

**Fedora**:

```bash
sudo dnf install cmake ninja-build nasm perl meson
```

**macOS** (with [Homebrew](https://brew.sh); Perl is already included):

```bash
brew install cmake ninja nasm meson
```

## 2. Download the archives

Put each archive in its own folder, **without extracting it**: the script does that. Each folder must contain
**only one archive**, `.tar.gz`, `.tgz`, `.tar.xz` or `.zip`. The file name does not matter.

```
makeDLLs/
├── avif.cmake
├── common.cmake          functions used by avif.cmake
├── compiler/             llvm-mingw, already compiled
└── source/               sources to build
    ├── libavif/          libavif sources
    ├── aom/              sub-package: AV1 encoder
    └── dav1d/            sub-package: AV1 decoder
```

### Compiler: llvm-mingw

Releases page: <https://github.com/mstorsjo/llvm-mingw/releases> → folder `compiler`

Choose the file for the computer **you are building on**; each one builds both the 32-bit and the 64-bit DLLs.
Take the one with `ucrt` in its name, not `msvcrt`. If you already downloaded it for another library, you can reuse it.

| Your computer | The file name ends with |
|---|---|
| Windows, Intel or AMD | `ucrt-x86_64.zip` |
| Windows, ARM | `ucrt-aarch64.zip` |
| Linux, x86-64 (Intel or AMD) | `ucrt-ubuntu-XX.XX-x86_64.tar.xz` |
| Linux, ARM64 (for example Raspberry Pi with a 64-bit OS) | `ucrt-ubuntu-XX.XX-aarch64.tar.xz` |
| macOS, Intel or Apple Silicon | `ucrt-macos-universal.tar.xz` |

On Linux, choose an Ubuntu build compatible with your distribution's glibc version.
The script extracts the compiler again if the archive changes, even under the same name.

### Sources: libavif

Releases page: <https://github.com/AOMediaCodec/libavif/releases> → folder `source/libavif`

Under "Assets" take **Source code (tar.gz)** or **(zip)**, not the `artifacts` files, which are already compiled.

### Sub-package: libaom

**It is required:** libavif handles the file format, but it needs an AV1 codec to encode the images, here libaom.

Releases page: <https://aomedia.googlesource.com/aom/+refs> → folder `source/aom`

Under "Tags" open the highest version without `-rc` in its name and click **[tgz]**.
The downloaded file has a long code instead of the version in its name: this is normal.
libavif does not require a specific version: the latest one is normally fine.

### Sub-package: dav1d

**It is required:** it is the AV1 decoder, which libavif uses by default instead of the one in libaom.

Releases page: <https://downloads.videolan.org/pub/videolan/dav1d/> → folder `source/dav1d`

Open the folder of the highest version and take `dav1d-VERSION.tar.xz`. Here too, the latest version is normally fine.

## 3. Build

Open a terminal in the `dev/makeDLLs` folder and run:

```
cmake -P avif.cmake
```

To build only one version, add `-DBIT=32` or `-DBIT=64` **before** `-P`:

```
cmake -DBIT=64 -P avif.cmake
```

The build succeeded if the `=== OK` lines appear:

```
-- === OK: .../dist/libavif/libavif32.dll
-- === OK: .../dist/libavif/libavif64.dll
```

Everything is in one folder, ready to distribute:

```
dist/libavif/
├── libavif32.dll
├── libavif64.dll
└── *.txt                 licenses of the included components
```

With `-DBIT`, the other DLL is not touched: if it was already there, it may be from an older version.
The license files are shared and are replaced on every build. After updating any archive, rebuild both architectures.

Do not run the scripts of several libraries at the same time: they share the compiler, which may need to be extracted.

## 4. Use the DLLs

| File | For |
|---|---|
| `dist/libavif/libavif32.dll` | 32-bit programs |
| `dist/libavif/libavif64.dll` | 64-bit programs |

- What matters is whether the program is 32-bit or 64-bit, not Windows.
- For BGRABitmap, copy the matching DLL beside the executable without renaming it. The Windows binding tries
  `libavif64.dll` or `libavif32.dll` according to the program's architecture, then `libavif.dll` in the same folder
  if the first DLL cannot be loaded, is older than version 0.8.4 or lacks required functions, and finally both names in the Windows DLL search path. Older bindings that only look for `libavif.dll` require that name or an explicit call to `LibAvifLoad`.
- If you distribute them, include the `.txt` license files found next to them.
- They use the UCRT runtime, which is included in Windows 10 and 11. On Windows 8 and 8.1, the UCRT is available via
  [update KB2999226](https://support.microsoft.com/help/2999226). The script does not verify compatibility with those systems.
- For C and C++ (MinGW, clang) the import libraries are `build/libavif32/liblibavif32.dll.a` and
  `build/libavif64/liblibavif64.dll.a`.

The DLL exports the functions in `avif.h`; libaom and dav1d are included, but their functions cannot be called
directly. Other codecs (rav1e, SVT-AV1), libyuv and the `avifenc` and `avifdec` programs are not included.

## 5. Update

Replace the archive in `source/libavif`, `source/aom` or `source/dav1d` with the new one and run the script again.
Nothing else needs cleaning. It is best to update one at a time.

Latest versions built successfully, to go back to if something goes wrong:

| llvm-mingw | libavif | libaom | dav1d |
|---|---|---|---|
| 20261215 | 1.4.2 | 3.15.3 | 1.6.0 |

## 6. Troubleshooting

| Message | What to do |
|---|---|
| `Program ... not found` | install it (step 1), then close and reopen the terminal |
| `No archive in ...` | download the file listed in step 2 |
| `Several archives in ...` | keep only the one you want to use |
| `is empty, damaged or not the right file` | download it again, making sure you take the sources; if it is the compiler, check in the table in step 2 that it is the one for your system |
| `... does not run on this computer` | you have the compiler for another system: see the table in step 2 |
| `... depends on: ...` | the DLL would need files that are not part of Windows, so it is discarded: use the versions in section 5 |
| on Windows, paths too long | move the folder to a short path, for example `C:\DLL` |

The `build` folder contains intermediate files, the extracted compiler and the import libraries (step 4): if you do not
need the latter, you can delete it at any time.
