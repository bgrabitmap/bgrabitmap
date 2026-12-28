# WebP: `libwebp32.dll` and `libwebp64.dll`

The `webp.cmake` script builds the 32-bit and 64-bit DLLs **for Windows** from the official sources.
It runs on **Windows, Linux or macOS**. It does not download or install anything: you download the sources yourself.
The `common.cmake` file must be in the same folder.

Each DLL is a single file that includes encoding, decoding and animations.

## 1. Prerequisites

| Program | Purpose |
|---|---|
| [CMake](https://cmake.org/download/) 3.22 or later | runs the script |
| [Ninja](https://github.com/ninja-build/ninja/releases) | runs the build |

The compiler does not need to be installed: it is one of the archives in step 2. Allow 2 GB of free disk space.

**Windows 10 and 11** (PowerShell; close and reopen the terminal when done):

```powershell
winget install Kitware.CMake
winget install Ninja-build.Ninja
```

**Debian and Ubuntu** (Debian 12, Ubuntu 22.04 or later):

```bash
sudo apt install cmake ninja-build
```

**Fedora**:

```bash
sudo dnf install cmake ninja-build
```

**macOS** (with [Homebrew](https://brew.sh)):

```bash
brew install cmake ninja
```

## 2. Download the archives

Put each archive in its own folder, **without extracting it**: the script does that. Each folder must contain
**only one archive**, `.tar.gz`, `.tgz`, `.tar.xz` or `.zip`. The file name does not matter.

```
makeDLLs/
├── webp.cmake
├── common.cmake          functions used by webp.cmake
├── compiler/             llvm-mingw, already compiled
└── source/               sources to build
    └── webp/             libwebp sources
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

### Sources: libwebp

Releases page: <https://storage.googleapis.com/downloads.webmproject.org/releases/webp/index.html>
→ folder `source/webp`

Take `libwebp-VERSION.tar.gz`. Avoid files with `windows`, `linux` or `mac` in their name, which are already compiled,
those with `rc`, which are not final, and `.asc` files, which are only signatures.

**Sub-packages:** none. This archive is all you need.

## 3. Build

Open a terminal in the `dev/makeDLLs` folder and run:

```
cmake -P webp.cmake
```

To build only one version, add `-DBIT=32` or `-DBIT=64` **before** `-P`:

```
cmake -DBIT=64 -P webp.cmake
```

The build succeeded if the `=== OK` lines appear:

```
-- === OK: .../dist/libwebp/libwebp32.dll
-- === OK: .../dist/libwebp/libwebp64.dll
```

Everything is in one folder, ready to distribute:

```
dist/libwebp/
├── libwebp32.dll
├── libwebp64.dll
└── *.txt                 licenses of the included components
```

With `-DBIT`, the other DLL is not touched: if it was already there, it may be from an older version.
The license files are shared and are replaced on every build. After updating any archive, rebuild both architectures.

Do not run the scripts of several libraries at the same time: they share the compiler, which may need to be extracted.

## 4. Use the DLLs

| File | For |
|---|---|
| `dist/libwebp/libwebp32.dll` | 32-bit programs |
| `dist/libwebp/libwebp64.dll` | 64-bit programs |

- What matters is whether the program is 32-bit or 64-bit, not Windows.
- Do not rename them: the program must load them by their full name, for example `libwebp64.dll`.
- If you distribute them, include the `.txt` license files found next to them.
- They use the UCRT runtime, which is included in Windows 10 and 11. On Windows 8 and 8.1, the UCRT is available via
  [update KB2999226](https://support.microsoft.com/help/2999226). The script does not verify compatibility with those systems.
- For C and C++ (MinGW, clang) the import libraries are `build/libwebp32/liblibwebp32.dll.a` and
  `build/libwebp64/liblibwebp64.dll.a`.

The DLL combines the functions of `libwebp`, `libwebpdemux`, `libwebpmux` and `libsharpyuv`, which are usually separate files.
Programs such as `cwebp` and `dwebp` are not built.

## 5. Update

Replace the archive in `source/webp` with the new one and run the script again. Nothing else needs cleaning.

Latest versions built successfully, to go back to if something goes wrong:

| llvm-mingw | libwebp |
|---|---|
| 20261215 | 1.6.0 |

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
