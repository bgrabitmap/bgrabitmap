# Builds libavif32.dll and libavif64.dll for Windows, from Windows, Linux or macOS.
#
# Required archives (see README-avif.md):
#   compiler            llvm-mingw, already compiled
#   source/libavif      libavif sources
#   source/aom          sources of libaom, the AV1 encoder (and spare decoder)
#   source/dav1d        sources of dav1d, the AV1 decoder
#
# Usage:  cmake -P avif.cmake
#         cmake -DBIT=64 -P avif.cmake      64-bit only (or 32)
# The -D option must come before -P.

cmake_minimum_required(VERSION 3.22)
set(README "README-avif.md")

include("${CMAKE_CURRENT_LIST_DIR}/common.cmake")

require_program(NASM nasm "$ENV{ProgramFiles}/NASM" "$ENV{LOCALAPPDATA}/bin/NASM")
require_program(PERL perl "$ENV{SystemDrive}/Strawberry/perl/bin")
require_program(MESON meson "$ENV{ProgramFiles}/Meson")
# libaom searches again for NASM when ENABLE_NASM is on.
get_filename_component(nasm_dir "${NASM}" DIRECTORY)
set(ENV{NASM_PATH} "${nasm_dir}")

set(AVIF "${BUILD}/src-avif/libavif")
set(AOM "${BUILD}/src-avif/aom")
set(DAV1D "${BUILD}/src-avif/dav1d")
find_archive(file source/libavif)
extract("${file}" "${AVIF}" include/avif/avif.h)
find_archive(file source/aom)
extract("${file}" "${AOM}" aom/aom_codec.h)
find_archive(file source/dav1d)
extract("${file}" "${DAV1D}" include/dav1d/dav1d.h)
prepare_compiler()

# Builds dav1d as a static library in WORK/dav1d. It uses Meson instead of CMake.
function(build_dav1d)
  set(tool "${LLVM}/bin/${TRIPLE}")
  set(family x86_64)
  if(CPU STREQUAL "i686")
    set(family x86)
  endif()
  set(cross "${WORK}/dav1d-cross.ini")
  file(WRITE "${cross}" "[binaries]
c = '${tool}-clang${EXE}'
ar = '${LLVM}/bin/llvm-ar${EXE}'
strip = '${LLVM}/bin/llvm-strip${EXE}'
windres = '${tool}-windres${EXE}'
nasm = '${NASM}'

[built-in options]
c_args = ['-ffunction-sections', '-fdata-sections']

[host_machine]
system = 'windows'
cpu_family = '${family}'
cpu = '${CPU}'
endian = 'little'
")
  set(ENV{NINJA} "${NINJA}")
  run("${MESON}" setup "${WORK}/dav1d" "${DAV1D}" --cross-file "${cross}"
    --buildtype=release --default-library=static --wrap-mode=nodownload
    -Denable_asm=true -Denable_tools=false -Denable_tests=false)
  run("${NINJA}" -C "${WORK}/dav1d" src/libdav1d.a)
endfunction()

set(options CODEC_LIBGAV1 CODEC_RAV1E CODEC_SVT CODEC_AVM LIBYUV LIBSHARPYUV
  LIBXML2 ZLIBPNG JPEG BUILD_APPS BUILD_TESTS BUILD_EXAMPLES BUILD_MAN_PAGES)
list(TRANSFORM options REPLACE "(.+)" "-DAVIF_\\1=OFF")

foreach(bit IN LISTS BIT)
  begin(libavif ${bit})
  set(aom_cpu x86_64)
  if(bit EQUAL 32)
    set(aom_cpu x86)
  endif()
  # First the AV1 codecs, then libavif, which uses them.
  build_dav1d()
  build_static("${AOM}" aom
    TARGETS aom
    OPTIONS -DAOM_TARGET_CPU=${aom_cpu} -DENABLE_NASM=ON
      "-DCMAKE_ASM_NASM_COMPILER=${NASM}" "-DPERL_EXECUTABLE=${PERL}"
      -DENABLE_DOCS=OFF -DENABLE_EXAMPLES=OFF -DENABLE_TESTDATA=OFF
      -DENABLE_TESTS=OFF -DENABLE_TOOLS=OFF)
  build_static("${AVIF}" avif
    TARGETS avif
    OPTIONS -DAVIF_CODEC_AOM=SYSTEM "-DAOM_INCLUDE_DIR=${AOM}"
      "-DAOM_LIBRARY=${WORK}/aom/libaom.a"
      -DAVIF_CODEC_DAV1D=SYSTEM "-DDAV1D_INCLUDE_DIR=${DAV1D}/include"
      "-DDAV1D_LIBRARY=${WORK}/dav1d/src/libdav1d.a" ${options})
  # libavif_internal.a is libavif without the codecs, which are merged here.
  link_dll(MACRO AVIF_API
    HEADERS "${AVIF}/include/avif/avif.h"
    LIBRARIES "${WORK}/avif/libavif_internal.a" "${WORK}/aom/libaom.a"
              "${WORK}/dav1d/src/libdav1d.a")
  # fastfeat, vector and x86inc are third-party code included in libaom.
  copy_licenses(LICENSE.libavif "${AVIF}/LICENSE"
    LICENSE.libaom "${AOM}/LICENSE" PATENTS.libaom "${AOM}/PATENTS"
    LICENSE.fastfeat "${AOM}/third_party/fastfeat/LICENSE"
    LICENSE.vector "${AOM}/third_party/vector/LICENSE"
    LICENSE.x86inc "${AOM}/third_party/x86inc/LICENSE"
    LICENSE.dav1d "${DAV1D}/COPYING"
    LICENSE.winpthreads "${LLVM}/${TRIPLE}/share/mingw32/COPYING.winpthreads.txt")
  message(STATUS "=== OK: ${DLL}")
endforeach()
