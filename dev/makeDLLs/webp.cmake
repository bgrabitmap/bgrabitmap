# Builds libwebp32.dll and libwebp64.dll for Windows, from Windows, Linux or macOS.
#
# Required archives (see README-webp.md):
#   compiler            llvm-mingw, already compiled
#   source/webp         libwebp sources
#
# Usage:  cmake -P webp.cmake
#         cmake -DBIT=64 -P webp.cmake      64-bit only (or 32)
# The -D option must come before -P.

cmake_minimum_required(VERSION 3.22)
set(README "README-webp.md")

include("${CMAKE_CURRENT_LIST_DIR}/common.cmake")

set(WEBP "${BUILD}/src-webp/libwebp")
find_archive(file source/webp)
extract("${file}" "${WEBP}" src/webp/decode.h)
prepare_compiler()

set(options ANIM_UTILS CWEBP DWEBP GIF2WEBP IMG2WEBP VWEBP WEBPINFO WEBPMUX EXTRAS)
list(TRANSFORM options REPLACE "(.+)" "-DWEBP_BUILD_\\1=OFF")

foreach(bit IN LISTS BIT)
  begin(libwebp ${bit})
  build_static("${WEBP}" webp
    TARGETS webp webpdemux libwebpmux sharpyuv
    OPTIONS ${options})
  set(b "${WORK}/webp")
  link_dll(MACRO "WEBP_EXTERN|SHARPYUV_EXTERN"
    HEADERS "${WEBP}/src/webp/types.h" "${WEBP}/src/webp/decode.h"
            "${WEBP}/src/webp/encode.h" "${WEBP}/src/webp/demux.h" "${WEBP}/src/webp/mux.h"
            "${WEBP}/sharpyuv/sharpyuv.h" "${WEBP}/sharpyuv/sharpyuv_csp.h"
    LIBRARIES "${b}/libwebp.a" "${b}/libwebpmux.a" "${b}/libwebpdemux.a" "${b}/libsharpyuv.a")
  copy_licenses(LICENSE.libwebp "${WEBP}/COPYING" PATENTS.libwebp "${WEBP}/PATENTS")
  message(STATUS "=== OK: ${DLL}")
endforeach()
