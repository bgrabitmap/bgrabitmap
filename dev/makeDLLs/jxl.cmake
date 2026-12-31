# Builds libjxl32.dll and libjxl64.dll (JPEG XL) for Windows, from Windows, Linux or macOS.
#
# Required archives (see README-jxl.md):
#   compiler            llvm-mingw, already compiled
#   source/libjxl       libjxl sources
#   source/brotli, source/highway, source/skcms
#                       components, in the versions required by libjxl
#
# Usage:  cmake -P jxl.cmake
#         cmake -DBIT=64 -P jxl.cmake      64-bit only (or 32)
# The -D option must come before -P.

cmake_minimum_required(VERSION 3.22)
set(README "README-jxl.md")

include("${CMAKE_CURRENT_LIST_DIR}/common.cmake")

set(JXL "${BUILD}/src-jxl/libjxl")
find_archive(file source/libjxl)
extract("${file}" "${JXL}" lib/include/jxl/decode.h)

# Extracts a component and checks its version against the one listed in deps.sh:
# THIRD_PARTY_NAME="commit"  # version
function(component name marker)
  find_archive(file source/${name})
  extract("${file}" "${JXL}/third_party/${name}" "${marker}")
  string(TOUPPER "${name}" upper)
  file(STRINGS "${JXL}/deps.sh" line REGEX "^THIRD_PARTY_${upper}=")
  if(line MATCHES "=\"([0-9a-f]+)\"[ \t]*#[ \t]*v?([^ \t]+)")
    set(commit "${CMAKE_MATCH_1}")
    set(version "${CMAKE_MATCH_2}")
    # GitHub names the folder name-version or name-commit.
    if(NOT ORIGINAL_FOLDER MATCHES "^${name}-v?(.+)$")
      message(WARNING "Cannot check ${name} version from folder '${ORIGINAL_FOLDER}'. Expected ${version} or ${commit}.")
    elseif(NOT CMAKE_MATCH_1 STREQUAL version AND NOT CMAKE_MATCH_1 STREQUAL commit)
      message(FATAL_ERROR "This version of libjxl requires ${name} ${version}, "
        "but source/${name} contains ${ORIGINAL_FOLDER}. Download the required one.")
    endif()
  else()
    message(WARNING "Required version of ${name} not found in deps.sh: not checked.")
  endif()
endfunction()
component(brotli c/include/brotli/decode.h)
component(highway hwy/highway.h)
component(skcms skcms.cc)
prepare_compiler()

set(options TOOLS EXAMPLES BENCHMARK DEVTOOLS FUZZERS JNI SJPEG OPENEXR PLUGINS
  TCMALLOC VIEWERS MANPAGES DOXYGEN)
list(TRANSFORM options REPLACE "(.+)" "-DJPEGXL_ENABLE_\\1=OFF")

# The functions in gain_map.h and compressed_icc.h are missing from the official DLLs too.
file(GLOB headers "${JXL}/lib/include/jxl/*.h")
list(FILTER headers EXCLUDE REGEX "/(gain_map|compressed_icc)\\.h$")

foreach(bit IN LISTS BIT)
  begin(libjxl ${bit})
  build_static("${JXL}" jxl
    TARGETS jxl jxl_cms jxl_threads
    OPTIONS -DJPEGXL_STATIC=ON -DBUILD_TESTING=OFF -DJPEGXL_ENABLE_SKCMS=ON ${options})
  set(b "${WORK}/jxl")
  file(GLOB_RECURSE components "${b}/third_party/libbrotli*.a" "${b}/third_party/libhwy.a")
  link_dll(MACRO "JXL_EXPORT|JXL_CMS_EXPORT|JXL_THREADS_EXPORT"
    HEADERS ${headers}
    LIBRARIES "${b}/lib/libjxl.a" "${b}/lib/libjxl_cms.a" "${b}/lib/libjxl_threads.a"
              ${components})
  copy_licenses(LICENSE.libjxl "${JXL}/LICENSE" PATENTS.libjxl "${JXL}/PATENTS"
    LICENSE.brotli "${JXL}/third_party/brotli/LICENSE"
    LICENSE.highway "${JXL}/third_party/highway/LICENSE"
    LICENSE.highway-bsd3 "${JXL}/third_party/highway/LICENSE-BSD3"
    LICENSE.skcms "${JXL}/third_party/skcms/LICENSE")
  message(STATUS "=== OK: ${DLL}")
endforeach()
