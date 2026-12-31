# Functions and settings shared by avif.cmake, jxl.cmake and webp.cmake.
# It is not run directly: each script includes it, after setting README.

set(ROOT "${CMAKE_CURRENT_LIST_DIR}")
set(BUILD "${ROOT}/build")
set(DIST "${ROOT}/dist")
set(EXE "")
if(CMAKE_HOST_WIN32)
  set(EXE ".exe")
endif()

if(NOT DEFINED BIT)
  set(BIT 32 64)
elseif(NOT BIT MATCHES "^(32|64)$")
  message(FATAL_ERROR "BIT must be 32 or 64")
endif()

# The only DLLs the result may depend on: they are part of Windows 10 and 11.
set(WINDOWS_DLLS "^(kernel32|advapi32|ucrtbase|api-ms-win-crt-.*)\\.dll$")

function(run)
  execute_process(COMMAND ${ARGV} COMMAND_ECHO STDOUT RESULT_VARIABLE result)
  if(NOT result EQUAL 0)
    message(FATAL_ERROR "Command failed (${result}): ${ARGV0}")
  endif()
endfunction()

# Looks for a program in PATH and in the usual installation folders.
function(require_program variable name)
  find_program(${variable} ${name} PATHS ${ARGN})
  if(NOT ${variable})
    message(FATAL_ERROR "Program '${name}' not found. See \"Prerequisites\" in ${README}")
  endif()
  set(${variable} "${${variable}}" PARENT_SCOPE)
endfunction()

# Finds the only archive in FOLDER (relative to this script).
function(find_archive variable folder)
  file(GLOB found "${ROOT}/${folder}/*")
  list(FILTER found INCLUDE REGEX "\\.(tar\\.gz|tgz|tar\\.xz|zip)$")
  list(LENGTH found count)
  if(count EQUAL 0)
    message(FATAL_ERROR
      "No archive in ${folder}. See \"Download the archives\" in ${README}")
  elseif(count GREATER 1)
    list(JOIN found "\n  " names)
    message(FATAL_ERROR "Several archives in ${folder}, keep only one:\n  ${names}")
  endif()
  set(${variable} "${found}" PARENT_SCOPE)
endfunction()

# Extracts an archive and moves the folder that contains the marker file to destination.
# The name that folder had in the archive is returned in ORIGINAL_FOLDER.
function(extract file destination marker)
  message(STATUS "Extracting ${file}")
  set(temporary "${destination}.tmp")
  file(REMOVE_RECURSE "${temporary}" "${destination}")
  file(MAKE_DIRECTORY "${temporary}")
  execute_process(COMMAND "${CMAKE_COMMAND}" -E tar xf "${file}"
    WORKING_DIRECTORY "${temporary}" RESULT_VARIABLE result)
  # Some archives have a top-level folder, others do not.
  file(GLOB candidates "${temporary}/*")
  set(match "")
  foreach(candidate IN ITEMS "${temporary}" LISTS candidates)
    if(EXISTS "${candidate}/${marker}")
      set(match "${candidate}")
      break()
    endif()
  endforeach()
  if(NOT result EQUAL 0 OR match STREQUAL "")
    file(REMOVE_RECURSE "${temporary}")
    message(FATAL_ERROR "${file}\nis empty, damaged or not the right file "
      "(${marker} not found). Download it again following ${README}")
  endif()
  file(RENAME "${match}" "${destination}")
  file(REMOVE_RECURSE "${temporary}")
  get_filename_component(name "${match}" NAME)
  set(ORIGINAL_FOLDER "${name}" PARENT_SCOPE)
endfunction()

# Extracts llvm-mingw on first use or archive change, checks it and sets LLVM.
function(prepare_compiler)
  find_archive(file compiler)
  get_filename_component(name "${file}" NAME)
  string(REGEX REPLACE "\\.(tar\\.gz|tgz|tar\\.xz|zip)$" "" name "${name}")
  if(name STREQUAL "" OR name STREQUAL "." OR name STREQUAL "..")
    message(FATAL_ERROR "Invalid compiler archive name: ${file}")
  endif()
  set(folder "${BUILD}/llvm-mingw/${name}")
  set(clang "bin/x86_64-w64-mingw32-clang${EXE}")
  file(SHA256 "${file}" digest)
  set(stamp "${folder}/.archive.sha256")
  set(previous "")
  if(EXISTS "${stamp}")
    file(READ "${stamp}" previous)
  endif()
  if(NOT EXISTS "${folder}/${clang}" OR NOT previous STREQUAL digest)
    extract("${file}" "${folder}" "${clang}")
    file(WRITE "${stamp}" "${digest}")
  endif()
  execute_process(COMMAND "${folder}/${clang}" --version
    RESULT_VARIABLE result OUTPUT_QUIET ERROR_QUIET)
  if(NOT result EQUAL 0)
    message(FATAL_ERROR "${name} does not run on this computer (${result}).\n"
      "Check in ${README} which llvm-mingw file to download.")
  endif()
  set(LLVM "${folder}" PARENT_SCOPE)
endfunction()

# Sets the variables needed to build the 32 or 64-bit version of LIBRARY.
macro(begin library bit)
  set(NAME "${library}${bit}")
  set(CPU x86_64)
  if("${bit}" EQUAL 32)
    set(CPU i686)
  endif()
  set(TRIPLE "${CPU}-w64-mingw32")
  set(WORK "${BUILD}/${NAME}")
  # One folder per library, with both DLLs.
  set(PACKAGE "${DIST}/${library}")
  set(DLL "${PACKAGE}/${NAME}.dll")
  set(IMPORT_LIBRARY "${WORK}/lib${NAME}.dll.a")
  message(STATUS "=== ${NAME}: building")
  # Remove the previous DLL when this target starts building. Failures during
  # source extraction or compiler setup leave the previous DLL untouched.
  file(REMOVE_RECURSE "${WORK}" "${DLL}")
  file(MAKE_DIRECTORY "${WORK}" "${PACKAGE}")
endmacro()

# Builds the targets as static libraries in WORK/subfolder.
function(build_static source subfolder)
  cmake_parse_arguments(PARSE_ARGV 2 A "" "" "TARGETS;OPTIONS")
  set(output "${WORK}/${subfolder}")
  set(tool "${LLVM}/bin/${TRIPLE}")
  # One section per function: the linker drops the unused ones.
  set(sections "-ffunction-sections -fdata-sections")
  run("${CMAKE_COMMAND}" -S "${source}" -B "${output}" -G Ninja -Wno-dev
    --no-warn-unused-cli
    "-DCMAKE_MAKE_PROGRAM=${NINJA}"
    -DCMAKE_BUILD_TYPE=Release
    -DBUILD_SHARED_LIBS=OFF
    "-DCMAKE_C_FLAGS=${sections}"
    "-DCMAKE_CXX_FLAGS=${sections}"
    -DCMAKE_SYSTEM_NAME=Windows
    "-DCMAKE_SYSTEM_PROCESSOR=${CPU}"
    "-DCMAKE_C_COMPILER=${tool}-clang${EXE}"
    "-DCMAKE_CXX_COMPILER=${tool}-clang++${EXE}"
    "-DCMAKE_RC_COMPILER=${tool}-windres${EXE}"
    # Libraries installed on this computer must not be used.
    "-DCMAKE_FIND_ROOT_PATH=${LLVM}/${TRIPLE}"
    -DCMAKE_FIND_ROOT_PATH_MODE_PROGRAM=NEVER
    -DCMAKE_FIND_ROOT_PATH_MODE_LIBRARY=ONLY
    -DCMAKE_FIND_ROOT_PATH_MODE_INCLUDE=ONLY
    -DCMAKE_FIND_ROOT_PATH_MODE_PACKAGE=ONLY
    -DCMAKE_DISABLE_FIND_PACKAGE_PkgConfig=ON
    # No downloads during the build.
    -DFETCHCONTENT_FULLY_DISCONNECTED=ON
    ${A_OPTIONS})
  run("${CMAKE_COMMAND}" --build "${output}" --target ${A_TARGETS})
endfunction()

# Finds the functions declared in the headers with one of the macros (A|B|C).
function(public_functions variable macro)
  set(names "")
  foreach(file IN LISTS ARGN)
    file(READ "${file}" text)
    # ; [ ] and \ are special in CMake: here they can simply be replaced.
    string(REPLACE "\\\n" " " text "${text}")
    string(REPLACE "\\" " " text "${text}")
    string(REPLACE "[" " " text "${text}")
    string(REPLACE "]" " " text "${text}")
    string(REPLACE ";" "$" text "${text}")
    # Both kinds of comment must be removed together: a "//" may contain "/*".
    string(REGEX REPLACE "//[^\n]*|/\\*([^*]|\\*+[^*/])*\\*+/" " " text "${text}")
    string(REGEX REPLACE "(^|\n)[ \t]*#[^\n]*" "\n" text "${text}")
    string(REGEX MATCHALL "(^|[^A-Za-z0-9_])(${macro})[ \t\r\n]" uses "${text}")
    string(REGEX MATCHALL "(^|[^A-Za-z0-9_])(${macro})[ \t\r\n][^$(){}]*\\(" found "${text}")
    list(LENGTH uses n_uses)
    list(LENGTH found n_found)
    if(NOT n_uses EQUAL n_found)
      message(FATAL_ERROR "Unrecognized declarations in ${file}")
    endif()
    foreach(declaration IN LISTS found)
      if(NOT declaration MATCHES "([A-Za-z0-9_]+)[ \t\r\n]*\\($")
        message(FATAL_ERROR "Unrecognized declaration in ${file}: ${declaration}")
      endif()
      list(APPEND names "${CMAKE_MATCH_1}")
    endforeach()
  endforeach()
  if(NOT names)
    message(FATAL_ERROR "No functions found in the headers")
  endif()
  list(REMOVE_DUPLICATES names)
  list(SORT names)
  set(${variable} "${names}" PARENT_SCOPE)
endfunction()

# Merges the static libraries into a single DLL that exports the public functions.
function(link_dll)
  cmake_parse_arguments(PARSE_ARGV 0 A "" "MACRO" "HEADERS;LIBRARIES")
  public_functions(names "${A_MACRO}" ${A_HEADERS})
  list(JOIN names "\n  " exports)
  file(WRITE "${WORK}/${NAME}.def" "LIBRARY ${NAME}.dll\nEXPORTS\n  ${exports}\n")
  foreach(file IN LISTS A_LIBRARIES)
    if(NOT EXISTS "${file}")
      message(FATAL_ERROR "The build did not create ${file}")
    endif()
  endforeach()
  run("${LLVM}/bin/${TRIPLE}-clang++${EXE}" -shared -static -s -o "${DLL}"
    "${WORK}/${NAME}.def" -Wl,--gc-sections -Wl,--icf=safe
    -Wl,--no-insert-timestamp
    -Wl,--start-group ${A_LIBRARIES} -Wl,--end-group -lpthread
    "-Wl,--out-implib,${IMPORT_LIBRARY}")
  # The DLL must depend only on files that are part of Windows.
  execute_process(COMMAND "${LLVM}/bin/llvm-readobj${EXE}" --coff-imports "${DLL}"
    OUTPUT_VARIABLE text RESULT_VARIABLE result)
  string(REGEX MATCHALL "\n  Name: [^\r\n]+" imports "${text}")
  if(NOT result EQUAL 0 OR NOT imports)
    file(REMOVE "${DLL}")
    message(FATAL_ERROR "Cannot check the dependencies of ${NAME}.dll")
  endif()
  foreach(line IN LISTS imports)
    string(REGEX REPLACE "^\n  Name: " "" import "${line}")
    string(TOLOWER "${import}" import)
    if(NOT import MATCHES "${WINDOWS_DLLS}")
      file(REMOVE "${DLL}")
      message(FATAL_ERROR "${NAME}.dll depends on: ${import}")
    endif()
  endforeach()
endfunction()

# Copies the licenses next to the DLLs, as NAME.txt. Arguments: pairs of name and file.
function(copy_licenses)
  set(mingw "${LLVM}/${TRIPLE}/share/mingw32")
  set(pairs ${ARGN}
    LICENSE.llvm "${LLVM}/LICENSE.TXT"
    LICENSE.mingw-w64-runtime "${mingw}/COPYING.MinGW-w64-runtime.txt")
  file(GLOB old LIST_DIRECTORIES false "${PACKAGE}/LICENSE.*.txt" "${PACKAGE}/PATENTS.*.txt")
  if(old)
    file(REMOVE ${old})
  endif()
  while(pairs)
    list(POP_FRONT pairs name origin)
    configure_file("${origin}" "${PACKAGE}/${name}.txt" COPYONLY)
  endwhile()
endfunction()

require_program(NINJA ninja "$ENV{LOCALAPPDATA}/Microsoft/WinGet/Links")
