# Generate the C headers for the scalar RV64 OpenCTI run from LLVM libc.
# Use a fresh external output directory. No installed sysroot is modified.
cmake_minimum_required(VERSION 3.20)
find_package(Python3 REQUIRED COMPONENTS Interpreter)
if(NOT IS_ABSOLUTE "${LIBC_SOURCE}" OR NOT IS_ABSOLUTE "${OUTPUT_DIR}"
   OR EXISTS "${OUTPUT_DIR}")
  message(FATAL_ERROR "Supply absolute LIBC_SOURCE and a new OUTPUT_DIR")
endif()

# Match the Linux RISC-V full header profile. LLVM libc uses binary128
# long double here and does not advertise a RISC-V half math library.
set(LLVM_LIBC_FULL_BUILD ON)
set(LIBC_TYPES_HAS_FLOAT128 ON)
include("${LIBC_SOURCE}/config/linux/riscv/entrypoints.txt")
set(math_entries)
foreach(symbol IN LISTS TARGET_LIBM_ENTRYPOINTS)
  if(symbol MATCHES "^libc[.]src[.]math[.]([A-Za-z0-9_]+)$")
    list(APPEND math_entries -e "${CMAKE_MATCH_1}")
  endif()
endforeach()
if(NOT "nan" IN_LIST math_entries)
  message(FATAL_ERROR "Missing LLVM libc RV64 math entry points")
endif()

set(headers "${LIBC_SOURCE}/include")
file(COPY "${headers}/__llvm-libc-common.h" "${headers}/llvm-libc-macros"
     "${headers}/llvm-libc-types" DESTINATION "${OUTPUT_DIR}")
foreach(name IN ITEMS math stdint)
  set(entries)
  if(name STREQUAL "math")
    set(entries ${math_entries})
  endif()
  execute_process(
    COMMAND "${Python3_EXECUTABLE}" -B "${LIBC_SOURCE}/utils/hdrgen/main.py"
            ${entries} "${headers}/${name}.yaml" -o "${OUTPUT_DIR}/${name}.h"
    COMMAND_ERROR_IS_FATAL ANY)
endforeach()
