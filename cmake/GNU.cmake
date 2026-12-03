# Compiler specific flags for GNU Fortran compiler

set(traceback "-fbacktrace")
#set(check_all "-fbounds-check")
set(check_all "-fcheck=all")
set(cpp "-cpp")

# gfortran 16.1 at -O0 can silently skip string copies of certain lengths
# (32 or 64 bytes, depending on -mtune).  Copying via library calls avoids it.
# Remove once gfortran 16.1 no longer needs to be supported:
# https://github.com/Goddard-Fortran-Ecosystem/yaFyaml/issues/102
set(string_copy "")
if (CMAKE_Fortran_COMPILER_VERSION VERSION_GREATER_EQUAL 16.1
    AND CMAKE_Fortran_COMPILER_VERSION VERSION_LESS 16.2)
  # The option only exists for x86 targets, so ask the compiler.
  include(CheckFortranCompilerFlag)
  check_fortran_compiler_flag("-mstringop-strategy=libcall" HAS_STRINGOP_LIBCALL)
  if (HAS_STRINGOP_LIBCALL)
    set(string_copy "-mstringop-strategy=libcall")
  endif()
endif()

set(CMAKE_Fortran_FLAGS_DEBUG  "-O0")
set(CMAKE_Fortran_FLAGS_RELEASE "-O3")
set(CMAKE_Fortran_FLAGS "-g -O0 ${cpp} ${traceback} -ffree-line-length-512 ${check_all} ${string_copy}")
#set(CMAKE_Fortran_FLAGS "-g -O0 ${cpp} ${traceback} -ffree-line-length-512 ${check_all} -fsanitize=address")


add_definitions(-D_GNU)
