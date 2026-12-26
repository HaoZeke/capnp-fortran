# Smoke: build a tiny program against capnp_fortran via add_subdirectory
# (same path as FetchContent_MakeAvailable).
cmake_minimum_required(VERSION 3.16)
# Ninja will not generate a try_compile for an unrecognized Fortran
# compiler until this rule exists in the project that first enables Fortran.
if(CMAKE_Fortran_COMPILER MATCHES "lfortran" OR "$ENV{FC}" MATCHES "lfortran")
  set(CMAKE_Fortran_MODDIR_FLAG "-J ")
  set(CMAKE_Fortran_PREPROCESS_SOURCE
    "<CMAKE_Fortran_COMPILER> --cpp <DEFINES> <INCLUDES> <FLAGS> -E <SOURCE> -o <PREPROCESSED_SOURCE>")
  list(APPEND CMAKE_TRY_COMPILE_PLATFORM_VARIABLES
    CMAKE_Fortran_PREPROCESS_SOURCE
    CMAKE_Fortran_MODDIR_FLAG)
endif()
project(capnp_fortran_fetchcontent_smoke LANGUAGES Fortran)

# Compiler detection inside project() replaces CMAKE_Fortran_MODDIR_FLAG.
if(CMAKE_Fortran_COMPILER MATCHES "lfortran")
  set(CMAKE_Fortran_MODDIR_FLAG "-J ")
endif()

set(CAPNP_FORTRAN_BUILD_PLUGIN OFF CACHE BOOL "" FORCE)
set(CAPNP_FORTRAN_INSTALL OFF CACHE BOOL "" FORCE)
add_subdirectory("${CAPNP_FORTRAN_SOURCE_DIR}" "${CMAKE_BINARY_DIR}/capnp_fortran-build")

add_executable(smoke smoke.f90)
target_link_libraries(smoke PRIVATE capnp_fortran::capnp_fortran)
get_filename_component(_smoke_fc "${CMAKE_Fortran_COMPILER}" NAME)
if(_smoke_fc MATCHES "lfortran")
  target_compile_options(smoke PRIVATE
    $<$<COMPILE_LANGUAGE:Fortran>:--separate-compilation>
    $<$<COMPILE_LANGUAGE:Fortran>:--cpp>
    $<$<COMPILE_LANGUAGE:Fortran>:--realloc-lhs-arrays>)
endif()
