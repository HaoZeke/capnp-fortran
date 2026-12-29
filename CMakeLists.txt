# capnp-fortran — CMake build for FetchContent / add_subdirectory consumers.
#
# Official Cap'n Proto C++ owns find_package(CapnProto) and CapnProto::capnp.
# This Fortran port deliberately uses a different project / namespace:
#
#   include(FetchContent)
#   FetchContent_Declare(
#     capnp_fortran
#     GIT_REPOSITORY https://github.com/HaoZeke/capnp-fortran.git
#     GIT_TAG        v0.5.1
#   )
#   FetchContent_MakeAvailable(capnp_fortran)
#   target_link_libraries(myapp PRIVATE capnp_fortran::capnp_fortran)
#
# Fortran source modules remain `use capnp` (language API). CMake package name
# is capnp_fortran so it never shadows CapnProtoConfig.cmake.
# Checked-in .f90 sources only (run `pixi run gen` before release if .fypp changes).

cmake_minimum_required(VERSION 3.16)

# LFortran takes the module directory as the argument after -J.
# A trailing space keeps that split when CMake joins the flag to the
# directory, and the Fortran dependency copy then looks in fortran_mods.
if(CMAKE_Fortran_COMPILER MATCHES "lfortran" OR "$ENV{FC}" MATCHES "lfortran")
  set(CMAKE_Fortran_MODDIR_FLAG "-J ")
  # Ninja refuses to generate a try_compile for an unrecognized Fortran
  # compiler until this rule exists, and the rule has to be copied into
  # that test project.
  set(CMAKE_Fortran_PREPROCESS_SOURCE
    "<CMAKE_Fortran_COMPILER> --cpp <DEFINES> <INCLUDES> <FLAGS> -E <SOURCE> -o <PREPROCESSED_SOURCE>")
  list(APPEND CMAKE_TRY_COMPILE_PLATFORM_VARIABLES
    CMAKE_Fortran_PREPROCESS_SOURCE
    CMAKE_Fortran_MODDIR_FLAG)
endif()

project(
  capnp_fortran
  VERSION 0.5.1
  DESCRIPTION "Native modern-Fortran Cap'n Proto (wire, packed, canonical, RPC, capnpc-fortran)"
  LANGUAGES Fortran C
)

# Compiler detection inside project() replaces CMAKE_Fortran_MODDIR_FLAG.
# Set it again so -J and the directory stay two words.
if(CMAKE_Fortran_COMPILER MATCHES "lfortran")
  set(CMAKE_Fortran_MODDIR_FLAG "-J ")
endif()

include(GNUInstallDirs)
include(CMakePackageConfigHelpers)

# When pulled via FetchContent / add_subdirectory, default to library only.
if(CMAKE_SOURCE_DIR STREQUAL CMAKE_CURRENT_SOURCE_DIR)
  set(_capnp_fortran_is_toplevel ON)
else()
  set(_capnp_fortran_is_toplevel OFF)
endif()

# Prefix CAPNP_FORTRAN_* — Cap'n Proto C++ already uses CAPNP_* (CAPNP_EXECUTABLE, …).
option(CAPNP_FORTRAN_BUILD_PLUGIN "Build the capnpc-fortran schema plugin" ${_capnp_fortran_is_toplevel})
option(CAPNP_FORTRAN_BUILD_SHARED "Build shared library instead of static" OFF)
option(CAPNP_FORTRAN_INSTALL "Install targets and package config" ${_capnp_fortran_is_toplevel})

# Same source set as meson.build (interop tier); order is irrelevant for modern CMake+gfortran.
set(CAPNP_FORTRAN_SOURCES
  src/capnp_kinds.f90
  src/capnp_endian.F90
  src/capnp_pointer.f90
  src/capnp_arena.F90
  src/capnp_message.F90
  src/capnp_any.f90
  src/capnp_packed.f90
  src/capnp_union.f90
  src/capnp_serialize.f90
  src/capnp_stream.f90
  src/capnp_canonical.f90
  src/capnp.f90
  src/capnp_cabi.f90
  src/capnp_posix.f90
  src/capnp_posix_os.c
  src/capnp_rpc_transport.f90
  src/rpc_capnp.f90
  src/rpc_twoparty_capnp.f90
  src/rpc_threeparty_capnp.f90
  src/capnp_rpc.F90
  src/capnp_schema.f90
  src/capnp_dynamic.f90
  src/capnp_codec.f90
  src/capnp_text_i32.f90
  src/capnp_text.f90
  src/capnp_json_i32.f90
  src/capnp_json.f90
  src/stream_capnp.f90
)

if(CAPNP_FORTRAN_BUILD_SHARED)
  add_library(capnp_fortran SHARED ${CAPNP_FORTRAN_SOURCES})
else()
  add_library(capnp_fortran STATIC ${CAPNP_FORTRAN_SOURCES})
endif()
add_library(capnp_fortran::capnp_fortran ALIAS capnp_fortran)

set(_capnp_fortran_mod_dir "${CMAKE_CURRENT_BINARY_DIR}/fortran_mods")
set_target_properties(capnp_fortran PROPERTIES
  OUTPUT_NAME capnp_fortran
  VERSION ${PROJECT_VERSION}
  SOVERSION ${PROJECT_VERSION_MAJOR}
  Fortran_MODULE_DIRECTORY "${_capnp_fortran_mod_dir}"
  POSITION_INDEPENDENT_CODE ON
  EXPORT_NAME capnp_fortran
)

target_include_directories(capnp_fortran
  PUBLIC
    $<BUILD_INTERFACE:${_capnp_fortran_mod_dir}>
    $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}/capnp_fortran>
)

# Free-form F2018. gfortran accepts -ffree-line-length-none.
# LLVM flang rejects that flag, so only GNU receives it.
# LFortran reports an unknown compiler id, so match its executable name.
get_filename_component(_capnp_fortran_fc "${CMAKE_Fortran_COMPILER}" NAME)
set(_capnp_fortran_flags "")
if(_capnp_fortran_fc MATCHES "lfortran")
  # LFortran writes module files into fortran_mods through CMAKE_Fortran_MODDIR_FLAG.
  file(MAKE_DIRECTORY "${_capnp_fortran_mod_dir}")
  set(_capnp_fortran_flags
    --separate-compilation
    --cpp
    --realloc-lhs-arrays)
elseif(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  set(_capnp_fortran_flags -std=f2018 -ffree-line-length-none)
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "LLVMFlang|Flang")
  set(_capnp_fortran_flags -std=f2018)
endif()
foreach(_capnp_flag IN LISTS _capnp_fortran_flags)
  target_compile_options(capnp_fortran PRIVATE
    $<$<COMPILE_LANGUAGE:Fortran>:${_capnp_flag}>)
endforeach()

if(CAPNP_FORTRAN_BUILD_PLUGIN)
  enable_language(C)
  add_executable(capnpc-fortran
    app/cmdline.c
    app/capnpc_emit.f90
    app/main.f90
  )
  add_executable(capnpf
    app/cmdline.c
    app/os_errno.c
    app/os_errno.f90
    app/capnpf.f90
  )
  target_link_libraries(capnpc-fortran PRIVATE capnp_fortran::capnp_fortran)
  target_link_libraries(capnpf PRIVATE capnp_fortran::capnp_fortran)
  set_target_properties(capnpc-fortran capnpf PROPERTIES
    Fortran_MODULE_DIRECTORY "${_capnp_fortran_mod_dir}"
  )
  if(_capnp_fortran_fc MATCHES "lfortran")
    # LFortran does not produce a PIE binary, so CMake's install-time
    # relink looks for a CMakeRelink output that was never written.
    # Linking with the install rpath lets cmake --install copy the
    # executable and the module files.
    set_target_properties(capnpc-fortran capnpf PROPERTIES
      BUILD_WITH_INSTALL_RPATH TRUE)
  endif()
  foreach(_capnp_flag IN LISTS _capnp_fortran_flags)
    target_compile_options(capnpc-fortran PRIVATE
      $<$<COMPILE_LANGUAGE:Fortran>:${_capnp_flag}>)
    target_compile_options(capnpf PRIVATE
      $<$<COMPILE_LANGUAGE:Fortran>:${_capnp_flag}>)
  endforeach()
endif()

if(CAPNP_FORTRAN_INSTALL)
  install(TARGETS capnp_fortran
    EXPORT capnp_fortranTargets
    ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
    LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
    RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
  )
  if(CAPNP_FORTRAN_BUILD_PLUGIN)
    install(TARGETS capnpc-fortran capnpf
      EXPORT capnp_fortranTargets
      RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
    )
  endif()
  install(DIRECTORY "${_capnp_fortran_mod_dir}/"
    DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}/capnp_fortran
    FILES_MATCHING PATTERN "*.mod"
  )

  install(EXPORT capnp_fortranTargets
    FILE capnp_fortranTargets.cmake
    NAMESPACE capnp_fortran::
    DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/capnp_fortran
  )

  configure_package_config_file(
    "${CMAKE_CURRENT_SOURCE_DIR}/cmake/capnp_fortranConfig.cmake.in"
    "${CMAKE_CURRENT_BINARY_DIR}/capnp_fortranConfig.cmake"
    INSTALL_DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/capnp_fortran
  )
  write_basic_package_version_file(
    "${CMAKE_CURRENT_BINARY_DIR}/capnp_fortranConfigVersion.cmake"
    VERSION ${PROJECT_VERSION}
    COMPATIBILITY SameMajorVersion
  )
  install(FILES
    "${CMAKE_CURRENT_BINARY_DIR}/capnp_fortranConfig.cmake"
    "${CMAKE_CURRENT_BINARY_DIR}/capnp_fortranConfigVersion.cmake"
    DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/capnp_fortran
  )

  # pkg-config, for build systems that do not speak CMake. Cflags points at
  # the .mod directory, which is what a Fortran consumer needs on the
  # compile line; meson's pkg.generate writes the same file.
  set(prefix "${CMAKE_INSTALL_PREFIX}")
  set(exec_prefix "\${prefix}")
  if(IS_ABSOLUTE "${CMAKE_INSTALL_LIBDIR}")
    set(libdir "${CMAKE_INSTALL_LIBDIR}")
  else()
    set(libdir "\${prefix}/${CMAKE_INSTALL_LIBDIR}")
  endif()
  if(IS_ABSOLUTE "${CMAKE_INSTALL_BINDIR}")
    set(bindir "${CMAKE_INSTALL_BINDIR}")
  else()
    set(bindir "\${prefix}/${CMAKE_INSTALL_BINDIR}")
  endif()
  if(IS_ABSOLUTE "${CMAKE_INSTALL_INCLUDEDIR}")
    set(includedir "${CMAKE_INSTALL_INCLUDEDIR}")
  else()
    set(includedir "\${prefix}/${CMAKE_INSTALL_INCLUDEDIR}")
  endif()
  configure_file(
    "${CMAKE_CURRENT_SOURCE_DIR}/capnp-fortran.pc.in"
    "${CMAKE_CURRENT_BINARY_DIR}/capnp-fortran.pc"
    @ONLY
  )
  install(FILES "${CMAKE_CURRENT_BINARY_DIR}/capnp-fortran.pc"
    DESTINATION ${CMAKE_INSTALL_LIBDIR}/pkgconfig
  )
endif()
