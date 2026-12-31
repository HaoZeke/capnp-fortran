project(
  'capnp-fortran',
  ['fortran', 'c'],
  version: '0.6.0',
  license: 'MIT',
  default_options: ['warning_level=2', 'c_std=c11'],
)

# The Fortran runtime, compiled from the checked-in generated .f90 sources
# (the .fypp templates are pre-expanded by `pixi run gen`). Meson scans Fortran
# module dependencies, so source order here is irrelevant.
capnp_fsrc = files(
  'src/capnp_kinds.f90',
  'src/capnp_endian.F90',
  'src/capnp_pointer.f90',
  'src/capnp_arena.F90',
  'src/capnp_message.F90',
  'src/capnp_any.f90',
  'src/capnp_packed.f90',
  'src/capnp_union.f90',
  'src/capnp_serialize.f90',
  'src/capnp_stream.f90',
  'src/capnp_canonical.f90',
  'src/capnp.f90',
  'src/capnp_cabi.f90',
  'src/capnp_posix.f90',
  'src/capnp_rpc_transport.f90',
  'src/rpc_capnp.f90',
  'src/rpc_twoparty_capnp.f90',
  'src/rpc_threeparty_capnp.f90',
  'src/capnp_rpc.F90',
  'src/capnp_schema.f90',
  'src/capnp_dynamic.f90',
  'src/capnp_codec.f90',
  'src/capnp_text_i32.f90',
  'src/capnp_text.f90',
  'src/capnp_json_i32.f90',
  'src/capnp_json.f90',
  'src/stream_capnp.f90',
)

capnp_flib = library(
  'capnp_fortran',
  capnp_fsrc,
  'src/capnp_posix_os.c',
  link_language: 'fortran',
  install: true,
)

# A subproject reaches the modules through meson itself; an installed
# package has to carry them, or a consumer cannot `use capnp` at all.
# Meson compiles them into the target's private directory and passes its
# own -J, so copy them at install time rather than redirecting the
# compiler.
meson.add_install_script(
  find_program('python3'),
  meson.current_source_dir() / 'scripts/install-fortran-modules.py',
  get_option('includedir') / 'capnp-fortran',
)

# Consumers reach this through `dependency('capnp-fortran')`, which falls
# back to this subproject via a .wrap. Meson tracks the Fortran module
# directory of a linked target itself, so `use capnp` resolves without the
# consumer naming an include path.
capnp_fortran_dep = declare_dependency(link_with: capnp_flib)
meson.override_dependency('capnp-fortran', capnp_fortran_dep)

# The schema plugin, so `capnp compile -o capnpc-fortran` works from an
# installed package rather than only from a build tree.
capnpc_fortran = executable(
  'capnpc-fortran',
  ['app/cmdline.c', 'app/capnpc_emit.f90', 'app/main.f90'],
  link_with: capnp_flib,
  link_language: 'fortran',
  install: true,
)

capnpf = executable(
  'capnpf',
  ['app/cmdline.c', 'app/os_errno.c', 'app/os_errno.f90', 'app/capnpf.f90'],
  link_with: capnp_flib,
  link_language: 'fortran',
  install: true,
)

pkg = import('pkgconfig')
pkg.generate(
  capnp_flib,
  name: 'capnp-fortran',
  description: 'Native modern-Fortran Cap\'n Proto (wire, packed, canonical, RPC)',
  filebase: 'capnp-fortran',
  url: 'https://capnp-fortran.rgoswami.me',
  extra_cflags: ['-I${includedir}/capnp-fortran'],
)

# c-capnproto reference runtime. It ships autotools/cmake, but the runtime is
# just three .c files plus its headers, so we compile those directly from a
# vendored clone (see interop/README.md).
fs = import('fs')
# third_party/, not subprojects/: meson sandboxes subprojects/ against direct
# file references, and c-capnproto has no meson build of its own.
ccapnp_lib_dir = 'third_party/c-capnproto/lib'
have_ccapnp = fs.is_dir(ccapnp_lib_dir)

if have_ccapnp
  ccapnp_inc = include_directories(ccapnp_lib_dir)
  ccapnp_lib = static_library(
    'ccapnp',
    files(
      ccapnp_lib_dir / 'capn.c',
      ccapnp_lib_dir / 'capn-malloc.c',
      ccapnp_lib_dir / 'capn-stream.c',
    ),
    include_directories: ccapnp_inc,
    # The reference sources predate -Wall/-Wextra hygiene; do not fail on them.
    c_args: ['-w'],
  )
else
  ccapnp_inc = []
  ccapnp_lib = []
  message(
    'c-capnproto sources not found under ' + ccapnp_lib_dir + '; the golden '
    + 'master tests will be skipped. Fetch with `git clone '
    + 'https://github.com/HaoZeke/c-capnproto '
    + 'third_party/c-capnproto`.',
  )
endif

# pkg-config only: an optional dependency that falls through to the CMake
# lookup warns about the toolchain state on hosts where CMake cannot
# probe the compilers, and a consumer building with --fatal-meson-warnings
# then fails on a dependency this project does not need.
cmocka_dep = dependency('cmocka', required: false, method: 'pkg-config')

subdir('interop')
