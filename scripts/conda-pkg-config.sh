# Sourced by the scripts that build against Cap'n Proto C++.
# pkg-config reads PKG_CONFIG_PATH before its default directories, so the
# active conda or pixi environment comes first and a capnp.pc under /usr
# does not replace the pinned one.
if [[ -n "${CONDA_PREFIX:-}" && -d "$CONDA_PREFIX/lib/pkgconfig" ]]; then
  export PKG_CONFIG_PATH="$CONDA_PREFIX/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
fi
