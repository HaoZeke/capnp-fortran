# Module-output flag for the Fortran compiler named by the argument.
# gfortran and LFortran take -J. flang records -module-dir.
# Callers pass either spelling into the same directory.
fortran_modflag() {
  local fc base
  fc=${1:-${FC:-gfortran}}
  base=${fc##*/}
  case "$base" in
    flang*|amdflang*) printf '%s\n' -module-dir ;;
    *) printf '%s\n' -J ;;
  esac
}
