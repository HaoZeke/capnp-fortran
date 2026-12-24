The CMake build passes `-ffree-line-length-none` only to gfortran.
LFortran's CMake build passes `--separate-compilation`, `--cpp` and `--realloc-lhs-arrays`.
LFortran writes the module files into `fortran_mods`, and CMake's module copy reads them there.
`cmake --install` copies the LFortran tools and the module files.
