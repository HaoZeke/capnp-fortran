The CMake build passes `-ffree-line-length-none` only to gfortran.
LFortran's CMake build passes `--separate-compilation`, `--cpp` and `--realloc-lhs-arrays`.
LFortran writes the module files into `fortran_mods`, and CMake's module copy reads them there.
The LFortran module-directory flag is set again after `project()`, which replaces it.
`cmake --install` copies the LFortran tools and the module files.
Ninja can configure LFortran because the Fortran preprocess rule is set.
