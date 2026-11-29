The bare-compiler test build stops before compiling when `test/tester.f90`
uses a test module that is not in its source list. That list now includes
the callback and membrane suites.
