## Fix requested by CRAN

This version answers the mail of 2026-12-24 (Prof. Ripley), which asks for a
correction before 2027-01-14. ggplot3d 0.1.0 was published on 2026-12-23.

* r-devel-linux-x86_64-fedora-clang, "whether package can be installed":
  ERROR. With libc++ 23 the bundled Clipper2 sources did not compile
  (`no member named 'back_inserter' in namespace 'std'`,
  `no member named 'llabs' in namespace 'std'`). `clipper.core.h` and
  `clipper.engine.cpp` now include the standard headers for the names they
  use (`<iterator>`, `<cstdlib>`, `<exception>`, `<limits>`, `<utility>`).
  I reproduced the errors with clang 23.1.9 and libc++ on Ubuntu; with the
  fix every source file of the package compiles there. The change is listed
  in `inst/VENDORED-PATCHES`.
* r-devel-linux-x86_64-fedora-gcc, "native routine registration": NOTE.
  The package now calls `R_forceSymbols(dll, TRUE)`.

The version also contains the changes made since the 0.1.0 tarball was
uploaded on 2026-11-28; they are listed in `NEWS.md`.

## Test environments

* local Windows 11, R 4.6.1
* win-builder, R-devel: 1 NOTE (days since last update), check time 559 s
* GitHub Actions: ubuntu-latest (R-devel, release, oldrel-1), windows-latest
  (release), macos-latest (release)

## R CMD check results

0 errors | 0 warnings | 1 note

* Days since last update. The update is the correction CRAN asked for.

On Linux the check may also report the installed size. The compiled scene
engine includes the bundled Manifold (Apache License 2.0) and Clipper2 (Boost
Software License 1.0) geometry libraries, which make up most of the `libs`
directory. Their authors are listed in `Authors@R` and their notices in
`inst/COPYRIGHTS`.

## Notes for the reviewer

* Examples, tests and vignettes write only to `tempdir()`.
* The scene compiler and raster backend use at most 2 threads when
  `_R_CHECK_LIMIT_CORES_` is set (option `ggplot3d.threads`).
