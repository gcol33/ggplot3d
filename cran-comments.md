## Resubmission

This tarball replaces ggplot3d 0.1.0 uploaded on 2026-11-18, which is still in
the incoming queue and has not been reviewed, and my replacement of it from
earlier today (2026-11-28), which cut some axis labels when `clip = "off"`.
The version stays 0.1.0 because the package is not yet on CRAN. Since the
first upload I fixed two rendering bugs:

* Paths on the globe frame were split into too few pieces when the great
  circle ran toward the viewer, so a route could be drawn inside the sphere.
  The subdivision now bounds the error in depth as well as on the page.
* Text labels could lie on top of the lines and points they name. Labels now
  move to the nearest free place around their anchor (argument `clear`).

## New submission

This is the first CRAN release of ggplot3d.

## Test environments

* local Windows 11, R 4.6.1
* win-builder, R-devel
* GitHub Actions: ubuntu-latest (R-devel, release, oldrel-1), windows-latest
  (release), macos-latest (release)

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

On Linux the check may also report the installed size. The compiled scene
engine includes the bundled Manifold (Apache License 2.0) and Clipper2 (Boost
Software License 1.0) geometry libraries, which make up most of the `libs`
directory. Their authors are listed in `Authors@R` and their notices in
`inst/COPYRIGHTS`.

## Notes for the reviewer

* Examples, tests and vignettes write only to `tempdir()`.
* The scene compiler and raster backend use at most 2 threads when
  `_R_CHECK_LIMIT_CORES_` is set (option `ggplot3d.threads`).
