## Resubmission

This tarball replaces ggplot3d 0.1.0 uploaded on 2026-11-18, which was in the
incoming queue and had not been reviewed. My first replacement, uploaded
earlier today (2026-11-28), did not pass the incoming pretest on Debian:

* Examples with CPU (user + system) or elapsed time > 5s:
  `annotation_raster_3d` 4.96 s user, 0.076 s system. The example drew two
  textured image planes. It now draws one image on part of a side; the
  two-plane variant is in
  `\donttest{}`.

The version stays 0.1.0 because the package is not yet on CRAN. Since the
first upload I fixed three bugs:

* Paths on the globe frame were split into too few pieces when the great
  circle ran toward the viewer, so a route could be drawn inside the sphere.
  The subdivision now bounds the error in depth as well as on the page.
* Text labels could lie on top of the lines and points they name. Labels now
  move to the nearest free place around their anchor (argument `clear`).
* `export_3d()` failed for globe plots: a parallel drawn from -180 to 180
  degrees ends at its start only up to rounding, and its tube was built open.
  Such paths are now exported as closed tubes.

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
