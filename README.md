
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# ggplot3d <img src="man/figures/logo.svg" align="right" height="139" alt="ggplot3d logo" />

*three-dimensional plots with ggplot2*

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/ggplot3d)](https://CRAN.R-project.org/package=ggplot3d)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/grand-total/ggplot3d)](https://cran.r-project.org/package=ggplot3d)
[![Monthly
downloads](https://cranlogs.r-pkg.org/badges/ggplot3d)](https://cran.r-project.org/package=ggplot3d)
[![R-CMD-check](https://github.com/gcol33/ggplot3d/actions/workflows/R-CMD-check.yml/badge.svg)](https://github.com/gcol33/ggplot3d/actions/workflows/R-CMD-check.yml)
[![Codecov test
coverage](https://codecov.io/gh/gcol33/ggplot3d/graph/badge.svg)](https://app.codecov.io/gh/gcol33/ggplot3d)
[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

<p align="center">

<img src="man/figures/ggplot3d-hero.svg" alt="Height bands of the Maunga Whau volcano every 10 metres, from blue at 90 metres through beige to red at 200 metres, drawn as a flat ggplot2 contour map on the left and, with coord_3d(), draped over the shaded volcano surface on the right." width="100%">
</p>

ggplot3d draws three-dimensional points, paths, surfaces and solids with
[ggplot2](https://ggplot2.tidyverse.org/).

The package extends ggplot2’s grammar of graphics with a z position
scale and a camera. Each panel combines its layers into a scene, the
collection of geometry used to determine which parts are visible. You
can map variables to position, colour and fill, choose a view, and save
the plot with `ggsave()`.

ggplot3d supports:

- Surfaces with observations, contours and fitted values.
- Columns, extruded polygons and indexed meshes.
- Continuous, discrete and date/time z scales, including transformations
  and facets.
- Vector drawing and raster rendering from the same scene geometry.

[How overlapping geometry is
drawn](https://gillescolling.com/ggplot3d/articles/visibility.html)
explains how overlapping geometry is ordered and split.

## Installation

The development version compiles C++17 code. Install build tools for
your operating system:

| Operating system | Build tools |
|----|----|
| Windows | [Rtools](https://cran.r-project.org/bin/windows/Rtools/) matching your R version |
| macOS | Run `xcode-select --install` in Terminal |
| Debian / Ubuntu | Install `r-base-dev` |

Check that R can find the compiler:

``` r
pkgbuild::has_build_tools(debug = TRUE)
```

Install the development package:

``` r
# install.packages("pak")
pak::pak("gcol33/ggplot3d")
```

## Usage

1.  Map three position columns with `aes()`.
2.  Add a three-dimensional layer and `coord_3d()`.

The data below contain a regular grid of x and y positions and a height
z. A surface connects neighbouring grid positions. The point layer marks
selected positions above and below that surface.

``` r
library(ggplot2)
library(ggplot3d)

surface <- expand.grid(x = seq(-2, 2, length.out = 15),
                       y = seq(-2, 2, length.out = 15))
surface$z <- with(surface, exp(-(x^2 + y^2) / 2))
observations <- surface[c(49, 73, 97, 121, 145, 169), ]
observations$z <- observations$z + c(0.3, -0.3, 0.3, -0.3, 0.3, -0.3)

ggplot(surface, aes(x, y, z = z)) +
  geom_surface_3d(fill = "#2E6F9E") +
  geom_point_3d(data = observations, colour = "#B5342B", size = 3) +
  coord_3d()
```

<img src="man/figures/README-surface-points-1.svg" alt="A curved blue surface with red observations above and below it, partially hidden by the surface." width="100%" />

The result is a ggplot object. Layer geometry is depth-sorted together
within the panel, including where the surface covers a point.

## Intersecting surfaces

Each surface has its own data and fill. Their intersection determines
which pieces are visible from the chosen camera.

``` r
first <- surface
first$z <- with(first, 0.6 * x)
second <- surface
second$z <- with(second, -0.6 * x + 0.2 * y)

ggplot(first, aes(x, y, z = z)) +
  geom_surface_3d(fill = "#2E6F9E") +
  geom_surface_3d(data = second, fill = "#9E5E0F") +
  coord_3d(azimuth = -45, elevation = 60)
```

<img src="man/figures/README-intersections-1.svg" alt="Blue and orange sloping surfaces intersect along their middle." width="100%" />

## Columns

Map z to the top of each column. The default baseline is zero; `zmin`
supplies a baseline from the data.

``` r
columns <- expand.grid(x = 1:3, y = 1:3)
columns$z <- c(2, 4, 3, 5, 2, 4, 3, 6, 2)

ggplot(columns, aes(x, y, z = z)) +
  geom_col_3d(fill = "#2E6F9E", width = 0.65, depth = 0.65) +
  coord_3d()
```

<img src="man/figures/README-columns-1.svg" alt="Nine blue columns on a three-by-three grid with different heights." width="100%" />

## Raster output

A raster backend draws the scene into pixels at the requested
resolution. It is useful for dense geometry and fixed-size images. Set
it inside the coordinate system.

``` r
raster_plot <- ggplot(surface, aes(x, y, z = z)) +
  geom_surface_3d(fill = "#2E6F9E") +
  geom_point_3d(data = observations, colour = "#B5342B", size = 3) +
  coord_3d(backend = backend_3d("raster", dpi = 144, antialias = 2))
raster_plot
```

<img src="man/figures/README-raster-1.svg" alt="A raster rendering of the curved blue surface and red observations." width="100%" />

``` r
ggsave("surface.png", raster_plot, width = 5, height = 4.5, dpi = 144)
```

## Documentation

Start with [Get
started](https://gillescolling.com/ggplot3d/articles/ggplot3d.html) to
create and save a plot.

The [article
index](https://gillescolling.com/ggplot3d/articles/index.html) groups
guides by building plots, data types, appearance, output and sharing,
scientific examples, mathematical examples, and internals and
extensions.

- [Preparing data for 3D
  layers](https://gillescolling.com/ggplot3d/articles/data-preparation.html):
  coordinate tables, joins, grouped paths and matrix grids.
- [Scaling heights and facet
  ranges](https://gillescolling.com/ggplot3d/articles/z-scale.html):
  transformations, categories, limits and facets.
- [Choosing layers for observations and
  grids](https://gillescolling.com/ggplot3d/articles/layers.html):
  points, paths, gridded surfaces, columns, distributions and intervals.
- [Building surfaces and
  solids](https://gillescolling.com/ggplot3d/articles/surfaces-solids.html):
  meshes, fitted and level surfaces, hulls, solid glyphs and sweeps.
- [Choosing camera
  views](https://gillescolling.com/ggplot3d/articles/camera.html): view
  angles, projections and plot bounds.
- [Positioning groups and
  observations](https://gillescolling.com/ggplot3d/articles/positions.html):
  jitter, dodge, stack and align labels.
- [Styling axes, legends and
  panes](https://gillescolling.com/ggplot3d/articles/guides-themes.html):
  labels, colourbars and panel styling.
- [Displaying intervals and
  summaries](https://gillescolling.com/ggplot3d/articles/intervals.html):
  supplied bounds and grouped summaries.
- [Slicing fields and point
  densities](https://gillescolling.com/ggplot3d/articles/field-slices.html):
  axis-aligned and oblique sections, contours and density bandwidths.
- [Choosing rendering and image
  formats](https://gillescolling.com/ggplot3d/articles/backends.html):
  vector, raster and hybrid rendering, including PDF output.
- [Lighting and styling
  surfaces](https://gillescolling.com/ggplot3d/articles/lighting.html):
  light presets, materials and shaded legends.
- [Animating cameras and
  data](https://gillescolling.com/ggplot3d/articles/motion.html): camera
  paths and changing data.
- [How overlapping geometry is
  drawn](https://gillescolling.com/ggplot3d/articles/visibility.html):
  how the scene resolves overlapping geometry.

Function help is available in R, for example `?coord_3d` and
`?geom_surface_3d`.

## Getting help

Send questions and bug reports to [GitHub
issues](https://github.com/gcol33/ggplot3d/issues). Include a small
reproducible example, the rendering backend, and `sessionInfo()`.

## Contributing

See [Contributing](https://github.com/gcol33/ggplot3d/blob/main/CONTRIBUTING.md) for development setup and
documentation checks.

## Support

I’m a PhD student who builds R packages in my free time because I
believe good tools should be free and open. I started these projects for
my own work and figured others might find them useful too.

If this package saved you some time, buying me a coffee is a nice way to
say thanks. It helps with my coffee addiction.

[![Buy Me A
Coffee](https://img.shields.io/badge/-Buy%20me%20a%20coffee-FFDD00?logo=buymeacoffee&logoColor=black)](https://buymeacoffee.com/gcol33)

## Acknowledgements

ggplot3d builds on ggplot2’s grammar, scales and extension classes, and
R’s grid graphics system.

## License

MIT, see [LICENSE.md](https://github.com/gcol33/ggplot3d/blob/main/LICENSE.md).

## Citation

To cite ggplot3d in publications, use:

``` text
Colling G (2026). _ggplot3d: 3D Plots in the Grammar of Graphics_. R
package version 0.0.0.9000, <https://github.com/gcol33/ggplot3d>.
```

BibTeX:

``` bibtex
@Manual{,
  title = {ggplot3d: 3D Plots in the Grammar of Graphics},
  author = {Gilles Colling},
  year = {2026},
  note = {R package version 0.0.0.9000},
  url = {https://github.com/gcol33/ggplot3d},
}
```

Download the citation as
[BibTeX](https://gillescolling.com/ggplot3d/ggplot3d.bib) or
[RIS](https://gillescolling.com/ggplot3d/ggplot3d.ris).
