# 3D Plots in the Grammar of Graphics

Three-dimensional layers, z position scales and camera controls for
ggplot2. Panel scenes resolve visibility across layers for vector and
raster output. When attaching ggcube or ggrgl together with ggplot3d,
use qualified calls such as
[`ggplot3d::coord_3d()`](https://gillescolling.com/ggplot3d/reference/coord_3d.md)
for names shared by the packages.

## Options

- `ggplot3d.threads`:

  Number of threads the scene compiler and the raster backend use. The
  default `0` uses every logical core; at most 2 are used when
  `_R_CHECK_LIMIT_CORES_` is set. The compiled scene is the same for
  every thread count. Accepts representable nonnegative integers; see
  [`backend_3d()`](https://gillescolling.com/ggplot3d/reference/backend_3d.md).

- `ggplot3d.cache_bytes`:

  Memory, in bytes, kept for recently compiled scenes, so that redrawing
  a plot at the same size and view skips the compiler. Accepts one
  nonnegative number or `Inf`. Defaults to 256 MiB; 0 turns the cache
  off. See
  [`coord_3d()`](https://gillescolling.com/ggplot3d/reference/coord_3d.md).

- `ggplot3d.max.overlaps`:

  Default `max.overlaps` of
  [`geom_text_repel_3d()`](https://gillescolling.com/ggplot3d/reference/geom_label_3d.md)
  and
  [`geom_label_repel_3d()`](https://gillescolling.com/ggplot3d/reference/geom_label_3d.md):
  a label that overlaps more labels and points than this where it starts
  is not drawn. Accepts one nonnegative number or `Inf`. Defaults to 10.

- `ggplot3d.vector_markers`:

  Maximum markers per vector panel: one nonnegative whole number or
  `Inf` for unlimited. Default 50000. See
  [`geom_point_3d()`](https://gillescolling.com/ggplot3d/reference/geom_point_3d.md).

- `ggplot3d.shading_tolerance`:

  One positive finite number for the encoded sRGB tolerance of vector
  shading. Default `2 / 255`. See
  [`geom_surface_3d()`](https://gillescolling.com/ggplot3d/reference/geom_surface_3d.md).

- `ggplot3d.smooth_vector`:

  `"auto"` (default) or `"subdivide"` for smooth faces in vector output.
  See
  [`geom_surface_3d()`](https://gillescolling.com/ggplot3d/reference/geom_surface_3d.md).

- `ggplot3d.smooth_dpi`:

  One positive finite number for the minimum resolution of smooth
  shading images. Default 150. See
  [`geom_surface_3d()`](https://gillescolling.com/ggplot3d/reference/geom_surface_3d.md).

- `ggplot3d.quadric_segments`:

  One representable integer of at least 3 for quadric meshes in exports
  and shadows. Default 32. See
  [`geom_sphere_3d()`](https://gillescolling.com/ggplot3d/reference/geom_sphere_3d.md).

- `ggplot3d.text_scale`:

  One positive finite number. Layout (axis label thinning, axis title
  placement, label repulsion and guide text clearance) reserves this
  many times the measured size of each text, for output whose text is
  later drawn larger than the device measured it, such as an SVG whose
  stylesheet enlarges text on small screens or renders it in a wider
  font. Drawn text and label boxes keep their measured size. Default 1.

## See also

Useful links:

- <https://gillescolling.com/ggplot3d/>

- <https://github.com/gcol33/ggplot3d>

- Report bugs at <https://github.com/gcol33/ggplot3d/issues>

## Author

**Maintainer**: Gilles Colling <gilles.colling051@gmail.com>
([ORCID](https://orcid.org/0000-0003-3070-6066)) \[copyright holder\]

Authors:

- Gilles Colling <gilles.colling051@gmail.com>
  ([ORCID](https://orcid.org/0000-0003-3070-6066)) \[copyright holder\]

Other contributors:

- The Manifold Authors (Bundled Manifold library) \[contributor,
  copyright holder\]

- Angus Johnson (Bundled Clipper2 library) \[contributor, copyright
  holder\]

- Jared Hoberock (Manifold utilities) \[contributor, copyright holder\]

- Nathan Bell (Manifold utilities) \[contributor, copyright holder\]

- Wenzel Jakob (Disjoint-set implementation) \[contributor, copyright
  holder\]

- wi-re (Singular value decomposition) \[contributor, copyright holder\]

- Sun Microsystems, Inc. (Mathematical functions) \[copyright holder\]

- Antti Kuukka (Public-domain quickhull adapted in Manifold)
  \[contributor\]

- Sterling Orsten (Public-domain linalg adapted in Manifold)
  \[contributor\]
