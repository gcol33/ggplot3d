# ggplot3d 0.1.1

* The package installs with clang 23 and libc++ 23: the bundled Clipper2
  sources include the standard headers for the names they use.
* Native routines are registered with forced symbols.
* `view3dProxy()` steers a rendered `view_3d()` viewer from a Shiny server:
  `view3d_camera()`, `view3d_select()`, `view3d_play()`, `view3d_pause()`
  and `view3d_frame()` change the camera, the selection and the camera path
  without rebuilding the plot.
* `stat_surface_3d()` returns one row per grid point for `method = "grid"`
  surfaces, and a continuous fill scale of such a surface trains on the
  point values: its range reaches the data's extremes instead of the range
  of the face means.
* Building a plot and preparing `view_3d()` output are faster for large
  surfaces: packet assembly, validation, scale mapping and the viewer
  encodings run in native code, and the viewer payload is smaller.
* `read_mesh_3d()` and `read_points_3d()` scale 8- and 16-bit PLY colour
  channels by the range of their type. A file whose byte channels never
  exceed 1 was read as unit-range colours before.
* `mesh_3d()` with no vertices or faces, a binary STL with zero triangles
  and a PLY with zero vertices stop with a message that names the empty
  mesh.
* Surface, contour, isosurface, slice and hull layers used without
  `coord_3d()` stop with "3D layers require coord_3d()." like the other 3D
  layers.
* `stat_ridgeline_3d()` drops a group with fewer than two observations with
  a warning; before, the whole panel lost its ridges.
* `stat_bin_2d_3d()` and `stat_bin_hex_3d()` count a missing weight as zero;
  before, one missing weight dropped the layer.
* A field without levels inside its range asks for `levels`, and
  `stat_isofunction_3d(render = "trace")` accepts `position_identity()`.
* Dimension brackets and `geom_edge_3d(shape = "tube")` accept `arrow.fill`
  when `arrow` is not given.

# ggplot3d 0.1.0

* Initial CRAN release.
* `coord_3d()` adds a third position scale (`scale_z_continuous()` and
  relatives) and a camera to ggplot2. Plain ggplot2 layers such as
  `geom_point()` and `geom_path()` work inside it.
* Every panel is one scene: points, paths, surfaces, solids, text and the
  panel box are sorted together with exact visibility, so layers intersect
  and occlude each other correctly. Output is vector (grid) or raster
  through `backend_3d()`.
* Layers for points, paths, surfaces, meshes, solids, volumes, voxels,
  rasters, simple features, intervals, labels and annotations, with
  statistics for density, smoothing, hulls, isosurfaces, binning,
  streamlines and parametric and implicit surfaces.
* Lighting and materials (`light_3d()`, `material_3d()`), shadows, depth
  cues, clipping planes, edges and outlines.
* Faceting by slices and views, curvilinear frames (cylindrical, spherical,
  globe, simplex, hyperbolic), animation (`animate_3d()`, camera paths),
  an interactive viewer (`view_3d()`) and export to mesh and vector formats
  (`export_3d()`).
* Mesh tools: reading, normals, smoothing, subdivision, decimation,
  remeshing, curvature and geodesics.
