# Grid surfaces as vertex rows

## Measured starting point (2026-12-07, commit a6ae612)

A 1000 x 1000 grid surface (2e6 triangles) through `view_3d()`:

- build about 14 s (rgl `surface3d()` + `rglwidget()` about 1 s), host under ambient load;
- profile: ggplot2 build 3.2 s (stat 1.1 s, scale mapping 1.15 s, training 0.4 s), surface emitter 3.7 s, viewer packet 3.2 s, the rest gtable and layout;
- `StatSurface3D` emits one row per triangle corner: about 6e6 rows for about 1e6 grid points.

Estimated (not measured) gain of vertex rows: 4 to 5 s of the build, from the row-proportional stages.

## What reads the corner rows today

- `face_fill_samples_3d()` (`R/binned-faces.R`): under flat shading the `fill` column holds the face mean on every corner, `.vertex_fill` the vertex value, `.face_fill` a copy of the mean.
- `band_train_df_3d()` / `band_map_df_3d()`: binned and stepped fill scales train on `.vertex_fill`; `.band_fill` carries the inverse-mapped vertex value.
- `band_split_primitives_3d()` in `packet_from_primitives_3d()`: splits faces at bin edges from per-corner `.band_*` values.
- Smooth shading (`smooth_corners_3d()`), texture coordinates (`texture_corners_3d()`), `check_face_materials_3d()`, `surface_normals_3d()` + lattice columns.
- The mesh stats that share `face_fill_samples_3d()` and the `.face`/`.corner`/`.vertex` layout (isosurface, smooth, parametric, raster, reconstruct, sweep, volumes). The meshes article and the mesh-processing examples read that layout through `layer_data()` of `stat_isosurface_3d()`.

## Plan

1. `method = "grid"` only: the stat emits the grid points used by at least one triangle, one row each, with a stable `.vertex` id per group and, per row, the two triangles of the cell it starts as vertex ids (NA when the cell has none). Delaunay surfaces and the mesh stats keep corner rows.
2. One place computes per face from vertex values: the flat face fill (mean of the corners' numeric fill, mapped through the trained fill scale), the band split values, and `z_mean`. A numeric fill per vertex survives mapping through a copy taken after `map_statistic` (a hook in `adapt_layer_3d()`), and the trained fill scale reaches the emitter through the layer params after the build.
3. Scale training: continuous gradient fills train on vertex values, as binned and stepped fills already do. This is the one visible change: the legend range reaches the data's extremes instead of the face means'. Name it in NEWS.
4. Reference before the change: PNGs of flat, smooth, binned, stepped and textured grid surfaces, each with and without `max_edge` and missing z. After: identical except where a continuous gradient's range moved; check those by recomputing the colours from the new range.
5. Time the 2e6 build with `bench/viewer-bench.R` and the profile script, alternating with rgl on the same host.
