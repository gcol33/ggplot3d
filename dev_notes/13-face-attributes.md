# Face attributes in the faces table

## Problem

A face's flat normal (`normal_x/y/z`), its fill and, for `alpha_mode =
"surface"`, its sheet live in the R-side `styles` table. `styles_3d()` groups
rows by every style column, so a surface whose faces each have their own
normal or fill gets one style row per face: the 1000 x 1000 grid surface
(2e6 triangles) carries `style_count` 2,000,000 with 17 columns.

Measured 2026-12-08 (`view_3d()` of that surface, `fill = z`, wrappers around
each function, total 10.4 s with wrapper overhead):

| part | s |
|---|---|
| `styles_3d()` (grouping 2e6 rows by 17 columns, normals) | 0.90 |
| `view_material_table_3d()` + `view_style_columns_3d()` | 1.11 |
| `unit_rows_3d()` (face normals, mostly) | 0.59 |
| `validate_scene_packet()` (all calls; part is the style table) | 1.08 |
| `merge_scene_packets()` (remaps style ids) | 0.57 |
| `packet_from_primitives_3d()` total | 2.66 |
| ggplot2's build (stat, scales) | about 1.8 |

## Design

Per-face quantities become optional columns of the `faces` table, the one
place they live; `styles` keeps only what faces share (material, alpha mode,
shade flag, hatch, texture, colour of strokes):

| table | column | type | meaning |
|---|---|---|---|
| faces (optional) | normal_x, normal_y, normal_z | dbl | Flat face normal in normalised panel coordinates, or NA |
| faces (optional) | red, green, blue, alpha | dbl | Face fill channels in [0, 1], sRGB encoded as corner colours are, or NA (unfilled) |
| faces (optional) | sheet | int | Sheet of `alpha_mode = "surface"` |

Rules:
- One representation: a face's normal, fill and sheet are read from the faces
  table everywhere (emitters write them, backends and exports read them).
  `styles` no longer carries `normal_*`, `sheet` or the fill of faces. No
  reader falls back to the style columns.
- Corner colours (per-corner, interpolated) stay as they are and take
  precedence over the face fill where present, as they take precedence over
  the style fill today.
- `merge_scene_packets()` concatenates the columns (NA-filled for packets
  without them); `validate_scene_packet()` checks ranges as for corners.
- The C++ reader (`src/scene/contract.h`, `wire.h`) accepts and passes the
  columns where the raster backend and the shading kernel use face fill or
  normal today (find where they read style normals/fill through R).
- The viewer (`inst/htmlwidgets/ggplot3d_view.js`) reads face fill and normal
  from typed face columns; the material table shrinks to the shared styles.
- Bump `schema_version`; update `dev_notes/08-scene-contract.md`,
  `R/scene-contract.R` and `src/scene/contract.h` together.

## Consumers to move

`grep -rln 'normal_x\|"nx", "ny", "nz"\|styles\$fill\|sheet' R/ src/ inst/htmlwidgets/`
lists them: emitters, backend-shading, binned-faces, export-formats, frames
(frame-3d, frame-globe), layers-plane, layers-surface, layers-sweep,
mesh-processing, outline-3d, positions-project, space-3d, space-inside,
stats-common, stats-reconstruct, view-3d, the grid, raster and light backends.

## Acceptance

- Rendered output unchanged: `bench/raster-compare.R` 0 differing fields; grid
  PNGs of the referee scenes and of flat/smooth/binned/textured surfaces
  byte-identical before and after; viewer pixel tests pass.
- Full suite passes.
- `style_count` of the grid surface becomes O(1); `view_3d()` time reported
  before and after.
