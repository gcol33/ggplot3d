# Adapt a registered ggplot2 layer to three dimensions

Adapt a registered ggplot2 layer to three dimensions

## Usage

``` r
layer_3d(
  layer,
  mapping = NULL,
  ...,
  occlusion = "depth",
  shade = FALSE,
  hidden = "hide"
)
```

## Arguments

- layer:

  A ggplot2 layer.

- mapping:

  Additional aesthetic mappings.

- ...:

  Fixed aesthetics and rendering parameters, such as `clip_planes`, a
  list of
  [`clip_plane_3d()`](https://gillescolling.com/ggplot3d/reference/clip_plane_3d.md)
  planes that replaces the coordinate system's planes for this layer, or
  `cast_shadow`, `TRUE` or `FALSE`, which puts the layer into or keeps
  it out of the shadows of
  [`shadow_3d()`](https://gillescolling.com/ggplot3d/reference/shadow_3d.md)
  whatever its `casters`. Aesthetic aliases follow
  [`geom_point_3d()`](https://gillescolling.com/ggplot3d/reference/geom_point_3d.md);
  supplying both spellings is an error. Crossbar
  `middle.color`/`middle.colour` and `box.color`/`box.colour` arguments
  retain their explicit pairs.

- occlusion:

  `"depth"` (default) sorts the layer into the scene by depth;
  `"overlay"` draws it over the scene.

- shade:

  Whether to shade faces.

- hidden:

  Strokes behind faces: `"hide"` (default) removes them, `"dashed"`
  draws them dashed and `"show"` draws them solid. Text layers take
  `"hide"` or `"see_through"`, for labels whose anchor is hidden.

## Value

A ggplot2 layer adapted to the 3D scene.

## Examples

``` r
d <- data.frame(x = 1:3, y = c(1, 3, 2), z = c(2, 1, 3))
ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) +
  layer_3d(ggplot2::geom_point(size = 3)) + coord_3d()
```
