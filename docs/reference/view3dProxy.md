# Change a rendered viewer from the Shiny server

`view3dProxy()` addresses a
[`view3dOutput()`](https://gillescolling.com/ggplot3d/reference/view_3d-shiny.md)
that is already on the page, so the server can turn its camera, change
its selection or move along its camera path without building and sending
the plot again. The verbs return the proxy, so calls chain with `|>`.
Messages sent before the widget has rendered wait until it has.

## Usage

``` r
view3dProxy(outputId, session = shiny::getDefaultReactiveDomain())

view3d_camera(proxy, ..., panel = NULL)

view3d_select(proxy, keys)

view3d_play(proxy)

view3d_pause(proxy)

view3d_frame(proxy, frame)
```

## Arguments

- outputId:

  Output identifier of the viewer, as given to
  [`view3dOutput()`](https://gillescolling.com/ggplot3d/reference/view_3d-shiny.md);
  inside a module, the identifier without the namespace.

- session:

  Shiny session; in a module, its session namespaces `outputId`.

- proxy:

  A proxy from `view3dProxy()`.

- ...:

  Camera arguments of
  [`coord_3d()`](https://gillescolling.com/ggplot3d/reference/coord_3d.md)
  (`projection`, `azimuth`, `elevation`, `roll`, `distance`, `fov`,
  `zoom`, `target`, `oblique`, `up`), or one list of them such as
  [`camera_3d()`](https://gillescolling.com/ggplot3d/reference/camera_3d.md)
  returns.

- panel:

  Panel index in layout order, or `NULL` for every panel.

- keys:

  Character vector of row keys; empty clears the selection.

- frame:

  Frame of the camera path, from 1.

## Value

`view3dProxy()` returns a `ggplot3d_view_proxy`; the verbs return it
invisibly.

## Details

`view3d_camera()` takes the camera arguments of
[`coord_3d()`](https://gillescolling.com/ggplot3d/reference/coord_3d.md),
or a list from
[`camera_3d()`](https://gillescolling.com/ggplot3d/reference/camera_3d.md),
and changes only the ones it is given; `oblique` and an oblique
`projection` set the depth shear as in
[`coord_3d()`](https://gillescolling.com/ggplot3d/reference/coord_3d.md).
The viewer reports the new camera in `input$<outputId>_camera`.
`view3d_select()` replaces the selection with the rows of `keys` (the
`data_id` aesthetic, the key of a shared data object, or
`"<layer>:<row>"`) and reports it in `input$<outputId>_selected`.
`view3d_play()`, `view3d_pause()` and `view3d_frame()` control the
camera path given to
[`view_3d()`](https://gillescolling.com/ggplot3d/reference/view_3d.md);
frames count from 1.

## Examples

``` r
if (requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("htmlwidgets", quietly = TRUE)) {
  ui <- shiny::fluidPage(
    shiny::sliderInput("azimuth", "Azimuth", -180, 180, -60),
    shiny::actionButton("top", "Top view"),
    view3dOutput("scene"))
  server <- function(input, output, session) {
    output$scene <- renderView3d({
      p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp)) +
        geom_point_3d() + coord_3d()
      view_3d(p, panel = 1)
    })
    shiny::observeEvent(input$azimuth, view3d_camera(view3dProxy("scene"), azimuth = input$azimuth))
    shiny::observeEvent(input$top, view3d_camera(view3dProxy("scene"), camera_3d("top")))
  }
  app <- shiny::shinyApp(ui, server)
}
```
