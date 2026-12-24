#' Change a rendered viewer from the Shiny server
#'
#' `view3dProxy()` addresses a [view3dOutput()] that is already on the page,
#' so the server can turn its camera, change its selection or move along its
#' camera path without building and sending the plot again. The verbs return
#' the proxy, so calls chain with `|>`. Messages sent before the widget has
#' rendered are queued until it has.
#'
#' `view3d_camera()` takes the camera arguments of [coord_3d()], or a list
#' from [camera_3d()], and changes only the ones it is given; `oblique` and an
#' oblique `projection` set the depth shear as in [coord_3d()]. The viewer
#' reports the new camera in `input$<outputId>_camera`.
#' `view3d_select()` replaces the selection with the rows of `keys` (the
#' `data_id` aesthetic, the key of a shared data object, or `"<layer>:<row>"`)
#' and reports it in `input$<outputId>_selected`.
#' `view3d_play()`, `view3d_pause()` and `view3d_frame()` control the camera
#' path given to [view_3d()]; frames count from 1.
#'
#' @param outputId Output identifier of the viewer, as given to
#'   [view3dOutput()]; inside a module, the identifier without the namespace.
#' @param session Shiny session; in a module, its session namespaces
#'   `outputId`.
#' @param proxy A proxy from `view3dProxy()`.
#' @param ... Camera arguments of [coord_3d()] (`projection`, `azimuth`,
#'   `elevation`, `roll`, `distance`, `fov`, `zoom`, `target`, `oblique`,
#'   `up`), or one list of them such as [camera_3d()] returns.
#' @param panel Panel index in layout order, or `NULL` for every panel.
#' @param keys Character vector of row keys; empty clears the selection.
#' @param frame Frame of the camera path, from 1.
#' @return `view3dProxy()` returns a `ggplot3d_view_proxy`; the verbs return
#'   it invisibly.
#' @examples
#' if (requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("htmlwidgets", quietly = TRUE)) {
#'   ui <- shiny::fluidPage(
#'     shiny::sliderInput("azimuth", "Azimuth", -180, 180, -60),
#'     shiny::actionButton("top", "Top view"),
#'     view3dOutput("scene"))
#'   server <- function(input, output, session) {
#'     output$scene <- renderView3d({
#'       p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp)) +
#'         geom_point_3d() + coord_3d()
#'       view_3d(p, panel = 1)
#'     })
#'     shiny::observeEvent(input$azimuth, view3d_camera(view3dProxy("scene"), azimuth = input$azimuth))
#'     shiny::observeEvent(input$top, view3d_camera(view3dProxy("scene"), camera_3d("top")))
#'   }
#'   app <- shiny::shinyApp(ui, server)
#' }
#' @export
view3dProxy <- function(outputId, session = shiny::getDefaultReactiveDomain()) {
  scene_assert(is.character(outputId) && length(outputId) == 1L && !is.na(outputId) && nzchar(outputId),
    "outputId must be one output identifier")
  scene_assert(!is.null(session) && is.function(session$ns) && is.function(session$sendCustomMessage),
    "view3dProxy() needs a Shiny session")
  structure(list(id = session$ns(outputId), session = session), class = "ggplot3d_view_proxy")
}

#' @export
print.ggplot3d_view_proxy <- function(x, ...) {
  cat("<view3dProxy for output '", x$id, "'>\n", sep = "")
  invisible(x)
}

#' @rdname view3dProxy
#' @export
view3d_camera <- function(proxy, ..., panel = NULL) {
  values <- list(...)
  if (length(values) == 1L && is.null(names(values)) && is.list(values[[1L]])) values <- values[[1L]]
  names <- names(values)
  scene_assert(length(values) > 0L && !is.null(names) && all(nzchar(names)) && !anyDuplicated(names),
    "view3d_camera() needs named camera arguments")
  unknown <- setdiff(names, view_proxy_camera_names_3d)
  scene_assert(!length(unknown), paste0("view3d_camera() does not set ", paste(unknown, collapse = ", "),
    "; it sets ", paste(view_proxy_camera_names_3d, collapse = ", ")))
  camera <- unclass(resolve_camera_values_3d(values)[[1L]])
  fields <- unique(unlist(view_proxy_camera_fields_3d[names], use.names = FALSE))
  out <- camera[fields]
  if ("distance" %in% fields && !is.finite(out$distance)) out["distance"] <- list(NULL)
  view_proxy_send_3d(proxy, "camera", list(values = out, panel = view_proxy_panel_3d(panel)))
}

#' @rdname view3dProxy
#' @export
view3d_select <- function(proxy, keys) {
  scene_assert(is.atomic(keys) && !anyNA(keys), "keys must be a vector of row keys")
  view_proxy_send_3d(proxy, "select", list(keys = I(as.character(keys))))
}

#' @rdname view3dProxy
#' @export
view3d_play <- function(proxy) view_proxy_send_3d(proxy, "play", list())

#' @rdname view3dProxy
#' @export
view3d_pause <- function(proxy) view_proxy_send_3d(proxy, "pause", list())

#' @rdname view3dProxy
#' @export
view3d_frame <- function(proxy, frame) {
  scene_assert(is.numeric(frame) && length(frame) == 1L && is.finite(frame) && frame >= 1 && frame == trunc(frame),
    "frame must be a positive integer")
  view_proxy_send_3d(proxy, "frame", list(frame = as.integer(frame) - 1L))
}

# Camera arguments the proxy sets, and the viewer camera fields each changes.
view_proxy_camera_fields_3d <- list(projection = c("projection", "shear"), azimuth = "azimuth",
  elevation = "elevation", roll = "roll", distance = "distance", fov = "fov", zoom = "zoom",
  target = "target", oblique = c("projection", "shear"), up = "up")
view_proxy_camera_names_3d <- names(view_proxy_camera_fields_3d)

view_proxy_panel_3d <- function(panel) {
  scene_assert(is.null(panel) || (is.numeric(panel) && length(panel) == 1L && is.finite(panel) &&
    panel >= 1 && panel == trunc(panel)), "panel must be a positive integer or NULL")
  if (is.null(panel)) NULL else as.integer(panel)
}

view_proxy_send_3d <- function(proxy, method, args) {
  scene_assert(inherits(proxy, "ggplot3d_view_proxy"), "proxy must come from view3dProxy()")
  proxy$session$sendCustomMessage("ggplot3d-proxy", list(id = proxy$id, method = method, args = args))
  invisible(proxy)
}
