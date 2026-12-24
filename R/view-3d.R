#' Explore a plot with orbit controls, tooltips and selection
#'
#' Draw a plot in a WebGL htmlwidget, using its mapped scenes and initial
#' cameras. Drag to orbit, use the wheel or pinch to zoom, and select Camera
#' code to copy the current angles into a coord_3d() call. Arrow keys orbit;
#' + and - zoom. Hovering a primitive shows its tooltip; clicking selects it.
#'
#' Interaction follows [ggiraph](https://davidgohel.github.io/ggiraph/) for
#' aesthetics, [deck.gl](https://deck.gl/docs/api-reference/core/layer) for
#' picking and [crosstalk](https://rstudio.github.io/crosstalk/) for linked
#' selection. Every `_3d` layer accepts two extra aesthetics: `tooltip`, the
#' text shown on hover, and `data_id`, the selection key; rows that share a
#' key are selected together, across layers. Without a `tooltip` mapping, the
#' tooltip lists the mapped aesthetics of the row under the pointer. Without a
#' `data_id`, each row of each layer is its own key, written `"<layer>:<row>"`.
#' Map these aesthetics in [ggplot2::ggplot()] when a layer comes from
#' ggplot2 itself, whose layer constructors do not accept them.
#'
#' The browser stores one interleaved vertex buffer per primitive kind (faces,
#' stroke segments, marker footprints) and identifies the primitive under the
#' pointer from an offscreen id image, by the same `primitive_id` the raster
#' backend returns in its id buffer.
#' @param plot A ggplot with [coord_3d()].
#' @param data Optional crosstalk `SharedData` whose `origData()` the plot
#'   draws, default NULL. Layers that draw these rows take their selection
#'   keys from it, share selections with the other crosstalk widgets of its
#'   group, and hide rows that a crosstalk filter removes.
#' @param width,height Widget dimensions in pixels, default 640 each.
#' @param panel NULL (default) shows the whole plot: every panel is live, and
#'   facet strips, legends, titles and the other parts outside the panels are
#'   embedded as SVG around them (requires svglite). A panel index in layout
#'   order shows that panel alone.
#' @param link Linked cameras, default TRUE: orbiting or zooming one panel
#'   turns every panel by the same amount, keeping their offsets. FALSE moves
#'   the panel under the pointer alone. A group name links the panels and
#'   also links this viewer with the other viewers on the page that have
#'   the same name: an orbit, zoom or reset in one applies to all, azimuth,
#'   elevation and roll changes add and zoom factors multiply, so each viewer
#'   keeps its own view. Linking the panels of a [facet_views_3d()] plot shown
#'   in separate viewers turns the front, top and side views as one object.
#' @param selection `"multiple"` (default) lets shift- or control-click add
#'   and remove keys, `"single"` keeps one key, `"none"` disables selection.
#'   Unselected primitives are dimmed while a selection exists.
#' @param tooltip Default tooltips listing mapped values, default TRUE. A
#'   mapped `tooltip` aesthetic is always shown.
#' @param elementId Optional HTML element identifier, default NULL. In Shiny,
#'   camera changes set the input named `paste0(elementId, "_camera")` and
#'   selections set `paste0(elementId, "_selected")` to the selected keys.
#' @param path A camera path from [camera_path_3d()], [orbit_3d()],
#'   [fly_through_3d()] or [dolly_zoom_3d()], or NULL (default). The viewer
#'   shows a Play button that moves every panel's camera along the path with
#'   the views [animate_3d()] renders; dragging or Reset stops it.
#' @param fps Camera views per second of the sampled path, default 30.
#' @return An htmlwidget of class ggplot3d_view. Its x contains schema_version
#'   (4), frame (the plot size in mm), chrome (the SVG of everything outside
#'   the panels, or NULL), panels, link (whether the panels share camera
#'   moves), link_group (the group name, or NULL), selection settings and
#'   capabilities.
#'   Each panel contains its rectangle in the frame, scene and furniture
#'   (schema-1 geometry whose table columns are base64 little-endian arrays,
#'   with mapped materials, the alpha_mode sheet key of every face, and
#'   quadric rows with their placement after camera pre and its inverse),
#'   axes, bounds, camera, framing, viewport, light,
#'   background, layers (the source rows, keys and tooltips of its
#'   primitives) and, with `path`, the sampled camera views. Geometry is
#'   transferred once; camera interaction and playback run in the browser.
#' @details Requires htmlwidgets and a browser with WebGL 2 and the
#'   `DecompressionStream` API (current Chrome, Edge, Firefox and Safari),
#'   which unpacks the compressed scene columns. Opaque geometry
#'   uses a depth buffer. Transparent geometry uses
#'   weighted blended order-independent transparency in linear light, an
#'   approximation requiring WebGL 2's `EXT_color_buffer_float` extension.
#'   Faces drawn with `alpha_mode = "surface"` contribute to it once per sheet: a
#'   depth pass per sheet keeps only the nearest fragment of each sheet, so a
#'   sheet folding over itself does not darken while other sheets show
#'   through it. Sheets whose screen extents do not overlap share a pass;
#'   past 32 passes, the remaining sheets blend face by face.
#'   Spheres, cylinders and cones are ray cast (Sigg et al. 2006): each
#'   pixel's ray meets the exact surface, which writes its own depth and is
#'   lit at its exact normal; a translucent one contributes to the transparency once
#'   per side.
#'   Strokes and markers widen to their physical size
#'   in the vertex shader, and face lighting uses the same linear-light colour
#'   calculation as static output. Text uses plain browser text drawn over
#'   the scene, hidden only when its anchor is clipped. Furniture and its labels rotate
#'   with the camera. The widget element receives `ggplot3d:camera`,
#'   `ggplot3d:hover` and `ggplot3d:select` events. No external scripts load.
#'
#'   A discrete `tooltip` or `data_id` mapping does not split groups, so paths
#'   and surfaces keep their shape.
#' @examples
#' cars <- data.frame(mtcars, model = rownames(mtcars))
#' p <- ggplot2::ggplot(cars, ggplot2::aes(wt, mpg, z = hp,
#'     colour = factor(cyl), tooltip = model, data_id = model)) +
#'   geom_point_3d(size = 3) + coord_3d() + ggplot2::facet_wrap(~am)
#' \donttest{
#' if (requireNamespace("htmlwidgets", quietly = TRUE) &&
#'     requireNamespace("svglite", quietly = TRUE)) {
#'   view_3d(p, width = 720, height = 400)
#' }
#' if (requireNamespace("htmlwidgets", quietly = TRUE)) {
#'   p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp)) +
#'     geom_point_3d(size = 3) + coord_3d()
#'   views <- p + facet_views_3d(c("front", "isometric"))
#'   front <- view_3d(views, panel = 1, width = 320, height = 320, link = "cars")
#'   iso <- view_3d(views, panel = 2, width = 320, height = 320, link = "cars")
#'   view_3d(p, panel = 1, path = orbit_3d(degrees = 360, duration = 6))
#' }
#' }
#' @export
view_3d <- function(plot, data = NULL, width = 640L, height = 640L, panel = NULL,
                    link = TRUE, selection = c("multiple", "single", "none"),
                    tooltip = TRUE, elementId = NULL, path = NULL, fps = 30) {
  motion_require_3d("htmlwidgets")
  motion_plot_coord_3d(plot)
  plot <- mono_plot_3d(plot)
  motion_dimensions_3d(width, height, 96)
  selection <- match.arg(selection)
  scene_assert(is.null(panel) || (is.numeric(panel) && length(panel) == 1L && is.finite(panel) &&
    panel >= 1 && panel == trunc(panel)), "panel must be a positive integer")
  scene_assert(isTRUE(link) || isFALSE(link) ||
    (is.character(link) && length(link) == 1L && !is.na(link) && nzchar(link)),
    "link must be TRUE, FALSE or one group name")
  scene_assert(isTRUE(tooltip) || isFALSE(tooltip), "tooltip must be TRUE or FALSE")
  scene_assert(is.null(path) || inherits(path, "ggplot3d_camera_path"),
    "path must be a camera path such as camera_path_3d() or orbit_3d()")
  scene_assert(is.numeric(fps) && length(fps) == 1L && is.finite(fps) && fps > 0,
    "fps must be a positive finite number")
  shared <- view_shared_data_3d(data)
  if (is.null(panel)) motion_require_3d("svglite")
  scratch <- tempfile(fileext = ".png")
  on.exit(unlink(scratch), add = TRUE)
  device <- motion_open_device_3d("png", scratch, width, height, 96)
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device), add = TRUE, after = FALSE)
  built <- ggplot2::ggplot_build(plot)
  table <- ggplot2::ggplot_gtable(built)
  count <- length(motion_panels_3d(table))
  scene_assert(count > 0L, "plot has no 3D scene panels")
  scene_assert(is.null(panel) || panel <= count, "panel is outside the plot layout")
  if (!is.null(panel)) table <- view_panel_layout_3d(table, panel)
  # Furniture layout supplies authoritative physical margins and text metrics.
  forced <- layout_scene_panels_3d(table)
  device_mm <- unname(grDevices::dev.size("in") * 25.4)
  layers <- view_layers_3d(built, shared, tooltip)
  panels <- lapply(seq_along(forced), function(i) {
    selected <- forced[[i]]
    view <- view_panel_3d(selected, path, fps)
    size <- c(selected$outer_viewport$width_mm, selected$outer_viewport$height_mm)
    view$rect_mm <- c(if (is.null(panel)) selected$device_origin_in * 25.4 else c(0, 0), size)
    view$layers <- lapply(view_panel_layers_3d(layers, selected$panel_params$panel_id), function(layer) {
      layer$rows <- view_column_3d(layer$rows)
      layer$tooltip <- view_tooltip_column_3d(layer$tooltip)
      layer
    })
    view
  })
  grDevices::dev.off(device)
  frame <- if (is.null(panel)) device_mm else panels[[1L]]$rect_mm[3:4]
  x <- list(schema_version = 4L, shade_glsl = shade_glsl_cpp(view_max_lights_3d),
    frame = list(width_mm = frame[1L], height_mm = frame[2L]),
    chrome = if (is.null(panel)) view_chrome_3d(table, width, height) else NULL,
    panels = panels, link = !isFALSE(link),
    link_group = if (is.character(link)) link else NULL,
    selection = list(mode = selection, dim = 0.2,
      group = if (is.null(shared)) NULL else shared$groupName()),
    capabilities = list(opaque_visibility = "depth-buffer",
      transparency = "weighted-blended", text = "plain-anchor", geometry_schema = 1L,
      picking = "id-buffer", buffers = "interleaved-per-kind", markers = "instanced-disc-quads",
      quadrics = "ray-cast"))
  htmlwidgets::createWidget("ggplot3d_view", x, width = width, height = height,
    package = "ggplot3d", elementId = elementId,
    dependencies = if (is.null(shared)) NULL else crosstalk::crosstalkLibs(),
    sizingPolicy = htmlwidgets::sizingPolicy(padding = 0, browser.fill = FALSE))
}

#' Shiny bindings for the interactive 3D viewer
#'
#' Place a viewer in a Shiny user interface and render a reactive expression
#' returning [view_3d()]. In a module, pass `ns("scene")` to `view3dOutput()`
#' and assign `output$scene` inside `shiny::moduleServer()`.
#' Camera updates set `input$scene_camera`; selections set
#' `input$scene_selected` to the selected data keys. Shiny supplies the widget identifier, so
#' `view_3d()` can leave `elementId` at its default.
#'
#' @param outputId Output identifier, namespaced in a module's user interface.
#' @param width,height CSS dimensions, default `"100%"` and `"400px"`.
#' @param expr An expression returning a `ggplot3d_view` htmlwidget.
#' @param env Environment in which to evaluate `expr`.
#' @param quoted Whether `expr` is already quoted.
#' @return `view3dOutput()` returns an HTML output container.
#'   `renderView3d()` returns a Shiny render function.
#' @examples
#' if (requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("htmlwidgets", quietly = TRUE)) {
#'   ui <- shiny::fluidPage(view3dOutput("scene"))
#'   server <- function(input, output, session) {
#'     output$scene <- renderView3d({
#'       p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp)) +
#'         geom_point_3d() + coord_3d()
#'       view_3d(p, panel = 1)
#'     })
#'   }
#'   app <- shiny::shinyApp(ui, server)
#' }
#' @name view_3d-shiny
#' @export
view3dOutput <- function(outputId, width = "100%", height = "400px") {
  motion_require_3d("shiny")
  motion_require_3d("htmlwidgets")
  htmlwidgets::shinyWidgetOutput(outputId, "ggplot3d_view", width, height,
    package = "ggplot3d")
}

#' @rdname view_3d-shiny
#' @export
renderView3d <- function(expr, env = parent.frame(), quoted = FALSE) {
  motion_require_3d("shiny")
  motion_require_3d("htmlwidgets")
  if (!quoted) expr <- substitute(expr)
  htmlwidgets::shinyRenderWidget(expr, view3dOutput, env, quoted = TRUE)
}

# A standalone panel measures furniture at the widget size, with its own
# guides and camera supplying the framing group. It keeps the layout's aspect
# where the theme or a shared camera fixed one; a panel whose camera differs
# from its neighbours' (facet views) takes the shape of its own projected
# frame, as a plot of that view alone does.
view_panel_layout_3d <- function(table, panel) {
  cells <- which(vapply(table$grobs, function(g) length(motion_panels_3d(g)) > 0L, logical(1)))
  cell <- table$layout[cells[panel], ]
  # A panel drawn over the reserve outside its cell brings those rows and columns.
  pad <- as.integer((table$grobs[[cells[panel]]]$reserve_3d %or3d% numeric(4)) > 0)
  selected <- table[(cell$t - pad[1L]):(cell$b + pad[3L]), (cell$l - pad[4L]):(cell$r + pad[2L])]
  params <- motion_panels_3d(table$grobs[[cells[panel]]])[[1L]]$panel_params
  if (!isTRUE(table$respect) && isTRUE(params$camera_varies)) {
    aspect <- panel_aspect_3d(params)
    if (!is.null(aspect)) {
      selected$widths[grid::unitType(selected$widths) == "null"] <- grid::unit(1, "null")
      selected$heights[grid::unitType(selected$heights) == "null"] <- grid::unit(aspect, "null")
      selected$respect <- TRUE
      selected <- panel_reserve_table_3d(selected, list(params),
        motion_panels_3d(table$grobs[[cells[panel]]])[[1L]]$theme, aspect)
    }
  }
  selected$grobs <- lapply(selected$grobs, function(g) {
    if (!length(motion_panels_3d(g))) return(grid::nullGrob())
    motion_map_panels_3d(g, function(p) {
      p$frame_group <- list(list(params = p$panel_params, theme = p$theme))
      p
    })
  })
  selected
}

# One panel of the viewer: its scene, furniture for every camera, axis
# candidates and initial camera.
view_panel_3d <- function(selected, path = NULL, fps = 30) {
  params <- selected$panel_params
  outer <- selected$outer_viewport
  furniture <- selected$layout_furniture
  frame <- frame_of_3d(params)
  all_params <- params
  all_params$coord_params$panes <- vapply(frame$panes(), `[[`, character(1), "name")
  all_params$coord_params$box <- "all"
  all_furniture <- panel_furniture_3d(all_params, selected$theme, outer, as.list(selected$frame_group))
  packets <- resolve_draw_packets_3d(selected$packets, furniture$camera, furniture$viewport)
  packets <- resolve_glyph_packets_3d(packets, furniture$camera, furniture$viewport)
  # Layers whose labels the viewer keeps clear of the scene, as print does
  # (clear_text_3d()), and those of them that drop overlapping labels.
  text_layers <- function(keep) unique(unlist(lapply(packets, function(p) if (keep(p)) p$text$layer_id))) %or3d% integer()
  cleared <- text_layers(function(p) isTRUE(attr(p, "clear_text")))
  overlap <- text_layers(function(p) isTRUE(attr(p, "clear_text")) && isTRUE(attr(p, "check_overlap")))
  packet <- merge_scene_packets(packets, params$panel_id)
  packet <- splat_points_packet_3d(packet, furniture$camera, furniture$viewport)
  furniture_view <- view_packet_3d(all_furniture$packet, params$camera$pre)
  furniture_view$materials <- view_furniture_tags_3d(frame, all_furniture, furniture_view$materials)
  axes <- lapply(names(params$axis_guides), function(name) {
    guide <- params$axis_guides[[name]]
    m <- furniture$overlay$fit$metrics[[name]]
    list(axis = match(guide$axis, c("x", "y", "z")) - 1L,
      visible = guide_on_box_3d(guide, params),
      candidates = view_axis_candidates_3d(frame, guide),
      position = guide$params$position, secondary = guide$secondary,
      values = unname(guide$position), minor = unname(guide$minor),
      labels = view_labels_3d(guide$labels), title = view_labels_3d(guide$title),
      text = view_text_style_3d(m$text), title_style = view_text_style_3d(m$title),
      line = view_line_style_3d(element_3d(paste0("axis.line.", guide$axis), guide$theme)),
      ticks = view_line_style_3d(element_3d(paste0("axis.ticks.", guide$axis), guide$theme)),
      angle = m$angle, tick_length = m$tick_length, gap = m$gap,
      title_gap = m$title_gap, label_extent = m$label_extent,
      label_size = unname(rotated_extent_3d(m$label, m$angle)), title_size = unname(m$title_size),
      dodge = guide$params$n.dodge, minor_ticks = isTRUE(guide$params$minor.ticks),
      thin = thin_labels_of_3d(guide), check_overlap = isTRUE(guide$params$check.overlap),
      cap = guide$params$cap)
  })
  bg <- element_3d("panel.background", selected$theme)
  raw_camera <- unclass(params$camera)
  # Automatic camera values use JSON null; finite resolved values travel separately.
  raw_camera[c("distance", "near", "far")] <- lapply(raw_camera[c("distance", "near", "far")],
    function(value) if (is.na(value) || !is.finite(value)) NULL else value)
  packet <- light_material_packet_3d(packet, as_lights_3d(params$coord_params$light))
  glyphs <- view_glyphs_3d(packets)
  # Glyph rows index the emitted vertices, so a scene with glyphs keeps them.
  list(id = params$panel_id, scene = view_packet_3d(packet, params$camera$pre, share_vertices = !length(glyphs)), glyphs = glyphs,
    clear_layers = I(as.integer(cleared)), overlap_layers = I(as.integer(overlap)),
    furniture = furniture_view, axes = unname(axes),
    bounds = unname(lapply(seq_len(nrow(frame$bounds())), function(i) unname(frame$bounds()[i, ]))),
    box_bounds = unname(lapply(seq_len(nrow(frame_box_bounds_3d(frame))), function(i) unname(frame_box_bounds_3d(frame)[i, ]))),
    camera = raw_camera,
    framing = list(frame = params$coord_params$frame,
      zoom_scale = furniture$camera$zoom / params$camera$zoom,
      origin = unname(furniture$overlay$fit$origin),
      panes = params$coord_params$panes, box = params$coord_params$box,
      back = as.list(frame$back_candidates()), floor = as.list(frame$floor_panes())),
    viewport = c(furniture$viewport, list(outer_width_mm = outer$width_mm,
      outer_height_mm = outer$height_mm)),
    reference = list(corners_mm = unname(furniture_overlay_3d(furniture, NULL, selected$theme)$corners_mm)),
    light = view_lights_3d(panel_lights_3d(params$coord_params$light, params)),
    depth_cue = view_depth_cue_3d(params$coord_params$depth_cue, selected$theme),
    background = if (visible_element_3d(bg)) view_rgba_3d(bg$fill) else c(0, 0, 0, 0),
    path = if (is.null(path)) NULL else view_path_3d(path, fps, params, furniture$viewport, frame$bounds()))
}

# Deferred outline vertices keep their millimetre coordinates and orientation
# outside the compiled scene schema. Vertex indices refer to the merged scene.
view_glyphs_3d <- function(packets) {
  shift <- 0L; out <- list()
  for (packet in packets) {
    glyph <- attr(packet, "glyph_mm")
    if (!is.null(glyph$orientation)) {
      spec <- glyph$orientation
      columns <- c(list(centre = glyph$centre, local = glyph$local), spec[c("u", "v", "up")])
      columns <- lapply(columns, function(x) if (is.null(x)) NULL else view_column_3d(as.double(t(x))))
      out[[length(out) + 1L]] <- c(list(rows = view_column_3d(as.integer(glyph$rows + shift)),
        facing = spec$facing, angle = view_column_3d(spec$angle)), columns)
    }
    shift <- shift + length(packet$vertices$x)
  }
  out
}

# Everything the static plot draws outside its scene panels, as one SVG of
# the widget's size: strips, legends, titles, captions and the plot
# background.
view_chrome_3d <- function(table, width, height) {
  chrome <- motion_map_panels_3d(table, function(g) grid::nullGrob())
  svg <- svglite::svgstring(width = width / 96, height = height / 96, standalone = FALSE)
  device <- grDevices::dev.cur()
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device), add = TRUE)
  grid::grid.newpage()
  grid::grid.draw(chrome)
  grDevices::dev.off(device)
  as.character(svg())
}

# Camera views of a path for the viewer to play, as columns, with the frame
# step in seconds and the magnification of the path's framing.
view_path_3d <- function(path, fps, params, viewport, bounds) {
  camera <- params$camera
  context <- motion_path_context_3d(camera, params,
    function() min(1, viewport$width_mm / viewport$height_mm))
  sampled <- path_sample_3d(path, NULL, fps, context)
  cameras <- lapply(sampled$steps, motion_camera_3d, base = camera)
  fitted <- frame_camera_3d(cameras[[1L]], viewport, motion_frame_mode_3d(sampled$steps), bounds)
  table <- motion_camera_table_3d(cameras, sampled$times)
  table$distance[is.na(table$distance)] <- -1
  shear <- do.call(rbind, lapply(cameras, `[[`, "shear"))
  c(as.list(table), list(shear_x = shear[, 1L], shear_y = shear[, 2L],
    step = if (length(sampled$times) > 1L) sampled$times[2L] else 1,
    loop = sampled$closed, zoom_scale = fitted$zoom / cameras[[1L]]$zoom))
}

# Pane membership and outward model normals of furniture primitives, so the
# viewer can choose rear panes and rear edges for each camera it shows.
view_furniture_tags_3d <- function(frame, furniture, materials) {
  panes <- frame$panes()
  names(panes) <- vapply(panes, `[[`, character(1), "name")
  tags <- lapply(seq_len(materials$n), function(i) if (i <= length(furniture$tags)) furniture$tags[[i]])
  # The normals of all tags on one pane are worked out together, row by row.
  owner <- rep(seq_along(tags), lengths(lapply(tags, `[[`, "panes")))
  pane <- unlist(lapply(tags, function(tag) as.character(tag$panes)))
  at <- matrix(as.double(unlist(lapply(tags[owner], `[[`, "at"))), ncol = 3L, byrow = TRUE)
  normals <- matrix(NA_real_, length(owner), 3L)
  for (name in unique(pane)) {
    rows <- which(pane == name)
    normals[rows, ] <- pane_normals_3d(frame, panes[[name]], at[rows, , drop = FALSE], furniture$camera)
  }
  rows <- split(seq_along(owner), factor(owner, seq_along(tags)))
  tags <- lapply(seq_along(tags), function(i) {
    tag <- tags[[i]]
    if (is.null(tag)) return(NULL)
    list(type = tag$type, panes = as.list(tag$panes), normals = lapply(rows[[i]], function(r) normals[r, ]))
  })
  if (!all(vapply(tags, is.null, logical(1)))) materials$columns$frame <- view_material_field_3d(tags, materials$n)
  materials
}

# Candidate placements of an axis guide in model space: the path, tick and
# minor tick anchors, neighbours that give the local direction of a curved
# path, and the vertex that carries the title of a simplex part.
view_axis_candidates_3d <- function(frame, guide) {
  candidates <- frame$axis_candidates(guide)
  rows <- function(m) unname(lapply(seq_len(nrow(m)), function(i) unname(m[i, ])))
  at <- function(candidate, values) frame$map(axis_candidate_points_3d(candidate, values))
  out <- lapply(candidates, function(candidate) {
    xyz <- rbind(candidate$start, candidate$end)
    path <- if (frame$linear) frame$map(xyz) else polyline_model_3d(frame, xyz)$model
    values <- guide$position
    entry <- list(path = rows(path), ticks = rows(at(candidate, values)), minor = rows(at(candidate, guide$minor)))
    if (nrow(path) > 2L && length(values)) {
      entry$before <- rows(at(candidate, values - 1e-4)); entry$after <- rows(at(candidate, values + 1e-4))
    }
    title <- candidate$title
    if (identical(title$type, "vertex")) entry$title_at <- unname(drop(frame$map(matrix(title$at, 1L))))
    entry
  })
  list(auto = attr(candidates, "auto") %or3d% "lower", options = unname(out))
}

view_rgba_3d <- function(colour) {
  if (is.null(colour) || is.na(colour)) return(c(0, 0, 0, 0))
  unname(grDevices::col2rgb(colour, alpha = TRUE)[, 1L] / 255)
}

view_labels_3d <- function(labels) {
  if (is.atomic(labels)) return(unname(as.character(labels)))
  vapply(seq_along(labels), function(i) {
    if (is.expression(labels) || is.language(labels[[i]])) paste(deparse(labels[[i]]), collapse = " ")
    else as.character(labels[[i]])
  }, character(1))
}

view_text_style_3d <- function(element) {
  visible <- visible_element_3d(element)
  if (!visible) element <- list()
  list(visible = visible,
    colour = view_rgba_3d(element$colour), size = element$size %or3d% 11,
    family = element$family %or3d% "sans-serif", face = element$face %or3d% "plain")
}

view_line_style_3d <- function(element) {
  visible <- visible_element_3d(element)
  if (!visible) element <- list()
  list(visible = visible, colour = view_rgba_3d(element$colour),
    width = element$linewidth %or3d% 0.5)
}

# The viewer has no homogeneous clipper: it receives finite vertices with the
# camera pre already applied. Quadrics with a bounded image are ray cast in
# the browser and travel as quadric rows; the others become inscribed meshes.
view_packet_3d <- function(packet, pre = diag(4), share_vertices = TRUE) {
  cast <- view_quadrics_3d(packet$quadrics, pre)
  quadrics <- NULL
  if (length(cast$rows)) {
    quadrics <- lapply(packet$quadrics[c("layer_id", "source_row", "style_id", "partition", "opacity", "kind",
      "radius_ratio", "cap_0", "cap_1", intersect("clip_data", names(packet$quadrics)))], `[`, cast$rows)
    packet <- subset_quadrics_3d(packet, setdiff(seq_along(packet$quadrics$kind), cast$rows))
  }
  packet <- scene_finite_packet_3d(packet, pre)
  # Translucent faces join sheets, which the viewer receives per face.
  if (any(packet$lattices$grids$opacity < 1)) packet <- scene_expand_lattices_3d(packet)
  if (share_vertices && is.null(packet$lattices)) packet <- view_shared_vertices_3d(packet)
  if (!is.null(quadrics)) {
    grids <- packet$lattices$grids
    last <- max(0L, unlist(lapply(packet[primitive_kinds_3d], `[[`, "primitive_id")), grids$primitive_id + grids$cell_count - 1L)
    packet$quadrics <- c(list(primitive_id = last + seq_along(cast$rows)), quadrics,
      list(to_box = as.double(cast$to_box), to_local = as.double(cast$to_local)))
  }
  styles <- packet$styles
  textures <- panel_textures_3d(styles)
  columns <- c(view_style_columns_3d(styles), view_materials_3d(styles, packet$materials),
    list(texture = textures$index - 1L))
  faces <- packet$faces
  # Only translucent faces join a sheet.
  sheet <- integer(length(faces$offset))
  if (any(faces$opacity < 1)) {
    fill <- face_colours_3d(faces)
    face_row <- match(faces$style_id, styles$style_id)
    sheet_columns <- intersect(c("colour", "alpha_mode"), names(styles))
    face_styles <- structure(lapply(styles[sheet_columns], `[`, face_row), names = sheet_columns,
      row.names = c(NA_integer_, -length(face_row)), class = "data.frame")
    sheet <- as.integer(surface_sheets_3d(face_styles, fill, face_sheets_3d(faces), faces$layer_id, faces$opacity))
  }
  packet$face_fields <- view_material_table_3d(Filter(Negate(is.null),
    list(fill = view_fill_column_3d(faces, seq_along(faces$offset)), normal = view_normals_3d(face_normals_3d(faces)))), length(faces$offset))
  packet$faces <- faces[setdiff(names(faces), c(face_normal_columns_3d, face_fill_columns_3d, "sheet"))]
  packet$styles <- NULL
  packet$materials <- view_material_table_3d(columns, nrow(styles))
  # The viewer identifies rows by primitive; corner source rows stay behind.
  packet$corners$source_row <- NULL
  for (table in names(scene_schemas())) packet[[table]] <- lapply(packet[[table]], view_column_3d)
  lattices <- view_lattices_3d(packet$lattices)
  packet$lattices <- NULL
  packet <- unclass(packet)
  packet$lattices <- lattices
  packet$face_sheet <- view_column_3d(sheet)
  packet$textures <- lapply(textures$textures, function(t)
    list(png = base64_3d(texture_png_3d(t$image)), interpolate = t$interpolate))
  packet
}

# Lattices for the viewer, which expands them into faces after the packet's
# own: their tables as typed columns, the cell fills as a colour field and,
# where the points carry normals, those as octahedral pairs (NA rows as
# (0, 0, 1)) with a flag per point whose normal is given.
view_lattices_3d <- function(lattices) {
  if (is.null(lattices)) return(NULL)
  points <- lattices$points
  cells <- lattices$cells
  out <- list(grids = lapply(lattices$grids, view_column_3d), point = view_column_3d(points$point),
    source_row = view_column_3d(points$source_row), cell = view_column_3d(cells$cell),
    fill = view_material_table_3d(list(fill = view_fill_column_3d(cells, seq_along(cells$cell))), length(cells$cell)))
  if (!is.null(points$normal_x)) {
    normal <- view_normal_rows_cpp(cbind(as.double(points$normal_x), as.double(points$normal_y), as.double(points$normal_z)))
    given <- !is.na(normal[, 1L])
    if (!all(given)) normal[!given, ] <- matrix(c(0, 0, 1), sum(!given), 3L, byrow = TRUE)
    out$normal <- view_bytes_3d(view_oct16_bytes_cpp(normal), 2L, 2L)
    out$normal_given <- view_column_3d(given)
  }
  out
}

# Quadric rows the viewer ray casts (Sigg, Weyrich, Botsch and Gross 2006):
# those whose local bounding box lies at positive w after camera pre, so that
# the image is bounded and a screen rectangle covers it. Per row the
# placement composed with pre and its inverse, 16 column-major entries each.
view_quadrics_3d <- function(q, pre) {
  pre <- matrix(as.double(pre), 4L, 4L)
  n <- length(q$kind)
  to_box <- to_local <- matrix(0, 16L, n)
  keep <- logical(n)
  for (i in seq_len(n)) {
    m <- pre %*% matrix(vapply(quadric_transform_columns, function(column) q[[column]][i], numeric(1)), 4L, 4L)
    r <- max(1, if (q$kind[i] == 3L) q$radius_ratio[i] else 1)
    corners <- cbind(as.matrix(expand.grid(c(-r, r), c(-r, r), c(if (q$kind[i] == 1L) -1 else 0, 1))), 1)
    keep[i] <- all((m %*% t(corners))[4L, ] > 0)
    if (keep[i]) { to_box[, i] <- m; to_local[, i] <- solve(m) }
  }
  list(rows = which(keep), to_box = to_box[, keep, drop = FALSE], to_local = to_local[, keep, drop = FALSE])
}

# Lights the viewer can show at once (the uniform arrays of its kernel).
view_max_lights_3d <- 8L

# Kernel material of each viewer style: (ambient, diffuse, specular,
# shininess), (specular colour reflectance, linear back colour or -1), the
# style (id, quantised specular, bands or frame, break count), its two
# parameter rows, and whether it is lit at the vertices.
# Style rows without a material (index 0) get NA rows, which travel as null.
view_materials_3d <- function(styles, table) {
  index <- material_index_3d(styles)
  k <- ifelse(index > 0L, index, NA_integer_)
  if (!any(index > 0L)) return(list())
  kernel <- kernel_materials_3d(table)
  back <- kernel$back[k, , drop = FALSE]
  none <- !is.na(k) & !stats::complete.cases(back)
  back[none, ] <- rep(c(-1, 0, 0), each = sum(none))
  list(material = cbind(kernel$ambient[k], kernel$diffuse[k], kernel$specular[k], kernel$shininess[k]),
    material2 = cbind(kernel$specular_colour[k], back),
    style = cbind(kernel$style[k], kernel$steps[k], kernel$bands[k], kernel$breaks[k]),
    style_a = kernel$a[k, , drop = FALSE], style_b = kernel$b[k, , drop = FALSE],
    emission = kernel$emission[k, , drop = FALSE],
    vertex = table$lighting[k] %in% "vertex")
}

# Per style row, the paint the viewer needs, as columns: RGBA rows, scalar
# vectors, and lists for ragged values (dash patterns, labels).
view_style_columns_3d <- function(styles) {
  n <- nrow(styles)
  metrics <- paint_metrics_3d(styles)
  get <- function(key, default) {
    value <- style_value_3d(styles, key, default)
    if (is.list(value) && all(vapply(value, function(x) is.atomic(x) && length(x) == 1L, logical(1)))) unlist(value) else value
  }
  linetype <- get("linetype", 1)
  dash_groups <- row_groups_3d(list(if (is.list(linetype)) vapply(linetype, as.character, "") else linetype, metrics$width_mm))
  patterns <- lapply(dash_groups$first, function(i) {
    dash <- dash_pattern_3d(linetype[[i]], metrics$width_mm[i])
    dash[is.finite(dash)]
  })
  halo <- get("halo_colour", NA_character_)
  out <- list(fill = view_colour_column_3d(get("fill", NA_character_)),
    colour = view_colour_column_3d(get("colour", NA_character_)),
    shape = get("shape", 19), width_mm = metrics$width_mm, border_mm = metrics$border_mm,
    linetype = linetype, shade = get("shade", FALSE),
    label = view_labels_3d(style_value_3d(styles, "label", "")),
    fontsize = get("fontsize", get("size", 3.88) * 72.27 / 25.4),
    family = get("family", "sans-serif"), fontface = get("fontface", 1),
    halo_colour = view_rgba_rows_3d(halo, zero = FALSE),
    anchor = get(".anchor", FALSE), alpha_mode = get("alpha_mode", "face"),
    dash = structure(list(values = patterns, index = dash_groups$id), class = "view_dictionary_3d"))
  Filter(Negate(is.null), out)
}

# A field of unit normals (rows of a matrix, NA rows for none), or NULL.
view_normals_3d <- function(normal) {
  if (is.null(normal)) return(NULL)
  if (!is.double(normal)) storage.mode(normal) <- "double"
  structure(list(rows = view_normal_rows_cpp(normal)), class = "view_normals_3d")
}

# A colour field: RGBA rows of the distinct colours with a per-row index
# when they repeat (a quarter of the rows or fewer), else RGBA rows; missing
# colours are zero rows.
view_colour_column_3d <- function(colour) {
  codes <- value_codes_3d(colour)
  view_colour_field_3d(view_rgba_rows_3d(codes$values, zero = TRUE), codes$index)
}

# The colour field of RGBA rows of distinct colours and a 1-based code per
# row.
view_colour_field_3d <- function(rgba, index) {
  if (nrow(rgba) * 4L > length(index)) return(rgba[index, , drop = FALSE])
  structure(list(values = lapply(seq_len(nrow(rgba)), function(i) rgba[i, ]), index = index),
    class = "view_dictionary_3d")
}

# The colour field of the fills of rows `rows` of a table with face fill
# columns (red, green, blue, optional alpha), as view_colour_column_3d()
# makes it from face_colours_3d(): distinct colours in order of first
# occurrence, a missing fill among them as a zero row.
view_fill_column_3d <- function(table, rows) {
  if (is.null(table$red)) return(view_colour_column_3d(rep(NA_character_, length(rows))))
  every <- length(rows) == length(table$red)
  pick <- function(x) as.double(if (every) x else x[rows])
  alpha <- if (is.null(table$alpha)) NULL else pick(table$alpha)
  codes <- face_colour_codes_cpp(pick(table$red), pick(table$green), pick(table$blue), alpha)
  index <- codes$index
  first <- codes$first
  missing <- which(is.na(index))
  if (length(missing)) {
    before <- sum(first < missing[1L])
    index <- index + (index > before)
    index[missing] <- before + 1L
    first <- append(first, missing[1L], before)
  }
  byte <- function(x) floor(x[first] * 255 + 0.5) / 255
  a <- if (is.null(alpha)) rep(1, length(first)) else byte(alpha)
  rgba <- cbind(byte(pick(table$red)), byte(pick(table$green)), byte(pick(table$blue)), ifelse(is.na(a), 1, a))
  rgba[is.na(rgba[, 1L]), ] <- 0
  view_colour_field_3d(rgba, index)
}

# Colours as RGBA rows in [0, 1]; missing colours are zero rows or NA rows.
view_rgba_rows_3d <- function(colour, zero) {
  out <- matrix(if (zero) 0 else NA_real_, length(colour), 4L)
  given <- !is.na(colour)
  if (any(given)) out[given, ] <- t(colour_channels_3d(colour[given], alpha = TRUE)) / 255
  out
}

# The viewer's materials as one columnar table of `n` style rows. Each field
# is a constant shared by every row, a dictionary of distinct values with a
# per-row index, a float32 column of fixed width, or a list with null for
# rows without a value (NA rows of a matrix or vector). A field given as a
# view_dictionary_3d (values and 1-based index) is already grouped.
view_material_table_3d <- function(columns, n) {
  list(n = as.integer(n), columns = lapply(columns, view_material_field_3d, n = n))
}

view_material_field_3d <- function(x, n) {
  if (!n) return(list(rows = list()))
  if (inherits(x, "view_normals_3d")) {
    m <- x$rows
    if (anyNA(m) || n == 1L || all(vapply(1:3, function(j) all(m[, j] == m[1L, j]), logical(1)))) x <- m
    else return(c(list(type = "oct16", width = 3L), view_bytes_3d(view_oct16_bytes_cpp(m), 2L, 2L)))
  }
  if (inherits(x, "view_dictionary_3d")) {
    if (length(x$values) == 1L) return(list(const = x$values[[1L]]))
    return(list(dictionary = x$values, index = view_column_3d(x$index - 1L)))
  }
  if (is.list(x)) {
    if (all(vapply(x, identical, logical(1), x[[1L]]))) return(list(const = x[[1L]]))
    return(list(rows = x))
  }
  if (is.factor(x)) x <- as.character(x)
  m <- if (is.matrix(x)) x else matrix(x, ncol = 1L)
  same <- if (n == 1L) TRUE else all(vapply(seq_len(ncol(m)), function(j) {
    v <- m[, j]; if (anyNA(v)) all(is.na(v)) else all(v == v[1L])
  }, logical(1)))
  if (same) return(list(const = if (all(is.na(m[1L, ]))) NULL else unname(m[1L, ])))
  if ((is.numeric(m) || is.logical(m)) && !anyNA(m)) {
    groups <- row_groups_3d(lapply(seq_len(ncol(m)), function(j) as.double(m[, j])))
    if (length(groups$first) * 4L <= n) {
      return(list(width = ncol(m), dictionary = lapply(groups$first, function(i) unname(m[i, ])),
        index = view_column_3d(groups$id - 1L)))
    }
    return(c(list(type = "f32", width = ncol(m)), view_bytes_3d(view_f32_bytes_cpp(as.double(m), ncol(m)), 4L, ncol(m))))
  }
  missing <- rowSums(is.na(m)) == ncol(m)
  list(rows = lapply(seq_len(n), function(i) if (missing[i]) NULL else unname(m[i, ])))
}

# Lights for the viewer, which resolves camera-space vectors per frame:
# kind, space, vector, linear colours times intensity and falloff, and the
# colour transfer as uTransfer = (transfer id, range, neutral cosine).
view_lights_3d <- function(light) {
  if (is.null(light)) return(NULL)
  for (environment in Filter(function(l) l$kind == light_kinds_3d[["environment"]], light$lights)) light$ambient <- light$ambient + environment_mean_3d(environment, light$linear)
  light$lights <- Filter(function(l) l$kind != light_kinds_3d[["environment"]], light$lights)
  if (length(light$lights) > view_max_lights_3d) warning("view_3d() shows the first ", view_max_lights_3d, " lights.", call. = FALSE)
  linear <- light$linear %or3d% TRUE
  transfer <- transfer_settings_3d(light)
  list(lights = lapply(light$lights, function(l) list(kind = l$kind, space = l$space, vector = l$vector,
      colour = light_rgb_3d(l$colour, l$intensity, linear), ground = light_rgb_3d(l$ground, l$intensity, linear),
      falloff = l$falloff)),
    ambient = rep_len(light$ambient, 3L), mode = light$mode, direction = light$direction, space = light$space,
    diffuse = light$diffuse, transfer = c(transfer$transfer, transfer$range, transfer$neutral),
    encoded = transfer$encoded, viewer = light$viewer %or3d% 0, shadow = transfer$shadow, highlight = transfer$highlight)
}

# A numeric column as a typed array: little-endian float32 for doubles,
# int32 for integers and uint8 for logicals. A column of one repeated value
# travels as that value, an integer arithmetic sequence as its first value
# and step; any other column as base64 bytes.
view_column_3d <- function(x) {
  type <- if (is.logical(x)) "u8" else if (is.integer(x)) "i32" else "f32"
  n <- length(x)
  kind <- view_column_kind_cpp(x)
  if (kind == 1L) return(list(type = type, n = n, first = as.double(x[1L]), step = 0))
  if (kind == 2L) return(list(type = type, n = n, first = x[1L], step = x[2L] - x[1L]))
  bytes <- switch(type, u8 = as.raw(as.integer(x)), i32 = writeBin(x, raw(), size = 4L, endian = "little"),
    f32 = view_f32_bytes_cpp(as.double(x), 1L))
  c(list(type = type), view_bytes_3d(bytes, if (type == "u8") 1L else 4L))
}

# Bytes of a typed column as base64. Columns of 4 KiB or more are stored as
# byte planes (the k-th byte of every element together, which groups the
# slowly varying sign and exponent bytes of floats) compressed with zlib
# (RFC 1950), when that is smaller; `zip` then gives the element size.
# Elements of 2 or 4 bytes may instead be stored as their differences from
# the element `stride` before them (view_delta_planes_cpp()), integers
# modulo 2^(8 size), when that compresses better on the first 64 KiB;
# `delta` then gives the stride. Smooth columns (positions along a grid,
# normals, indices of sorted values) differ little from element to element.
view_bytes_3d <- function(bytes, size, stride = 1L) {
  n <- length(bytes)
  if (n >= 4096L && n %% size == 0L) {
    delta <- NULL
    if (size %in% c(2L, 4L)) {
      sample <- bytes[seq_len(min(n, 65536L %/% (size * stride) * size * stride))]
      if (length(memCompress(view_delta_planes_cpp(sample, size, stride), type = "gzip")) <
          length(memCompress(view_byte_planes_cpp(sample, size), type = "gzip"))) delta <- as.integer(stride)
    }
    planes <- if (!is.null(delta)) view_delta_planes_cpp(bytes, size, stride)
      else if (size > 1L) view_byte_planes_cpp(bytes, size) else bytes
    packed <- memCompress(planes, type = "gzip")
    if (length(packed) < 0.9 * n) return(c(list(zip = size), if (!is.null(delta)) list(delta = delta), list(b64 = base64_3d(packed))))
  }
  list(b64 = base64_3d(bytes))
}

# The vertex table with coincident vertices merged and corners renumbered.
# Vertices keep the order of their first occurrence.
view_shared_vertices_3d <- function(packet) {
  v <- packet$vertices
  if (length(v$x) < 2L) return(packet)
  groups <- row_groups_3d(v[c("x", "y", "z", "w")])
  if (length(groups$first) == length(v$x)) return(packet)
  packet$vertices <- lapply(v, `[`, groups$first)
  packet$corners$vertex <- groups$id[packet$corners$vertex]
  packet
}

