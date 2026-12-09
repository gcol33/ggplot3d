#' @include utils-3d.R
NULL

.emitters_3d <- new.env(parent = emptyenv())

solid_defaults_3d <- function() ggplot2::aes(colour = NA, fill = "grey70", linewidth = 0.3, linetype = 1, alpha = 1)

# Smallest positive gap between distinct finite values: the default cell size of
# a lattice of centres.
lattice_spacing_3d <- function(v, default = 1) {
  d <- diff(sort(unique(v[is.finite(v)])))
  d <- d[d > 0]
  if (length(d)) min(d) else default
}

paint_metrics_3d <- function(styles) {
  point_lwd <- style_value_3d(styles, "stroke", 0.5) * 96 / 25.4 / 2
  fontsize <- style_value_3d(styles, "size", 1.5) * 72.27 / 25.4 + point_lwd
  line_lwd <- style_value_3d(styles, "linewidth", 0.5) * 72.27 / 25.4
  shape <- style_value_3d(styles, "shape", 19)
  radius <- fontsize * 25.4 / 72 * ifelse(shape == 20, .25, .375)
  border <- point_lwd * 25.4 / 192 * !(shape %in% 15:18)
  if (!is.null(styles$colour)) border[is.na(styles$colour)] <- 0
  list(point_lwd = point_lwd, fontsize = fontsize, line_lwd = line_lwd,
       width_mm = line_lwd * 25.4 / 96,
       radius_mm = radius + border, body_radius_mm = radius, border_mm = border)
}

# Body outline in mm of a square, diamond or triangle point shape (pch 0, 2,
# 5, 6, 15, 17, 18, 22 to 25) of body radius r; NULL for round shapes.
marker_body_3d <- function(shape, r) {
  if (shape %in% c(0,15,22)) {
    r <- r * if (shape == 22) sqrt(pi / 4) else 1
    return(cbind(c(-1,1,1,-1), c(-1,-1,1,1)) * r)
  }
  if (shape %in% c(5,18,23)) {
    r <- r * if (shape == 23) sqrt(pi / 2) else if (shape == 5) sqrt(2) else 1
    return(cbind(c(0,1,0,-1),c(-1,0,1,0)) * r)
  }
  if (!shape %in% c(2,6,17,24,25)) return(NULL)
  r <- r * sqrt(4 * pi / (3 * sqrt(3)))
  xy <- cbind(c(0,-sqrt(3)/2,sqrt(3)/2),c(1,-.5,-.5)) * r
  if (shape %in% c(6,25)) xy[,2L] <- -xy[,2L]
  xy
}

marker_footprints_3d <- function(styles) {
  metrics <- paint_metrics_3d(styles)
  shapes <- style_value_3d(styles, "shape", 19)
  keys <- paste(shapes, metrics$body_radius_mm, metrics$border_mm, sep = ":")
  chosen <- which(!duplicated(keys)); index <- match(keys, keys[chosen])
  shapes <- shapes[chosen]
  radii <- metrics$radius_mm[chosen]
  footprint <- list(kind = rep.int(1L, length(chosen)), offset = rep.int(1L, length(chosen)),
    count = rep.int(0L, length(chosen)), radius_x_mm = radii, radius_y_mm = radii, angle = rep(0, length(chosen)))
  vertices <- list(x_mm = numeric(), y_mm = numeric(), ring = integer())
  for (i in which(shapes %in% c(0,2,5,6,15,17,18,22:25))) {
    shape <- shapes[i]; border <- metrics$border_mm[chosen[i]]
    xy <- marker_body_3d(shape, metrics$body_radius_mm[chosen[i]])
    centre <- colMeans(xy)
    area <- sum(xy[,1L] * xy[c(2:nrow(xy),1L),2L] - xy[,2L] * xy[c(2:nrow(xy),1L),1L])
    if (area < 0) xy <- xy[nrow(xy):1L,,drop=FALSE]
    next_xy <- xy[c(2:nrow(xy),1L),,drop=FALSE]
    delta <- next_xy-xy; lengths <- sqrt(rowSums(delta^2))
    normals <- cbind(delta[,2L],-delta[,1L])/lengths
    previous <- normals[c(nrow(xy),seq_len(nrow(xy)-1L)),,drop=FALSE]
    offsets <- (normals + previous) / (1 + rowSums(normals * previous))
    outer <- xy + border * offsets
    rings <- list(outer)
    if (shape %in% c(0,2,5,6)) {
      inner <- xy - border * offsets
      if (all(rowSums((inner-centre) * (xy-centre)) > 0)) rings[[2L]] <- inner
    }
    polygon <- do.call(rbind,rings)
    footprint$kind[i] <- 2L; footprint$offset[i] <- length(vertices$x_mm)+1L; footprint$count[i] <- nrow(polygon)
    vertices$x_mm <- c(vertices$x_mm,polygon[,1L]); vertices$y_mm <- c(vertices$y_mm,polygon[,2L])
    vertices$ring <- c(vertices$ring,rep(seq_along(rings),vapply(rings,nrow,integer(1))))
  }
  list(index=index,footprints=footprint,vertices=vertices)
}

# Kinds of adjustment an emitter accepts: "nudge", "jitter", "dodge",
# "stack" (stack and fill) and "planar" (ggplot2's own x/y adjustments).
# Identity and position_project_3d() are accepted by every geometry.
position_kinds_3d <- c("nudge", "jitter", "dodge", "stack", "planar")

# Columns holding a geometry's interval along one axis: lower (NA when the
# interval starts at zero), upper, and the anchor position (NA when absent).
extent_3d <- function(lower = NA_character_, upper, centre = NA_character_) {
  if (!is.character(upper) || length(upper) != 1L || is.na(upper)) stop("upper must be one nonmissing column name.", call. = FALSE)
  for (name in c("lower", "centre")) {
    value <- get(name)
    if (!is.character(value) || length(value) != 1L) stop(name, " must be one column name or NA_character_.", call. = FALSE)
  }
  c(lower = as.character(lower), upper = upper, centre = as.character(centre))
}

#' Register a geometry emitter
#' @param space Optional function of data, params and panel_params returning a
#'   space specification. Layer-owned canonical geometry then shares coordinate
#'   munching and remunches against the final camera and viewport.
#' @param geom A ggplot2 geom prototype.
#' @param emit Function accepting data, params and panel_params.
#' @param aesthetics Additional supported aesthetics.
#' @param setup_data Optional geometry setup function.
#' @param stat_adapter Optional stat prototype.
#' @param position_check Optional extra position validation, a function of
#'   the position and the panel's scales that signals an error.
#' @param positions Position adjustments the geometry accepts besides
#'   identity: any of `"nudge"` ([position_nudge_3d()]), `"jitter"`
#'   ([position_jitter_3d()]), `"dodge"` ([position_dodge_3d()]), `"stack"`
#'   ([position_stack_3d()], [position_fill_3d()]) and `"planar"` (ggplot2's
#'   own nudge, jitter and dodge, which move x and y only).
#' @param extents Named list, by axis `"x"`, `"y"`, `"z"`, of the columns
#'   holding the geometry's interval along that axis, as character vectors
#'   `c(lower = , upper = , centre = )`; `lower` or `centre` may be `NA`.
#'   Stacking and dodging read and rewrite these columns. An axis not listed
#'   takes its own coordinate as both the interval end and the anchor.
#' @param replace Whether to replace an existing registration.
#' @param prepare_data,prepare_aesthetics Optional preparation functions applied
#'   to every layer drawing the geom inside [coord_3d()]: `prepare_data(data)`
#'   receives the layer data, `prepare_aesthetics(out, data, plot, params)` the
#'   evaluated aesthetics with the layer data, plot and layer parameters.
#' @param parameters Named list of further drawing parameters the geom accepts,
#'   with their defaults. They reach the emitter in `params`.
#' @param default_z Height of a layer without a z mapping. The default 0
#'   trains the z scale; `-Inf` places the layer on the floor without training it.
#' @param tween How [tween_3d()] pairs the layer's rows between two states.
#'   `"row"`: each row is one mark (points, text, columns), paired by group
#'   and order. `"path"` and `"polygon"`: the rows of a group form an open or
#'   closed line, resampled by arc length when the two states differ in
#'   length. `"group"` (default): the rows of a group form one shape (a
#'   surface, a mesh) that morphs row by row when its row count is unchanged
#'   and cross-fades otherwise.
#' @param vertex_rows Whether the emitter reads the vertex rows that
#'   [stat_surface_3d()] returns for a grid: one row per grid point, with the
#'   ids and corners of the triangles it starts in the columns `.face1`,
#'   `.face1_2`, `.face1_3`, `.face2`, `.face2_2` and `.face2_3`. Otherwise
#'   those rows reach the emitter as one row per triangle corner, keyed by
#'   `.face` and `.corner`.
#' @return NULL invisibly. Registers the emitter for subsequent layers.
#' @details
#' The emitter receives scale-transformed positions normalised to the panel box.
#' It returns a scene packet from [new_scene_packet()]. Vertices hold x, y, z;
#' corners index vertices; primitive offsets index corners. Style IDs index the
#' style table. Source rows and layer IDs preserve input identity.
#' @examples
#' GeomTriangle3D <- ggplot2::ggproto("GeomTriangle3D", ggplot2::Geom,
#'   required_aes = c("x", "y", "z"),
#'   default_aes = ggplot2::aes(fill = "steelblue", alpha = 1),
#'   draw_key = ggplot2::draw_key_polygon)
#' emit_triangle <- function(data, params, panel_params) {
#'   stopifnot(nrow(data) == 3L)
#'   new_scene_packet(
#'     vertices = list(x = as.double(data$x), y = as.double(data$y),
#'                     z = as.double(data$z)),
#'     corners = list(vertex = 1:3, source_row = as.integer(data$.source)),
#'     faces = c(list(offset = 1L, count = 3L, style_id = 1L,
#'       source_row = as.integer(data$.source[1]),
#'       layer_id = as.integer(data$.layer[1]), opacity = data$alpha[1]),
#'       as.list(grDevices::col2rgb(data$fill[1])[, 1] / 255)),
#'     styles = data.frame(style_id = 1L, colour = NA_character_, shade = FALSE),
#'     panel_id = panel_params$panel_id)
#' }
#' register_geom_3d(GeomTriangle3D, emit_triangle, replace = TRUE)
#' triangle <- ggplot2::layer(geom = GeomTriangle3D, stat = "identity",
#'   position = "identity", params = list())
#' d <- data.frame(x = c(0, 1, 0), y = c(0, 0, 1), z = c(0, 1, 1))
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) +
#'   layer_3d(triangle) + coord_3d()
#' @export
register_geom_3d <- function(geom, emit, aesthetics = character(), setup_data = NULL,
                             stat_adapter = NULL, position_check = NULL, replace = FALSE,
                             prepare_data = NULL, prepare_aesthetics = NULL, parameters = list(),
                             default_z = 0, positions = "nudge", extents = list(),
                             tween = c("group", "row", "path", "polygon"), space = NULL, vertex_rows = FALSE) {
  tween <- check_choice_3d(if (missing(tween)) "group" else tween, c("group", "row", "path", "polygon"), "tween")
  if (!inherits(geom, "Geom")) stop("geom must be a ggplot2 Geom prototype.", call. = FALSE)
  for (name in c("emit", "setup_data", "position_check", "prepare_data", "prepare_aesthetics", "space")) {
    value <- get(name)
    if (!is.function(value) && !(name != "emit" && is.null(value))) stop(name, " must be a function", if (name != "emit") " or NULL", ".", call. = FALSE)
  }
  if (!is.null(stat_adapter) && !inherits(stat_adapter, "Stat")) stop("stat_adapter must be a Stat prototype or NULL.", call. = FALSE)
  if (!is.list(parameters) || (length(parameters) && (is.null(names(parameters)) || any(!nzchar(names(parameters)))))) stop("parameters must be a named list.", call. = FALSE)
  positions <- check_choices_3d(positions, position_kinds_3d, "positions")
  if (!is.list(extents) || !all(names(extents) %in% c("x", "y", "z")) ||
      !all(vapply(extents, function(e) is.character(e) && setequal(names(e), c("lower", "upper", "centre")), logical(1)))) {
    stop("extents must be a list named x, y or z, with lower, upper and centre column names in each entry.", call. = FALSE)
  }
  check_flag_3d(replace, "replace")
  check_flag_3d(vertex_rows, "vertex_rows")
  if (!is.numeric(default_z) || length(default_z) != 1L || is.na(default_z)) stop("default_z must be one nonmissing number.", call. = FALSE)
  name <- class(geom)[1L]
  if (exists(name, .emitters_3d, inherits = FALSE) && !replace) stop("Emitter already registered for ", name, ".", call. = FALSE)
  .emitters_3d[[name]] <- list(name = name, geom = geom, emit = emit, aesthetics = aesthetics,
                              setup_data = setup_data, stat_adapter = stat_adapter, position_check = position_check,
                              prepare_data = prepare_data, prepare_aesthetics = prepare_aesthetics,
                              parameters = parameters, default_z = default_z,
                              positions = positions, extents = extents, tween = tween, space = space,
                              vertex_rows = vertex_rows)
  if (exists(".layer_components_3d", envir = topenv(), inherits = FALSE)) {
    rm(list = ls(.layer_components_3d), envir = .layer_components_3d)
  }
  invisible(NULL)
}

# Drawing parameters of the geoms that draw triangulated surfaces.
surface_parameters_3d <- list(outline = NULL, edges = NULL, alpha_mode = "face", shading = "flat", material = NULL, hatch = NULL, texture = NULL)

# Per-corner attributes of a smooth-shaded layer: the unit vertex normals of
# face corners and, where the fill varies within a face, the encoded sRGB fill
# channels of every face corner. Other corners carry NA.
smooth_corners_3d <- function(data, primitives, kinds, counts, normalised = FALSE) {
  owner <- rep.int(seq_along(counts), counts)
  face <- kinds[owner] == "faces"
  out <- list()
  if (all(c("nx", "ny", "nz") %in% names(data))) {
    normal <- matrix(NA_real_, length(primitives), 3L)
    n <- cbind(data$nx, data$ny, data$nz)[primitives[face], , drop = FALSE]
    size <- sqrt(rowSums(n^2))
    good <- is.finite(size) & size > 0
    if (!normalised) n[good, ] <- n[good, , drop = FALSE] / size[good]
    n[!good, ] <- NA_real_
    normal[face, ] <- n
    out[c("normal_x", "normal_y", "normal_z")] <- lapply(1:3, function(k) normal[, k])
  }
  fill <- data$fill
  if (!is.null(fill) && any(face)) {
    key <- match(fill[primitives], unique(fill[primitives]))
    varies <- tapply(key[face], owner[face], function(k) any(k != k[1L]))
    if (any(varies)) {
      rgb <- matrix(NA_real_, length(primitives), 3L)
      painted <- face & !is.na(fill[primitives])
      rgb[painted, ] <- t(colour_channels_3d(fill[primitives[painted]])) / 255
      out[c("red", "green", "blue")] <- lapply(1:3, function(k) rgb[, k])
    }
  }
  out
}

# A line-end gap in millimetres, from a number of millimetres or a grid unit.
gap_mm_3d <- function(gap) {
  if (is.null(gap)) return(0)
  if (grid::is.unit(gap)) gap <- grid::convertWidth(gap, "mm", valueOnly = TRUE)
  if (!is.numeric(gap) || length(gap) != 1L || !is.finite(gap) || gap < 0)
    stop("start_gap and end_gap must be one non-negative length in millimetres or a grid unit.", call. = FALSE)
  as.double(gap)
}

# Drawing parameters every 3D geom accepts, with their defaults.
scene_draw_formals_3d <- function() {
  alist(data = , panel_params = , coord = , .emitter = , .layer_id = 1L,
    na.rm = FALSE, occlusion = "depth", shade = FALSE, hidden = "hide",
    method = "grid", max_edge = Inf, wireframe = FALSE,
    lineend = "butt", linejoin = "round", linemitre = 10,
    arrow = NULL, arrow.fill = NULL, start_gap = 0, end_gap = 0, parse = FALSE, check_overlap = FALSE, clear = FALSE,
    size.unit = "mm", rule = "evenodd", base = 0, cap = "both",
    width = NULL, depth = NULL, onto = "zmin", .project = NULL,
    render = "marker", edl = 1, raster = FALSE, cast_shadow = NULL, clip_planes = NULL, .key_context = NULL)
}

find_emitter_3d <- function(geom) {
  if (!is.null(geom$scene_entry)) return(geom$scene_entry)
  for (name in class(geom)) {
    entry <- .emitters_3d[[name]]
    if (!is.null(entry)) return(entry)
  }
  NULL
}

scene_geom_3d <- function(parent, entry) {
  ggplot2::ggproto(NULL, parent,
    scene_entry = entry,
    required_aes = if (entry$name == "GeomSegment") c("x", "y") else parent$required_aes,
    optional_aes = union(parent$optional_aes, c(z_aesthetics, interactive_aesthetics_3d, entry$aesthetics, ".tween_group",
      if (entry$name == "GeomSegment") c("xend", "yend"))),
    extra_params = union(parent$extra_params, c(".emitter", ".layer_id", ".project", ".key_context", "occlusion", "shade", "hidden", "method", "max_edge", "wireframe", "render", "edl", "raster", "cast_shadow", "clip_planes")),
    handle_na = function(data, params) data,
    setup_data = function(data, params) {
      if (entry$name == "GeomSegment") {
        for (axis in c("x", "y", "z")) if (is.null(data[[paste0(axis, "end")]])) data[[paste0(axis, "end")]] <- data[[axis]]
      }
      if (!is.null(entry$setup_data)) data <- entry$setup_data(data, params)
      else if (entry$name != "GeomSegment") data <- parent$setup_data(data, params)
      data
    },
    draw_panel = scene_draw_panel_3d(entry)
  )
}

# The formals of draw_panel are the parameters ggplot2 passes to the geom: the
# common set and the parameters registered with the emitter.
scene_draw_panel_3d <- function(entry) {
  draw <- function() {
    params <- as.list(environment(), all.names = TRUE)
    if (!inherits(params$coord, "Coord3D")) stop("3D layers require coord_3d().", call. = FALSE)
    drawn <- emit_scene_3d(params$data, params[setdiff(names(params), c("data", "panel_params", "coord", ".layer_id"))],
      params$panel_params, params$.layer_id)
    if (inherits(drawn, "grob")) return(drawn)
    # A packet resolved at draw time stays in the panel while still empty.
    if (isTRUE(attr(drawn, "draw_time"))) grid::gTree(packet = drawn, cl = "scene_layer_grob") else scene_layer_grob(drawn)
  }
  arguments <- scene_draw_formals_3d()
  arguments$.emitter <- entry$name
  arguments[names(entry$parameters)] <- entry$parameters
  formals(draw) <- arguments
  draw
}

# An emitter returns a scene packet, or an annotation grob drawn over the scene.
emit_scene_3d <- function(data, params, panel_params, layer_id) {
  check_3d_build(!is.null(panel_params$camera) && !is.null(panel_params$ranges$z))
  entry <- .emitters_3d[[params$.emitter]]
  if (is.null(entry)) stop("Unknown 3D emitter: ", params$.emitter, call. = FALSE)
  if (is.function(entry$space)) {
    panel_params$space_context <- bind_space_3d(entry$space(data, params, panel_params), panel_params)
  }
  recipe <- list(data = data, params = params, panel_params = panel_params, layer_id = layer_id)
  if (is.null(data$.source)) data$.source <- seq_len(nrow(data))
  if (!is.null(data$.origin)) data$.source <- data$.origin
  data$.layer <- rep.int(as.integer(layer_id), nrow(data))
  params$occlusion <- match.arg(params$occlusion %or3d% "depth", c("depth", "overlay"))
  params$hidden <- match.arg(params$hidden %or3d% "hide", c("hide", "dashed", "show", "see_through"))
  if (identical(params$hidden, "see_through") && !identical(entry$name, "GeomText"))
    stop("hidden = \"see_through\" applies to text layers.", call. = FALSE)
  if (identical(entry$name, "GeomPoint") && params$hidden != "hide") stop("Hidden-line policies require stroke geometry.", call. = FALSE)
  if (identical(entry$name, "GeomText") && !params$hidden %in% c("hide", "see_through"))
    stop("Text layers take hidden = \"hide\" or \"see_through\".", call. = FALSE)
  params$render <- match.arg(params$render %or3d% "marker", c("marker", "splat"))
  if (params$render == "splat" && entry$name != "GeomPoint") stop("render = \"splat\" requires a point layer.", call. = FALSE)
  edl <- params$edl %or3d% 1
  if (!is.numeric(edl) || length(edl) != 1L || !is.finite(edl) || edl < 0) stop("edl must be a nonnegative number.", call. = FALSE)
  raster <- if ("raster" %in% names(entry$parameters)) FALSE else params$raster %or3d% FALSE
  if (!is.logical(raster) || length(raster) != 1L || is.na(raster)) stop("raster must be TRUE or FALSE.", call. = FALSE)
  cast_shadow <- params$cast_shadow
  if (!is.null(cast_shadow) && (!is.logical(cast_shadow) || length(cast_shadow) != 1L || is.na(cast_shadow)))
    stop("cast_shadow must be TRUE or FALSE.", call. = FALSE)
  if (!is.null(params$texture)) data <- texture_coordinates_3d(data)
  data <- normalise_positions_3d(data, panel_params)
  params$.space_context <- panel_params$space_context
  params$.space_munch <- panel_params$space_munch
  params$.band_scales <- params$.key_context$band_scales
  params$clip_planes <- layer_clip_planes_3d(params$clip_planes, panel_params)
  if ("edges" %in% names(entry$parameters)) {
    params$edges <- layer_stroke_default_3d(params$edges, panel_params$coord_params$edges)
    params$outline <- layer_stroke_default_3d(params$outline, panel_params$coord_params$outline)
  }
  packet <- if (is.null(params$.project)) entry$emit(data, params, panel_params) else emit_projected_3d(entry, data, params, panel_params)
  if (inherits(packet, "grob")) return(packet)
  if (!is.null(panel_params$space_context) && !isTRUE(attr(packet, "space_mapped")) && !isTRUE(attr(packet, "model_space"))) {
    packet <- space_packet_3d(packet, panel_params$space_context)
  }
  unstyled <- packet
  if (!is.null(panel_params$space_context)) packet <- panel_params$space_context$space$style_packet(packet, panel_params$space_context)
  camera_free <- isTRUE(panel_params$space_context$linear_action) && isTRUE(attr(packet, "space_mapped"))
  if (camera_free) attr(packet, "space_unstyled") <- unstyled
  validate_scene_packet(packet)
  if (raster && nrow(packet$styles)) packet$styles$raster <- TRUE
  if (!is.null(cast_shadow) && nrow(packet$styles)) packet$styles$cast_shadow <- cast_shadow
  if (identical(params$hidden, "see_through") && length(packet$text$offset))
    packet$text$see_through <- rep(TRUE, length(packet$text$offset))
  frame <- frame_of_3d(panel_params)
  if (length(params$clip_planes) || !isTRUE(frame$identity)) packet <- scene_expand_lattices_3d(packet)
  # Packets already placed in model space, such as rigid glyphs, skip the
  # frame; outside the identity frame they are cut by their anchors instead.
  model_space <- isTRUE(attr(packet, "model_space"))
  # Cutting and framing rebuild the geometry, which is validated again.
  rebuilt <- FALSE
  if (length(params$clip_planes) && (!model_space || isTRUE(frame$identity))) {
    packet <- clip_packet_planes_3d(packet, params$clip_planes)
    attr(packet, "parent") <- NULL
    rebuilt <- TRUE
  }
  if ((!is.null(panel_params$space_context) && !camera_free) || isTRUE(attr(packet, "draw_time"))) attr(packet, "draw_recipe") <- recipe
  if (!model_space && !isTRUE(frame$identity)) {
    packet <- frame_packet_3d(frame, packet, panel_params$camera$clip_data)
    rebuilt <- TRUE
  }
  if (rebuilt) validate_scene_packet(packet)
  if (isTRUE(params$clear) && length(packet$text$offset)) {
    attr(packet, "clear_text") <- TRUE
    attr(packet, "check_overlap") <- isTRUE(params$check_overlap)
  }
  packet
}

`%or3d%` <- function(x, y) if (is.null(x)) y else x

# Sheet of each face: the connected component of the faces that share a vertex
# position. The label is the smallest face index of the component, reached by
# taking the minimum over shared vertices and then following labels to their
# own label until nothing changes.
connected_face_sheets_3d <- function(x, y, z, face) {
  o <- order(x, y, z, method = "radix")
  vertex <- integer(length(x))
  vertex[o] <- cumsum(c(TRUE, diff(x[o]) != 0 | diff(y[o]) != 0 | diff(z[o]) != 0))
  label <- seq_len(max(face))
  repeat {
    corner <- label[face]
    o <- order(vertex, corner, method = "radix"); first <- o[!duplicated(vertex[o])]
    smallest <- integer(max(vertex)); smallest[vertex[first]] <- corner[first]
    via <- smallest[vertex]
    o <- order(face, via, method = "radix"); first <- o[!duplicated(face[o])]
    updated <- label; updated[face[first]] <- pmin(label[face[first]], via[first])
    repeat {
      jumped <- updated[updated]
      if (identical(jumped, updated)) break
      updated <- jumped
    }
    if (identical(updated, label)) return(label)
    label <- updated
  }
}

# Aesthetics of a halo behind screen text, named as in ggrepel.
text_halo_aesthetics_3d <- c("bg.colour", "bg.r")

# Shared styles of primitives and their own paint: `opacity` per primitive
# (alpha times the alpha of its paint colour) and `face_fill`, the fill of
# each face primitive (NA for other kinds), which the faces table carries.
# Faces and quadrics are painted by their fill; a quadric's stays a style.
# `fill`, when given, holds one colour per primitive that replaces the fill
# of its rows; given as colour codes, face_fill is returned as colour codes.
styles_3d <- function(data, rows, kinds, params, fill = NULL) {
  defaults <- list(colour = "black", fill = NA_character_, alpha = 1, linewidth = 0.5,
                   size = 1.5, shape = 19, linetype = 1, label = "", family = "", fontface = 1,
                   hjust = 0.5, vjust = 0.5, angle = 0, stroke = 0.5)
  # Label boxes behind text: padding and corner radius in mm, border colour.
  # Halo around text: colour and radius (bg.colour and bg.r aesthetics).
  if (length(kinds) != length(rows)) kinds <- rep_len(kinds, length(rows))
  extra <- c(intersect(c("label_padding", "label_r", "border_colour"), names(data)), intersect(c("bg.colour", "bg.r"), names(data)))
  given <- c(intersect(names(defaults), names(data)), extra)
  values <- stats::setNames(lapply(given, function(name) data[[name]][rows]), given)
  coded <- inherits(fill, "colour_codes_3d")
  if (!is.null(fill)) values$fill <- if (coded) fill$index else fill
  # Primitives of one kind with the same aesthetics share their paint, so it
  # is worked out once per distinct combination, at its first primitive.
  inputs <- row_groups_3d(c(unname(values), list(kinds)))
  first <- inputs$first
  kinds <- kinds[first]
  styles <- data.frame(style_id = seq_along(first))
  for (name in names(defaults)) styles[[name]] <- if (name %in% names(values)) values[[name]][first] else rep(defaults[[name]], length(first))
  if (coded) styles$fill <- fill$colours[fill$index[first]]
  # Classed labels (factors, dates) are drawn by their printed value, as grid's as.graphicsAnnot() does.
  if (is.object(styles$label) && !is.list(styles$label)) styles$label <- as.character(styles$label)
  for (name in extra) styles[[sub("bg.", "halo_", name, fixed = TRUE)]] <- values[[name]][first]
  face <- kinds == "faces"
  surface <- kinds %in% c("faces", "quadrics")
  styles$colour[surface] <- NA_character_
  alpha <- styles$alpha
  alpha[is.na(alpha)] <- 1
  chosen <- ifelse(surface, styles$fill, styles$colour)
  filled <- kinds == "markers" & styles$shape %in% 21:25 & !is.na(styles$fill)
  chosen[filled] <- styles$fill[filled]
  opacity <- as.double(alpha * colour_channels_3d(chosen, alpha = TRUE)[4L, ] / 255)
  face_fill <- ifelse(face, styles$fill, NA_character_)
  styles$fill[face] <- NA_character_
  styles$alpha <- 1
  if (!is.null(params$alpha_mode)) styles$alpha_mode <- rep(check_choice_3d(params$alpha_mode, c("face", "surface"), "alpha_mode"), length(first))
  groups <- row_groups_3d(as.list(styles[setdiff(names(styles), "style_id")]))
  representatives <- groups$first
  index <- groups$id[inputs$id]
  opacity <- opacity[inputs$id]
  face_fill <- if (coded) colour_codes_3d(face_fill, inputs$id) else face_fill[inputs$id]
  styles <- slice_rows_3d(styles, representatives)
  styles$style_id <- seq_len(nrow(styles))
  for (name in intersect(c("colour", "fill", "border_colour", "halo_colour"), names(styles))) {
    palette <- unique(styles[[name]])
    rgb <- grDevices::col2rgb(palette, alpha = TRUE)
    hex <- ifelse(is.na(palette), NA_character_, grDevices::rgb(rgb[1, ], rgb[2, ], rgb[3, ], maxColorValue = 255))
    styles[[name]] <- hex[match(styles[[name]], palette)]
  }
  styles$shade <- isTRUE(params$shade)
  hatch <- params$hatch
  if (inherits(hatch, "ggplot3d_hatch") && hatch$space == "screen") {
    styles$hatch_angle <- ifelse(surface[representatives], hatch$angle, NA_real_)
    styles$hatch_spacing <- hatch$spacing
    styles$hatch_cross <- hatch$cross
    styles$hatch_tone <- hatch$tone
    styles$hatch_colour <- hatch$colour
    styles$hatch_linewidth <- hatch$linewidth
    styles$hatch_alpha <- hatch$alpha
  }
  if (identical(params$render, "splat")) {
    styles$render <- "splat"
    styles$edl <- as.double(params$edl %or3d% 1)
  }
  styles$arrow <- I(rep(list(params[["arrow"]]), nrow(styles)))
  styles$arrow_fill <- params$arrow.fill %or3d% styles$colour
  gaps <- c(gap_mm_3d(params$start_gap), gap_mm_3d(params$end_gap))
  if (any(gaps > 0)) { styles$gap_start_mm <- gaps[1L]; styles$gap_end_mm <- gaps[2L] }
  styles$fontsize <- styles$size * text_size_pt_3d(params$size.unit)
  if (isTRUE(params$parse)) styles$label <- I(lapply(as.character(styles$label), function(x) parse(text = x)))
  list(styles = styles, opacity = opacity, index = index, face_fill = face_fill)
}

# Shared styles of primitives (styles_3d()) with the layer's material.
layer_styles_3d <- function(data, rows, kinds, params, fill = NULL) {
  material <- styles_3d(data, rows, kinds, params, fill)
  if (!is.null(params$material)) material$styles$material_id <- 1L
  material
}

# The partition of a layer's primitives: 2 for overlays, else 1.
layer_partition_3d <- function(params) if (identical(params$occlusion, "overlay")) 2L else 1L

# Whether each face of a face matrix has a fill: its own (`fill`, one per
# face) or that of its first row.
painted_faces_3d <- function(faces, data, fill = NULL) {
  if (is.null(fill)) return(!is.na(data$fill[faces[, 1L]]))
  if (inherits(fill, "colour_codes_3d")) return(!is.na(fill$colours)[fill$index])
  !is.na(fill)
}

vertex_identity_3d <- function(data, columns) {
  if (!nrow(data)) return(integer())
  values <- data[columns]
  order <- do.call(order, c(values, list(method = "radix")))
  id <- integer(nrow(data));id[order] <- cumsum(!duplicated(values[order, , drop = FALSE]))
  id
}

# `fill`, when given, holds one colour per primitive that replaces the fill
# of its rows: faces whose rows are shared vertices take a colour that is not
# a property of their rows (the flat colour of a face from its mean fill).
# Band splitting and munching rebuild primitives from rows, so before them
# every corner becomes a row of its own that carries its primitive's colour.
packet_from_primitives_3d <- function(data, primitives, kinds, params, panel_id, counts, fill = NULL) {
  if (!length(primitives)) return(new_scene_packet(panel_id = panel_id))
  banded <- any(paste0(".band_", names(params$.band_scales)) %in% names(data))
  if (!is.null(fill) && (banded || !is.null(params$.space_context))) {
    data <- slice_rows_3d(data, primitives)
    data$fill <- fill[rep.int(seq_along(counts), counts)]
    primitives <- seq_along(primitives)
    fill <- NULL
  }
  if (length(params$.band_scales)) {
    split <- band_split_primitives_3d(data, primitives, kinds, counts, params)
    data <- split$data; primitives <- split$primitives; kinds <- split$kinds
    counts <- split$counts; params <- split$params
  }
  space_mapped <- !is.null(params$.space_context)
  if (space_mapped) {
    context <- list(space_context = params$.space_context)
    munched <- params$.space_munch(data, primitives, kinds, counts, context)
    data <- munched$data; primitives <- munched$primitives
    kinds <- munched$kinds; counts <- munched$counts
    params$.munch_start <- munched$start; params$.munch_end <- munched$end
    params$.vertex_key <- NULL
    if(!length(primitives)) return(new_scene_packet(panel_id=panel_id))
  }
  offsets <- cumsum(c(1L, counts[-length(counts)]))
  rows <- primitives[offsets]
  # Per primitive its flat normal as three columns, NA where undefined: a
  # face takes the mean of its unit vertex normals, renormalised.
  normals <- NULL
  if (all(c("nx", "ny", "nz") %in% names(data)))
    normals <- face_normals_cpp(as.double(data$nx), as.double(data$ny), as.double(data$nz),
      as.integer(primitives), as.integer(counts), kinds == "faces")
  sheets <- NULL
  if (all(c(".band_nx", ".band_ny", ".band_nz") %in% names(data)))
    normals <- lapply(data[c(".band_nx", ".band_ny", ".band_nz")], function(column) {
      value <- as.double(column[rows])
      ifelse(is.finite(value), value, NA_real_)
    })
  if (identical(params$alpha_mode, "surface")) {
    owner <- rep.int(seq_along(counts), counts)
    corner <- kinds[owner] == "faces"
    sheets <- integer(length(rows))
    if (any(corner)) {
      p <- primitives[corner]
      sheets[unique(owner[corner])] <- connected_face_sheets_3d(data$x[p], data$y[p], data$z[p], match(owner[corner], unique(owner[corner])))
    }
  }
  material <- layer_styles_3d(data, rows, kinds, params, fill)
  texture <- texture_argument_3d(params$texture)
  if (!is.null(texture)) {
    uv <- texture_corners_3d(data, primitives, kinds, counts, texture)
    material <- texture_styles_3d(material, data, rows, kinds, counts, texture, uv)
  }
  compact <- compact_rows_cpp(as.integer(primitives), nrow(data))
  used <- compact$rows
  vertices <- lapply(data[c("x", "y", "z")], function(column) as.double(column[used]))
  if (!is.null(data$.w)) vertices$w <- as.double(data$.w[used])
  corners <- list(vertex = compact$index,
                  source_row = as.integer(data$.source[primitives]))
  if (identical(params$shading, "smooth")) corners <- c(corners, smooth_corners_3d(data, primitives, kinds, counts, isTRUE(params$.band_normals)))
  if (!is.null(texture)) corners <- c(corners, uv)
  if (!is.null(params$.vertex_key)) {
    key <- params$.vertex_key[used]
    representatives <- !duplicated(key)
    vertices <- lapply(data[used[representatives], c("x", "y", "z"), drop = FALSE], as.double)
    if (!is.null(data$.w)) vertices$w <- as.double(data$.w[used[representatives]])
    corners$vertex <- match(params$.vertex_key[primitives], key[representatives])
  }
  tables <- list()
  for (kind in unique(kinds)) {
    i <- which(kinds == kind)
    # A packet of one kind takes every primitive, in order.
    every <- length(i) == length(kinds)
    pick <- function(x) if (every) x else x[i]
    style <- pick(material$index)
    tables[[kind]] <- list(primitive_id = i, layer_id = data$.layer[pick(rows)],
      source_row = as.integer(data$.source[pick(rows)]), style_id = style, offset = pick(offsets), count = pick(counts),
      partition = rep.int(layer_partition_3d(params), length(i)), opacity = pick(material$opacity))
    if (kind == "faces") {
      if (!is.null(texture)) tables[[kind]]$coverage_opaque <- pick(material$coverage_opaque)
      if (!is.null(normals)) tables[[kind]][face_normal_columns_3d] <- lapply(normals, pick)
      tables[[kind]] <- c(tables[[kind]], face_fill_table_3d(pick(material$face_fill), alpha = FALSE))
      if (!is.null(sheets)) tables[[kind]]$sheet <- sheets[i]
    }
    if (kind == "polylines") {
      tables[[kind]]$width_mm <- paint_metrics_3d(material$styles)$width_mm[style]
      tables[[kind]]$cap <- rep.int(match(params$lineend %or3d% "butt", c("butt", "round", "square")) - 1L, length(i))
      tables[[kind]]$join <- rep.int(match(params$linejoin %or3d% "round", c("round", "mitre", "bevel")) - 1L, length(i))
      tables[[kind]]$mitre_limit <- rep(params$linemitre %or3d% 10, length(i))
      tables[[kind]]$hidden <- rep.int(match(params$hidden %or3d% "hide", c("hide", "dashed", "show")) - 1L, length(i))
      arrow <- params[["arrow"]]
      tables[[kind]]$arrow_start <- rep(!is.null(arrow) && arrow$ends %in% c(1L, 3L), length(i))
      tables[[kind]]$arrow_end <- rep(!is.null(arrow) && arrow$ends %in% c(2L, 3L), length(i))
      if (space_mapped) {
        tables[[kind]]$arrow_start <- tables[[kind]]$arrow_start & params$.munch_start[i]
        tables[[kind]]$arrow_end <- tables[[kind]]$arrow_end & params$.munch_end[i]
      }
      # A point (.cut_x, .cut_y, .cut_z) on a path's first or last row gives the
      # line along which that end of the stroke is cut; it becomes a vertex of
      # its own.
      if (!space_mapped && all(c(".cut_x", ".cut_y", ".cut_z") %in% names(data))) {
        ends <- list(start = primitives[offsets[i]], end = primitives[offsets[i] + counts[i] - 1L])
        for (end in names(ends)) {
          point <- cbind(data$.cut_x, data$.cut_y, data$.cut_z)[ends[[end]], , drop = FALSE]
          given <- rowSums(is.finite(point)) == 3L
          ids <- integer(length(given))
          if (any(given)) {
            ids[given] <- length(vertices$x) + seq_len(sum(given))
            for (k in 1:3) vertices[[k]] <- c(vertices[[k]], as.double(point[given, k]))
            if (!is.null(vertices$w)) vertices$w <- c(vertices$w, rep(1, sum(given)))
          }
          tables[[kind]][[paste0("cut_", end)]] <- as.integer(ids)
        }
      }
    }
    if (kind == "text") {
      for (key in c("hjust", "vjust", "angle")) tables[[kind]][[key]] <- material$styles[[key]][style]
      measured <- unique(style)
      extent <- text_room_3d(text_extent_mm_3d(material$styles[measured, , drop = FALSE]))
      tables[[kind]]$width_mm <- extent[match(style, measured), 1L]
      tables[[kind]]$height_mm <- extent[match(style, measured), 2L]
    }
  }
  if ("markers" %in% kinds) {
    i <- which(kinds == "markers")
    style <- material$index[i]
    footprints <- marker_footprints_3d(material$styles)
    tables$markers$footprint_id <- footprints$index[style]
    tables$footprints <- footprints$footprints
    tables$footprint_vertices <- footprints$vertices
  }
  packet <- do.call(scene_packet_3d, c(list(vertices = vertices, corners = corners), tables,
                             list(styles = material$styles, panel_id = panel_id,
                                  materials = material_table_3d(params$material))))
  if (space_mapped) {
    attr(packet, "space_mapped") <- TRUE
    attr(packet, "model_space") <- TRUE
  }
  packet
}

valid_rows_3d <- function(data, params, columns = c("x", "y", "z")) {
  valid <- Reduce(`&`, lapply(data[columns], is.finite))
  if (any(!valid) && !isTRUE(params$na.rm)) warning("Removed ", sum(!valid), " rows with missing 3D positions.", call. = FALSE)
  valid
}

nondegenerate_triangles_3d <- function(data, faces) {
  a <- as.matrix(data[faces[, 2L], c("x", "y", "z")]) - as.matrix(data[faces[, 1L], c("x", "y", "z")])
  b <- as.matrix(data[faces[, 3L], c("x", "y", "z")]) - as.matrix(data[faces[, 1L], c("x", "y", "z")])
  normal <- a[, c(2L, 3L, 1L), drop = FALSE] * b[, c(3L, 1L, 2L), drop = FALSE] -
    a[, c(3L, 1L, 2L), drop = FALSE] * b[, c(2L, 3L, 1L), drop = FALSE]
  sqrt(rowSums(normal^2)) > 256 * .Machine$double.eps * pmax(rowSums(a^2), rowSums(b^2))
}

unique_edges_3d <- function(edges, vertex, mesh = rep.int(1L, length(vertex))) {
  a <- edges[, 1L]; b <- edges[, 2L]
  edges[!duplicated(data.frame(mesh = mesh[a], a = pmin(vertex[a], vertex[b]),
                              b = pmax(vertex[a], vertex[b]))), , drop = FALSE]
}

# `fill`, when given, holds one colour per face of a matrix of faces, or a
# list of such vectors parallel to a list of matrices, replacing the fill of
# the faces' rows; `edge_fill` one per edge, by default the fill of its first
# row.
packet_from_faces_edges_3d <- function(data, faces, edges, params, panel_params, fill = NULL, edge_fill = NULL) {
  if (is.matrix(faces)) faces <- list(faces)
  if (!is.null(fill) && !is.list(fill)) fill <- list(fill)
  if (isTRUE(params$wireframe)) {
    faces <- list(); fill <- NULL
    if (all(is.na(data$colour))) data$colour <- "grey30"
  }
  if (is.null(params$texture) && !".band_fill" %in% names(data)) {
    painted <- if (is.null(fill)) lapply(faces, painted_faces_3d, data = data) else lapply(fill, Negate(is.na))
    faces <- Map(function(f, keep) if (all(keep)) f else f[keep, , drop = FALSE], faces, painted)
    if (!is.null(fill)) fill <- Map(function(x, keep) if (all(keep)) x else x[keep], fill, painted)
  }
  stroked <- !is.na(data$colour[edges[, 1L]])
  edges <- edges[stroked, , drop = FALSE]
  counts <- unlist(lapply(faces, function(f) rep.int(ncol(f), nrow(f))), use.names = FALSE)
  if (!is.null(fill)) fill <- c(unlist(fill, use.names = FALSE), if (is.null(edge_fill)) data$fill[edges[, 1L]] else edge_fill[stroked])
  packet_from_primitives_3d(data, corner_rows_cpp(faces, edges),
    c(rep("faces", length(counts)), rep("polylines", nrow(edges))), params, panel_params$panel_id,
    c(counts, rep.int(2L, nrow(edges))), fill)
}

emit_points_3d <- function(data, params, panel_params) {
  if (is.character(data$shape)) {
    identity_coord <- ggplot2::ggproto(NULL, ggplot2::Coord, transform = function(data, panel_params) data)
    data$shape <- ggplot2::GeomPoint$draw_panel(data, panel_params, identity_coord)$pch
  }
  rows <- which(valid_rows_3d(data, params))
  packet_from_primitives_3d(data, rows, rep("markers", length(rows)), params, panel_params$panel_id, rep.int(1L, length(rows)))
}

emit_text_3d <- function(data, params, panel_params) {
  rows <- which(valid_rows_3d(data, params) & !is.na(data$label))
  packet_from_primitives_3d(data, rows, rep("text", length(rows)), params, panel_params$panel_id, rep.int(1L, length(rows)))
}

emit_paths_3d <- function(data, params, panel_params) {
  valid <- valid_rows_3d(data, params)
  fields <- intersect(c("colour", "linewidth", "alpha", "linetype"), names(data))
  rows <- order(match(data$group, unique(data$group)), seq_len(nrow(data)))
  a <- head(rows, -1L); b <- tail(rows, -1L)
  good <- data$group[a] == data$group[b] & valid[a] & valid[b]
  a <- a[good]; b <- b[good]
  same <- rep(TRUE, max(0L, length(a) - 1L))
  for (field in fields) {
    ids <- match(data[[field]], unique(data[[field]]))
    same <- same & ids[head(a, -1L)] == ids[tail(a, -1L)]
  }
  start <- c(TRUE, head(b, -1L) != tail(a, -1L) | !same)[seq_along(a)]
  counts <- diff(c(which(start), length(a) + 1L)) + 1L
  counts <- counts[seq_len(sum(start))]
  positions <- seq_along(a) + cumsum(start)
  primitives <- integer(length(a) + sum(start))
  primitives[positions] <- b
  primitives[positions[start] - 1L] <- a[start]
  packet_from_primitives_3d(data, primitives, rep("polylines", length(counts)), params, panel_params$panel_id, counts)
}

emit_segments_3d <- function(data, params, panel_params) {
  valid <- valid_rows_3d(data, params, c("x", "y", "z", "xend", "yend", "zend"))
  data <- data[valid, , drop = FALSE]
  ends <- data
  ends[c("x", "y", "z")] <- data[c("xend", "yend", "zend")]
  all <- rbind(data, ends)
  n <- nrow(data)
  primitives <- as.vector(rbind(seq_len(n), seq_len(n) + n))
  packet_from_primitives_3d(all, primitives, rep("polylines", n), params, panel_params$panel_id, rep.int(2L, n))
}

# The value an optional column takes in rows of a packet that lacks it.
scene_optional_default_3d <- function(column) {
  switch(column, coverage_opaque = TRUE, clip_data = TRUE, see_through = FALSE, cut_start = 0L, cut_end = 0L, sheet = 1L, NA_real_)
}

# The packets are validated; merging only shifts their indices within the
# checked totals, so the merged packet is valid as well.
merge_scene_packets <- function(packets, panel_id) {
  packets <- unname(packets)
  if (!length(packets)) return(new_scene_packet(panel_id = panel_id))
  lapply(packets, validate_scene_packet)
  schema <- scene_schemas()
  sizes <- vapply(packets, function(p) c(vertex = length(p$vertices$x),
    corner = length(p$corners$vertex), footprint = length(p$footprints$kind),
    footprint_vertex = length(p$footprint_vertices$x_mm), style = nrow(p$styles),
    primitive = sum(vapply(p[c("faces", "polylines", "markers", "text", "quadrics")],
                           function(t) length(t$primitive_id), integer(1))) +
      sum(p$lattices$grids$cell_count)), numeric(6))
  totals <- rowSums(sizes)
  scene_assert(all(totals <= .Machine$integer.max), "merged packet exceeds integer index capacity")
  shifts <- sizes
  for (key in rownames(sizes)) shifts[key, ] <- c(0, head(cumsum(sizes[key, ]), -1L))
  material_count <- vapply(packets, function(p) nrow(p$materials), integer(1))
  material_shift <- c(0L, head(cumsum(material_count), -1L))
  texture_count <- vapply(packets, function(p) max(c(0L, p$styles$texture_id), na.rm = TRUE), numeric(1))
  texture_shift <- c(0L, head(cumsum(texture_count), -1L))
  # Validated index columns are integer, so a zero shift keeps them as they are.
  shifted <- function(x, by) if (by == 0) x else as.integer(x + by)
  for (j in seq_along(packets)) {
    packet <- packets[[j]]
    shift <- shifts[, j]
    packet$corners$vertex <- shifted(packet$corners$vertex, shift[["vertex"]])
    packet$footprints$offset <- as.integer(ifelse(packet$footprints$count == 0L, 1L,
      packet$footprints$offset + shift[["footprint_vertex"]]))
    next_id <- shift[["primitive"]]
    for (kind in c("faces", "polylines", "markers", "text")) {
      tab <- packet[[kind]]
      tab$primitive_id <- seq_along(tab$primitive_id) + as.integer(next_id)
      next_id <- next_id + length(tab$primitive_id)
      if (kind == "faces" && !is.null(packet$lattices)) {
        grids <- packet$lattices$grids
        grids$primitive_id <- as.integer(next_id + 1 + c(0, cumsum(grids$cell_count))[seq_along(grids$cell_count)])
        next_id <- next_id + sum(grids$cell_count)
        grids$style_id <- shifted(grids$style_id, shift[["style"]])
        grids$vertex_offset <- shifted(grids$vertex_offset, shift[["vertex"]])
        packet$lattices$grids <- grids
      }
      tab$offset <- shifted(tab$offset, shift[["corner"]])
      tab$style_id <- shifted(tab$style_id, shift[["style"]])
      if (kind == "markers") tab$footprint_id <- shifted(tab$footprint_id, shift[["footprint"]])
      for (column in intersect(c("cut_start", "cut_end"), names(tab)))
        tab[[column]] <- as.integer(ifelse(tab[[column]] > 0L, tab[[column]] + shift[["vertex"]], 0L))
      packet[[kind]] <- tab
    }
    quadric <- packet$quadrics
    quadric$primitive_id <- seq_along(quadric$primitive_id) + as.integer(next_id)
    quadric$style_id <- as.integer(quadric$style_id + shift[["style"]])
    packet$quadrics <- quadric
    packet$styles$style_id <- as.integer(packet$styles$style_id + shift[["style"]])
    if (!is.null(packet$styles$material_id)) packet$styles$material_id <- as.integer(packet$styles$material_id + material_shift[j])
    if (!is.null(packet$styles$texture_id)) packet$styles$texture_id <- as.integer(packet$styles$texture_id + texture_shift[j])
    packets[[j]] <- packet
  }
  # Coverage and data clipping default to TRUE; corner attributes to NA.
  optional <- scene_optional_schemas()
  tables <- lapply(names(schema), function(kind) {
    extra <- names(optional[[kind]])
    extra <- extra[extra %in% unlist(lapply(packets, function(p) names(p[[kind]])))]
    columns <- lapply(c(names(schema[[kind]]), extra), function(column) {
      parts <- lapply(packets, function(p) p[[kind]][[column]] %or3d%
        rep(scene_optional_default_3d(column), length(p[[kind]][[1L]])))
      if (length(parts) == 1L) parts[[1L]] else unlist(parts, use.names = FALSE)
    })
    names(columns) <- c(names(schema[[kind]]), extra)
    columns
  })
  names(tables) <- names(schema)
  styles <- lapply(packets, `[[`, "styles")
  columns <- unique(unlist(lapply(styles, names), use.names = FALSE))
  styles <- lapply(styles, function(s) {
    for (column in setdiff(columns, names(s))) s[[column]] <- rep(NA, nrow(s))
    s[columns]
  })
  material <- lapply(columns, function(column) {
    values <- lapply(styles, `[[`, column)
    value <- do.call(c, values)
    if (any(vapply(values, inherits, logical(1), "AsIs"))) value <- I(value)
    value
  })
  names(material) <- columns
  material <- structure(material, class = "data.frame", row.names = .set_row_names(as.integer(totals[["style"]])))
  result <- c(list(schema_version = scene_schema_version, panel_id = as.integer(panel_id),
                   style_count = as.integer(totals[["style"]])), tables,
              list(styles = material, materials = merge_materials_3d(packets)))
  latticed <- Filter(Negate(is.null), lapply(packets, `[[`, "lattices"))
  if (length(latticed)) result$lattices <- merge_lattice_tables_3d(latticed)
  class(result) <- "ggplot3d_scene_packet"
  splats <- unlist(lapply(packets, attr, "splats"), recursive = FALSE)
  if (length(splats)) attr(result, "splats") <- splats
  result
}

# Lattice tables of several packets, one after another; an optional column
# that only some of them have is NA in the others.
merge_lattice_tables_3d <- function(lattices) {
  schema <- scene_lattice_schemas()
  optional <- scene_lattice_optional_schemas()
  out <- lapply(names(schema), function(name) {
    extra <- names(optional[[name]])
    extra <- extra[extra %in% unlist(lapply(lattices, function(l) names(l[[name]])))]
    columns <- lapply(c(names(schema[[name]]), extra), function(column) {
      parts <- lapply(lattices, function(l) l[[name]][[column]] %or3d% rep(NA_real_, length(l[[name]][[1L]])))
      if (length(parts) == 1L) parts[[1L]] else unlist(parts, use.names = FALSE)
    })
    stats::setNames(columns, c(names(schema[[name]]), extra))
  })
  stats::setNames(out, names(schema))
}

merge_materials_3d <- function(packets) {
  bind_material_tables_3d(lapply(packets, `[[`, "materials"))
}

# Packets keep their lattices when `lattices` is TRUE; otherwise they are
# expanded into faces.
collect_scene_layers <- function(panel, panel_params, theme, lattices = FALSE) {
  result <- list(packets = list(), underlay = list(), overlay = list())
  extra <- frame_of_3d(panel_params)$scene_packets
  if (is.function(extra)) result$packets <- extra(panel_params, theme)
  result$frame_packets <- length(result$packets)
  for (grob in panel) {
    if (is.null(grob) || inherits(grob, "zeroGrob") || inherits(grob, "null")) next
    if (inherits(grob, "scene_layer_grob")) result$packets[[length(result$packets) + 1L]] <- if (lattices) grob$packet else scene_expand_lattices_3d(grob$packet)
    else if (inherits(grob, "scene_underlay_grob")) result$underlay[[length(result$underlay) + 1L]] <- grob
    else if (inherits(grob, "scene_overlay_grob")) result$overlay[[length(result$overlay) + 1L]] <- grob
    else stop("Unsupported nonempty panel grob: ", class(grob)[1L], ". Register a 3D emitter or explicit decoration adapter.", call. = FALSE)
  }
  result
}

# Marks placed by one coordinate per row accept every adjustment.
mark_positions_3d <- c("nudge", "jitter", "dodge", "stack", "planar")
register_geom_3d(ggplot2::GeomPoint, emit_points_3d, positions = mark_positions_3d, tween = "row")
register_geom_3d(ggplot2::GeomPath, emit_paths_3d, positions = mark_positions_3d, tween = "path")
register_geom_3d(ggplot2::GeomLine, emit_paths_3d, positions = mark_positions_3d, tween = "path")
register_geom_3d(ggplot2::GeomSegment, emit_segments_3d, positions = c("nudge", "jitter", "dodge"), tween = "row")
register_geom_3d(ggplot2::GeomText, emit_text_3d, aesthetics = text_halo_aesthetics_3d, parameters = list(clear = TRUE),
  positions = mark_positions_3d, tween = "row")
# geom_blank() and expand_limits() train scales and draw nothing.
register_geom_3d(ggplot2::GeomBlank, function(data, params, panel_params) {
  new_scene_packet(vertices = list(x = numeric(), y = numeric(), z = numeric()))
}, positions = mark_positions_3d)

# Geom constructors share their stat constructor's preprocessing and expose
# the selected stat in the conventional third argument.
geom_from_stat_3d <- function(stat) {
  geom <- get(stat, mode = "function")
  args <- formals(geom)
  default_geom <- args$geom
  default_stat <- NULL
  replace_layer <- function(expr) {
    if (!is.call(expr)) return(expr)
    if (identical(expr[[1L]], as.name("make_layer_3d"))) {
      default_stat <<- expr[[5L]]
      expr[[2L]] <- default_geom
      expr[[5L]] <- as.name("stat")
      expr$default_stat <- default_stat
      return(expr)
    }
    for (i in seq_along(expr)[-1L]) expr[[i]] <- replace_layer(expr[[i]])
    expr
  }
  body(geom) <- replace_layer(body(geom))
  if (is.null(default_stat)) stop("A geom factory requires a shared layer constructor.", call. = FALSE)
  names(args)[names(args) == "geom"] <- "stat"
  args$stat <- default_stat
  formals(geom) <- args
  geom
}
