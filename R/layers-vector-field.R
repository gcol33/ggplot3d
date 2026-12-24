vector_norm_3d <- function(data) sqrt(rowSums(as.matrix(data[c("u", "v", "w")])^2))

prepare_vectors_3d <- function(out, data, plot, params) {
  if (!all(c("x", "y", "z", "u", "v", "w") %in% names(out))) return(out)
  out$norm <- vector_norm_3d(out)
  length <- rep(params$scale, nrow(out))
  if (isTRUE(params$normalise)) length <- ifelse(out$norm > 0, length / out$norm, 0)
  pivot <- switch(params$pivot, tail = 0, middle = 0.5, tip = 1)
  for (i in seq_len(3L)) {
    axis <- c("x", "y", "z")[i]
    delta <- out[[c("u", "v", "w")[i]]] * length
    out[[paste0(axis, "end")]] <- out[[axis]] + (1 - pivot) * delta
    out[[axis]] <- out[[axis]] - pivot * delta
  }
  out
}

GeomQuiver3D <- ggplot2::ggproto("GeomQuiver3D", ggplot2::Geom,
  required_aes = c("x", "y", "z", "xend", "yend", "zend"),
  optional_aes = c("u", "v", "w", "norm"),
  default_aes = ggplot2::aes(colour = "grey25", fill = "grey50", linewidth = 0.5, linetype = 1, alpha = 1),
  draw_key = ggplot2::draw_key_path
)

vector_maps_3d <- function(direction, radial, axial) {
  maps <- align_z_3d(direction)
  for (i in seq_len(nrow(direction))) maps[, , i] <- sweep(maps[, , i], 2L, c(radial[i], radial[i], axial[i]), "*")
  maps
}

# Shafts (kind 2) and heads (kind 3, radius ratio 0) of filled vectors as
# quadrics from `base` along `axis` (mapped box positions and offsets) with
# radius `radius` in model units about the model-space `direction`; rows
# without fill keep the mesh of `mesh_rows(rows)`, drawn by its edges.
emit_vector_solids_3d <- function(data, base, axis, direction, radius, kind, ratio, params, panel_params, mesh_rows) {
  analytic <- !is.na(data$fill) & rowSums(axis^2) > 0
  packets <- list()
  if (any(!analytic)) packets$mesh <- mesh_rows(which(!analytic))
  if (any(analytic)) {
    rows <- which(analytic)
    basis <- align_z_3d(direction[rows, , drop = FALSE])
    maps <- array(0, c(3L, 3L, length(rows))); fixed <- maps
    for (i in seq_along(rows)) {
      maps[, 1:2, i] <- basis[, 1:2, i] * radius[rows[i]]
      fixed[, 3L, i] <- axis[rows[i], ]
    }
    packets$quadric <- emit_quadric_instances_3d(data[rows, , drop = FALSE], NULL, maps, rep("model", length(rows)), kind,
      params, panel_params, fixed = fixed, radius_ratio = ratio, centre = base[rows, , drop = FALSE])
  }
  merge_emitted_3d(unname(packets), panel_params)
}

# Cone heads of vectors from `start` to `end` (mapped box positions) in the
# aspect-scaled model space: direction, length, unit direction, head length,
# the head axis as a box offset (tip minus base centre) and the base radius.
vector_heads_3d <- function(start, end, scale, head_length, head_width) {
  direction <- sweep(end - start, 2L, scale, "*")
  length <- sqrt(rowSums(direction^2))
  unit <- direction / length
  head <- length * head_length
  list(direction = direction, length = length, unit = unit, head = head,
       axis = sweep(unit * head, 2L, scale, "/"), radius = length * head_width)
}

# Mapped box positions of each cone head's apex followed by `n` points on its
# base circle, one matrix of n + 1 rows per vector.
vector_head_outline_3d <- function(start, end, scale, head_length, head_width, n = 32L) {
  heads <- vector_heads_3d(start, end, scale, head_length, head_width)
  frames <- align_z_3d(heads$direction)
  theta <- 2 * pi * (seq_len(n) - 1L) / n
  ring <- cbind(cos(theta), sin(theta))
  lapply(seq_len(nrow(start)), function(i) {
    circle <- sweep(ring %*% t(frames[, 1:2, i]) * heads$radius[i], 2L, scale, "/")
    rbind(end[i, ], sweep(circle, 2L, end[i, ] - heads$axis[i, ], "+"))
  })
}

emit_vectors_3d <- function(data, params, panel_params) {
  frame <- frame_of_3d(panel_params)
  scale <- model_scale_3d(panel_params)
  start <- frame$map(as.matrix(data[c("x", "y", "z")]))
  end <- frame$map(as.matrix(data[c("xend", "yend", "zend")]))
  heads <- vector_heads_3d(start, end, scale, if (params$head == "cone") params$head_length else 0, params$head_width)
  keep <- is.finite(heads$length) & heads$length > 0
  heads <- lapply(heads, function(v) if (is.matrix(v)) v[keep, , drop = FALSE] else v[keep])
  data <- data[keep, , drop = FALSE]
  start <- start[keep, , drop = FALSE]; end <- end[keep, , drop = FALSE]
  if (!nrow(data)) return(new_scene_packet(panel_id = panel_params$panel_id))
  direction <- heads$direction; length <- heads$length
  unit_direction <- heads$unit; head <- heads$head
  packets <- list()
  if (params$shaft == "line") {
    shaft <- data
    tip <- end - heads$axis
    shaft[c("x", "y", "z")] <- as.data.frame(start)
    shaft[c("xend", "yend", "zend")] <- as.data.frame(tip)
    line_params <- params
    if (params$head == "flat") line_params$arrow <- grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")
    packets[[1L]] <- emit_segments_3d(shaft, line_params, panel_params)
  } else if (params$shaft == "tube") {
    tip <- end - heads$axis
    packets[[1L]] <- emit_vector_solids_3d(data, start, tip - start, direction, length * params$shaft_width,
      2L, 1, params, panel_params, function(rows) {
        mesh <- glyph_mesh_3d("cylinder", params$detail)
        mesh$vertices[, 3L] <- mesh$vertices[, 3L] + 1
        maps <- vector_maps_3d(direction[rows, , drop = FALSE], length[rows] * params$shaft_width, (length[rows] - head[rows]) / 2)
        emit_glyph_instances_3d(data[rows, , drop = FALSE], maps, rep("model", length(rows)), mesh, params, panel_params)
      })
  }
  if (params$head == "flat" && params$shaft != "line") {
    arrow <- data
    base <- end - sweep(unit_direction * (length * 0.25), 2L, scale, "/")
    arrow[c("x", "y", "z")] <- as.data.frame(base)
    arrow[c("xend", "yend", "zend")] <- as.data.frame(end)
    line_params <- params
    line_params$arrow <- grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")
    packets[[length(packets) + 1L]] <- emit_segments_3d(arrow, line_params, panel_params)
  }
  if (params$head == "cone" && params$head_length > 0 && params$head_width > 0) {
    axis <- heads$axis
    packets[[length(packets) + 1L]] <- emit_vector_solids_3d(data, end - axis, axis, direction, heads$radius,
      3L, 0, params, panel_params, function(rows) {
        mesh <- glyph_mesh_3d("cone", params$detail)
        mesh$vertices[, 3L] <- mesh$vertices[, 3L] - 1
        anchors <- data[rows, , drop = FALSE]
        anchors[c("x", "y", "z")] <- anchors[c("xend", "yend", "zend")]
        maps <- vector_maps_3d(direction[rows, , drop = FALSE], length[rows] * params$head_width, head[rows] / 2)
        emit_glyph_instances_3d(anchors, maps, rep("model", length(rows)), mesh, params, panel_params)
      })
  }
  packet <- merge_emitted_3d(packets, panel_params)
  attr(packet, "model_space") <- TRUE
  packet
}

vector_parameters_3d <- list(scale = 1, normalise = FALSE, pivot = "tail", head = "cone",
  shaft = "line", head_length = 0.25, head_width = 0.1, shaft_width = 0.025, detail = 1L)
register_geom_3d(GeomQuiver3D, emit_vectors_3d,
  prepare_aesthetics = prepare_vectors_3d, parameters = vector_parameters_3d,
  positions = c("nudge", "jitter"), tween = "row",
  extents = list(x = extent_3d("x", "xend"), y = extent_3d("y", "yend"), z = extent_3d("z", "zend")))

vector_layer_3d <- function(mapping, data, stat, position, extra, scale, normalise, pivot, head, shaft,
                            head_length, head_width, shaft_width, detail, shade, na.rm, show.legend, inherit.aes) {
  for (name in c("scale", "head_length", "head_width", "shaft_width")) {
    value <- get(name)
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value < 0) stop(name, " must be nonnegative.", call. = FALSE)
  }
  if (head_length > 1) stop("head_length must be at most one.", call. = FALSE)
  make_layer_3d(GeomQuiver3D, mapping, data, stat, position,
    stats_params_3d(list(scale = scale, normalise = check_flag_3d(normalise, "normalise"),
      pivot = match.arg(pivot, c("tail", "middle", "tip")), head = match.arg(head, c("cone", "flat", "none")),
      shaft = match.arg(shaft, c("line", "tube", "none")), head_length = head_length,
      head_width = head_width, shaft_width = shaft_width, detail = check_detail_3d(detail),
      shade = shade, na.rm = na.rm), extra), show.legend, inherit.aes)
}

#' Vector fields with solid cone heads
#'
#' Maps x/y/z as anchors and u/v/w as vector components in original data
#' units. Endpoints are transformed by the position scales. Cone orientation
#' is calculated from the resulting endpoints after frame and aspect mapping.
#' Filled cone heads and tube shafts are analytic quadrics (Sigg et al.
#' 2006) with exact outlines and per-sample depth; heads without a fill are
#' drawn by the edges of a cone mesh of `detail` subdivisions.
#' `normalise = TRUE` makes the input vectors unit length before applying
#' `scale`. Computed variables `norm`, `xend`, `yend`, `zend` are available
#' through `after_stat()`. Zero-length vectors draw no geometry.
#' @param mapping,data,stat,position,...,na.rm,show.legend,inherit.aes Standard layer arguments.
#' @param scale Nonnegative vector length multiplier.
#' @param normalise Whether to normalise the input vectors.
#' @param pivot Anchor location: `"tail"`, `"middle"` or `"tip"`.
#' @param head Head type: solid `"cone"`, a `"flat"` arrow, or `"none"`.
#' @param shaft Shaft geometry: `"line"`, `"tube"` or `"none"`.
#' @param head_length,head_width Head length and base radius as fractions of vector length.
#' @param shaft_width Tube radius as a fraction of vector length.
#' @param detail Glyph mesh subdivision, from 0 to 6.
#' @param shade Whether to apply lighting.
#' @return A ggplot2 layer.
#' @examples
#' d <- expand.grid(x = -1:1, y = -1:1, z = 0:1)
#' d$u <- -d$y; d$v <- d$x; d$w <- 0.5
#' p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z, u = u, v = v, w = w,
#'                                fill = ggplot2::after_stat(norm))) +
#'   geom_quiver_3d(scale = 0.4) + coord_3d()
#' \donttest{
#' p
#' }
#' @export
geom_quiver_3d <- function(mapping = NULL, data = NULL, stat = "identity", position = "identity", ...,
                           scale = 1, normalise = FALSE, pivot = "tail", head = "cone", shaft = "line",
                           head_length = 0.25, head_width = 0.1, shaft_width = 0.025, detail = 1L,
                           shade = TRUE, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  vector_layer_3d(mapping, data, stat, position, list(...), scale, normalise, pivot, head, shaft,
    head_length, head_width, shaft_width, detail, shade, na.rm, show.legend, inherit.aes)
}

#' @rdname geom_quiver_3d
#' @export
geom_cone_3d <- function(mapping = NULL, data = NULL, stat = "identity", position = "identity", ...,
                         scale = 1, normalise = FALSE, pivot = "tail", head_width = 0.25, detail = 1L,
                         shade = TRUE, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  vector_layer_3d(mapping, data, stat, position, list(...), scale, normalise, pivot, "cone", "none",
    1, head_width, 0, detail, shade, na.rm, show.legend, inherit.aes)
}
