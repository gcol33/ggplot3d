GeomBracket3D <- ggplot2::ggproto("GeomBracket3D", ggplot2::Geom,
  required_aes = c("x", "y", "xend", "yend"),
  optional_aes = c("label", "zend"),
  default_aes = ggplot2::aes(colour = "black", linewidth = 0.5, linetype = 1, alpha = NA,
    size = 3.88, family = "", fontface = 1, lineheight = 1.2, hjust = 0.5, vjust = 0.5, angle = 0),
  draw_key = ggplot2::draw_key_path
)

#' Brackets and dimension lines between two points
#'
#' Marks the span from (`x`, `y`, `z`) to (`xend`, `yend`, `zend`) with a line
#' set off to one side and an optional label at its middle. `type = "bracket"`
#' draws a bracket whose tips point back at the two ends, as
#' `ggsignif::geom_signif()` and `ggpubr::geom_bracket()` mark compared
#' groups. `type = "dimension"` draws a dimension line as in technical
#' drawing: extension lines from the two ends, and a line between them whose
#' arrowheads end on the extension lines.
#'
#' The offset is in units of the panel box, so `offset = c(0, 0, 0.05)` lifts
#' the line by 5% of the box height whatever the z scale. Without a `zend`
#' mapping the span is level at `z`. The label is placed beside the middle of the
#' line on the side of the offset, 0.8 mm clear of the line on the page at any
#' zoom, the same gap as between axis labels and their ticks. Setting `hjust` or `vjust`
#' places the label by that justification at the middle of the line instead.
#' Like other data, parts outside the panel box are clipped;
#' dimension lines drawn outside an object at the edge of the box need
#' `coord_3d(clip_data = FALSE)`.
#' @param mapping,data,stat,position,...,na.rm,show.legend,inherit.aes Standard
#'   layer arguments. `...` takes fixed aesthetics and the 3D drawing
#'   parameters, and `arrow` replaces the arrowheads of dimension lines.
#' @param type `"bracket"` or `"dimension"`.
#' @param offset Displacement of the line from the two ends, a vector
#'   `c(x, y, z)` in fractions of the panel box.
#' @param tip_length Length of the bracket tips in fractions of the panel box;
#'   extension lines start half this length clear of the two ends. Tips never
#'   reach past the two ends.
#' @return A ggplot2 layer.
#' @section Aesthetics:
#' `x`, `y`, `xend` and `yend` are required; `z`, `zend`, `label`, `colour`,
#' `linewidth`, `linetype`, `alpha` and the text aesthetics `size`, `family`,
#' `fontface`, `lineheight`, `hjust`, `vjust` and `angle` are optional.
#' @examples
#' cols <- data.frame(x = 1:3, y = 1, z = c(4, 7, 5))
#' pair <- data.frame(x = 1, xend = 2, y = 1, yend = 1, z = 7.5, label = "p = 0.01")
#' p <- ggplot2::ggplot(cols, ggplot2::aes(x, y, z = z)) +
#'   geom_col_3d() +
#'   geom_bracket_3d(ggplot2::aes(xend = xend, yend = yend, label = label), data = pair) +
#'   coord_3d(clip_data = FALSE)
#' \donttest{
#' p
#' }
#'
#' \donttest{
#' box <- data.frame(x = 0, y = 0, z = 0, xend = 4, yend = 0, zend = 0, label = "4 m")
#' ggplot2::ggplot(box, ggplot2::aes(x, y, z = z, xend = xend, yend = yend,
#'                                 zend = zend, label = label)) +
#'   geom_bracket_3d(type = "dimension", offset = c(0, -0.08, 0)) +
#'   coord_3d(clip_data = FALSE)
#' }
#' @export
geom_bracket_3d <- function(mapping = NULL, data = NULL, stat = "identity", position = "identity", ...,
                            type = c("bracket", "dimension"), offset = c(0, 0, 0.05), tip_length = 0.02,
                            na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  type <- match.arg(type)
  check_bracket_offset_3d(offset, tip_length)
  make_layer_3d(GeomBracket3D, mapping, data, stat, position,
    c(list(type = type, offset = offset, tip_length = tip_length, na.rm = na.rm), list(...)),
    show.legend, inherit.aes)
}

check_bracket_offset_3d <- function(offset, tip_length) {
  if (!is.numeric(offset) || length(offset) != 3L || any(!is.finite(offset)) || all(offset == 0)) {
    stop("offset must be three finite numbers c(x, y, z), not all zero.", call. = FALSE)
  }
  if (!is.numeric(tip_length) || length(tip_length) != 1L || !is.finite(tip_length) || tip_length < 0) {
    stop("tip_length must be a nonnegative number.", call. = FALSE)
  }
}

# Rows of data repeated once per point of each path, with the positions of the
# k points of row i taken from row i of points[[1]], ..., points[[k]].
path_rows_3d <- function(data, points) {
  k <- length(points)
  rows <- data[rep(seq_len(nrow(data)), each = k), , drop = FALSE]
  for (j in seq_len(3L)) rows[[c("x", "y", "z")[j]]] <- as.vector(do.call(rbind, lapply(points, function(p) p[, j])))
  rows
}

emit_paths_of_3d <- function(data, points, params, panel_params) {
  k <- length(points); n <- nrow(data)
  packet_from_primitives_3d(path_rows_3d(data, points), seq_len(k * n), rep("polylines", n), params,
    panel_params$panel_id, rep.int(k, n))
}

emit_brackets_3d <- function(data, params, panel_params) {
  data$zend <- data$zend %or3d% data$z
  data <- data[valid_rows_3d(data, params, c("x", "y", "z", "xend", "yend", "zend")), , drop = FALSE]
  if (!nrow(data)) return(new_scene_packet(panel_id = panel_params$panel_id))
  check_bracket_offset_3d(params$offset, params$tip_length)
  offset <- matrix(params$offset, nrow(data), 3L, byrow = TRUE)
  away <- offset / sqrt(sum(params$offset^2))
  tip <- min(params$tip_length, sqrt(sum(params$offset^2)))
  a <- unname(as.matrix(data[c("x", "y", "z")])); b <- unname(as.matrix(data[c("xend", "yend", "zend")]))
  start <- a + offset; end <- b + offset
  packets <- if (identical(params$type, "dimension")) {
    gap <- tip / 2
    plain <- params; plain$arrow <- NULL
    params$arrow <- params[["arrow"]] %or3d% grid::arrow(angle = 20, length = grid::unit(2, "mm"), ends = "both", type = "closed")
    list(emit_paths_of_3d(data, list(a + gap * away, start), plain, panel_params),
         emit_paths_of_3d(data, list(b + gap * away, end), plain, panel_params),
         emit_paths_of_3d(data, list(start, end), params, panel_params))
  } else {
    list(emit_paths_of_3d(data, list(start - tip * away, start, end, end - tip * away), params, panel_params))
  }
  if (!is.null(data$label)) {
    labels <- data
    labels[c("x", "y", "z")] <- as.data.frame((start + end) / 2)
    centred <- labels$hjust == 0.5 & labels$vjust == 0.5
    if (any(centred) && !is.null(panel_params$camera)) {
      # The mark beside which the label stands: the line and the tips or
      # extension lines, which all lie on the side opposite the offset.
      page <- page_projector_3d(panel_params)
      ends <- if (identical(params$type, "dimension")) list(start, end, a + tip / 2 * away, b + tip / 2 * away)
        else list(start, end, start - tip * away, end - tip * away)
      stroke <- max(vapply(packets, function(p) max(c(0, p$polylines$width_mm)), numeric(1)))
      label_styles <- styles_3d(labels, seq_len(nrow(labels)), "text", params)$styles
      extent <- text_room_3d(text_extent_mm_3d(label_styles))
      fontsize <- style_fontsize_3d(label_styles)
      for (i in which(centred)) {
        mark <- page(do.call(rbind, lapply(ends, function(p) p[i, ])))
        middle <- unlist(labels[i, c("x", "y", "z")])
        side <- page(rbind(middle, middle + away[i, ]))
        if (!all(is.finite(c(mark, side)))) next
        centre <- text_beside_mark_3d(mark, rotated_extent_3d(extent[i, , drop = FALSE], labels$angle[i])[1L, ],
          text_gap_mm_3d(fontsize[i]) + stroke / 2, prefer = side[2L, ] - side[1L, ], free_side = FALSE)
        just <- text_just_at_3d(centre, extent[i, ], labels$angle[i])
        labels$hjust[i] <- just[1L]; labels$vjust[i] <- just[2L]
      }
    }
    packets[[length(packets) + 1L]] <- emit_text_3d(labels, params, panel_params)
  }
  packet <- merge_scene_packets(packets, panel_params$panel_id)
  if (!is.null(data$label)) attr(packet, "draw_time") <- TRUE
  packet
}


# Page millimetres of positions in the normalised panel box, for the camera and
# panel size of `panel_params` (a 100 mm square before the panel size is
# known); NA for points at or behind the eye. With `mapped = TRUE` the
# positions are already in frame coordinates, as in scene packets.
page_projector_3d <- function(panel_params, mapped = FALSE) {
  camera <- panel_params$camera
  viewport <- panel_params$viewport %or3d% new_scene_viewport(100, 100)
  basis <- frame_basis_3d(camera, viewport)
  frame <- frame_of_3d(panel_params)
  function(xyz) {
    if (!is.matrix(xyz)) xyz <- matrix(xyz, ncol = 3L)
    p <- frame_positions_3d(if (mapped) xyz else frame$map(xyz), camera, basis, behind = "na")
    cbind(p[, 1L] * viewport$width_mm, p[, 2L] * viewport$height_mm)
  }
}

# Offset in page millimetres from the midpoint of a straight mark to the centre
# of a text box `size` mm wide and high set beside it. The first two rows of
# `page` are the ends of the mark's line and further rows its other points
# (ticks, tips). The box stands on one side of that line, `gap` mm beyond every
# point of the mark along the line's normal (clear_of_bar_3d), so it clears the
# whole mark whatever its slant on the page. `prefer` is a page direction
# picking the side, and the normal of a mark seen end-on. With `free_side`, the
# side whose box meets fewer `obstacles` (page boxes x0, y0, x1, y1) is taken,
# then the side of `prefer`, then the upper side.
text_beside_mark_3d <- function(page, size, gap, prefer = c(0, 1), free_side = TRUE,
                                obstacles = matrix(numeric(), 0L, 4L)) {
  along <- page[2L, ] - page[1L, ]
  normal <- c(-along[2L], along[1L])
  if (sqrt(sum(normal^2)) < 1e-9) normal <- prefer
  if (sqrt(sum(normal^2)) < 1e-9) normal <- c(0, 1)
  normal <- normal / sqrt(sum(normal^2))
  sides <- list(normal, -normal)
  midpoint <- (page[1L, ] + page[2L, ]) / 2
  offsets <- lapply(sides, function(n) n * clear_of_bar_3d(page, n, size, gap))
  hits <- vapply(offsets, function(o) {
    if (!free_side || !nrow(obstacles)) return(0)
    box <- c(midpoint + o - size / 2, midpoint + o + size / 2)
    sum(obstacles[, 1L] < box[3L] & obstacles[, 3L] > box[1L] & obstacles[, 2L] < box[4L] & obstacles[, 4L] > box[2L])
  }, numeric(1))
  toward <- vapply(sides, function(n) sum(n * prefer), numeric(1))
  up <- vapply(sides, function(n) n[2L], numeric(1))
  offsets[[order(hits, -round(toward, 9), -up)[1L]]]
}

# hjust and vjust that put the centre of a text box `extent` mm wide and high,
# turned by `angle` degrees, at page offset `offset` mm from its anchor.
text_just_at_3d <- function(offset, extent, angle = 0) {
  a <- angle * pi / 180
  local <- c(cos(a) * offset[1L] + sin(a) * offset[2L], -sin(a) * offset[1L] + cos(a) * offset[2L])
  0.5 - local / pmax(extent, 1e-6)
}

# hjust and vjust, one row per page direction, that set a text box wholly on
# the side each direction points to, anchored at the point of its boundary
# opposite that side: the box edge, not an inscribed circle, so a diagonal
# direction puts a corner at the anchor. A zero direction centres the box.
text_just_away_3d <- function(direction) {
  m <- apply(abs(direction), 1L, max)
  scale <- ifelse(m > 0, m, 1)
  0.5 - 0.5 * direction / scale
}

register_geom_3d(GeomBracket3D, emit_brackets_3d,
  parameters = list(type = "bracket", offset = c(0, 0, 0.05), tip_length = 0.02))
