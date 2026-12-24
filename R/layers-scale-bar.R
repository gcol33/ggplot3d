GeomScaleBar3D <- ggplot2::ggproto("GeomScaleBar3D", ggplot2::GeomBlank,
  default_aes = ggplot2::aes(colour = "black", linewidth = 0.6, alpha = NA,
    size = 3, family = "", fontface = 1, lineheight = 1.2))

#' A scale bar lying in a coordinate plane
#'
#' Draws a bar of the given length in original data units, with in-plane end
#' ticks and a label at the same depth. Perspective foreshortens it together
#' with that plane. It measures distance locally at its own position. The end
#' ticks cross the bar by 2.75 pt on each side at the plane's page scale, the
#' length of ggplot2's default axis ticks, whatever the zoom. The label is placed
#' 0.8 mm beside the bar, on the side that meets fewer of the points and
#' lines of the scene, and above the bar when both sides meet as many.
#' The annotation uses the trained scales and leaves their ranges unchanged.
#' @param axis Axis along which the bar measures distance: `"x"`, `"y"`, `"z"`.
#' @param length Positive bar length in original data units.
#' @param unit Text appended to the length.
#' @param plane `"floor"`, a box pane name, `"xy"`, `"xz"`, `"yz"`, or a
#'   `list(axis = , at = )` plane as in [position_project_3d()].
#' @param at Optional named numeric position in original data units. Missing
#'   coordinates start one tenth of the way across the trained panel range;
#'   the plane fixes the coordinate perpendicular to it.
#' @param label Label text, defaulting to the length and unit.
#' @param ... Fixed appearance such as `colour`, `linewidth` and text `size`.
#' @return A ggplot2 layer.
#' @examples
#' d <- data.frame(x = c(0, 1000), y = c(0, 1000), z = c(0, 100))
#' ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_point_3d() +
#'   annotation_scale_3d(length = 100, unit = "m") +
#'   coord_3d(projection = "perspective")
#' @export
annotation_scale_3d <- function(axis = "x", length = 1, unit = "", plane = "floor", at = NULL,
                                label = NULL, ...) {
  axis <- match.arg(axis, c("x", "y", "z"))
  if (!is.numeric(length) || length(length) != 1L || !is.finite(length) || length <= 0) stop("length must be positive and finite.", call. = FALSE)
  if (!is.character(unit) || length(unit) != 1L || is.na(unit)) stop("unit must be one string.", call. = FALSE)
  if (!is.null(at) && (!is.numeric(at) || is.null(names(at)) || anyDuplicated(names(at)) ||
      !all(names(at) %in% c("x", "y", "z")) || any(!is.finite(at)))) stop("at must be a named finite x/y/z position.", call. = FALSE)
  if (is.null(label)) label <- trimws(paste(format(length, trim = TRUE), unit))
  if (!is.character(label) || length(label) != 1L || is.na(label)) stop("label must be one string.", call. = FALSE)
  if (is.character(plane) && length(plane) == 1L && plane %in% text_planes_3d) {
    plane <- paste0(setdiff(c("x", "y", "z"), strsplit(plane, "", fixed = TRUE)[[1L]]), "min")
  }
  targets <- project_spec_3d(plane)
  make_layer_3d(GeomScaleBar3D, NULL, data.frame(.annotation = 1), "identity", "identity",
    c(list(axis = axis, bar_length = length, unit = unit, targets = targets, at = at, label = label), list(...)), FALSE, FALSE)
}

emit_scale_bar_3d <- function(data, params, panel_params) {
  axes <- c("x", "y", "z"); a <- match(params$axis, axes)
  view <- panel_params[[params$axis]]
  if (isTRUE(view$is_discrete())) stop("A scale bar needs a continuous axis.", call. = FALSE)
  targets <- projection_targets_3d(list(onto = params$targets, axes = NULL), panel_params)
  if (length(targets) != 1L || targets[[1L]]$axis == a) stop("Choose one plane containing the scale-bar axis.", call. = FALSE)
  target <- targets[[1L]]; b <- setdiff(1:3, c(a, target$axis))
  start <- stats::setNames(rep(0.1, 3L), axes)
  for (axis in names(params$at)) start[[axis]] <- scale_unit_3d(axis, params$at[[axis]], panel_params)
  start[target$axis] <- target$value
  raw <- view$get_transformation()$inverse(panel_params$ranges[[params$axis]][1L] + start[a] * diff(panel_params$ranges[[params$axis]]))
  end <- start; end[a] <- scale_unit_3d(params$axis, raw + params$bar_length, panel_params)
  if (any(!is.finite(c(start, end))) || any(c(start, end) < 0 | c(start, end) > 1)) {
    stop("The complete scale bar must fit inside the panel; reduce length or change at.", call. = FALSE)
  }
  page <- page_projector_3d(panel_params)
  # Page millimetres per box unit in the bar's plane: the longer of the page
  # images of a unit step along its two in-plane axes at the bar's start, which
  # stays finite when the plane is seen edge-on.
  steps <- rbind(start, start, start); steps[2L, a] <- steps[2L, a] + 1e-3; steps[3L, b] <- steps[3L, b] + 1e-3
  on_page <- page(steps)
  per_unit <- max(sqrt(rowSums(sweep(on_page[2:3, , drop = FALSE], 2L, on_page[1L, ])^2))) / 1e-3
  half <- if (is.finite(per_unit) && per_unit > 0) scale_bar_tick_mm_3d / per_unit else 0.008
  vertices <- rbind(start, end, start, start, end, end)
  vertices[c(3, 5), b] <- vertices[c(3, 5), b] - half
  vertices[c(4, 6), b] <- vertices[c(4, 6), b] + half
  rows <- data[rep(1L, 6L), , drop = FALSE]
  rows[axes] <- as.data.frame(vertices)
  line <- packet_from_primitives_3d(rows, 1:6, rep("polylines", 3L), params, panel_params$panel_id, rep.int(2L, 3L))
  text <- data[1L, , drop = FALSE]
  text[axes] <- as.list((start + end) / 2)
  text$label <- params$label; text$angle <- 0; text$hjust <- 0.5; text$vjust <- 0.5
  projected <- page(vertices)
  material <- styles_3d(text, 1L, "text", params)
  extent <- pmax(text_extent_mm_3d(material$styles)[1L, ], 1e-6)
  marks <- panel_params$scene_marks
  obstacles <- if (length(marks)) scene_obstacles_3d(marks, page_projector_3d(panel_params, mapped = TRUE),
    panel_params$camera$pre %or3d% diag(4)) else matrix(numeric(), 0L, 4L)
  # Before the scene is known, at build time, the side away from the centre
  # of the box on the page stands in for the side free of data.
  prefer <- c(0, 1)
  if (is.null(marks) && all(is.finite(projected))) {
    prefer <- (projected[1L, ] + projected[2L, ]) / 2 - page(c(0.5, 0.5, 0.5))[1L, ]
    prefer[!is.finite(prefer)] <- 0
  }
  centre <- if (all(is.finite(projected))) text_beside_mark_3d(projected, text_room_3d(extent),
    text_gap_mm_3d(style_fontsize_3d(material$styles)[1L]) + max(line$polylines$width_mm) / 2, prefer = prefer, obstacles = obstacles) else c(0, 0)
  text$hjust <- 0.5 - centre[1L] / extent[1L]; text$vjust <- 0.5 - centre[2L] / extent[2L]
  packet <- merge_scene_packets(list(line, emit_text_3d(text, params, panel_params)), panel_params$panel_id)
  attr(packet, "draw_time") <- TRUE
  packet
}

# Length in millimetres by which each end tick crosses the bar on either side:
# 2.75 pt, ggplot2's default axis.ticks.length.
scale_bar_tick_mm_3d <- 2.75 * 25.4 / 72.27

# Distance along the unit page normal from the bar's midpoint to the centre of a
# label box `size` mm wide and high, chosen so the box stands `gap` mm beyond
# every page point of the bar and its ticks along that normal. The box then
# clears the whole line through the bar (separating axis), not only the
# midpoint, whatever the bar's slant on the page.
clear_of_bar_3d <- function(page, normal, size, gap) {
  midpoint <- (page[1L, ] + page[2L, ]) / 2
  reach <- max(drop(sweep(page, 2L, midpoint) %*% normal))
  reach + sum(abs(normal) * size / 2) + gap
}

register_geom_3d(GeomScaleBar3D, emit_scale_bar_3d, default_z = -Inf,
  parameters = list(axis = "x", bar_length = 1, unit = "", targets = list(list(pane = "floor")), at = NULL, label = "1"))
