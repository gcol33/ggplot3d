#' Camera-aligned orientation guides
#'
#' A triad shows the positive model x, y and z directions in each panel,
#' including panels drawn without axes. Its corner and physical size stay
#' fixed as the camera moves, as in the orientation widget in ParaView.
#' Add it with `ggplot2::guides(orientation = guide_triad_3d())`.
#' `annotation_north_3d()` adds a single direction arrow through the same guide
#' system. Its `north` vector specifies north in model coordinates.
#' @param position One of `"bottomleft"`, `"bottomright"`, `"topleft"`,
#'   `"topright"`, or `"auto"` (the default), the corner where the
#'   projected box leaves the most room, so that the least space is added
#'   around the panel for the guide.
#' @param size Width and height of the guide as a physical grid unit.
#' @param labels Three axis labels.
#' @param colour Three axis colours, or one colour for every axis.
#' @param linewidth Arrow width in millimetres.
#' @param theme Local theme overrides for the text (`axis.text`).
#' @param north A finite, nonzero numeric direction vector of length three.
#' @param label Label of the north arrow.
#' @return `guide_triad_3d()` returns a guide; `annotation_north_3d()` returns
#'   a ggplot2 guides specification that can be added to a plot.
#' @references ParaView, `vtkPVAxesWidget`; lattice, `panel.cloud` direction arrows.
#' @examples
#' d <- data.frame(x = 1:3, y = c(1, 3, 2), z = c(2, 1, 3))
#' p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_point_3d() +
#'   coord_3d(axes = character())
#' shown <- p + ggplot2::guides(orientation = guide_triad_3d())
#' \donttest{
#' shown
#' p + annotation_north_3d(north = c(0, 1, 0))
#' }
#' @export
guide_triad_3d <- function(position = "auto", size = grid::unit(24, "mm"),
                           labels = c("x", "y", "z"), colour = c("#B33B33", "#278048", "#3166AD"),
                           linewidth = 0.5, theme = NULL) {
  orientation_guide_3d(diag(3), labels, colour, position, size, linewidth, theme)
}

#' @rdname guide_triad_3d
#' @export
annotation_north_3d <- function(north = c(0, 1, 0), label = "N", position = "auto",
                                size = grid::unit(24, "mm"), colour = "black", linewidth = 0.5,
                                theme = NULL) {
  if (!is.numeric(north) || length(north) != 3L || any(!is.finite(north)) || sum(north^2) <= 0) {
    stop("north must be a finite nonzero direction of length three.", call. = FALSE)
  }
  ggplot2::guides(north = orientation_guide_3d(matrix(north / sqrt(sum(north^2)), 1L), label,
    colour, position, size, linewidth, theme))
}

orientation_guide_3d <- function(directions, labels, colour, position, size, linewidth, theme) {
  position <- match.arg(position, c("bottomleft", "bottomright", "topleft", "topright", "auto"))
  if (!grid::is.unit(size) || length(size) != 1L || !grid::unitType(size) %in% c("mm", "cm", "inches", "points", "bigpts", "picas")) {
    stop("size must be one physical grid unit.", call. = FALSE)
  }
  if (!is.finite(as.numeric(size)) || as.numeric(size) <= 0) stop("size must be positive.", call. = FALSE)
  n <- nrow(directions)
  if (!is.character(labels) || length(labels) != n || anyNA(labels)) stop("labels must give one label per direction.", call. = FALSE)
  if (!is.character(colour) || !length(colour) %in% c(1L, n) || anyNA(colour)) stop("colour must give one colour per direction.", call. = FALSE)
  grDevices::col2rgb(colour)
  if (!is.numeric(linewidth) || length(linewidth) != 1L || !is.finite(linewidth) || linewidth <= 0) stop("linewidth must be positive.", call. = FALSE)
  ggplot2::new_guide(position = position, size = size, labels = labels, colour = rep_len(colour, n),
    directions = directions, linewidth = linewidth, theme = theme,
    available_aes = c("orientation", "north"), super = GuideOrientation3D)
}

GuideOrientation3D <- ggplot2::ggproto("GuideOrientation3D", ggplot2::Guide,
  params = c(ggplot2::Guide$params, list(size = grid::unit(24, "mm"), labels = c("x", "y", "z"),
    colour = "black", directions = diag(3), linewidth = 0.5)),
  # The square the guide takes in its corner of the panel, in millimetres,
  # inset `inset` from both panel edges; the panel keeps its box clear of it.
  corner_3d = function(self, theme) {
    p <- self$params
    text <- element_3d("axis.text", theme + (p$theme %or3d% ggplot2::theme()))
    fontsize <- text$size %or3d% 9
    extent <- text_room_3d(max(grid::convertWidth(grid::stringWidth(p$labels), "mm", TRUE), fontsize * 25.4 / 72))
    list(position = p$position, side = max(grid::convertUnit(p$size, "mm", valueOnly = TRUE), 2 * extent + 4),
      inset = 2, extent = extent, text = text, fontsize = fontsize)
  },
  # The square placed in its corner of the panel: the corner resolved, and its
  # lower left corner in page millimetres.
  placed_corner_3d = function(self, furniture, theme) {
    corner <- self$corner_3d(theme)
    fit <- furniture$overlay$fit
    if (identical(corner$position, "auto")) {
      frame <- furniture$overlay$frame %or3d% FrameBox
      box <- frame_positions_3d(frame$bounds(), furniture$camera, frame_basis_3d(furniture$camera, fit$viewport), "na")[, 1:2, drop = FALSE]
      box <- sweep(box[stats::complete.cases(box), , drop = FALSE], 2L, c(fit$viewport$width_mm, fit$viewport$height_mm), "*")
      # An eye inside the box sees no outline to keep clear of.
      corner$position <- if (nrow(box) < 3L || nrow(box) < nrow(frame$bounds())) "bottomleft" else
        corner_position_3d(corner, box[grDevices::chull(box), , drop = FALSE], fit$viewport, fit$reserve)
    }
    page <- guide_text_bounds_3d(fit)
    if (corner$side + 2 * corner$inset > min(page[3:4])) stop("Panel is too small for the orientation guide.", call. = FALSE)
    corner$left <- if (endsWith(corner$position, "left")) corner$inset else page[3L] - corner$side - corner$inset
    corner$bottom <- if (startsWith(corner$position, "bottom")) corner$inset else page[4L] - corner$side - corner$inset
    corner
  },
  # The placed square as an obstacle for axis text, in page millimetres.
  obstacles_3d = function(self, furniture, theme) {
    corner <- self$placed_corner_3d(furniture, theme)
    list(boxes = matrix(c(corner$left, corner$bottom, corner$left + corner$side, corner$bottom + corner$side), 1L))
  },
  draw_panel_3d = function(self, furniture, theme) {
    p <- self$params
    viewport <- furniture$viewport
    basis <- frame_basis_3d(furniture$camera, viewport)
    direction <- p$directions %*% basis$basis
    corner <- self$placed_corner_3d(furniture, theme)
    text <- corner$text; fontsize <- corner$fontsize; extent <- corner$extent; side <- corner$side
    # Each label stands just beyond its arm's tip, the gap measured from the
    # edge of its own rectangle; the arms are as long as the square allows
    # with every label inside it, so a foreshortened arm leaves the others
    # room.
    gp <- grid::gpar(fontsize = fontsize, fontfamily = text$family %or3d% "", fontface = text$face %or3d% 1)
    half <- t(vapply(p$labels, function(label) {
      g <- grid::textGrob(label, gp = gp)
      c(grid::convertWidth(grid::grobWidth(g), "mm", TRUE), grid::convertHeight(grid::grobHeight(g), "mm", TRUE)) / 2
    }, numeric(2)))
    gap <- text_clearance_mm_3d(list(size = fontsize))
    unit_ends <- direction / max(1, max(sqrt(rowSums(direction^2))))
    reach <- sqrt(rowSums(unit_ends^2))
    heading <- unit_ends / pmax(reach, 1e-9)
    heading[reach <= 1e-6, ] <- rep(c(0, 1), each = sum(reach <= 1e-6))
    standoff <- vapply(seq_len(nrow(heading)), function(i) {
      u <- abs(heading[i, ])
      min(ifelse(u > 1e-9, half[i, ] / u, Inf)) + gap
    }, numeric(1))
    room <- side / 2
    arm <- min(vapply(seq_len(nrow(heading)), function(i) {
      free <- room - abs(heading[i, ]) * standoff[i] - half[i, ]
      limit <- ifelse(abs(unit_ends[i, ]) > 1e-9, free / abs(unit_ends[i, ]), Inf)
      if (any(free < 0)) 0 else min(limit)
    }, numeric(1)))
    if (!is.finite(arm)) arm <- room / 2
    ends <- unit_ends * arm
    depth <- drop(p$directions %*% basis$forward)
    children <- list()
    for (i in order(depth, decreasing = TRUE)) {
      length <- sqrt(sum(ends[i, ]^2))
      if (length > 1e-6) {
        children[[length(children) + 1L]] <- grid::segmentsGrob(side / 2, side / 2,
          side / 2 + ends[i, 1L], side / 2 + ends[i, 2L], default.units = "mm",
          arrow = grid::arrow(type = "closed", length = grid::unit(min(2, arm / 3), "mm")),
          gp = grid::gpar(col = p$colour[i], fill = p$colour[i], lwd = p$linewidth * 72.27 / 25.4))
      } else children[[length(children) + 1L]] <- grid::circleGrob(side / 2, side / 2, r = grid::unit(0.6, "mm"),
        default.units = "mm", gp = grid::gpar(col = p$colour[i], fill = p$colour[i]))
      offset <- heading[i, ] * standoff[i]
      children[[length(children) + 1L]] <- grid::textGrob(p$labels[i], side / 2 + ends[i, 1L] + offset[1L],
        side / 2 + ends[i, 2L] + offset[2L], default.units = "mm",
        gp = grid::gpar(col = p$colour[i], fontsize = fontsize, fontfamily = text$family %or3d% "", fontface = text$face %or3d% 1))
    }
    grid::gTree(children = do.call(grid::gList, children), directions = direction, size_mm = side,
      vp = grid::viewport(grid::unit(corner$left, "mm"), grid::unit(corner$bottom, "mm"),
        grid::unit(side, "mm"), grid::unit(side, "mm"), just = c(0, 0)), name = "orientation-guide-3d")
  }
)
