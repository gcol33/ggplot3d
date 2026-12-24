ordination_scores_3d <- function(model, choices, scores_args) {
  scene_assert(is.list(scores_args), "scores_args must be a list")
  scene_assert(is.numeric(choices) && length(choices) == 3L && !anyDuplicated(choices) &&
    all(is.finite(choices) & choices >= 1 & choices == trunc(choices)), "choices must select three distinct positive axes")
  if (inherits(model, "prcomp")) {
    scene_assert(!is.null(model$x), "The prcomp fit must retain its scores (retx = TRUE)")
    scores <- list(sites = model$x, species = model$rotation)
  } else if (is.list(model) && !is.null(model$sites)) scores <- model
  else {
    rlang::check_installed("vegan")
    scene_assert(!any(c("x", "choices", "display", "tidy") %in% names(scores_args)), "scores_args must leave choices and display to the biplot")
    scores <- do.call(vegan::scores, c(list(x = model, choices = choices, display = c("sites", "species")), scores_args))
    if (is.matrix(scores)) scores <- list(sites = scores)
    choices <- 1:3
  }
  convert <- function(matrix, name) {
    if (is.null(matrix)) return(data.frame(x = numeric(), y = numeric(), z = numeric(), id = character()))
    matrix <- as.matrix(matrix)
    scene_assert(is.numeric(matrix) && ncol(matrix) >= max(choices) && all(is.finite(matrix)), paste(name, "must contain three finite score axes"))
    ids <- rownames(matrix) %or3d% as.character(seq_len(nrow(matrix)))
    scene_assert(!anyNA(ids) && !anyDuplicated(ids), paste(name, "score identifiers must be unique"))
    data.frame(x = matrix[, choices[1L]], y = matrix[, choices[2L]], z = matrix[, choices[3L]], id = ids)
  }
  list(sites = convert(scores$sites, "Site"), species = convert(scores$species, "Species"))
}

ordination_groups_3d <- function(sites, groups) {
  if (is.null(groups)) {sites$.biplot_group <- "Sites";return(sites)}
  if (is.data.frame(groups)) {
    scene_assert(all(c("id", "group") %in% names(groups)), "groups requires id and group columns")
    ids <- as.character(groups$id);values <- groups$group
  } else {ids <- names(groups);values <- groups}
  scene_assert(!is.null(ids) && !anyNA(ids) && !anyDuplicated(ids) && setequal(ids, sites$id),
    "groups must identify every site exactly once by its score row name")
  sites$.biplot_group <- values[match(sites$id, ids)]
  scene_assert(!anyNA(sites$.biplot_group), "Site groups must be non-missing")
  sites
}

#' Compose a three-axis ordination biplot
#'
#' Site scores become points; species or variable scores become solid-headed
#' quiver arrows from the origin. Optional group regions use the existing
#' ellipsoid or convex-hull statistic. For prcomp, the coordinates are `x`
#' and `rotation`. For vegan fits, extraction and scaling use [vegan::scores()].
#' A named list returned by that function can also be supplied directly.
#' Each arrow-tip label is placed beyond its tip on the side the arrow points to on
#' the page, as [vegan::ordiArrowTextXY()] places biplot labels, a millimetre
#' clear of every arrowhead, of the other labels, of the site points, arrow
#' shafts and other points and lines of the plot, and of the outlines of the
#' group regions. Like all text it is drawn over the scene.
#' @param model A prcomp fit, a vegan ordination fit, or a list with sites and
#'   optional species score matrices.
#' @param choices Three ordination axes.
#' @param groups Named group vector, keyed by site-score row names, or a data
#'   frame with id and group columns. Its row order is arbitrary.
#' @param region `"none"`, `"ellipsoid"` or `"hull"`.
#' @param loading_scale Explicit multiplier of variable/species scores.
#' @param point_size Site marker size in millimetres.
#' @param label_loadings Whether to label arrow tips.
#' @param label_size Arrow-tip label size, in ggplot2 text size units (mm).
#' @param arrow_colour Colour of the arrow shafts and their unshaded cone heads.
#' @param level Ellipsoid coverage level.
#' @param scores_args Additional arguments to vegan's scores method.
#' @return A list of layers to add to a ggplot with coord_3d().
#' @examples
#' fit <- stats::prcomp(iris[1:4], scale. = TRUE)
#' p <- ggplot2::ggplot() + biplot_3d(fit, loading_scale = 2) + coord_3d()
#' \donttest{
#' p
#' groups <- stats::setNames(iris$Species, rownames(iris))
#' ggplot2::ggplot() + biplot_3d(fit, groups = groups,
#'   region = "ellipsoid", loading_scale = 2) + coord_3d()
#' }
#' @export
biplot_3d <- function(model, choices = 1:3, groups = NULL, region = c("none", "ellipsoid", "hull"),
                           loading_scale = 1, point_size = 1.5, label_loadings = TRUE, label_size = 4, arrow_colour = "#5C6166", level = 0.95, scores_args = list()) {
  region <- match.arg(region)
  for (name in c("loading_scale", "point_size", "label_size")) {
    value <- get(name)
    scene_assert(is.numeric(value) && length(value) == 1L && is.finite(value) && value >= 0, paste(name, "must be nonnegative"))
  }
  label_loadings <- check_flag_3d(label_loadings, "label_loadings")
  scores <- ordination_scores_3d(model, choices, scores_args)
  sites <- ordination_groups_3d(scores$sites, groups)
  mapping <- ggplot2::aes(x, y, z = z, colour = .biplot_group, fill = .biplot_group, group = .biplot_group)
  layers <- list(geom_point_3d(mapping, data = sites, size = point_size, inherit.aes = FALSE),
    ggplot2::labs(colour = "Group", fill = "Group"))
  if (region != "none") layers <- c(layers, list(if (region == "ellipsoid")
    stat_ellipsoid_3d(mapping, data = sites, type = "norm", level = level, alpha = 0.2, detail = 1, inherit.aes = FALSE)
    else stat_hull_3d(mapping, data = sites, alpha = 0.2, inherit.aes = FALSE)))
  arrows <- scores$species
  if (nrow(arrows)) {
    arrows[c("u", "v", "w")] <- arrows[c("x", "y", "z")] * loading_scale
    arrows[c("x", "y", "z")] <- 0
    head <- list(head_length = 0.15, head_width = 0.05)
    layers <- c(layers, list(do.call(geom_quiver_3d, c(list(ggplot2::aes(x, y, z = z, u = u, v = v, w = w),
      data = arrows, inherit.aes = FALSE, colour = arrow_colour, fill = arrow_colour, linewidth = 0.6,
      shade = FALSE), head))))
    if (label_loadings) layers <- c(layers, list(make_layer_3d(GeomArrowLabel3D,
      ggplot2::aes(x = u, y = v, z = w, xend = x, yend = y, zend = z, label = id), arrows, "identity", "identity",
      c(list(size = label_size, na.rm = FALSE), head), NA, FALSE)))
  }
  layers
}

# Arrow-tip labels set beyond their arrow on the page, as ordiArrowTextXY()
# places biplot labels in vegan: the projected direction from the arrow tail
# (xend, yend, zend) to its tip sets hjust and vjust, so the text box lies on
# the side the arrow points to. With the panel size known at draw time, each
# box then slides along that direction until it stands `gap` millimetres clear
# of every projected cone head (head_length and head_width as in
# geom_quiver_3d()), of the points and lines of the other layers and of the
# labels placed before it; the anchor stays at the tip and the move is carried
# by the justification.
GeomArrowLabel3D <- ggplot2::ggproto("GeomArrowLabel3D", ggplot2::GeomText,
  required_aes = c("x", "y", "z", "xend", "yend", "zend", "label"))

emit_arrow_labels_3d <- function(data, params, panel_params) {
  frame <- frame_of_3d(panel_params)
  camera <- panel_params$camera
  viewport <- panel_params$viewport %or3d% new_scene_viewport(100, 100)
  basis <- frame_basis_3d(camera, viewport)
  mm <- function(xyz) {
    p <- frame_positions_3d(xyz, camera, basis, behind = "na")
    cbind(p[, 1L] * viewport$width_mm, p[, 2L] * viewport$height_mm)
  }
  data <- data[valid_rows_3d(data, params) & !is.na(data$label), , drop = FALSE]
  tip <- frame$map(as.matrix(data[c("x", "y", "z")]))
  tail <- frame$map(as.matrix(data[c("xend", "yend", "zend")]))
  anchor <- mm(tip)
  direction <- anchor - mm(tail)
  direction[!is.finite(direction)] <- 0
  just <- text_just_away_3d(direction)
  data$hjust <- just[, 1L]
  data$vjust <- just[, 2L]
  packet <- emit_text_3d(data, params, panel_params)
  attr(packet, "draw_time") <- TRUE
  if (is.null(panel_params$viewport) || !length(packet$text$offset)) return(packet)
  outlines <- vector_head_outline_3d(tail, tip, model_scale_3d(panel_params), params$head_length, params$head_width)
  boxes <- do.call(rbind, lapply(outlines, function(points) {
    xy <- mm(points)
    if (!all(is.finite(xy))) return(NULL)
    c(apply(xy, 2L, min), apply(xy, 2L, max))
  }))
  boxes <- boxes %or3d% matrix(numeric(), 0L, 4L)
  if (length(panel_params$scene_marks)) {
    page <- page_projector_3d(panel_params, mapped = TRUE)
    pre <- camera$pre %or3d% diag(4)
    boxes <- rbind(boxes, scene_obstacles_3d(panel_params$scene_marks, page, pre),
      region_outline_obstacles_3d(panel_params$scene_marks, page, pre))
  }
  tab <- packet$text
  styles <- packet$styles[match(tab$style_id, packet$styles$style_id), , drop = FALSE]
  extent <- text_room_3d(text_extent_mm_3d(styles))
  for (i in seq_along(tab$offset)) {
    if (!all(is.finite(anchor[i, ]))) next
    a <- tab$angle[i] * pi / 180
    rotation <- matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2L)
    centre <- anchor[i, ] + drop(rotation %*% ((0.5 - c(tab$hjust[i], tab$vjust[i])) * extent[i, ]))
    away <- if (sqrt(sum(direction[i, ]^2)) > 1e-9) direction[i, ] else c(0, 1)
    size <- rotated_extent_3d(extent[i, , drop = FALSE], tab$angle[i])[1L, ]
    moved <- slide_clear_3d(centre, extent[i, ], tab$angle[i], away, boxes, params$gap)
    boxes <- rbind(boxes, c(moved - size / 2, moved + size / 2))
    local <- drop(t(rotation) %*% (moved - anchor[i, ])) / pmax(extent[i, ], 1e-6)
    packet$text$hjust[i] <- 0.5 - local[1L]
    packet$text$vjust[i] <- 0.5 - local[2L]
  }
  packet
}

register_geom_3d(GeomArrowLabel3D, emit_arrow_labels_3d, positions = "nudge", tween = "row",
  parameters = list(head_length = 0, head_width = 0, gap = 1),
  extents = list(x = extent_3d("x", "xend"), y = extent_3d("y", "yend"), z = extent_3d("z", "zend")))

utils::globalVariables(c(".biplot_group", "u", "v", "w", "id"))
