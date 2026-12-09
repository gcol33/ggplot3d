Layout3D <- ggplot2::ggproto("Layout3D", ggplot2::Layout,
  panel_scales_z = NULL,
  position_pass = 0L,
  provisional_z = FALSE,
  train_position = function(self, data, x_scale, y_scale) {
    layout <- self$layout
    if (is.null(self$panel_scales_x)) self$panel_scales_x <- self$facet$init_scales(layout, x_scale = x_scale, params = self$facet_params)$x
    if (is.null(self$panel_scales_y)) self$panel_scales_y <- self$facet$init_scales(layout, y_scale = y_scale, params = self$facet_params)$y
    stock <- identical(body(ggproto_function_3d(self$facet$train_scales)), body(ggproto_function_3d(ggplot2::Facet$train_scales)))
    if (!stock) self$facet$train_scales(self$panel_scales_x, self$panel_scales_y, layout, data, self$facet_params)
    scales <- self$context$scales
    self$position_pass <- self$position_pass + 1L
    if (!scales$has_scale("z") && self$position_pass >= 2L) scales$add(scale_z_continuous())
    if (is.null(self$panel_scales_z) || (self$provisional_z && scales$has_scale("z"))) {
      prototype <- scales$get_scales("z") %or3d% scale_z_continuous()
      self$panel_scales_z <- lapply(seq_len(max(layout$SCALE_Z)), function(i) prototype$clone())
      self$provisional_z <- !scales$has_scale("z")
    }
    for (d in data) {
      if (stock) {
        for (axis in c("x", "y")) {
          panel_scales <- self[[paste0("panel_scales_", axis)]]
          if (is.null(panel_scales)) next
          vars <- intersect(panel_scales[[1L]]$aesthetics, names(d))
          if (length(vars)) scale_apply_3d(d, vars, "train", row_scale_ids_3d(d, layout, axis), panel_scales)
        }
      }
      ids <- row_scale_ids_3d(d, layout, "z")
      single <- length(ids) == 1L || (length(ids) && all(ids == ids[1L]))
      for (i in unique(ids)) {
        scale <- self$panel_scales_z[[i]]
        for (column in intersect(scale$aesthetics, names(d))) {
          values <- if (single) d[[column]] else d[[column]][which(ids == i)]
          if (is.numeric(values) && !all(is.finite(values))) values <- values[is.finite(values)]
          if (length(values)) position_scale_apply_3d(scale, "train", values)
        }
      }
    }
  },
  map_position = function(self, data) {
    layout <- self$layout
    lapply(data, function(d) {
      for (axis in c("x", "y", "z")) {
        panel_scales <- self[[paste0("panel_scales_", axis)]]
        vars <- if (axis == "z") intersect(z_aesthetics, names(d)) else intersect(panel_scales[[1L]]$aesthetics, names(d))
        if (!length(vars) || !length(panel_scales)) next
        mapped <- scale_apply_3d(d, vars, "map", row_scale_ids_3d(d, layout, axis), panel_scales)
        if (!is.null(mapped)) d[vars] <- mapped
      }
      d
    })
  },
  reset_scales = function(self) {
    ggplot2::ggproto_parent(ggplot2::Layout, self)$reset_scales()
    if (self$facet$shrink) lapply(self$panel_scales_z, function(s) s$reset())
    invisible()
  },
  get_scales = function(self, i) {
    out <- ggplot2::ggproto_parent(ggplot2::Layout, self)$get_scales(i)
    row <- match(i, self$layout$PANEL)
    out$z <- self$panel_scales_z[[self$layout$SCALE_Z[row]]]
    out
  },
  setup_panel_params = function(self) {
    coord <- self$coord
    panels <- lapply(seq_len(nrow(self$layout)), function(i) {
      row <- self$layout[i, ]
      scales <- self$get_scales(row$PANEL)
      out <- coord$setup_panel_params(scales$x, scales$y, self$coord_params)
      out <- c(out, coord$axis_view(scales$z, "z"))
      out$panel_id <- as.integer(as.character(row$PANEL))
      out$scale_ids <- c(x = row$SCALE_X, y = row$SCALE_Y, z = row$SCALE_Z)
      out$ranges <- list(x = out$x.range, y = out$y.range, z = out$z.range)
      view <- if (is.null(row$VIEW)) NULL else self$facet_params$views[[row$VIEW]]
      out$camera <- if (is.null(view)) coord$panel_camera(i, nrow(self$layout)) else coord$view_camera(view)
      out$camera_varies <- !is.null(view) || length(coord$cameras) > 1L
      if (identical(coord$model_aspect, "data")) out$camera$aspect <- as.double(vapply(out$ranges, diff, numeric(1)))
      out$coord_params <- coord$config
      if (!is.null(row$LIGHT) && !isTRUE(self$facet_params$inherit_light))
        out$coord_params["light"] <- list(self$facet_params$lights[[row$LIGHT]])
      out$frame <- bind_frame_3d(coord$frame %or3d% FrameBox, out)
      out$space_context <- coord$bind_space(out)
      if (!is.null(out$space_context)) out$camera <- space_action_camera_3d(out$camera, out$space_context)
      out$space_munch <- coord$munch
      out$axis_titles <- lapply(c("x", "y", "z"), function(axis) {
        name <- scales[[axis]]$name
        if (!inherits(name, "waiver")) return(name)
        # labs(z = NULL) stores an explicit NULL, which removes the title.
        if (axis %in% names(self$context$labels)) return(self$context$labels[[axis]])
        mapping <- self$context$mapping[[axis]]
        if (!is.null(mapping)) return(axis_mapping_label_3d(mapping))
        self$facet$params$axis_titles_3d[[axis]]
      })
      names(out$axis_titles) <- c("x", "y", "z")
      parts <- (coord$frame %or3d% FrameBox)$parts
      out$part_titles <- stats::setNames(lapply(parts, function(part) {
        label <- self$context$labels[[part]]
        if (!is.null(label)) return(label)
        mapping <- self$context$mapping[[part]]
        if (!is.null(mapping)) axis_mapping_label_3d(mapping) else part
      }), parts)
      out
    })
    self$panel_params <- self$facet$setup_panel_params(panels, coord)
    if (is.environment(self$context$key_context)) {
      self$context$key_context$camera <- self$panel_params[[1L]]$camera
      self$context$key_context$light <- panel_lights_3d(self$panel_params[[1L]]$coord_params$light,
        self$panel_params[[1L]])
    }
    invisible()
  },
  render = function(self, panels, data, theme, labels) {
    table <- ggplot2::ggproto_parent(ggplot2::Layout, self)$render(panels, data, theme, labels)
    # The respected panel cell holds the box alone: shaped like the box, or
    # as a theme aspect ratio sets it, with the guides in rows and columns
    # outside it as in a 2D panel.
    # Panels framed to their drawn geometry carry those bounds, and the camera
    # centred on them, in their grobs.
    params <- self$panel_params
    for (scene in unlist(lapply(table$grobs, motion_panels_3d), recursive = FALSE)) {
      id <- scene$panel_params$panel_id
      params[[id]][c("frame", "camera")] <- scene$panel_params[c("frame", "camera")]
    }
    aspect <- if (!stereo_side_by_side_3d(self$coord$config$stereo)) theme$aspect.ratio %or3d% self$coord$aspect(params[[1L]])
    if (!isTRUE(table$respect) || is.null(aspect)) return(table)
    if (is.null(theme$aspect.ratio)) {
      rows <- unique(table$layout$t[grepl("^panel", table$layout$name)])
      table$heights[rows] <- grid::unit(aspect, "null")
    }
    panel_reserve_table_3d(table, params, theme, aspect)
  },
  setup_panel_guides = function(self, guides, layers) {
    self$panel_params <- lapply(self$panel_params, function(p) {
      if (exists("setup_guides_3d", mode = "function")) return(setup_guides_3d(p, guides, self$context$theme,
        self$context$scales, self$context$layer_mappings))
      p$axis_guides <- lapply(p[c("x", "y", "z")], function(s) list(breaks = s$get_breaks(), labels = s$get_labels()))
      p
    })
    invisible()
  }
)

# A panel shaped like its box, `aspect` high per unit width, holds the box in
# the respected null cell and its axis labels and titles in the reserve around
# it, millimetres of text on each side. As the axes of a 2D panel, the reserve
# lies outside the cell: in the axis row or column next to the panel, widened
# to the reserve, and the panel grob draws over it unclipped, so legends,
# neighbouring panels and plots aligned with it by patchwork meet the box
# itself. Where a strip lies next to the panel instead, the reserve is a row
# or column of its own between them, inside the span of the panel. The
# reserve is how far the guides reach past a box of nominal size that fills
# its cell; it changes little with the box size.
panel_reserve_table_3d <- function(table, panel_params, theme, aspect, nominal = 100) {
  mode <- panel_params[[1L]]$coord_params$frame %or3d% "sphere"
  groups <- lapply(panel_params, function(p) list(params = p, theme = theme))
  # Measured on a box of its own shape: room a cell of another shape leaves
  # beside the box scales with the panel and is not counted on.
  box <- new_scene_viewport(nominal, nominal * (panel_aspect_3d(panel_params[[1L]]) %or3d% aspect))
  fits <- lapply(groups, function(g) measure_guides_3d(g$params, g$theme, new_scene_viewport(4 * nominal, 4 * nominal)))
  reserve <- if (mode %in% c("view", "azimuth")) {
    Reduce(pmax, Map(function(g, m) guide_reserve_3d(g$params, m, box, mode), groups, fits))
  } else Reduce(pmax, lapply(fits, `[[`, "reserve"))
  panel <- which(grepl("^panel", table$layout$name))
  # Sides are 1 top, 2 right, 3 bottom, 4 left. The track next to a panel on
  # a side is an axis track when it holds axis grobs alone.
  next_track <- function(i, side) {
    at <- table$layout[i, ]
    k <- switch(side, at$t - 1L, at$r + 1L, at$b + 1L, at$l - 1L)
    lay <- table$layout
    inside <- if (side %in% c(2L, 4L)) lay$l == k & lay$r == k & lay$t <= at$b & lay$b >= at$t
      else lay$t == k & lay$b == k & lay$l <= at$r & lay$r >= at$l
    if (any(inside) && all(grepl("^axis-", lay$name[inside]))) as.integer(k) else NA_integer_
  }
  tracks <- vapply(1:4, function(side) vapply(panel, next_track, integer(1), side), integer(length(panel)))
  tracks <- matrix(tracks, length(panel), 4L)
  widened <- !is.na(tracks)
  for (side in 1:4) for (k in unique(tracks[widened[, side], side])) {
    if (side %in% c(2L, 4L)) table$widths[k] <- grid::unit.pmax(table$widths[k], grid::unit(reserve[side], "mm"))
    else table$heights[k] <- grid::unit.pmax(table$heights[k], grid::unit(reserve[side], "mm"))
  }
  # Strips of a panel run over the widened tracks beside it, as wide as the
  # panel with its reserve.
  for (j in seq_along(panel)) {
    at <- table$layout[panel[j], ]
    lay <- table$layout
    across <- grepl("^strip-[tb]", lay$name) & lay$l == at$l & lay$r == at$r
    along <- grepl("^strip-[lr]", lay$name) & lay$t == at$t & lay$b == at$b
    if (widened[j, 4L]) table$layout$l[across] <- tracks[j, 4L]
    if (widened[j, 2L]) table$layout$r[across] <- tracks[j, 2L]
    if (widened[j, 1L]) table$layout$t[along] <- tracks[j, 1L]
    if (widened[j, 3L]) table$layout$b[along] <- tracks[j, 3L]
  }
  # Own tracks for the sides of panel columns and rows that border a strip.
  spread <- function(table, cols, before, after) {
    first <- if (cols) "l" else "t"; last <- if (cols) "r" else "b"
    add <- if (cols) gtable::gtable_add_cols else gtable::gtable_add_rows
    at <- table$layout[[first]][panel]
    sides <- if (cols) c(4L, 2L) else c(1L, 3L)
    for (k in sort(unique(at), decreasing = TRUE)) {
      aligned <- table$layout[[first]] == k & table$layout[[last]] == k
      if (!all(widened[at == k, sides[2L]])) {
        table <- add(table, grid::unit(after, "mm"), k)
        table$layout[[last]][aligned] <- k + 1L
      }
      if (!all(widened[at == k, sides[1L]])) {
        table <- add(table, grid::unit(before, "mm"), k - 1L)
        table$layout[[first]][aligned] <- k
      }
    }
    table
  }
  table <- spread(table, TRUE, reserve[4L], reserve[2L])
  table <- spread(table, FALSE, reserve[1L], reserve[3L])
  # Drawing starts its own fit of the reserve from the one the tracks were
  # sized for, and so settles on it, not on another split of the same panel.
  table$grobs[panel] <- lapply(table$grobs[panel], motion_map_panels_3d, function(scene) {
    scene$panel_params$layout_reserve <- reserve
    group <- scene$frame_group; id <- as.character(scene$panel_params$panel_id)
    if (is.environment(group) && !is.null(group[[id]])) group[[id]]$params$layout_reserve <- reserve
    scene
  })
  for (j in seq_along(panel)) {
    i <- panel[j]
    table$grobs[[i]] <- reserve_panel_grob_3d(table$grobs[[i]], ifelse(widened[j, ], reserve, 0))
  }
  table$layout$clip[panel] <- "off"
  table
}

# A panel grob drawn over its cell and the reserve beside it outside the
# cell, c(top, right, bottom, left) in millimetres. The enlarged viewport is
# set when drawing, inside whatever cell gtable or patchwork placed the grob in.
reserve_panel_grob_3d <- function(grob, reserve) {
  grid::gTree(children = grid::gList(grob), reserve_3d = reserve, name = "panel-reserve-3d", cl = "reserve_panel_3d")
}

#' @importFrom grid makeContext
#' @export
makeContext.reserve_panel_3d <- function(x) {
  r <- x$reserve_3d
  enlarged <- grid::viewport(grid::unit(-r[4L], "mm"), grid::unit(-r[3L], "mm"),
    grid::unit(1, "npc") + grid::unit(r[2L] + r[4L], "mm"),
    grid::unit(1, "npc") + grid::unit(r[1L] + r[3L], "mm"), just = c(0, 0))
  x$vp <- if (is.null(x$vp)) enlarged else grid::vpStack(x$vp, enlarged)
  x
}

axis_mapping_label_3d <- function(mapping) {
  expression <- if (inherits(mapping, "quosure")) unclass(mapping)[[2L]] else mapping
  if (is.symbol(expression)) return(as.character(expression))
  if (is.character(expression) && length(expression) == 1L) return(expression)
  deparse1(expression)
}

axis_view_3d <- function(scale, limits, expand, axis) {
  helper <- ggplot2::coord_cartesian(xlim = limits, expand = expand)
  helper_params <- helper$setup_params(list())
  view <- helper$setup_panel_params(scale, ggplot2::scale_y_continuous(), helper_params)
  fields <- c(axis, paste0(axis, ".sec"), paste0(axis, ".range"))
  range <- view[[paste0(axis, ".range")]]
  if (length(range) == 2L && all(is.finite(range)) && diff(range) == 0) {
    provisional <- scale$get_transformation()$inverse(range[1L] + c(-0.5, 0.5))
    helper <- ggplot2::coord_cartesian(xlim = provisional, expand = expand)
    view <- helper$setup_panel_params(scale, ggplot2::scale_y_continuous(), helper$setup_params(list()))
  }
  view[fields]
}

# Calls method (train or map) of the scale of each row on the rows of each
# scale, for each of vars, and returns the results in row order, as
# ggplot2's scale_apply() does; rows that share one scale are passed whole.
# scale$train(x) or scale$map(x). A continuous scale with ggplot2's train()
# and map(), a scales continuous range and censoring out-of-bounds handling
# trains on the finite range of plain numbers and maps them in one pass,
# with the same results.
position_scale_apply_3d <- function(scale, method, x) {
  if (!is.double(x) || is.object(x) || !length(x) || !stock_position_scale_3d(scale)) return(scale[[method]](x))
  if (method == "train") {
    finite <- finite_range_cpp(x)
    if (!length(finite)) return(scale$train(x))
    return(scale$train(finite))
  }
  limits <- scale$get_limits()
  na <- scale$na.value
  if (!is.numeric(limits) || length(limits) != 2L || anyNA(limits) || length(na) != 1L || !(is.numeric(na) || is.na(na)))
    return(scale$map(x))
  censor_map_cpp(x, limits[1L], limits[2L], as.double(na))
}

stock_position_scale_3d <- function(scale) {
  same <- function(f, g) identical(body(ggproto_function_3d(f)), body(g)) && identical(formals(ggproto_function_3d(f)), formals(g))
  inherits(scale, "ScaleContinuousPosition") && inherits(scale$range, "ContinuousRange") &&
    same(scale$map, ggproto_function_3d(ggplot2::ScaleContinuousPosition$map)) &&
    same(scale$train, ggproto_function_3d(ggplot2::ScaleContinuous$train)) &&
    same(scale$oob, scales::censor) &&
    identical(body(scale$range$train), body(scales::ContinuousRange$public_methods$train))
}

# The position scale of each row of `data` for `axis`: its panel's SCALE_X,
# SCALE_Y or SCALE_Z, or one id for every row when all panels share it.
row_scale_ids_3d <- function(data, layout, axis) {
  ids <- layout[[paste0("SCALE_", toupper(axis))]]
  panel <- data$PANEL
  if (length(ids) && all(ids == ids[1L]) && is.factor(panel) && !anyNA(panel) &&
      all(levels(panel) %in% as.character(layout$PANEL))) return(ids[1L])
  ids <- ids[match(panel, layout$PANEL)]
  if (anyNA(ids)) stop("Rows without a panel scale.", call. = FALSE)
  ids
}

scale_apply_3d <- function(data, vars, method, scale_id, scales) {
  if (!length(vars) || !nrow(data)) return(NULL)
  first <- scale_id[1L]
  if (length(scale_id) == 1L || all(scale_id == first)) {
    return(lapply(vars, function(var) {
      for (i in setdiff(seq_along(scales), first)) scales[[i]][[method]](data[[var]][0L])
      position_scale_apply_3d(scales[[first]], method, data[[var]])
    }))
  }
  index <- split(seq_along(scale_id), factor(scale_id, levels = seq_along(scales)))
  lapply(vars, function(var) {
    pieces <- lapply(seq_along(scales), function(i) position_scale_apply_3d(scales[[i]], method, data[[var]][index[[i]]]))
    used <- which(lengths(pieces) > 0L)
    if (method != "map" || !length(used)) return(NULL)
    out <- pieces[[used[1L]]][rep(NA_integer_, length(scale_id))]
    for (i in used) out[index[[i]]] <- pieces[[i]]
    out
  })
}
