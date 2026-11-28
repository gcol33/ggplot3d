clearance_device <- function(code) {
  path <- tempfile(fileext = ".png")
  ragg::agg_png(path, width = 6, height = 6, units = "in", res = 100)
  on.exit({ grDevices::dev.off(); unlink(path) }, add = TRUE)
  force(code)
}

clearance_furniture <- function(plot) {
  params <- ggplot2::ggplot_build(plot)$layout$panel_params[[1L]]
  panel_furniture_3d(params, ggplot2::complete_theme(), new_scene_viewport(150, 150))
}

clearance_plot <- function(...) {
  ggplot2::ggplot(data.frame(x = c(-2, 1, 2), y = c(1, -2, 2), z = c(-1, 2, 1)), ggplot2::aes(x, y, z = z)) +
    geom_point_3d() + coord_3d() +
    ggplot2::scale_x_continuous(breaks = c(-1, 0, 1), minor_breaks = NULL) +
    ggplot2::scale_y_continuous(breaks = c(-1, 0, 1), minor_breaks = NULL) +
    scale_z_continuous(breaks = c(-1, 0, 1), minor_breaks = NULL) + list(...)
}

title_metrics <- function() list(title_size = matrix(c(10, 3), 1L), title_gap = 1, title_clearance = 0.8)

test_that("an axis label moves at most its own diagonal off data, else keeps its place on a halo", {
  clearance_device({
    furniture <- clearance_furniture(clearance_plot())
    theme <- ggplot2::complete_theme()
    free <- furniture_overlay_3d(furniture, NULL, theme)$label_layout$x
    i <- which(free$keep)[1L]
    box <- free$boxes[i, ]
    # Data covering the label and reaching 200 mm on every side: clearing it
    # would carry the label off the page.
    wall <- matrix(box + c(-200, -200, 200, 200), 1L)
    blocked <- furniture_overlay_3d(furniture, NULL, theme, wall)$label_layout$x
    expect_equal(blocked$keep, free$keep)
    expect_equal(blocked$boxes[i, ], box)
    expect_true(blocked$halo[i])
    # A mark just under the label's edge: a short move clears it, without a halo.
    size <- box[3:4] - box[1:2]
    dot <- matrix(c(box[1:2] + size / 2 - 0.2, box[1:2] + size / 2 + 0.2), 1L)
    moved <- furniture_overlay_3d(furniture, NULL, theme, dot)$label_layout$x
    travel <- sqrt(sum((moved$boxes[i, 1:2] - box[1:2])^2))
    expect_gt(travel, 0)
    expect_lte(travel, sqrt(sum(size^2)))
    expect_false(moved$halo[i])
  })
})

test_that("guide text never moves further past the page than it was set", {
  bounds <- c(0, 0, 100, 100)
  # The only clearing move along (0, -1) leaves the page: the text keeps its place.
  edge <- place_guide_text_3d(c(50, 2), c(6, 3), 0, c(0, -1), matrix(c(48, 1, 52, 3), 1L), bounds, 0.5)
  expect_equal(edge$location, c(50, 2))
  expect_true(edge$halo)
  inside <- place_guide_text_3d(c(50, 50), c(6, 3), 0, c(0, -1), matrix(c(48, 51, 52, 53), 1L), bounds, 0.5)
  expect_lt(inside$location[2L], 50)
  expect_false(inside$halo)
  clear <- place_guide_text_3d(c(50, 50), c(6, 3), 0, c(0, -1), matrix(c(0, 0, 1, 1), 1L), bounds, 0.5)
  expect_equal(clear, list(location = c(50, 50), halo = FALSE))
})

test_that("a blocked axis title tries its other sides before a halo", {
  m <- title_metrics()
  bounds <- c(0, 0, 100, 100)
  set <- c(list(kind = "text", normal = c(0, -1)), text_box_3d(c(50, 10), m$title_size[1L, ], 0))
  alternative <- c(list(kind = "text", normal = c(1, 0)), text_box_3d(c(80, 20), m$title_size[1L, ], 0))
  set$alternatives <- list(alternative)
  text <- matrix(numeric(), 0L, 4L)
  # Data over the set side, from the page bottom up past the title.
  wall <- matrix(c(30, -50, 70, 20), 1L)
  placed <- place_axis_title_3d(set, m, text, wall, bounds)
  expect_false(placed$halo)
  expect_equal(placed$title$location, alternative$location)
  # With every side blocked, the title keeps its set side on a halo.
  placed <- place_axis_title_3d(set, m, text, rbind(wall, c(60, 0, 100, 40)), bounds)
  expect_true(placed$halo)
  expect_equal(placed$title$location, set$location)
  # Labels in the way of the set side push it off the page: another side is taken.
  labels <- matrix(c(40, 3.5, 60, 12), 1L)
  low <- c(list(kind = "text", normal = c(0, -1)), text_box_3d(c(50, 3), m$title_size[1L, ], 0))
  low$alternatives <- list(alternative)
  expect_equal(place_axis_title_3d(low, m, labels, text, bounds)$title$location, alternative$location)
})

test_that("box titles carry the past-the-end sides as alternatives", {
  clearance_device({
    furniture <- clearance_furniture(clearance_plot())
    project <- furniture_projector_3d(furniture)
    frame <- furniture$overlay$frame
    ctx <- typography_context_3d(frame, furniture$camera, furniture$viewport, project)
    guide <- furniture$overlay$params$axis_guides$x
    layout <- axis_layout_3d(frame, guide, project, project(frame$bounds()))
    title <- guide_typography_3d(ctx, guide, furniture$overlay$fit$metrics$x, layout)$title
    expect_length(title$alternatives, 2L)
    ends <- layout$at(c(1, 0))[, 1:2]
    for (k in 1:2) {
      along <- title$alternatives[[k]]$location - ends[k, ]
      expect_equal(abs(sum(along * title$alternatives[[k]]$normal)), sqrt(sum(along^2)), tolerance = 1e-8)
    }
  })
})

test_that("labels thin against one rectangle, given as bounds or a viewport", {
  locations <- rbind(c(-2, 50), c(50, 50))
  size <- cbind(c(3, 3), c(2, 2))
  none <- matrix(numeric(), 0L, 4L)
  expect_equal(thin_axis_labels_3d(locations, size, c(1, 0), none, c(-5, 0, 100, 100))$keep, c(TRUE, TRUE))
  expect_equal(thin_axis_labels_3d(locations, size, c(1, 0), none, new_scene_viewport(100, 100))$keep, c(FALSE, TRUE))
  fit <- list(origin = c(10, 5), reserve = c(6, 7, 5, 10), viewport = new_scene_viewport(80, 60))
  expect_equal(guide_text_bounds_3d(fit), c(0, 0, 97, 71))
  expect_equal(guide_text_bounds_3d(fit, clipped = TRUE), c(10, 5, 90, 65))
})

test_that("panel guides are obstacles for axis text and the corner square keeps clear of labels", {
  clearance_device({
    g <- expand.grid(x = seq(-2, 2, length.out = 6), y = seq(-2, 2, length.out = 6))
    g$z <- g$x * g$y
    plot <- ggplot2::ggplot(g, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d() +
      ggplot2::scale_fill_viridis_c(guide = guide_colourbar_3d()) + coord_3d() +
      ggplot2::guides(orientation = guide_triad_3d(position = "topleft"))
    furniture <- clearance_furniture(plot)
    theme <- ggplot2::complete_theme()
    guides <- furniture$overlay$params$panel_guides
    triad <- Filter(function(guide) inherits(guide, "GuideOrientation3D"), guides)[[1L]]$obstacles_3d(furniture, theme)
    bar <- Filter(function(guide) inherits(guide, "GuideColourbar3D"), guides)[[1L]]$obstacles_3d(furniture, theme)
    expect_equal(dim(triad$boxes), c(1L, 4L))
    expect_null(triad$axis)
    expect_identical(bar$axis, "z")
    expect_gt(nrow(bar$boxes), 10L)
    overlay <- furniture_overlay_3d(furniture, NULL, theme)
    square <- triad$boxes[1L, ]
    for (name in names(overlay$label_layout)) {
      layout <- overlay$label_layout[[name]]
      boxes <- layout$boxes[layout$keep, , drop = FALSE]
      over <- boxes[, 1L] < square[3L] & boxes[, 3L] > square[1L] & boxes[, 2L] < square[4L] & boxes[, 4L] > square[2L]
      expect_false(any(over & !layout$halo[layout$keep]))
    }
  })
  corner <- list(position = "bottomleft", inset = 2, side = 20)
  viewport <- new_scene_viewport(100, 100)
  outline <- rbind(c(60, 60), c(90, 60), c(90, 90), c(60, 90))
  reserve <- rep(10, 4)
  expect_equal(corner_reserve_3d(reserve, corner, outline, viewport), reserve)
  # A label in the reserve beside the square's corner needs more room.
  label <- matrix(c(-6, 2, -2, 5), 1L)
  grown <- corner_reserve_3d(reserve, corner, outline, viewport, boxes = label)
  expect_true(any(grown > reserve))
})

test_that("the title of a closed ring has four sides, below first", {
  clearance_device({
    d <- data.frame(month = rep(1:12, 2), site = rep(1:2, each = 12), value = seq_len(24))
    plot <- ggplot2::ggplot(d, ggplot2::aes(month, site, z = value)) + geom_point_3d() + coord_cylindrical_3d()
    furniture <- clearance_furniture(plot)
    project <- furniture_projector_3d(furniture)
    frame <- furniture$overlay$frame
    layout <- axis_layout_3d(frame, furniture$overlay$params$axis_guides$x, project, project(frame$bounds()))
    expect_true(layout$closed)
    normals <- do.call(rbind, lapply(layout$title_sides, `[[`, "normal"))
    expect_equal(normals, rbind(c(0, -1), c(0, 1), c(1, 0), c(-1, 0)))
    points <- do.call(rbind, lapply(layout$title_sides, function(side) (side$a + side$b) / 2))
    hull <- rbind(layout$path[, 1:2], project(frame$bounds())[, 1:2])
    expect_equal(points[, 2L][1:2], range(hull[, 2L]))
    expect_equal(points[, 1L][3:4], rev(range(hull[, 1L])))
  })
})

test_that("guide text gaps are a quarter of the font size", {
  expect_equal(text_clearance_mm_3d(list(size = 8.8)), 0.25 * 8.8 * 25.4 / 72.27)
  clearance_device({
    gap_of <- function(size) {
      plot <- clearance_plot(ggplot2::theme(axis.text = ggplot2::element_text(size = size)))
      params <- ggplot2::ggplot_build(plot)$layout$panel_params[[1L]]
      m <- measure_guides_3d(params, ggplot2::complete_theme(ggplot2::theme_get() +
        ggplot2::theme(axis.text = ggplot2::element_text(size = size))), new_scene_viewport(150, 150))$metrics$x
      m$gap - element_margin_mm_3d(m$text)
    }
    expect_equal(gap_of(16), 2 * gap_of(8), tolerance = 1e-8)
  })
})

test_that("a title stays level beside an edge shorter on the page than itself", {
  m <- list(title_size = matrix(c(20, 4), 1L), title_gap = 1, tick_length = 1, gap = 1)
  short <- axis_title_geometry_3d(c(0, 0), c(5, 10), c(1, 0), m, 0)
  long <- axis_title_geometry_3d(c(0, 0), c(20, 40), c(1, 0), m, 0)
  expect_equal(short$angle, 0)
  expect_equal(long$angle, atan2(40, 20) * 180 / pi)
  expect_null(FrameGlobe$upright_titles)
})

test_that("labels laid in a plane stay inside the inner box, clipped or not", {
  d <- data.frame(x = c(1e6, 2e6, 3e6), y = 1:3, z = 1:3)
  for (clip in c("on", "off")) {
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_point_3d() +
      ggplot2::scale_x_continuous(labels = scales::label_comma()) +
      ggplot2::guides(x = guide_axis_3d(label_orientation = "plane", ticks = "in_plane"),
        y = guide_axis_3d(label_orientation = "plane", ticks = "in_plane")) +
      coord_3d(clip = clip)
    grDevices::pdf(NULL, width = 6, height = 6)
    params <- ggplot2::ggplot_build(p)$layout$panel_params[[1L]]
    sizes <- expand.grid(width = seq(80, 160, by = 20), height = seq(80, 160, by = 40))
    for (size in split(as.matrix(sizes), seq_len(nrow(sizes)))) {
      furniture <- panel_furniture_3d(params, ggplot2::complete_theme(), new_scene_viewport(size[1L], size[2L]))
      packet <- furniture$packet
      fit <- furniture$overlay$fit
      xy <- furniture_projector_3d(furniture)(scene_vertices_xyz_3d(packet$vertices))[, 1:2, drop = FALSE]
      rows <- unlist(Map(function(o, n) o + seq_len(n) - 1L, packet$faces$offset, packet$faces$count))
      face_xy <- xy[packet$corners$vertex[rows], , drop = FALSE]
      expect_gt(nrow(face_xy), 100L)
      tol <- 1e-6
      expect_true(all(face_xy[, 1L] >= fit$origin[1L] - tol & face_xy[, 1L] <= fit$origin[1L] + fit$viewport$width_mm + tol))
      expect_true(all(face_xy[, 2L] >= fit$origin[2L] - tol & face_xy[, 2L] <= fit$origin[2L] + fit$viewport$height_mm + tol))
    }
    grDevices::dev.off()
  }
})

test_that("a tick label blocked by data moves along its normal past its own diagonal", {
  bounds <- c(0, 0, 100, 100)
  point <- matrix(c(44, 44, 56, 56), 1L)
  size <- c(6, 3)
  stuck <- place_guide_text_3d(c(50, 50), size, 0, c(0, 1), point, bounds, 0.8)
  expect_true(stuck$halo)
  expect_equal(stuck$location, c(50, 50))
  moved <- place_guide_text_3d(c(50, 50), size, 0, c(0, 1), point, bounds, 0.8, limit = Inf)
  expect_false(moved$halo)
  expect_equal(moved$location[1L], 50)
  expect_gt(moved$location[2L] - 50, sqrt(sum(size^2)))
  expect_gte(moved$location[2L] - size[2L] / 2, point[4L] + 0.8 - 1e-6)
})
