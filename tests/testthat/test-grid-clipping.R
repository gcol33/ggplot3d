grid_path_area <- function(path) {
  abs(sum(vapply(split(seq_along(path$x), path$id), function(i) {
    next_i <- c(i[-1L], i[1L])
    sum(path$x[i] * path$y[next_i] - path$x[next_i] * path$y[i]) / 2
  }, numeric(1))))
}

test_that("native painted paths preserve even-odd footprint holes", {
  x <- c(0, 4, 4, 0)
  y <- c(0, 0, 4, 4)
  clipped <- ggplot3d:::grid_clip_paths_cpp(x, y, rep(1L, 4L),
    c(x, 1, 3, 3, 1), c(y, 1, 1, 3, 3), rep(1:2, each = 4L), 0, 0L, 0L, 10, 1e-5)
  expect_equal(grid_path_area(clipped), 12, tolerance = 1e-7)
  order <- as.vector(rbind(1:4, 5:8))
  interleaved <- ggplot3d:::grid_clip_paths_cpp(x, y, rep(1L, 4L),
    c(x, 1, 3, 3, 1)[order], c(y, 1, 1, 3, 3)[order], rep(1:2, each = 4L)[order], 0, 0L, 0L, 10, 1e-5)
  expect_equal(grid_path_area(interleaved), 12, tolerance = 1e-7)
})

test_that("native painted paths clip to the union of overlapping footprint rings", {
  x <- c(0, 4, 4, 0)
  y <- c(0, 0, 4, 4)
  mask_x <- c(0, 2, 2, 0, 1, 1, 3, 3)
  mask_y <- c(0, 0, 4, 4, 0, 4, 4, 0)
  clip <- function(rule) ggplot3d:::grid_clip_paths_cpp(x, y, rep(1L, 4L), mask_x, mask_y, rep(1:2, each = 4L),
    0, 0L, 0L, 10, 1e-5, mask_rule = clip_rule_3d(rule))
  expect_equal(grid_path_area(clip("evenodd")), 8, tolerance = 1e-7)
  # The rings wind in opposite directions, so their overlap has winding 0.
  expect_equal(grid_path_area(clip("winding")), 8, tolerance = 1e-7)
  expect_equal(grid_path_area(clip("union")), 12, tolerance = 1e-7)
})

test_that("intersecting quadrics paint their visible parts without device clips", {
  skip_on_cran()
  sphere <- function(centre) quadric_rows(1L, diag(0.2, 3L), centre)
  draw <- function(quadrics) {
    quadrics$kind <- as.integer(quadrics$kind)
    quadrics$style_id <- rep(1L, length(quadrics$kind))
    packet <- new_scene_packet(quadrics = quadrics, styles = data.frame(style_id = 1L, fill = "red", shade = TRUE))
    scene <- scene_compile(packet, new_camera_3d(azimuth = -90, elevation = 90), new_scene_viewport(100, 100))
    grob <- render_scene_grid(scene, scene$viewport, light = light_3d())
    Filter(function(g) inherits(g$gp$fill, "GridRadialGradient"), grob$children)
  }
  # Gradient centre in millimetres from the panel origin: grid places the
  # gradient against the bounding box of the path it fills.
  centre <- function(g) c(as.numeric(g$gp$fill$cx2) + min(as.numeric(g$x)) * 100,
                          as.numeric(g$gp$fill$cy2) + min(as.numeric(g$y)) * 100)
  width <- function(g) diff(range(as.numeric(g$x)))
  alone <- lapply(list(c(0.4, 0.5, 0.5), c(0.6, 0.5, 0.5)), function(at) draw(sphere(at))[[1L]])
  runs <- draw(Map(c, sphere(c(0.4, 0.5, 0.5)), sphere(c(0.6, 0.5, 0.5))))
  expect_gt(length(runs), 2L)
  for (g in runs) expect_null(g$vp)
  expect_true(any(vapply(runs, width, numeric(1)) < width(alone[[1L]]) - 0.05))
  expected <- do.call(rbind, lapply(alone, centre))
  for (g in runs) expect_lt(min(sqrt(colSums((t(expected) - centre(g))^2))), 1e-6)
})

test_that("native stroke outlines honour butt, square and round caps", {
  outline <- function(cap) ggplot3d:::grid_clip_paths_cpp(c(0, 2), c(0, 0), c(1L, 1L),
    c(-1, 3, 3, -1), c(-1, -1, 1, 1), rep(1L, 4L), 1, cap, 0L, 10, 1e-6)
  butt <- outline(0L); square <- outline(2L); round <- outline(1L)
  expect_equal(range(butt$x), c(0, 2))
  expect_equal(range(butt$y), c(-0.5, 0.5))
  expect_equal(grid_path_area(butt), 2)
  expect_equal(range(square$x), c(-0.5, 2.5))
  expect_equal(grid_path_area(square), 3)
  expect_equal(grid_path_area(round), 2 + pi / 4, tolerance = 1e-5)
})

test_that("native stroke mitres bevel at the requested ratio", {
  outline <- function(limit) ggplot3d:::grid_clip_paths_cpp(c(0, 1, 1), c(0, 0, 1), rep(1L, 3L),
    c(-2, 3, 3, -2), c(-2, -2, 3, 3), rep(1L, 4L), 1, 0L, 1L, limit, 1e-6)
  bevel <- outline(1)
  mitre <- outline(2)
  expect_equal(grid_path_area(mitre) - grid_path_area(bevel), 0.125, tolerance = 1e-7)
  cached <- ggplot3d:::grid_clip_paths_cpp(numeric(), numeric(), integer(),
    c(-2, 3, 3, -2), c(-2, -2, 3, 3), rep(1L, 4L), 1, 0L, 1L, 2, 1e-6, mitre$outline)
  expect_identical(cached[c("x", "y", "id")], mitre[c("x", "y", "id")])
})

test_that("separate stroke paths retain their paint operations", {
  path <- ggplot3d:::grid_clip_paths_cpp(c(0, 2, 0, 2), c(0, 0, 0, 0), rep(1:2, each = 2L),
    c(-1, 3, 3, -1), c(-1, -1, 1, 1), rep(1L, 4L), 1, 0L, 0L, 10, 1e-6)
  expect_identical(unique(path$path_id), 1:2)
  expect_equal(grid_path_area(path), 4)
})

test_that("collinear round joins preserve butt endpoints on short paths", {
  path <- ggplot3d:::grid_clip_paths_cpp(c(0, 0.1, 0.2), c(0, 0, 0), rep(1L, 3L),
    c(-2, 3, 3, -2), c(-2, -2, 2, 2), rep(1L, 4L), 2, 0L, 0L, 10, 1e-6)
  expect_equal(range(path$x), c(0, 0.2))
  expect_equal(grid_path_area(path), 0.4)
})

test_that("crossing offset joins retain native stroke paint", {
  path <- ggplot3d:::grid_clip_paths_cpp(c(0, 0.1, 0.1), c(0, 0, 0.1), rep(1L, 3L),
    c(-2, 3, 3, -2), c(-2, -2, 2, 2), rep(1L, 4L), 2, 0L, 0L, 10, 1e-6)
  expect_false(path$supported)
})

clipped_grid_stroke <- function(cap = 0L, linetype = "solid") {
  packet <- new_scene_packet(
    vertices = list(x = c(0.1, 0.9), y = c(0.2, 0.8), z = c(0.5, 0.5)),
    corners = list(vertex = 1:2), polylines = list(offset = 1L, cap = cap, width_mm = 4),
    styles = data.frame(style_id = 1L, colour = "red", linetype = linetype))
  scene <- scene_compile(packet, new_camera_3d(azimuth = -90, elevation = 90), new_scene_viewport(100, 100))
  scene$fragments$mask_offset[] <- 1L
  scene$fragments$mask_count[] <- 4L
  scene$masks <- list(x_npc = c(0, 0.5, 0.5, 0), y_npc = c(0, 0, 1, 1), ring = rep(1L, 4L))
  scene
}

test_that("solid butt-ended masked strokes paint exact geometry without device clips", {
  scene <- clipped_grid_stroke()
  scene$fragments$opacity[] <- 0.5
  grob <- render_scene_grid(scene, scene$viewport)$children[[1L]]
  expect_s3_class(grob, "pathgrob")
  expect_null(grob$vp)
  expect_equal(grob$gp$alpha, 0.5)
  expect_identical(grob$gp$fill, "red")
  expect_lte(max(as.numeric(grob$x)), 0.5 + 1e-12)
  f <- scene$fragments
  i <- seq.int(f$offset[1L], length.out = 2L)
  a <- c(scene$vertices$x_npc[i[1L]], scene$vertices$y_npc[i[1L]]) * 100
  b <- c(scene$vertices$x_npc[i[2L]], scene$vertices$y_npc[i[2L]]) * 100
  direction <- (b - a) / sqrt(sum((b - a)^2))
  xy <- cbind(as.numeric(grob$x), as.numeric(grob$y)) * 100
  distance <- sweep(xy, 2L, a) %*% c(-direction[2L], direction[1L])
  expect_equal(range(as.vector(distance)), c(-2, 2), tolerance = 2e-8)
  testthat::local_mocked_bindings(grid_capabilities_3d = function() list(clipping_paths = FALSE))
  expect_no_error(render_scene_grid(scene, scene$viewport))
})

test_that("curved caps and obliquely cut dashes use filled visible outlines", {
  dashed <- clipped_grid_stroke(linetype = "dashed")
  dashed$masks$x_npc <- c(0, 0.35, 0.35, 0)
  for (scene in list(clipped_grid_stroke(1L), dashed)) {
    grob <- render_scene_grid(scene, scene$viewport)$children[[1L]]
    expect_s3_class(grob, "pathgrob")
    expect_null(grob$vp)
  }
})

test_that("visible centreline intervals bound the departure of stroke ends", {
  square <- function(x0, x1, y0 = -1, y1 = 1) list(x = c(x0, x1, x1, x0), y = c(y0, y0, y1, y1), id = rep(1L, 4L))
  intervals <- function(mask, cap = 0L) grid_stroke_intervals_cpp(c(0, 10), c(0, 0), c(1L, 1L),
    mask$x, mask$y, mask$id, 0.5, cap, 0L, 10)
  straight <- intervals(square(2, 6))
  expect_equal(straight$x, c(2, 6))
  expect_identical(c(straight$start_kind, straight$end_kind), c(1L, 1L))
  expect_equal(c(straight$start_deviation, straight$end_deviation, straight$lateral), c(0, 0, 0))
  expect_equal(intervals(square(2, 6), cap = 1L)$end_deviation, 0.25)
  oblique <- intervals(list(x = c(2, 6, 7, 3), y = c(-1, -1, 1, 1), id = rep(1L, 4L)))
  expect_equal(oblique$x, c(2.5, 6.5))
  expect_equal(c(oblique$start_deviation, oblique$end_deviation), c(0.125, 0.125))
  whole <- intervals(square(-1, 11))
  expect_identical(c(whole$start_kind, whole$end_kind), c(0L, 0L))
  expect_equal(whole$lateral, 0)
  expect_equal(intervals(square(-1, 11, 0.1, 1))$uncovered, 0.25)
  narrow <- intervals(square(-1, 11, -0.2, 1))
  expect_equal(narrow$lateral, 0.05, tolerance = 1e-6)
})

test_that("masked strokes cut square to their centreline are drawn as strokes", {
  packet <- new_scene_packet(
    vertices = list(x = c(0.1, 0.9), y = c(0.5, 0.5), z = c(0.5, 0.5)),
    corners = list(vertex = 1:2), polylines = list(offset = 1L, cap = 0L, width_mm = 1),
    styles = data.frame(style_id = 1L, colour = "red"))
  scene <- scene_compile(packet, new_camera_3d(azimuth = -90, elevation = 90), new_scene_viewport(100, 100))
  scene$fragments$mask_offset[] <- 1L
  scene$fragments$mask_count[] <- 4L
  scene$masks <- list(x_npc = c(0, 0.5, 0.5, 0), y_npc = c(0, 0, 1, 1), ring = rep(1L, 4L))
  grob <- render_scene_grid(scene, scene$viewport)$children[[1L]]
  expect_s3_class(grob, "polyline")
  expect_null(grob$vp)
  expect_identical(grob$gp$lineend, "butt")
  f <- scene$fragments
  start <- scene$vertices$x_npc[f$offset[1L]]
  expect_equal(sort(as.numeric(grob$x)), sort(c(start, 0.5)))
})

test_that("filled marker footprints preserve native fill and border paint", {
  data <- data.frame(x = 0.5, y = 0.5, z = 0.5, size = 4, stroke = 0.5, shape = 19,
    colour = "red", fill = NA_character_, alpha = 0.5, .layer = 1L, .source = 1L)
  packet <- emit_points_3d(data, list(), list(panel_id = 1L))
  scene <- scene_compile(packet, new_camera_3d(azimuth = -90, elevation = 90), new_scene_viewport(100, 100))
  scene$fragments$mask_offset[] <- 1L
  scene$fragments$mask_count[] <- 4L
  scene$masks <- list(x_npc = c(0, 0.5, 0.5, 0), y_npc = c(0, 0, 1, 1), ring = rep(1L, 4L))
  g <- render_scene_grid(scene, scene$viewport)$children[[1L]]
  expect_s3_class(g, "gTree")
  expect_null(g$vp)
  metrics <- paint_metrics_3d(packet$styles)
  expected <- c(pi * metrics$body_radius_mm^2 / 2,
    pi * (metrics$radius_mm^2 - (metrics$body_radius_mm - metrics$border_mm)^2) / 2)
  for (i in 1:2) {
    child <- g$children[[i]]
    expect_equal(child$gp$alpha, 0.5)
    expect_lte(max(as.numeric(child$x)), 0.5 + 1e-10)
    path <- list(x = as.numeric(child$x) * 100, y = as.numeric(child$y) * 100, id = child$id)
    expect_equal(grid_path_area(path), expected[i], tolerance = 0.001)
  }
  skip_if_not_installed("ragg")
  scene$viewport <- new_scene_viewport(20, 20, 254)
  scene$masks$x_npc <- c(0, 1, 1, 0)
  capture <- function(scene) {
    read <- ragg::agg_capture(width = 200, height = 200, res = 254, background = "white")
    on.exit(grDevices::dev.off())
    grid::grid.draw(render_scene_grid(scene, scene$viewport))
    grDevices::col2rgb(as.vector(read()))
  }
  scene$styles$fill <- "blue"
  for (shape in c(1, 15:21)) {
    scene$styles$shape <- shape
    scene$fragments$mask_count[] <- 4L
    painted <- capture(scene)
    scene$fragments$mask_count[] <- 0L
    native <- capture(scene)
    tolerance <- if (shape %in% c(1, 16, 21)) 3 else 2
    expect_true(max(abs(painted - native)) <= tolerance, info = paste("shape", shape))
  }
})

test_that("crossing offset joins preserve the native masked pixels", {
  skip_if_not_installed("ragg")
  packet <- new_scene_packet(
    vertices = list(x = c(0.5, 0.505, 0.505), y = c(0.5, 0.5, 0.505), z = rep(0.5, 3L)),
    corners = list(vertex = 1:3), polylines = list(offset = 1L, count = 3L, cap = 0L, width_mm = 2, opacity = 0.5),
    styles = data.frame(style_id = 1L, colour = "red"))
  scene <- scene_compile(packet, new_camera_3d(azimuth = -90, elevation = 90), new_scene_viewport(20, 20, 254))
  capture <- function(scene) {
    read <- ragg::agg_capture(width = 200, height = 200, res = 254, background = "white")
    on.exit(grDevices::dev.off())
    grob <- render_scene_grid(scene, scene$viewport)
    grid::grid.draw(grob)
    list(grob = grob$children[[1L]], pixels = read())
  }
  native <- capture(scene)
  scene$fragments$mask_offset[] <- 1L
  scene$fragments$mask_count[] <- 4L
  scene$masks <- list(x_npc = c(0, 1, 1, 0), y_npc = c(0, 0, 1, 1), ring = rep(1L, 4L))
  masked <- capture(scene)
  expect_s3_class(masked$grob, "polyline")
  expect_identical(masked$pixels, native$pixels)
  scene$masks$x_npc <- c(0, 0.5025, 0.5025, 0)
  cut <- capture(scene)
  expect_s3_class(cut$grob, "gTree")
  expect_false(is.null(cut$grob$vp$mask))
  # R's pdf() device truncates long mask content, so there the native stroke is
  # cut by a clipping path, which it writes in full.
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  clipped <- render_scene_grid(scene, scene$viewport)$children[[1L]]
  expect_s3_class(clipped$vp$clip, "GridClipPath")
  expect_true(isTRUE(clipped$vp$mask))
})

test_that("a fragment clip and a region meet in one clipping path where masks are short", {
  square <- function(x0, x1, rule) grid::pathGrob(c(x0, x1, x1, x0), c(0, 0, 1, 1), id = rep(1L, 4L), rule = rule)
  clip <- intersect_clips_3d(square(0, 0.6, "evenodd"), square(0.4, 1, "winding"))
  expect_equal(grid_path_area(list(x = as.numeric(clip$x), y = as.numeric(clip$y), id = clip$id)), 0.2, tolerance = 1e-7)
  expect_null(intersect_clips_3d(square(0, 0.3, "evenodd"), square(0.4, 1, "winding")))
  short <- list(clipping_paths = TRUE, large_definitions = FALSE)
  g <- clip_grob_3d(grid::rectGrob(), square(0, 0.6, "evenodd"), square(0.4, 1, "winding"), short)
  expect_s3_class(g$vp$clip, "GridClipPath")
  expect_true(isTRUE(g$vp$mask))
  expect_s3_class(clip_grob_3d(grid::rectGrob(), square(0, 0.3, "evenodd"), square(0.4, 1, "winding"), short), "null")
  masked <- clip_grob_3d(grid::rectGrob(), square(0, 0.6, "evenodd"), square(0.4, 1, "winding"), list(clipping_paths = TRUE))
  expect_s3_class(masked$vp$mask, "GridMask")
})

test_that("stroke outlines end along their cut directions", {
  x <- c(0, 10); y <- c(0, 0)
  mask <- list(x = c(-20, 30, 30, -20), y = c(-5, -5, 5, 5))
  outline <- function(cuts) ggplot3d:::grid_clip_paths_cpp(x, y, c(1L, 1L), mask$x, mask$y, rep(1L, 4L),
    2, 0L, 0L, 10, 0.01, cuts = cuts)
  butt <- outline(NULL)
  expect_equal(range(butt$x), c(0, 10))
  cut <- outline(matrix(c(1, 1, 1, -1), 1L))
  # Along (1, 1) at the start and (1, -1) at the end, the corners move one
  # half width along the stroke: in at the bottom and out at the top.
  corner <- function(px, py) any(abs(cut$x - px) < 1e-9 & abs(cut$y - py) < 1e-9)
  expect_true(corner(-1, -1) && corner(1, 1) && corner(11, -1) && corner(9, 1))
  steep <- outline(matrix(c(1, 0.001, NA, NA), 1L))
  expect_equal(min(steep$x), -10)
  expect_equal(max(steep$x), 10)
})

test_that("the vector backend ends a cut stroke along its cut line", {
  packet <- new_scene_packet(
    vertices = list(x = c(0.2, 0.8, 0.3, 0.7), y = c(0.5, 0.5, 0.7, 0.3), z = c(0.5, 0.5, 0.5, 0.5)),
    corners = list(vertex = 1:2),
    polylines = list(offset = 1L, count = 2L, width_mm = 4, style_id = 1L, layer_id = 1L,
                     cut_start = 3L, cut_end = 4L),
    styles = data.frame(style_id = 1L, colour = "black"))
  camera <- new_camera_3d(elevation = 90, azimuth = -90)
  viewport <- new_scene_viewport(60, 60)
  grob <- render_scene_grid(scene_compile(packet, camera, viewport), viewport)
  paths <- Filter(function(g) inherits(g, "pathgrob"), grob$children)
  expect_length(paths, 1L)
  xy <- cbind(as.numeric(paths[[1L]]$x), as.numeric(paths[[1L]]$y))
  # Each end lies on the line through the end point toward its cut vertex.
  p <- screen_positions_homogeneous_3d(cbind(packet$vertices$x, packet$vertices$y, packet$vertices$z, 1),
    camera, frame_basis_3d(camera, viewport))
  side <- function(q, a, b) (b[1] - a[1]) * (q[, 2] - a[2]) - (b[2] - a[2]) * (q[, 1] - a[1])
  start <- side(xy, p[1, ], p[3, ]); end <- side(xy, p[2, ], p[4, ])
  inner_start <- sign(side(p[2, , drop = FALSE], p[1, ], p[3, ]))
  inner_end <- sign(side(p[1, , drop = FALSE], p[2, ], p[4, ]))
  expect_true(all(start * inner_start >= -1e-6) && all(end * inner_end >= -1e-6))
  expect_true(sum(abs(start) < 1e-6) >= 2L && sum(abs(end) < 1e-6) >= 2L)
})
