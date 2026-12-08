test_that("line gaps move segment ends along the segment by the page distance", {
  packet <- new_scene_packet(
    vertices = list(x = c(0.5, 0.5), y = c(0.1, 0.9), z = c(0.5, 0.5)),
    corners = list(vertex = 1:2, source_row = 1:2),
    polylines = list(primitive_id = 1L, layer_id = 1L, source_row = 1L, style_id = 1L,
      offset = 1L, count = 2L, partition = 1L, opacity = 1, width_mm = 0.5),
    styles = data.frame(style_id = 1L, fill = NA_character_, colour = "black",
      gap_start_mm = 2, gap_end_mm = 5))
  camera <- new_camera_3d(azimuth = 0, elevation = 0)
  viewport <- new_scene_viewport(100, 100)
  trimmed <- trim_polyline_gaps_3d(packet, camera, viewport)
  basis <- frame_basis_3d(camera, viewport)
  page <- function(i) {
    v <- trimmed$vertices
    screen_positions_homogeneous_3d(cbind(v$x, v$y, v$z)[i, , drop = FALSE], camera, basis) * 100
  }
  original <- screen_positions_homogeneous_3d(cbind(0.5, c(0.1, 0.9), 0.5), camera, basis) * 100
  ends <- trimmed$corners$vertex
  expect_equal(sqrt(sum((page(ends[1L]) - original[1L, ])^2)), 2, tolerance = 1e-6)
  expect_equal(sqrt(sum((page(ends[2L]) - original[2L, ])^2)), 5, tolerance = 1e-6)
  expect_equal(length(trimmed$vertices$x), 4L)
  expect_error(gap_mm_3d(-1), "non-negative")
  expect_equal(gap_mm_3d(grid::unit(1, "cm")), 10)
})

test_that("legend titles centre on the keys", {
  d <- data.frame(x = 1:2, y = 1, z = 1:2, g = c("a", "b"))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z, fill = g)) + geom_col_3d() +
    ggplot2::guides(fill = guide_legend_3d(title = "a long legend title")) + coord_3d()
  legend <- gtable::gtable_filter(ggplot2::ggplotGrob(p), "guide-box")$grobs[[1L]]
  guide <- legend$grobs[[which(grepl("^guides", legend$layout$name))[1L]]]
  title <- guide$layout[guide$layout$name == "title", ]
  keys <- guide$layout[grepl("^key-", guide$layout$name), ]
  expect_equal(c(title$l, title$r), c(min(keys$l), max(keys$r)))
})

test_that("an automatic corner is the emptiest one, at any page scale", {
  outline <- rbind(c(0, 0), c(60, 0), c(100, 40), c(100, 100), c(40, 100), c(0, 60))
  corner <- list(position = "auto", side = 20, inset = 2)
  viewport <- new_scene_viewport(100, 100)
  expect_true(corner_position_3d(corner, outline, viewport, rep(0, 4)) %in% c("bottomright", "topleft"))
  narrow <- rbind(c(0, 0), c(100, 0), c(100, 100), c(30, 100), c(0, 70))
  expect_equal(corner_position_3d(corner, narrow, viewport, rep(0, 4)), "topleft")
  expect_equal(corner_position_3d(corner, narrow * 3, new_scene_viewport(300, 300), rep(0, 4)), "topleft")
  corner$position <- "topright"
  expect_equal(corner_position_3d(corner, narrow, viewport, rep(0, 4)), "topright")
})

test_that("guide labels left over data get a halo of the panel background", {
  text <- new_scene_packet(
    vertices = list(x = 0.5, y = 0.5, z = 0.5), corners = list(vertex = 1L, source_row = 1L),
    text = list(primitive_id = 1L, layer_id = 1L, source_row = 1L, style_id = 1L, offset = 1L, count = 1L,
      partition = 2L, opacity = 1, width_mm = 10, height_mm = 4, hjust = 0.5, vjust = 0.5, angle = 0),
    styles = data.frame(style_id = 1L, fill = NA_character_, colour = "black", label = "0.5",
      size = 3.88, fontsize = 11, family = "", fontface = 1, lineheight = 1.2))
  project <- function(xyz) cbind(xyz[, 1:2, drop = FALSE] * 100, 0)
  everywhere <- matrix(c(0, 0, 100, 100), 1L)
  out <- clear_text_3d(text, project, everywhere, halo = "#F5F6F8")
  expect_equal(out$styles$halo_colour[out$text$style_id], "#F5F6F8")
  expect_equal(out$style_count, nrow(out$styles))
  expect_silent(validate_scene_packet(out))
  plain <- clear_text_3d(text, project, everywhere)
  expect_null(plain$styles$halo_colour)
  expect_equal(grDevices::col2rgb(panel_fill_3d(ggplot2::theme_grey())), grDevices::col2rgb("grey92"))
  expect_equal(panel_fill_3d(ggplot2::theme_void()), "white")
})

test_that("data labels take a free place around their anchor", {
  places <- label_places_3d(c(0, 4), c(10, 4), around = TRUE)
  expect_equal(nrow(places), 9L)
  expect_equal(places[1:2, ], rbind(c(0, 4), c(0, 4)), ignore_attr = TRUE)
  expect_equal(label_places_3d(c(0, 4), c(10, 4)), rbind(c(0, 4), c(0, -4)), ignore_attr = TRUE)

  text <- new_scene_packet(
    vertices = list(x = 0.5, y = 0.5, z = 0.5), corners = list(vertex = 1L, source_row = 1L),
    text = list(primitive_id = 1L, layer_id = 1L, source_row = 1L, style_id = 1L, offset = 1L, count = 1L,
      partition = 2L, opacity = 1, width_mm = 10, height_mm = 4, hjust = 0.5, vjust = -0.8, angle = 0),
    styles = data.frame(style_id = 1L, fill = NA_character_, colour = "black", label = "Tokyo",
      size = 3.88, fontsize = 11, family = "", fontface = 1, lineheight = 1.2))
  line <- new_scene_packet(
    vertices = list(x = c(0.5, 0.9), y = c(0.5, 0.9), z = c(0.5, 0.5)),
    corners = list(vertex = 1:2, source_row = 1:2),
    polylines = list(primitive_id = 1L, layer_id = 1L, source_row = 1L, style_id = 1L,
      offset = 1L, count = 2L, partition = 1L, opacity = 1, width_mm = 0.5),
    styles = data.frame(style_id = 1L, fill = NA_character_, colour = "black"))
  project <- function(xyz) cbind(xyz[, 1:2, drop = FALSE] * 100, 0)
  marks <- scene_obstacles_3d(list(line), project)
  expect_gt(nrow(marks), 20L)
  expect_lt(max(marks[, 3L] - marks[, 1L]), 2.5)
  box <- function(packet) {
    extent <- text_room_3d(text_extent_mm_3d(packet$styles))[1L, ]
    centre <- c(50, 50) + (0.5 - c(packet$text$hjust, packet$text$vjust)) * extent
    c(centre - extent / 2, centre + extent / 2)
  }
  hits <- function(b) any(marks[, 1L] < b[3L] & marks[, 3L] > b[1L] & marks[, 2L] < b[4L] & marks[, 4L] > b[2L])
  expect_true(hits(box(text)))
  out <- clear_text_3d(text, project, marks, around = TRUE)
  expect_false(hits(box(out)))
  expect_silent(validate_scene_packet(out))
  untouched <- clear_text_3d(text, project, marks[0, , drop = FALSE], around = TRUE)
  attr(untouched, "occupied") <- NULL
  expect_identical(untouched, text)
})

test_that("cleared labels keep clear of each other, or drop out under check_overlap", {
  two <- new_scene_packet(
    vertices = list(x = c(0.5, 0.5), y = c(0.5, 0.5), z = c(0.5, 0.5)),
    corners = list(vertex = 1:2, source_row = 1:2),
    text = list(primitive_id = 1:2, layer_id = c(1L, 1L), source_row = 1:2, style_id = c(1L, 1L), offset = 1:2,
      count = c(1L, 1L), partition = c(2L, 2L), opacity = c(1, 1), width_mm = c(10, 10), height_mm = c(4, 4),
      hjust = c(0.5, 0.5), vjust = c(0.5, 0.5), angle = c(0, 0)),
    styles = data.frame(style_id = 1L, fill = NA_character_, colour = "black", label = "label",
      size = 3.88, fontsize = 11, family = "", fontface = 1, lineheight = 1.2))
  project <- function(xyz) cbind(xyz[, 1:2, drop = FALSE] * 100, 0)
  none <- matrix(numeric(), 0L, 4L)
  out <- clear_text_3d(two, project, none, around = TRUE)
  boxes <- attr(out, "occupied")
  expect_equal(nrow(boxes), 2L)
  expect_false(boxes[1L, 1L] < boxes[2L, 3L] && boxes[1L, 3L] > boxes[2L, 1L] &&
    boxes[1L, 2L] < boxes[2L, 4L] && boxes[1L, 4L] > boxes[2L, 2L])
  wall <- rbind(c(0, 0, 100, 47), c(0, 53, 100, 100), c(0, 0, 40, 100), c(60, 0, 100, 100))
  kept <- clear_text_3d(two, project, wall, around = TRUE)
  expect_length(kept$text$offset, 2L)
  dropped <- clear_text_3d(two, project, wall, around = TRUE, overlap = FALSE)
  expect_length(dropped$text$offset, 1L)
  expect_silent(validate_scene_packet(dropped))
  haloed <- clear_text_3d(two, project, wall, halo = "white", around = TRUE)
  expect_true(all(haloed$styles$halo_colour[match(haloed$text$style_id, haloed$styles$style_id)] == "white"))
})

test_that("only text and label layers are cleared; strokes of filled shapes are no obstacles", {
  d <- data.frame(x = 1:3, y = c(1, 3, 2), z = 1:3, label = c("a", "b", "c"))
  layer_packet <- function(layer) {
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z, label = label)) + layer + coord_3d()
    stats_scene_packets(p)[[1L]]
  }
  expect_true(isTRUE(attr(layer_packet(geom_label_3d()), "clear_text")))
  expect_true(isTRUE(attr(layer_packet(geom_text_3d(check_overlap = TRUE)), "check_overlap")))
  bracket <- layer_packet(geom_bracket_3d(ggplot2::aes(x = x, y = y, z = z, xend = x + 1, yend = y, zend = z)))
  expect_false(isTRUE(attr(bracket, "clear_text")))
  square <- new_scene_packet(
    vertices = list(x = c(.2, .8, .8, .2), y = c(.2, .2, .8, .8), z = rep(.5, 4)),
    corners = list(vertex = c(1:4, 1:4, 1L), source_row = rep(1L, 9)),
    faces = list(primitive_id = 1L, layer_id = 1L, source_row = 1L, style_id = 1L, offset = 1L, count = 4L, partition = 1L, opacity = 1, red = 190 / 255, green = 190 / 255, blue = 190 / 255),
    polylines = list(primitive_id = 2L, layer_id = 1L, source_row = 1L, style_id = 1L, offset = 5L, count = 5L,
      partition = 1L, opacity = 1, width_mm = 0.5),
    styles = data.frame(style_id = 1L, colour = "black"))
  project <- function(xyz) cbind(xyz[, 1:2, drop = FALSE] * 100, 0)
  expect_equal(nrow(scene_obstacles_3d(list(square), project)), 0L)
})

test_that("text layers are cleared unless clear = FALSE", {
  d <- data.frame(x = 1:2, y = 1:2, z = 1:2, label = c("a", "b"))
  cleared <- function(...) {
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z, label = label)) + geom_text_3d(...) + coord_3d()
    grDevices::pdf(tempfile(fileext = ".pdf"))
    on.exit(grDevices::dev.off(), add = TRUE)
    built <- ggplot2::ggplot_build(p)
    grob <- built$plot@layers[[1L]]$draw_geom(built$data[[1L]], built$layout)[[1L]]
    packets <- collect_scene_layers(list(grob), built$layout$panel_params[[1L]], built$plot@theme)$packets
    isTRUE(attr(packets[[1L]], "clear_text"))
  }
  expect_true(cleared())
  expect_false(cleared(clear = FALSE))
  expect_error(geom_text_3d(clear = NA), "clear")
})

test_that("region outlines are obstacles along the convex outline of each sheet", {
  square <- function(x0) list(x = x0 + c(0, .2, .2, 0), y = c(.4, .4, .6, .6), z = rep(.5, 4))
  a <- square(.1); b <- square(.6)
  packet <- new_scene_packet(
    vertices = list(x = c(a$x, b$x), y = c(a$y, b$y), z = c(a$z, b$z)),
    corners = list(vertex = 1:8, source_row = rep(1:2, each = 4)),
    faces = list(primitive_id = 1:2, layer_id = c(1L, 1L), source_row = 1:2, style_id = c(1L, 1L), offset = c(1L, 5L),
      count = c(4L, 4L), partition = c(1L, 1L), opacity = c(.2, .2), red = rep(190 / 255, 2), green = rep(190 / 255, 2), blue = rep(190 / 255, 2)),
    styles = data.frame(style_id = 1L, colour = NA_character_))
  project <- function(xyz) cbind(xyz[, 1:2, drop = FALSE] * 100, 0)
  boxes <- region_outline_obstacles_3d(list(packet), project, width = 0)
  expect_gt(nrow(boxes), 8L)
  centres <- cbind((boxes[, 1L] + boxes[, 3L]) / 2, (boxes[, 2L] + boxes[, 4L]) / 2)
  on_edge <- function(p, x0) abs(p[, 1L] - x0) < 1e-9 | abs(p[, 1L] - x0 - 20) < 1e-9 | abs(p[, 2L] - 40) < 1e-9 | abs(p[, 2L] - 60) < 1e-9
  expect_true(all(on_edge(centres, 10) | on_edge(centres, 60)))
  inside <- c(15, 45, 25, 55)
  expect_false(any(boxes[, 1L] > inside[1L] & boxes[, 3L] < inside[3L] & boxes[, 2L] > inside[2L] & boxes[, 4L] < inside[4L]))
  expect_true(any(centres[, 1L] < 50)); expect_true(any(centres[, 1L] > 50))
  between <- c(32, 45, 58, 55)
  expect_false(any(boxes[, 1L] < between[3L] & boxes[, 3L] > between[1L] & boxes[, 2L] < between[4L] & boxes[, 4L] > between[2L]))
})
