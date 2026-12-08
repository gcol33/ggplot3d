lattice_plot_data <- function() {
  g <- expand.grid(x = seq(0, 1, length.out = 9), y = seq(0, 2, length.out = 7))
  g$z <- sin(5 * g$x) + g$y^2
  g
}

# Packets of each panel, with lattices, and the packets the same plot emits
# when surfaces never travel as lattices.
lattice_and_explicit_packets <- function(plot) {
  run <- function() {
    built <- ggplot2::ggplot_build(plot)
    lapply(seq_along(built$layout$panel_params), function(panel) {
      grobs <- lapply(seq_along(built$plot@layers), function(i) built$plot@layers[[i]]$draw_geom(built$data[[i]], built$layout)[[panel]])
      collect_scene_layers(grobs, built$layout$panel_params[[panel]], built$plot@theme, lattices = TRUE)$packets
    })
  }
  grDevices::pdf(tempfile(fileext = ".pdf"))
  on.exit(grDevices::dev.off(), add = TRUE)
  lattice <- run()
  local_mocked_bindings(surface_lattice_ready_3d = function(...) FALSE)
  list(lattice = lattice, explicit = run())
}

test_that("grid surfaces travel as lattices that expand to the faces emitted corner by corner", {
  g <- lattice_plot_data()
  holes <- g; holes$z[c(5, 17, 30)] <- NA
  unpainted <- g; unpainted$w <- ifelse(unpainted$x > 0.7, NA, unpainted$z)
  two <- rbind(transform(g, k = "a"), transform(g, k = "b", z = z + 3))
  facets <- rbind(transform(g, f = "a"), transform(g, f = "b", z = -z))
  plots <- list(
    ggplot2::ggplot(g, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(colour = NA) + coord_3d(),
    ggplot2::ggplot(holes, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(colour = NA, na.rm = TRUE) + coord_3d(),
    ggplot2::ggplot(unpainted, ggplot2::aes(x, y, z = z, fill = w)) + geom_surface_3d(colour = NA) + coord_3d(),
    ggplot2::ggplot(two, ggplot2::aes(x, y, z = z, fill = z, group = k)) + geom_surface_3d(colour = NA) + coord_3d(),
    ggplot2::ggplot(facets, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(colour = NA) + ggplot2::facet_wrap(~f) + coord_3d(),
    ggplot2::ggplot(g, ggplot2::aes(x, y, z = z)) + geom_surface_3d(fill = "steelblue", colour = NA, alpha = 0.5,
      occlusion = "overlay") + coord_3d())
  for (plot in plots) {
    packets <- lattice_and_explicit_packets(plot)
    expect_true(all(unlist(lapply(packets$lattice, function(ps) vapply(ps, function(p) !is.null(p$lattices), logical(1))))))
    expect_identical(lapply(packets$lattice, function(ps) lapply(ps, scene_expand_lattices_3d)), packets$explicit)
  }
})

test_that("surfaces with strokes, smooth shading or textures stay corner by corner", {
  g <- lattice_plot_data()
  for (plot in list(
    ggplot2::ggplot(g, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(colour = "grey20") + coord_3d(),
    ggplot2::ggplot(g, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(shading = "smooth") + coord_3d(),
    ggplot2::ggplot(g, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(alpha = 0.5, alpha_mode = "surface") + coord_3d())) {
    packet <- stats_scene(plot)$packet
    expect_null(packet$lattices)
    expect_gt(length(packet$faces$offset), 0L)
  }
})

lattice_test_packet <- function(cells = 0:3, point = 0:5, vertex_offset = 1L, corners = list()) {
  new_scene_packet(
    vertices = list(x = c(0, 0, 0, 1, 1, 1, 0.5), y = c(0, 0.5, 1, 0, 0.5, 1, 0.5), z = rep(0.5, 7)),
    corners = corners,
    lattices = list(
      grids = list(rows = 2L, columns = 3L, vertex_offset = vertex_offset, vertex_count = length(point), cell_count = length(cells)),
      points = list(point = point, normal_x = rep(0, length(point)), normal_y = rep(0, length(point)), normal_z = rep(1, length(point))),
      cells = list(cell = cells, red = rep(0.5, length(cells)), green = rep(0.25, length(cells)), blue = rep(1, length(cells)))),
    styles = data.frame(style_id = 1L))
}

test_that("lattice faces follow the contract's corner pattern, source rows and normals", {
  packet <- lattice_test_packet()
  expanded <- scene_expand_lattices_3d(packet)
  expect_null(expanded$lattices)
  # Cells of a 2 x 3 lattice: (0, 0) then (0, 1), each as two triangles.
  expect_identical(expanded$corners$vertex, c(1L, 4L, 2L, 4L, 5L, 2L, 2L, 5L, 3L, 5L, 6L, 3L))
  expect_identical(expanded$corners$source_row, expanded$corners$vertex)
  expect_identical(expanded$faces$primitive_id, 1:4)
  expect_identical(expanded$faces$source_row, c(1L, 4L, 2L, 5L))
  expect_identical(expanded$faces$offset, c(1L, 4L, 7L, 10L))
  expect_equal(expanded$faces$normal_z, rep(1, 4))
  expect_equal(expanded$faces$red, rep(0.5, 4))
  expect_silent(validate_scene_packet(expanded))
})

test_that("invalid lattices are rejected", {
  expect_error(lattice_test_packet(cells = c(1L, 0L, 2L, 3L)), "cells must increase")
  expect_error(lattice_test_packet(cells = 0:1, point = c(0:2, 4:5)), "three corner points")
  expect_error(lattice_test_packet(cells = 0:1), "every lattice point")
  expect_error(lattice_test_packet(point = c(0:4, 6L)), "points must increase")
  expect_error(lattice_test_packet(vertex_offset = 3L), "missing vertices")
  expect_error(lattice_test_packet(corners = list(vertex = 2L)), "must not refer to lattice vertices")
  expect_error(new_scene_packet(
    vertices = list(x = c(0, 0, 0, 1, 1, 1, 0.5), y = c(0, 0.5, 1, 0, 0.5, 1, 0.5), z = rep(0.5, 7)),
    corners = list(vertex = c(7L, 7L, 7L)), faces = list(offset = 1L, primitive_id = 2L),
    lattices = list(grids = list(primitive_id = 1L, rows = 2L, columns = 3L, vertex_offset = 1L, vertex_count = 6L, cell_count = 4L),
      points = list(point = 0:5), cells = list(cell = 0:3)),
    styles = data.frame(style_id = 1L)), "primitive_id must be positive and unique")
})

test_that("merged lattices expand to the merged expanded packets, and the engine refuses them unexpanded", {
  a <- lattice_test_packet()
  b <- lattice_test_packet(cells = 0:1, point = c(0:1, 3:4))
  merged <- merge_scene_packets(list(a, b), 1L)
  expect_identical(scene_expand_lattices_3d(merged),
    merge_scene_packets(list(scene_expand_lattices_3d(a), scene_expand_lattices_3d(b)), 1L))
  expect_error(scene_compile(a, new_camera_3d(), new_scene_viewport(50, 50)), "lattices")
})

test_that("static drawing of a lattice surface matches drawing it corner by corner", {
  g <- lattice_plot_data()
  plot <- ggplot2::ggplot(g, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(colour = NA) + coord_3d()
  draw <- function() {
    file <- tempfile(fileext = ".svg")
    grDevices::svg(file, 4, 4)
    print(plot)
    grDevices::dev.off()
    # Element ids count up across the session's drawings.
    gsub('((id="|#)[a-z-]+)-[0-9]+', "\\1-n", readLines(file))
  }
  lattice <- draw()
  local_mocked_bindings(surface_lattice_ready_3d = function(...) FALSE)
  expect_identical(lattice, draw())
})
