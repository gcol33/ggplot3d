test_that("viewer serializes one mapped model scene with furniture and camera", {
  skip_on_cran()
  skip_if_not_installed("htmlwidgets")
  d <- data.frame(x = c(0, 1, 0), y = c(0, 0, 1), z = c(0, .4, 1))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) +
    geom_polygon_3d(fill = "#2878A0") +
    geom_point_3d(ggplot2::aes(colour = z), size = 3) +
    geom_path_3d(colour = "#B5342B") +
    geom_text_3d(ggplot2::aes(label = c("a", "b", "c"))) +
    coord_3d(projection = "perspective", azimuth = -35, elevation = 25,
      roll = 12, aspect = c(1, 2, 1))
  w <- view_3d(p, width = 360, height = 360, panel = 1, elementId = "motion-test")
  expect_s3_class(w, "htmlwidget")
  expect_s3_class(w, "ggplot3d_view")
  expect_identical(w$elementId, "motion-test")
  expect_identical(w$x$schema_version, 4L)
  expect_null(w$x$chrome)
  expect_length(w$x$panels, 1L)
  panel <- w$x$panels[[1L]]
  expect_equal(panel$camera$azimuth, -35)
  expect_equal(panel$camera$elevation, 25)
  expect_equal(panel$camera$roll, 12)
  expect_identical(panel$camera$projection, "perspective")
  expect_equal(panel$camera$aspect, c(1, 2, 1))
  expect_equal(panel$rect_mm[3:4], c(w$x$frame$width_mm, w$x$frame$height_mm))
  schemas <- ggplot3d:::scene_schemas()
  for (name in c("scene", "furniture")) {
    scene <- panel[[name]]
    expect_identical(scene$schema_version, 4L)
    expect_identical(scene$materials$n, as.integer(scene$style_count))
    expect_null(scene$styles)
    for (table in names(schemas)) {
      expect_identical(names(scene[[table]]), setdiff(names(schemas[[table]]), if (table == "corners") "source_row"))
      types <- vapply(scene[[table]], `[[`, character(1), "type")
      expect_identical(unname(types), unname(c(double = "f32", integer = "i32", logical = "u8")[schemas[[table]][names(scene[[table]])]]))
    }
  }
  expect_gt(length(decode_column(panel$scene$faces$offset)), 0)
  expect_gt(length(decode_column(panel$scene$polylines$offset)), 0)
  expect_gt(length(decode_column(panel$scene$markers$offset)), 0)
  expect_gt(length(decode_column(panel$scene$text$offset)), 0)
  materials <- decode_materials(panel$scene$materials)
  expect_true(all(vapply(materials, function(s) length(s$colour) == 4, logical(1))))
  expect_true(any(vapply(decode_materials(panel$scene$face_fields), function(s)
    isTRUE(all.equal(s$fill, ggplot3d:::view_rgba_3d("#2878A0"), tolerance = 1e-6)), logical(1))))
  expect_length(panel$axes, 3L)
  expect_identical(w$x$capabilities$opaque_visibility, "depth-buffer")
  expect_identical(w$x$capabilities$transparency, "weighted-blended")
  expect_identical(w$x$capabilities$markers, "instanced-disc-quads")
  expect_identical(w$x$capabilities$picking, "id-buffer")
  expect_true(all(is.finite(unlist(panel$viewport))))
  path <- tempfile(fileext = ".html")
  on.exit(unlink(c(path, sub(".html$", "_files", path)), recursive = TRUE), add = TRUE)
  htmlwidgets::saveWidget(w, path, selfcontained = FALSE)
  expect_true(file.exists(path))
  expect_match(paste(readLines(path), collapse = "\n"), "ggplot3d_view.js", fixed = TRUE)
})

test_that("binary columns round-trip the merged scene packet", {
  skip_on_cran()
  skip_if_not_installed("htmlwidgets")
  set.seed(3)
  d <- data.frame(x = runif(7), y = runif(7), z = c(-1e6, 0.1, 1 / 3, 2, 3, 4, 1e6))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_path_3d() + geom_point_3d() + coord_3d()
  w <- view_3d(p, width = 300, height = 300, panel = 1)
  packet <- ggplot3d:::merge_scene_packets(ggplot3d:::motion_panels_3d(ggplot2::ggplotGrob(p))[[1L]]$packets, 1L)
  scene <- w$x$panels[[1L]]$scene
  corner_xyzw <- function(vertices, corners) sapply(vertices, function(v) v[corners$vertex])
  decoded_vertices <- lapply(scene$vertices, decode_column)
  decoded_corners <- list(vertex = decode_column(scene$corners$vertex))
  expect_equal(corner_xyzw(decoded_vertices, decoded_corners), corner_xyzw(packet$vertices, packet$corners), tolerance = 1e-6)
  for (table in c("polylines", "markers")) {
    for (column in names(packet[[table]])) {
      value <- packet[[table]][[column]]
      decoded <- decode_column(scene[[table]][[column]])
      if (is.double(value)) expect_equal(decoded, value, tolerance = 1e-6, info = paste(table, column))
      else expect_identical(decoded, if (is.logical(value)) value else as.integer(value), info = paste(table, column))
    }
  }
  expect_identical(ggplot3d:::base64_3d(charToRaw("Man")), "TWFu")
  expect_identical(ggplot3d:::base64_3d(charToRaw("Ma")), "TWE=")
  expect_identical(ggplot3d:::base64_3d(charToRaw("M")), "TQ==")
  expect_identical(ggplot3d:::base64_3d(raw()), "")
})

test_that("viewer selects a facet and validates its arguments", {
  skip_on_cran()
  skip_if_not_installed("htmlwidgets")
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp)) +
    geom_point_3d() + coord_3d() + ggplot2::facet_wrap(~am)
  w <- view_3d(p, panel = 2, width = 480, height = 320)
  expect_length(w$x$panels, 1L)
  expect_identical(w$x$panels[[1L]]$id, 2L)
  expect_error(view_3d(p, panel = 3), "outside")
  expect_error(view_3d(p, panel = 0), "positive integer")
  expect_error(view_3d(p, link = NA), "link")
  expect_error(view_3d(p, tooltip = "yes"), "tooltip")
  expect_error(view_3d(p, selection = "some"), "should be one of")
  skip_if_not_installed("crosstalk")
  expect_error(view_3d(p, data = mtcars), "SharedData")
})

test_that("selected panels reflow their aspect and furniture at the widget size", {
  skip_on_cran()
  skip_if_not_installed("htmlwidgets")
  skip_if_not_installed("svglite")
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp)) +
    geom_point_3d(size = 4) + coord_3d() + ggplot2::theme_minimal(base_size = 17) +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))
  for (aspect in c(1, 0.5)) {
    plot <- p + ggplot2::theme(aspect.ratio = aspect)
    for (size in list(c(624, 384), c(384, 624))) {
      complete <- view_3d(plot, width = size[1], height = size[2])$x$panels[[1L]]
      stacked <- plot + ggplot2::facet_wrap(~am, ncol = 1)
      selected <- view_3d(stacked, panel = 2, width = size[1], height = size[2])
      panel <- selected$x$panels[[1L]]
      expect_null(selected$x$chrome)
      expect_identical(panel$id, 2L)
      expect_equal(panel$viewport, complete$viewport)
      expect_equal(panel$framing, complete$framing)
      expect_equal(panel$axes, complete$axes)
      expect_equal(panel$reference, complete$reference)
      expect_equal(panel$rect_mm[1:2], c(0, 0))
      expect_equal(panel$rect_mm[3:4], complete$rect_mm[3:4])
      # The theme aspect ratio shapes the box cell; the guides lie outside it.
      table <- ggplot2::ggplotGrob(plot)
      cell <- table$layout[table$layout$name == "panel", ]
      expect_equal(as.numeric(table$heights[cell$t]) / as.numeric(table$widths[cell$l]), aspect)
      expect_equal(max(panel$rect_mm[3:4] / (size / 96 * 25.4)), 1)
      expect_setequal(decode_column(panel$scene$markers$source_row), which(mtcars$am == 1))
    }
  }
  views <- p + facet_views_3d(c("front", "isometric"), ncol = 1)
  selected <- view_3d(views, panel = 2, width = 624, height = 384)$x$panels[[1L]]
  complete <- view_3d(p + do.call(coord_3d, camera_3d("isometric")),
    width = 624, height = 384)$x$panels[[1L]]
  expect_equal(selected$viewport, complete$viewport)
  expect_equal(selected$framing, complete$framing)
  expect_equal(selected$reference, complete$reference)
})

test_that("the whole plot keeps every panel at its place and embeds the rest as SVG", {
  skip_on_cran()
  skip_if_not_installed("htmlwidgets")
  skip_if_not_installed("svglite")
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp, colour = factor(cyl))) +
    geom_point_3d() + coord_3d() + ggplot2::facet_wrap(~am) + ggplot2::labs(title = "Cars")
  w <- view_3d(p, width = 720, height = 400)
  expect_equal(c(w$x$frame$width_mm, w$x$frame$height_mm), c(720, 400) / 96 * 25.4)
  expect_length(w$x$panels, 2L)
  rects <- do.call(rbind, lapply(w$x$panels, `[[`, "rect_mm"))
  expect_true(all(rects[, 1L] >= 0 & rects[, 1L] + rects[, 3L] <= w$x$frame$width_mm + 1e-6))
  expect_true(all(rects[, 2L] >= 0 & rects[, 2L] + rects[, 4L] <= w$x$frame$height_mm + 1e-6))
  expect_lt(rects[1L, 1L] + rects[1L, 3L], rects[2L, 1L])
  expect_equal(rects[1L, 2L], rects[2L, 2L])
  expect_match(w$x$chrome, "^<svg")
  expect_match(w$x$chrome, "Cars", fixed = TRUE)
  expect_match(w$x$chrome, "factor(cyl)", fixed = TRUE)
  expect_true(w$x$link)
  expect_false(view_3d(p, link = FALSE)$x$link)
  expect_identical(vapply(w$x$panels, `[[`, integer(1), "id"), 1:2)
})

test_that("viewers in one link group carry the group name", {
  skip_on_cran()
  skip_if_not_installed("htmlwidgets")
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, z = hp)) +
    geom_point_3d() + coord_3d() + facet_views_3d(c("front", "isometric"))
  front <- view_3d(p, panel = 1, width = 320, height = 320, link = "cars")
  iso <- view_3d(p, panel = 2, width = 320, height = 320, link = "cars")
  expect_identical(front$x$link_group, "cars")
  expect_identical(iso$x$link_group, "cars")
  expect_true(front$x$link)
  expect_equal(c(front$x$panels[[1L]]$camera$azimuth, iso$x$panels[[1L]]$camera$azimuth), c(-90, -45))
  expect_null(view_3d(p, panel = 1, width = 320, height = 320)$x$link_group)
  expect_error(view_3d(p, link = c("a", "b")), "one group name")
  script <- paste(readLines(system.file("htmlwidgets", "ggplot3d_view.js", package = "ggplot3d")), collapse = "
")
  expect_match(script, "linkGroups", fixed = TRUE)
})

test_that("viewer columns travel compactly and decode to the same values", {
  for (x in list(rep(2.5, 5), 3:9, c(4L, 4L, 4L), c(TRUE, TRUE), c(0.1, 0.7, 0.2), c(1L, 5L, 2L), integer(), 7L)) {
    column <- ggplot3d:::view_column_3d(x)
    expected <- if (is.double(x)) readBin(writeBin(x, raw(), size = 4L), "double", length(x), size = 4L) else x
    expect_equal(decode_column(column), expected)
  }
  expect_null(ggplot3d:::view_column_3d(3:9)$b64)
  expect_null(ggplot3d:::view_column_3d(rep(2.5, 5))$b64)
})

test_that("coincident viewer vertices are merged without moving any corner", {
  packet <- list(vertices = list(x = c(0, 1, 0, 1, 0.5), y = c(0, 0, 0, 0, 1), z = rep(0, 5), w = rep(1, 5)),
    corners = list(vertex = c(1L, 2L, 5L, 3L, 4L, 5L), source_row = 1:6))
  shared <- ggplot3d:::view_shared_vertices_3d(packet)
  expect_length(shared$vertices$x, 3L)
  position <- function(p) cbind(p$vertices$x, p$vertices$y, p$vertices$z)[p$corners$vertex, ]
  expect_identical(position(shared), position(packet))
  expect_identical(shared$corners$vertex, c(1L, 2L, 3L, 1L, 2L, 3L))
})

test_that("repetitive material fields travel as a dictionary", {
  fill <- rbind(c(1, 0, 0, 1), c(0, 0, 1, 1))[rep(1:2, 10), ]
  table <- ggplot3d:::view_material_table_3d(list(fill = fill, shade = rep(TRUE, 20L)), 20L)
  expect_length(table$columns$fill$dictionary, 2L)
  expect_identical(table$columns$shade$const, TRUE)
  rows <- decode_materials(table)
  expect_equal(t(vapply(rows, `[[`, numeric(4), "fill")), fill, ignore_attr = TRUE)
})

test_that("viewer normals travel as octahedral int16 pairs within 2e-4 radians", {
  set.seed(5)
  m <- matrix(stats::rnorm(3000), ncol = 3L)
  m <- rbind(m / sqrt(rowSums(m^2)), diag(3), -diag(3), c(0, 0.6, -0.8))
  table <- ggplot3d:::view_material_table_3d(list(normal = structure(list(rows = m), class = "view_normals_3d")), nrow(m))
  expect_identical(table$columns$normal$type, "oct16")
  decoded <- do.call(rbind, lapply(decode_materials(table), `[[`, "normal"))
  angle <- acos(pmin(1, rowSums(decoded * m)))
  expect_lt(max(angle), 2e-4)
  missing <- m; missing[2L, ] <- NA
  table <- ggplot3d:::view_material_table_3d(list(normal = structure(list(rows = missing), class = "view_normals_3d")), nrow(m))
  expect_null(decode_materials(table)[[2L]]$normal)
})

test_that("large viewer columns travel as compressed byte planes and decode exactly", {
  set.seed(3)
  for (x in list(stats::rnorm(5000), sample.int(300L, 5000L, TRUE), stats::runif(5000) > 0.5)) {
    column <- ggplot3d:::view_column_3d(x)
    expect_false(is.null(column$zip))
    expected <- if (is.double(x)) readBin(writeBin(x, raw(), size = 4L), "double", length(x), size = 4L) else x
    expect_identical(decode_column(column), expected)
  }
  noise <- as.raw(sample(0:255, 8000, TRUE))
  expect_null(ggplot3d:::view_bytes_3d(noise, 1L)$zip)
  expect_null(ggplot3d:::view_bytes_3d(raw(400), 4L)$zip)
})

test_that("differences that span the sign bit decode exactly", {
  round_trip <- function(bytes, size, stride) decode_column_bytes(list(zip = size, delta = stride,
    b64 = base64_3d(memCompress(view_delta_planes_cpp(bytes, size, stride), type = "gzip"))))
  # 0 and -0 differ by 0x80000000 as float32 bits, the pattern of NA_integer_.
  zeros <- writeBin(rep(c(0, -0, 1, -1), each = 3L), raw(), size = 4L, endian = "little")
  extremes <- writeBin(c(-32768L, 32767L, 0L, -1L, -32768L, 0L), raw(), size = 2L, endian = "little")
  for (stride in 1:3) {
    expect_no_warning(expect_identical(round_trip(zeros, 4L, stride), zeros))
    expect_no_warning(expect_identical(round_trip(extremes, 2L, stride), extremes))
  }
})

# The widget payload with every compressed column stored as plain base64.
unzip_payload <- function(v) {
  if (!is.list(v)) return(v)
  if (!is.null(v$zip) && !is.null(v$b64)) {
    v$b64 <- ggplot3d:::base64_3d(decode_column_bytes(v))
    v$zip <- NULL
    return(v)
  }
  attrs <- attributes(v)
  v[] <- lapply(v, unzip_payload)
  attributes(v) <- attrs
  v
}

test_that("a widget with compressed columns draws the same pixels as without", {
  skip_if_not_installed("htmlwidgets")
  grid <- expand.grid(x = seq_len(nrow(volcano)), y = seq_len(ncol(volcano)))
  grid$z <- as.vector(volcano)
  p <- ggplot2::ggplot(grid, ggplot2::aes(x, y, z = z, fill = z)) + geom_surface_3d(colour = NA) + coord_3d()
  packed <- view_3d(p, width = 300, height = 300, elementId = "packed")
  expect_match(as.character(jsonlite::toJSON(packed$x, auto_unbox = TRUE, null = "null")), "\"zip\":", fixed = FALSE)
  plain <- packed
  plain$x <- unzip_payload(packed$x)
  plain$elementId <- "plain"
  b <- viewer_browser(list(packed, plain), width = 700, height = 400)
  on.exit(b$close())
  px <- viewer_canvas_pixels(b, c("packed", "plain"))
  expect_gt(sum(px$packed$rgba[, 4L] > 0), 1000)
  expect_identical(px$packed$rgba, px$plain$rgba)
})

test_that("row groups ignore constant columns and keep match() semantics", {
  set.seed(2)
  a <- sample(c(1, 2, NA, NaN), 200, TRUE); b <- rep("k", 200); d <- rep(NA_real_, 200); e <- sample(3L, 200, TRUE)
  g <- ggplot3d:::row_groups_3d(list(a, b, d, e))
  key <- paste(match(a, unique(a)), e)
  expect_identical(g$id, match(key, unique(key)))
  expect_identical(g$first, which(!duplicated(key)))
  expect_identical(ggplot3d:::row_groups_3d(list(b, d))$id, rep(1L, 200))
  expect_identical(ggplot3d:::row_groups_3d(list(c(NA, NaN, NA)))$id, c(1L, 2L, 1L))
})
