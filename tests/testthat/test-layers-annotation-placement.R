placement_draw_packets <- function(plot, width = 150, height = 120) {
  grDevices::pdf(tempfile(fileext = ".pdf"))
  on.exit(grDevices::dev.off(), add = TRUE)
  built <- ggplot2::ggplot_build(plot)
  grobs <- lapply(seq_along(built$plot@layers), function(i) built$plot@layers[[i]]$draw_geom(built$data[[i]], built$layout)[[1L]])
  panel_params <- built$layout$panel_params[[1L]]
  collected <- collect_scene_layers(grobs, panel_params, built$plot@theme)
  viewport <- new_scene_viewport(width, height)
  packets <- resolve_draw_packets_3d(collected$packets, panel_params$camera, viewport)
  panel_params$viewport <- viewport
  list(packets = packets, panel_params = panel_params, frame_packets = collected$frame_packets,
    page = page_projector_3d(panel_params, mapped = TRUE))
}

# Page boxes (x0, y0, x1, y1) in mm of the text of a packet.
placement_text_boxes <- function(packet, page) {
  tab <- packet$text
  styles <- packet$styles[match(tab$style_id, packet$styles$style_id), , drop = FALSE]
  extent <- text_room_3d(text_extent_mm_3d(styles))
  anchor <- page(scene_box_xyz_3d(packet$vertices)[packet$corners$vertex[tab$offset], , drop = FALSE])
  lo <- anchor - cbind(tab$hjust, tab$vjust) * extent
  cbind(lo, lo + extent)
}

placement_apart <- function(a, b) max(b[1L] - a[3L], a[1L] - b[3L], b[2L] - a[4L], a[2L] - b[4L])

test_that("text beside a mark clears every mark point by the gap on the preferred side", {
  size <- c(14, 5); gap <- 1.1
  for (slant in seq(0, 345, by = 15)) for (sign in c(-1, 1)) {
    a <- slant * pi / 180
    along <- c(cos(a), sin(a)); normal <- c(-sin(a), cos(a))
    mark <- rbind(-20 * along, 20 * along, -20 * along - 2 * sign * normal, 20 * along - 2 * sign * normal)
    centre <- text_beside_mark_3d(mark, size, gap, prefer = sign * normal + 0.3 * along, free_side = FALSE)
    expect_gt(sum(centre * sign * normal), 0)
    corners <- sweep(as.matrix(expand.grid(c(-1, 1), c(-1, 1))) * rep(size / 2, each = 4L), 2L, centre, "+")
    expect_gte(min(corners %*% (sign * normal)), max(mark %*% (sign * normal)) + gap - 1e-9)
  }
  flat <- rbind(c(-10, 0), c(10, 0))
  expect_gt(text_beside_mark_3d(flat, size, gap)[2L], 0)
  above <- matrix(c(-5, 1, 5, 9), 1L)
  expect_lt(text_beside_mark_3d(flat, size, gap, obstacles = above)[2L], 0)
  expect_gt(text_beside_mark_3d(flat, size, gap, obstacles = rbind(above, c(-5, -9, 5, -1)))[2L], 0)
})

test_that("bracket labels keep the same page gap from their line at any panel size and view", {
  span <- data.frame(x = 0, y = 0, z = 0, xend = 4, yend = 1, zend = 2, label = "4 m")
  for (type in c("bracket", "dimension")) for (offset in list(c(0, 0, 0.08), c(0, -0.1, 0), c(0.05, 0.05, 0.05)))
    for (view in list(c(-60, 25), c(30, 60), c(150, 10))) {
      p <- ggplot2::ggplot(span, ggplot2::aes(x, y, z = z, xend = xend, yend = yend, zend = zend, label = label)) +
        geom_bracket_3d(type = type, offset = offset) +
        coord_3d(azimuth = view[1L], elevation = view[2L], clip_data = FALSE)
      for (size in list(c(80, 60), c(240, 180))) {
        drawn <- placement_draw_packets(p, size[1L], size[2L])
        packet <- Filter(function(x) length(x$text$offset), drawn$packets)[[1L]]
        box <- placement_text_boxes(packet, drawn$page)[1L, ]
        xy <- drawn$page(scene_box_xyz_3d(packet$vertices))
        lines <- xy[packet$corners$vertex[unlist(Map(function(o, n) o + seq_len(n) - 1L, packet$polylines$offset, packet$polylines$count))], , drop = FALSE]
        line <- if (type == "bracket") lines[2:3, ] else lines[5:6, ]
        along <- line[2L, ] - line[1L, ]
        normal <- c(-along[2L], along[1L]) / sqrt(sum(along^2))
        corners <- rbind(box[1:2], box[c(3, 2)], box[c(1, 4)], box[3:4])
        side <- sign(sum((colMeans(corners) - colMeans(line)) * normal))
        # The extension lines or tips lie on the other side of the line.
        expect_lt(max((lines - rep(line[1L, ], each = nrow(lines))) %*% (side * normal)), 1e-6)
        stroke <- max(packet$polylines$width_mm) / 2
        clearance <- min((corners - rep(line[1L, ], each = 4L)) %*% (side * normal))
        expect_equal(clearance, text_gap_mm_3d(style_fontsize_3d(packet$styles[packet$text$style_id[1L], , drop = FALSE])) + stroke, tolerance = 1e-6)
      }
    }
})

test_that("scale bar ticks have one page length and the label takes the free side", {
  d <- data.frame(x = c(0, 1000), y = c(0, 1000), z = c(0, 100))
  tick_mm <- function(packet, page) {
    xy <- page(scene_box_xyz_3d(packet$vertices))[packet$corners$vertex, , drop = FALSE]
    sqrt(sum((xy[4L, ] - xy[3L, ])^2))
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_point_3d() +
    annotation_scale_3d(length = 100, plane = "xz") + coord_3d(azimuth = -90, elevation = 0, projection = "orthographic")
  lengths <- vapply(list(c(80, 60), c(240, 180)), function(size) {
    drawn <- placement_draw_packets(p, size[1L], size[2L])
    tick_mm(Filter(function(x) length(x$text$offset), drawn$packets)[[1L]], drawn$page)
  }, numeric(1))
  expect_equal(lengths, rep(2 * scale_bar_tick_mm_3d, 2L), tolerance = 1e-6)
  side <- function(points) {
    q <- ggplot2::ggplot(points, ggplot2::aes(x, y, z = z)) + geom_point_3d(size = 3) +
      annotation_scale_3d(length = 300, plane = "xz", at = c(x = 100, z = 20)) +
      coord_3d(azimuth = -90, elevation = 0, projection = "orthographic")
    drawn <- placement_draw_packets(q)
    packet <- Filter(function(x) length(x$text$offset), drawn$packets)[[1L]]
    box <- placement_text_boxes(packet, drawn$page)[1L, ]
    bar <- drawn$page(scene_box_xyz_3d(packet$vertices))[packet$corners$vertex[1:2], ]
    obstacles <- scene_obstacles_3d(Filter(function(x) !length(x$text$offset), drawn$packets), drawn$page)
    list(above = mean(box[c(2, 4)]) > mean(bar[, 2L]),
      free = all(apply(obstacles, 1L, function(o) placement_apart(box, o) > 0)))
  }
  row <- function(z) data.frame(x = seq(0, 1000, by = 25), y = 500, z = z)
  empty <- side(data.frame(x = c(0, 1000), y = 500, z = c(0, 100)))
  expect_true(empty$above)
  crowded <- side(rbind(row(24), data.frame(x = c(0, 1000), y = 500, z = c(0, 100))))
  expect_false(crowded$above)
  expect_true(crowded$free)
})

test_that("biplot labels stand clear of site points and the other arrows", {
  sites <- expand.grid(a = seq(-1.5, 1.5, by = 0.25), b = seq(-1.5, 1.5, by = 0.25))
  scores <- list(sites = cbind(sites$a, sites$b, 0.3 * sites$a * sites$b),
    species = rbind(alpha = c(1.2, 0.3, 0.2), beta = c(-0.9, 0.9, 0.3), gamma = c(0.2, -1.1, 0.4)))
  for (view in list(c(-60, 30), c(-90, 90), c(120, 50))) {
    p <- ggplot2::ggplot() + biplot_3d(scores) + coord_3d(azimuth = view[1L], elevation = view[2L])
    drawn <- placement_draw_packets(p)
    labels <- Filter(function(x) length(x$text$offset), drawn$packets)[[1L]]
    boxes <- placement_text_boxes(labels, drawn$page)
    marks <- scene_obstacles_3d(Filter(function(x) !length(x$text$offset), drawn$packets), drawn$page)
    expect_gt(nrow(marks), nrow(sites))
    for (i in seq_len(nrow(boxes))) {
      expect_gte(min(apply(marks, 1L, function(o) placement_apart(boxes[i, ], o))), 1 - 1e-6)
    }
  }
})

test_that("hyperbolic distance labels stand outside their rings at any camera", {
  d <- data.frame(x = c(-0.5, 0.5, 0), y = c(0, 0, 0.5), z = 0)
  for (view in list(c(-90, 30), c(-30, 50), c(60, 20), c(150, 70))) {
    p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + geom_path_3d() +
      coord_hyperbolic_3d(distance_breaks = c(0, 0.5, 1, 2), azimuth = view[1L], elevation = view[2L])
    drawn <- placement_draw_packets(p, 100, 100)
    frame <- drawn$packets[seq_len(drawn$frame_packets)]
    rings <- Filter(function(x) length(x$polylines$offset), frame)[[1L]]
    labels <- Filter(function(x) length(x$text$offset), frame)[[1L]]
    boxes <- placement_text_boxes(labels, drawn$page)
    xy <- drawn$page(scene_box_xyz_3d(rings$vertices))
    text <- labels$styles$label[match(labels$text$style_id, labels$styles$style_id)]
    value <- as.numeric(text)
    for (i in which(value > 0)) {
      k <- match(value[i], c(0.5, 1, 2))
      ring <- xy[rings$corners$vertex[rings$polylines$offset[k] + seq_len(rings$polylines$count[k]) - 1L], , drop = FALSE]
      inside <- ring[, 1L] > boxes[i, 1L] & ring[, 1L] < boxes[i, 3L] & ring[, 2L] > boxes[i, 2L] & ring[, 2L] < boxes[i, 4L]
      expect_false(any(inside))
      # Outside the ring: the box centre lies farther from the ring's centre
      # than the ring point nearest to the box.
      centre <- colMeans(ring)
      mid <- (boxes[i, 1:2] + boxes[i, 3:4]) / 2
      nearest <- ring[which.min(rowSums(sweep(ring, 2L, mid)^2)), ]
      expect_gt(sqrt(sum((mid - centre)^2)), sqrt(sum((nearest - centre)^2)))
    }
  }
})
