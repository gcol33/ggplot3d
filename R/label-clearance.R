# Screen rectangles occupied by point glyphs and line segments.
# Box positions at which the engine draws scene vertices: the camera
# pre-transform applied to the homogeneous rows, then divided by w; rows at or
# behind infinity are NA.
scene_box_xyz_3d <- function(vertices, pre = diag(4)) {
  xyzw <- cbind(vertices$x, vertices$y, vertices$z, vertices$w %or3d% rep(1, length(vertices$x)))
  if (!identical(as.double(pre), as.double(diag(4)))) xyzw <- xyzw %*% t(matrix(as.double(pre), 4L, 4L))
  xyz <- xyzw[, 1:3, drop = FALSE] / xyzw[, 4L]
  xyz[xyzw[, 4L] <= 0, ] <- NA_real_
  xyz
}

guide_obstacles_3d <- function(packets, project, pre = diag(4)) {
  boxes <- list()
  add <- function(a, b, radius) {
    finite <- rowSums(is.finite(a) & is.finite(b)) == 2L
    if (any(finite)) boxes[[length(boxes) + 1L]] <<-
      cbind(pmin(a, b) - radius, pmax(a, b) + radius)[finite, , drop = FALSE]
  }
  for (packet in packets) {
    if (!length(packet$vertices$x) || (!length(packet$markers$offset) && !length(packet$polylines$offset))) next
    xy <- project(scene_box_xyz_3d(packet$vertices, pre))[, 1:2, drop = FALSE]
    for (kind in c("markers", "polylines")) {
      tab <- packet[[kind]]
      if (!length(tab$offset)) next
      if (kind == "markers") {
        points <- xy[packet$corners$vertex[tab$offset], , drop = FALSE]
        style <- packet$styles[match(tab$style_id, packet$styles$style_id), , drop = FALSE]
        add(points, points, paint_metrics_3d(style)$radius_mm)
      } else {
        counts <- pmax(tab$count - 1L, 0L)
        indices <- rep(tab$offset, counts) + sequence(counts) - 1L
        add(xy[packet$corners$vertex[indices], , drop = FALSE],
          xy[packet$corners$vertex[indices + 1L], , drop = FALSE], rep(tab$width_mm / 2, counts))
      }
    }
  }
  if (length(boxes)) do.call(rbind, boxes) else matrix(numeric(), 0L, 4L)
}

# Smallest move t >= 0 of a text rectangle along `direction` after which the
# rectangle, `size` wide and high and turned by `angle` degrees, stands at least
# `gap` millimetres clear of every axis-aligned box (x0, y0, x1, y1). Two convex
# shapes are disjoint exactly when their projections are disjoint on one of the
# four edge normals, so each box forbids the open interval of t on which all
# four projections overlap; the move is the first t outside every interval.
slide_clear_3d <- function(location, size, angle, direction, boxes, gap = 0) {
  norm <- sqrt(sum(direction^2))
  if (!nrow(boxes) || !is.finite(norm) || norm < 1e-9) return(location)
  d <- direction / norm
  r <- angle * pi / 180
  u <- c(cos(r), sin(r)); v <- c(-sin(r), cos(r))
  axes <- rbind(u, v, c(1, 0), c(0, 1))
  own <- size[1L] / 2 * abs(axes %*% u) + size[2L] / 2 * abs(axes %*% v) + gap
  dn <- drop(axes %*% d)
  centres <- cbind(boxes[, 1L] + boxes[, 3L], boxes[, 2L] + boxes[, 4L]) / 2
  halves <- cbind(boxes[, 3L] - boxes[, 1L], boxes[, 4L] - boxes[, 2L]) / 2
  lo <- rep(-Inf, nrow(boxes)); hi <- rep(Inf, nrow(boxes))
  for (k in 1:4) {
    reach <- own[k] + halves[, 1L] * abs(axes[k, 1L]) + halves[, 2L] * abs(axes[k, 2L])
    offset <- drop(centres %*% axes[k, ]) - sum(location * axes[k, ])
    if (abs(dn[k]) < 1e-12) {
      apart <- abs(offset) >= reach
      lo[apart] <- Inf; hi[apart] <- -Inf
    } else {
      ends <- cbind((offset - reach) / dn[k], (offset + reach) / dn[k])
      lo <- pmax(lo, pmin(ends[, 1L], ends[, 2L])); hi <- pmin(hi, pmax(ends[, 1L], ends[, 2L]))
    }
  }
  t <- 0
  repeat {
    inside <- lo < t & hi > t
    if (!any(inside)) break
    t <- max(hi[inside])
  }
  location + d * t
}

# Translate a label along its guide normal until its rectangle clears the data.
clear_label_location_3d <- function(location, size, obstacles, direction, gap = 0.8) {
  norm <- sqrt(sum(direction^2))
  if (!nrow(obstacles) || !is.finite(norm) || norm < 1e-9) return(location)
  direction <- direction / norm
  half <- size / 2 + gap
  for (step in seq_len(nrow(obstacles))) {
    box <- c(location - half, location + half)
    hit <- which(obstacles[, 1L] < box[3L] & obstacles[, 3L] > box[1L] &
      obstacles[, 2L] < box[4L] & obstacles[, 4L] > box[2L])
    if (!length(hit)) break
    distance <- vapply(hit, function(i) {
      travel <- rep(Inf, 2L)
      for (axis in 1:2) {
        if (direction[axis] > 1e-9) travel[axis] <- (obstacles[i, axis + 2L] - box[axis]) / direction[axis]
        else if (direction[axis] < -1e-9) travel[axis] <- (obstacles[i, axis] - box[axis + 2L]) / direction[axis]
      }
      min(travel)
    }, numeric(1))
    location <- location + direction * (max(distance) + 1e-6)
  }
  location
}

# Scene guide text uses justification to carry a physical offset from its anchor.
clear_guide_text_3d <- function(packet, project, obstacles, halo = NA_character_, pre = diag(4)) {
  tab <- packet$text
  if (!length(tab$offset) || !nrow(obstacles)) return(packet)
  styles <- packet$styles[match(tab$style_id, packet$styles$style_id), , drop = FALSE]
  extent <- text_room_3d(text_extent_mm_3d(styles))
  anchors <- project(scene_box_xyz_3d(packet$vertices, pre))[, 1:2, drop = FALSE]
  haloed <- integer()
  for (i in seq_along(tab$offset)) {
    a <- tab$angle[i] * pi / 180
    rotation <- matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2L)
    offset <- drop(rotation %*% ((0.5 - c(tab$hjust[i], tab$vjust[i])) * extent[i, ]))
    anchor <- anchors[packet$corners$vertex[tab$offset[i]], ]
    if (!all(is.finite(anchor))) next
    location <- anchor + offset
    direction <- if (sqrt(sum(offset^2)) > 1e-9) offset else c(0, 1)
    size <- rotated_extent_3d(extent[i, , drop = FALSE], tab$angle[i])[1L, ]
    # The label may also stand on the opposite side of its anchor; the side
    # needing the shorter move wins. A label carried further than its own
    # diagonal reads as belonging to something else, so such a move is not
    # taken and the label stays where it was set.
    sides <- list(location, anchor - offset)
    travel <- vapply(sides, function(start) {
      end <- clear_label_location_3d(start, size, obstacles, start - anchor + direction * 1e-9)
      sqrt(sum((end - start)^2))
    }, numeric(1))
    moved <- location
    if (travel[1L] > 0 && min(travel) <= sqrt(sum(size^2))) {
      start <- sides[[which.min(travel)]]
      moved <- clear_label_location_3d(start, size, obstacles, start - anchor + direction * 1e-9)
    } else if (travel[1L] > 0 && !is.na(halo)) {
      # A label left over data keeps its place and is set on a halo of the
      # panel background, so the data under it does not cross its glyphs.
      haloed <- c(haloed, i)
    }
    local <- drop(t(rotation) %*% (moved - location)) / pmax(extent[i, ], 1e-6)
    packet$text$hjust[i] <- tab$hjust[i] - local[1L]
    packet$text$vjust[i] <- tab$vjust[i] - local[2L]
  }
  if (length(haloed)) {
    if (is.null(packet$styles$halo_colour)) packet$styles$halo_colour <- NA_character_
    if (is.null(packet$styles$halo_r)) packet$styles$halo_r <- 0.1
    rows <- packet$styles[match(tab$style_id[haloed], packet$styles$style_id), , drop = FALSE]
    rows$style_id <- max(packet$styles$style_id) + seq_along(haloed)
    rows$halo_colour <- halo
    rows$halo_r <- 0.25
    packet$styles <- rbind(packet$styles, rows)
    packet$style_count <- as.integer(nrow(packet$styles))
    packet$text$style_id[haloed] <- rows$style_id
  }
  packet
}
