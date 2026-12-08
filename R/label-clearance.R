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

# Screen rectangles occupied by point glyphs and line segments. Faces are not
# obstacles: a label stands over a surface or a map as it stands over the
# panel. Strokes in a packet that also holds faces are the outlines and edges
# of those faces (polygon borders, wireframes), part of the same surface, and
# do not count either, nor do the frame's own strokes (graticules, rings),
# which belong to the panel furniture.
scene_obstacles_3d <- function(packets, project, pre = diag(4)) {
  boxes <- list()
  add <- function(a, b, radius) boxes[[length(boxes) + 1L]] <<- stroke_boxes_3d(a, b, radius)
  for (packet in packets) {
    if (!length(packet$vertices$x) || (!length(packet$markers$offset) && !length(packet$polylines$offset))) next
    xy <- project(scene_box_xyz_3d(packet$vertices, pre))[, 1:2, drop = FALSE]
    for (kind in c("markers", "polylines")) {
      tab <- packet[[kind]]
      if (!length(tab$offset) || (kind == "polylines" && length(packet$faces$offset))) next
      tab <- lapply(tab, `[`, tab$layer_id != scene_furniture_layer_3d)
      if (!length(tab$offset)) next
      if (kind == "markers") {
        points <- xy[packet$corners$vertex[tab$offset], , drop = FALSE]
        style <- packet$styles[match(tab$style_id, packet$styles$style_id), , drop = FALSE]
        add(points, points, paint_metrics_3d(style)$radius_mm)
      } else {
        counts <- pmax(tab$count - 1L, 0L)
        indices <- rep(tab$offset, counts) + sequence(counts) - 1L
        add(xy[packet$corners$vertex[indices], , drop = FALSE], xy[packet$corners$vertex[indices + 1L], , drop = FALSE],
          rep(tab$width_mm / 2, counts))
      }
    }
  }
  if (length(boxes)) do.call(rbind, boxes) else matrix(numeric(), 0L, 4L)
}

# Boxes (x0, y0, x1, y1) covering the page segments from rows of `a` to rows
# of `b`, each widened by its `radius`. A segment is covered by boxes around
# pieces of at most 2 mm, so the boxes of a slanted segment stay close to its
# stroke; segments with an end off the page are left out.
stroke_boxes_3d <- function(a, b, radius) {
  finite <- rowSums(is.finite(a) & is.finite(b)) == 2L
  a <- a[finite, , drop = FALSE]; b <- b[finite, , drop = FALSE]; radius <- rep_len(radius, length(finite))[finite]
  if (!nrow(a)) return(matrix(numeric(), 0L, 4L))
  step <- b - a
  pieces <- pmax(1, ceiling(sqrt(rowSums(step^2)) / 2))
  of <- rep(seq_along(pieces), pieces); k <- sequence(pieces)
  from <- a[of, , drop = FALSE] + step[of, , drop = FALSE] * ((k - 1) / pieces[of])
  to <- a[of, , drop = FALSE] + step[of, , drop = FALSE] * (k / pieces[of])
  cbind(pmin(from, to) - radius[of], pmax(from, to) + radius[of])
}

# Boxes along the outline on the page of each closed region drawn by faces
# (ellipsoids, hulls): one region per connected sheet of faces, its outline
# the convex hull of its projected corners, which is exact for the convex
# regions these are. The frame's own faces are left out.
region_outline_obstacles_3d <- function(packets, project, pre = diag(4), width = 0.5) {
  boxes <- list()
  for (packet in packets) {
    faces <- packet$faces
    if (!length(faces$offset)) next
    keep <- which(faces$layer_id != scene_furniture_layer_3d)
    if (!length(keep)) next
    xyz <- scene_box_xyz_3d(packet$vertices, pre)
    xy <- project(xyz)[, 1:2, drop = FALSE]
    rows <- lapply(keep, function(f) seq.int(faces$offset[f], length.out = faces$count[f]))
    corner <- packet$corners$vertex[unlist(rows)]
    face <- rep(seq_along(keep), lengths(rows))
    sheet <- connected_face_sheets_3d(xyz[corner, 1L], xyz[corner, 2L], xyz[corner, 3L], face)
    for (s in unique(sheet)) {
      points <- unique(xy[corner[sheet[face] == s], , drop = FALSE])
      points <- points[rowSums(is.finite(points)) == 2L, , drop = FALSE]
      if (nrow(points) < 3L) next
      ring <- grDevices::chull(points)
      boxes[[length(boxes) + 1L]] <- stroke_boxes_3d(points[ring, , drop = FALSE],
        points[c(ring[-1L], ring[1L]), , drop = FALSE], width / 2)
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
clear_label_location_3d <- function(location, size, obstacles, direction, gap = text_gap_mm_3d(11)) {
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

# Centres a text box of the given size may take, relative to its anchor: the
# set offset first. Guide text may also stand on the opposite side of its
# anchor. With `around`, the box may stand on any of the eight sides of the
# anchor (above, below, beside and the four corners, the candidate positions
# of point-feature label placement) at the gap the set offset leaves between
# anchor and box, nearest to the set place first.
label_places_3d <- function(offset, size, around = FALSE) {
  if (!around) return(rbind(offset, -offset))
  reach <- size / 2 + max(abs(offset) - size / 2, 0)
  sides <- as.matrix(expand.grid(-1:1, -1:1))
  sides <- sides[rowSums(abs(sides)) > 0, , drop = FALSE]
  places <- cbind(sides[, 1L] * reach[1L], sides[, 2L] * reach[2L])
  rbind(offset, places[order(sqrt((places[, 1L] - offset[1L])^2 + (places[, 2L] - offset[2L])^2)), , drop = FALSE])
}

# Clearance in millimetres between text of `fontsize` points and the marks
# around it: a quarter of the font size, the ratio of ggplot2's axis text
# margins to their font size.
text_gap_mm_3d <- function(fontsize) 0.25 * fontsize * 25.4 / 72.27

# Font size in points of each text style row.
style_fontsize_3d <- function(styles) {
  as.numeric(style_value_3d(styles, "fontsize", as.numeric(style_value_3d(styles, "size", 3.88)) * 72.27 / 25.4))
}

# Thickness of the halo set behind a label left over data, as a fraction of
# the height of a capital X; thicker than the bg.r default so that strokes
# under the label stop clear of its glyphs.
clearance_halo_r_3d <- 0.25

# Boxes (x0, y0, x1, y1) of overlapping pairs: TRUE where box `b` overlaps any
# row of `boxes`.
boxes_overlap_3d <- function(b, boxes) {
  nrow(boxes) > 0L && any(boxes[, 1L] < b[3L] & boxes[, 3L] > b[1L] & boxes[, 2L] < b[4L] & boxes[, 4L] > b[2L])
}

# Scene text uses justification to carry a physical offset from its anchor.
# Each label in turn takes the free place nearest to where it was set; labels
# already placed count as obstacles for the following ones, so labels also
# stay clear of each other. `occupied` holds the boxes of text placed before
# this packet, and the packet returns the boxes of its own labels in the
# attribute "occupied". A label with no free place within reach stays where
# it was set: with `overlap = FALSE` (check_overlap in ggplot2) a label that
# then overlaps earlier text is not drawn, and otherwise a label over data is
# set on a halo of the panel background when `halo` is a colour.
clear_text_3d <- function(packet, project, obstacles, halo = NA_character_, pre = diag(4), around = FALSE,
                          occupied = matrix(numeric(), 0L, 4L), overlap = TRUE, gap = NULL) {
  tab <- packet$text
  attr(packet, "occupied") <- occupied
  if (!length(tab$offset) || (!around && !nrow(obstacles))) return(packet)
  styles <- packet$styles[match(tab$style_id, packet$styles$style_id), , drop = FALSE]
  extent <- text_room_3d(text_extent_mm_3d(styles))
  gaps <- rep_len(gap %or3d% text_gap_mm_3d(style_fontsize_3d(styles)), length(tab$offset))
  anchors <- project(scene_box_xyz_3d(packet$vertices, pre))[, 1:2, drop = FALSE]
  haloed <- integer(); dropped <- integer()
  for (i in seq_along(tab$offset)) {
    a <- tab$angle[i] * pi / 180
    rotation <- matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2L)
    offset <- drop(rotation %*% ((0.5 - c(tab$hjust[i], tab$vjust[i])) * extent[i, ]))
    anchor <- anchors[packet$corners$vertex[tab$offset[i]], ]
    if (!all(is.finite(anchor))) next
    location <- anchor + offset
    direction <- if (sqrt(sum(offset^2)) > 1e-9) offset else c(0, 1)
    size <- rotated_extent_3d(extent[i, , drop = FALSE], tab$angle[i])[1L, ]
    blocking <- rbind(obstacles, occupied)
    # The label may take any of its places (where it was set first); from
    # each it slides outward until clear. The place needing the shortest
    # slide wins. A slide longer than the label's own diagonal would carry it
    # away from its anchor, so such a place does not count.
    places <- label_places_3d(offset, size, around)
    ends <- t(apply(places, 1L, function(place)
      clear_label_location_3d(anchor + place, size, blocking, place + direction * 1e-9, gaps[i])))
    travel <- sqrt(rowSums((ends - places - rep(anchor, each = nrow(places)))^2))
    moved <- location
    box <- function(centre) c(centre - size / 2, centre + size / 2)
    if (travel[1L] > 0 && min(travel) <= sqrt(sum(size^2))) {
      moved <- ends[which.min(travel), ]
    } else if (travel[1L] > 0) {
      if (!overlap && boxes_overlap_3d(box(location), occupied)) {
        dropped <- c(dropped, i)
        next
      }
      if (!is.na(halo) && boxes_overlap_3d(box(location) + c(-1, -1, 1, 1) * gaps[i], obstacles)) haloed <- c(haloed, i)
    }
    occupied <- rbind(occupied, box(moved) + c(-1, -1, 1, 1) * gaps[i] / 2)
    local <- drop(t(rotation) %*% (moved - location)) / pmax(extent[i, ], 1e-6)
    packet$text$hjust[i] <- tab$hjust[i] - local[1L]
    packet$text$vjust[i] <- tab$vjust[i] - local[2L]
  }
  if (length(haloed)) {
    if (is.null(packet$styles$halo_colour)) packet$styles$halo_colour <- NA_character_
    if (is.null(packet$styles$halo_r)) packet$styles$halo_r <- 0.1
    rows <- packet$styles[match(packet$text$style_id[haloed], packet$styles$style_id), , drop = FALSE]
    own <- !is.na(rows$halo_colour)
    haloed <- haloed[!own]; rows <- rows[!own, , drop = FALSE]
    if (length(haloed)) {
      rows$style_id <- max(packet$styles$style_id) + seq_along(haloed)
      rows$halo_colour <- halo
      rows$halo_r <- clearance_halo_r_3d
      packet$styles <- rbind(packet$styles, rows)
      packet$style_count <- as.integer(nrow(packet$styles))
      packet$text$style_id[haloed] <- rows$style_id
    }
  }
  if (length(dropped)) {
    keep <- setdiff(seq_along(tab$offset), dropped)
    packet$text <- lapply(packet$text, `[`, keep)
  }
  attr(packet, "occupied") <- occupied
  packet
}

# The labels of the data layers drawn with clear = TRUE, placed for the camera
# behind `project`, in layer order so each keeps clear of the labels placed
# before it. `frame_guide` marks the frame's own packets, which are neither
# cleared nor obstacles. Returns the packets, the obstacle boxes of the
# scene's marks and the boxes the labels occupy.
clear_scene_labels_3d <- function(packets, frame_guide, project, pre, halo) {
  marks <- scene_obstacles_3d(packets[!frame_guide], project, pre)
  occupied <- matrix(numeric(), 0L, 4L)
  cleared <- !frame_guide & vapply(packets, function(p) isTRUE(attr(p, "clear_text")), logical(1))
  for (i in which(cleared)) {
    packets[[i]] <- clear_text_3d(packets[[i]], project, marks, halo, pre, around = TRUE, occupied = occupied,
      overlap = !isTRUE(attr(packets[[i]], "check_overlap")))
    occupied <- attr(packets[[i]], "occupied")
  }
  list(packets = packets, marks = marks, occupied = occupied)
}
