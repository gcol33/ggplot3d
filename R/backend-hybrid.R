utils::globalVariables("raster_occlusion_cpp")

# Visibility of the primitives of a vector packet against a raster result, on
# the raster's pixel grid. A primitive is behind the image where it lies
# behind the coverage depth, the depth at which the image's accumulated alpha
# reaches half its final value: drawn under the image it is then misplaced
# by less of the image's coverage than drawn over it. Over opaque paint this
# is the opaque depth. Every primitive is widened by
# one pixel on each side for the test (strokes, marker footprints, and faces
# through an outline), so the pixels its antialiased edge touches are
# classified with it.
raster_occlusion_3d <- function(packet, camera, viewport, result) {
  pixel <- max(diff(result$extent[c(1L, 3L)]) * viewport$width_mm / result$width,
               diff(result$extent[c(2L, 4L)]) * viewport$height_mm / result$height)
  packet$polylines$width_mm <- packet$polylines$width_mm + 2 * pixel
  packet$polylines$mask_width_mm <- packet$polylines$mask_width_mm + 2 * pixel
  ellipse <- packet$footprints$kind == 1L
  for (axis in c("radius_x_mm", "radius_y_mm"))
    packet$footprints[[axis]][ellipse] <- packet$footprints[[axis]][ellipse] + pixel
  prepared <- raster_prepare_cpp(scene_engine_packet_3d(packet), camera, viewport, raster_threads_3d())
  colours <- raster_colours_3d(packet, prepared, NULL)
  faces <- colours[[1L]]
  if (ncol(faces)) {
    outline <- attr(faces, "outline"); outline[4L, ] <- 1
    attr(faces, "outline") <- outline
    attr(faces, "width_mm") <- attr(faces, "width_mm") + 2 * pixel
    colours[[1L]] <- faces
  }
  dashes <- rep(list(Inf), length(packet$polylines$width_mm))
  raster_occlusion_cpp(prepared$pointer, colours, dashes, result$extent,
    as.integer(result$width), as.integer(result$height), as.integer(result$antialias), result$buffers$coverage_depth)
}

# Partitions of a packet's primitives.
packet_partitions_3d <- function(packet) unlist(lapply(primitive_kinds_3d, function(k) packet[[k]]$partition))

# Whether a packet can be drawn into a hybrid panel's image: its primitives
# are depth tested or lie on a rear pane. The image is composited between
# the vector passes, so paint over every vector primitive (a front pane,
# occlusion = "overlay") cannot be in it.
hybrid_imageable_packet_3d <- function(packet) all(packet_partitions_3d(packet) %in% c(0L, 1L))

# Whether a hybrid panel draws an unmarked packet into its image: with
# `rasterise = "surfaces"` a packet that draws faces or quadrics, with `"all"`
# one that draws any primitive other than text.
hybrid_rasterised_packet_3d <- function(packet, rasterise) {
  kinds <- switch(rasterise, marked = character(), surfaces = c("faces", "quadrics"),
    all = c("faces", "quadrics", "polylines", "markers"))
  sum(vapply(kinds, function(k) length(packet[[k]]$partition), integer(1))) > 0L && hybrid_imageable_packet_3d(packet)
}

# Hybrid panels rasterise the layers drawn with `raster = TRUE`, the layers
# that `rasterise` selects, and the traced layers, and compile the
# rest, with the panel furniture, into vector fragments. Vector panels place
# their traced layers the same way. A vector primitive lies in front of the
# raster image, behind it, or partly behind; the image is drawn between two
# vector passes. Rear-pane paint in the image lies under its depth-tested
# paint and hides no vector primitive; the vector rear-pane primitives, drawn
# in the behind pass, lie under the image. A panel that draws any rear-pane
# layer into the image therefore draws every rear-pane data layer there, so
# their paint keeps its layer order and only the panel furniture stays under
# the image. The behind pass holds the primitives behind
# the image and the hidden part of the partial ones, so the image's
# antialiased edges composite over them; the front pass holds the rest. A
# partial primitive is clipped to its hidden pixels in the first pass and to
# their complement in the second, so it is painted once. Text is never
# behind the image: vector labels close the front pass, whose draw order puts
# text last, and the image layers' labels follow it.
render_hybrid_panel_3d <- function(x, furniture, backend) {
  panel <- x$panel_params$panel_id
  camera <- furniture$camera; viewport <- furniture$viewport
  light <- x$panel_params$coord_params$light
  traced <- vapply(x$packets, function(p) !is.null(attr(p, "raymarch")), logical(1))
  rasterise <- backend$rasterise %or3d% "marked"
  styled <- identical(backend$type, "hybrid") &
    vapply(x$packets, function(p) any(p$styles$raster %in% TRUE) || hybrid_rasterised_packet_3d(p, rasterise), logical(1))
  rasterised <- traced | styled
  splats <- vapply(x$packets, function(p) length(attr(p, "splats")) > 0L, logical(1))
  if (any(splats)) rasterised <- rasterised | splats |
    vapply(x$packets, function(p) hybrid_imageable_packet_3d(p) &&
      any(vapply(p[c("faces", "quadrics", "markers", "polylines")], function(t) length(t$partition) > 0L, logical(1))), logical(1))
  if (identical(backend$type, "hybrid") && any(unlist(lapply(x$packets[rasterised], packet_partitions_3d)) == 0L))
    rasterised <- rasterised | vapply(x$packets, function(p)
      any(packet_partitions_3d(p) == 0L) && hybrid_imageable_packet_3d(p), logical(1))
  specs <- raster_traced_specs_3d(x$packets[rasterised])
  raster_packet <- merge_scene_packets(x$packets[rasterised], panel)
  scene_assert(hybrid_imageable_packet_3d(raster_packet),
    "Rasterised layers of a hybrid panel need occlusion = \"depth\" or a rear pane.")
  vector_packet <- device_text_metrics_3d(merge_scene_packets(c(list(furniture$packet), x$packets[!rasterised]), panel))
  vector_marker_limit_3d(vector_packet)
  scene <- scene_compile(vector_packet, camera, viewport,
                         stable_partition = isTRUE(x$panel_params$coord_params$stable_partition))
  result <- raster_scene_3d(raster_packet, camera, viewport, backend$antialias, light,
    buffers = TRUE, blend = backend$blend, traced = specs, edl = depth_cue_edl_3d(x$panel_params))
  occlusion <- raster_occlusion_3d(vector_packet, camera, viewport, result)
  f <- scene$fragments
  kinds <- primitive_kinds_3d
  status <- integer(length(f$kind))
  for (k in seq_along(kinds)) {
    i <- which(f$kind == k)
    status[i] <- occlusion$status[[kinds[k]]][f$source_index[i]]
  }
  rings <- occlusion$rings
  owner <- paste(rings$kind, rings$row)
  keys <- unique(owner)
  region_id <- match(paste(f$kind, f$source_index), keys, nomatch = 0L)
  label <- f$kind == 4L
  status[label] <- 0L
  region_id[label] <- 0L
  # Rings wind counter-clockwise around hidden pixels and clockwise around
  # holes, so the nonzero winding rule, which clipping paths use, covers the
  # hidden pixels; a clockwise frame around the canvas turns that into the
  # complement.
  extent <- result$extent
  frame <- list(x = extent[c(1L, 1L, 3L, 3L)], y = extent[c(2L, 4L, 4L, 2L)])
  region <- function(key, complement) {
    j <- which(owner == key)
    x <- rings$x[j]; y <- rings$y[j]; id <- match(rings$ring[j], unique(rings$ring[j]))
    if (complement) { x <- c(frame$x, x); y <- c(frame$y, y); id <- c(rep(max(id) + 1L, 4L), id) }
    grid::pathGrob(x, y, id = id, rule = "winding", gp = grid::gpar(fill = "black", col = NA))
  }
  pass <- function(keep, complement, name) {
    selected <- scene
    selected$draw_order <- scene$draw_order[status[scene$draw_order] %in% keep]
    g <- render_scene_grid(selected, viewport, light = light,
      regions = list(id = region_id, grobs = lapply(keys, region, complement = complement)))
    g$name <- name
    g
  }
  behind <- pass(c(1L, 2L), FALSE, "scene-hybrid-behind-3d")
  front <- pass(c(0L, 2L), TRUE, "scene-hybrid-front-3d")
  children <- c(list(behind, raster_image_grob_3d(result), front), raster_text_3d(result, raster_packet))
  layers <- unlist(lapply(x$packets[rasterised], function(p)
    attr(p, "raymarch")$layer_id %or3d% c(vapply(attr(p, "splats"), `[[`, integer(1), "layer_id"),
      unique(unlist(lapply(p[primitive_kinds_3d], `[[`, "layer_id"))))))
  capabilities <- utils::modifyList(grid_capabilities_3d(), list(raster = TRUE, image_layers = sort(unique(as.integer(layers)))))
  grob <- grid::gTree(children = do.call(grid::gList, children), raster_result = result,
    occlusion = occlusion, capabilities = capabilities, name = "scene-hybrid-3d")
  list(scene = scene, grob = grob)
}
