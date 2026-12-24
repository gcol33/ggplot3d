utils::globalVariables(c("grid_clip_paths_cpp", "grid_stroke_intervals_cpp", "grid_coalesce_paths_cpp"))

# `large_definitions`: whether a group or mask can hold scene-sized content.
# R's own pdf() device writes at most about 16 kB of the content of a group or
# mask and drops the rest, while the stream keeps the length of the full
# content; there, clipping paths, which it writes in full, take the place of
# masks, and group compositing is not used.
grid_capabilities_3d <- function() {
  caps <- grDevices::dev.capabilities()
  large <- !identical(names(grDevices::dev.cur()), "pdf")
  groups <- large && getRversion() >= "4.2.0"
  list(vector = TRUE, clipping_paths = isTRUE(caps$clippingPaths),
       masks = length(caps$masks) > 0L && !all(is.na(caps$masks)),
       mask_type = if ("alpha" %in% caps$masks) "alpha" else if ("luminance" %in% caps$masks) "luminance" else NULL,
       large_definitions = large,
       group_atop = groups && "alpha" %in% caps$masks && "atop" %in% caps$compositing,
       group_over = groups && "alpha" %in% caps$masks && "over" %in% caps$compositing,
       group_multiply = groups && "multiply" %in% caps$compositing,
       gradients = getRversion() >= "4.1.0" && "LinearGradient" %in% caps$patterns,
       dash_phase = "physical segmented strokes", raster = FALSE)
}

# The first `frame_packets` packets come from the frame: guides, whose text
# keeps clear of the data, which in turn does not give way to them.
scene_panel_grob <- function(packets, panel_params, theme, underlay = list(), overlay = list(), frame_packets = 0L) {
  panel_params <- bind_drawn_bounds_3d(panel_params, packets)
  registry <- panel_params$coord_params$frame_registry
  if (is.null(registry)) registry <- new.env(parent = emptyenv())
  if (panel_params$panel_id == 1L || is.null(registry$group)) registry$group <- new.env(parent = emptyenv())
  group <- registry$group
  if (is.null(attr(group, "fit_cache"))) attr(group, "fit_cache") <- new.env(parent = emptyenv())
  group[[as.character(panel_params$panel_id)]] <- list(params = panel_params, theme = theme)
  grid::gTree(packets = packets, panel_params = panel_params, theme = theme,
    underlay = underlay, overlay = overlay, frame_group = group, frame_packets = frame_packets, cl = "scene_panel_grob", name = "scene-panel-3d")
}

#' @importFrom grid makeContent
#' @export
makeContent.scene_panel_grob <- function(x) {
  x$packets <- lapply(x$packets, scene_expand_lattices_3d)
  stereo <- x$panel_params$coord_params$stereo
  backend <- x$panel_params$coord_params$backend
  if (!is.null(stereo) && is.null(x$eye)) {
    if (identical(backend$type, "raymarch")) stop("Intrinsic stereo needs separate observer and facing settings for each eye.", call. = FALSE)
    return(grid::setChildren(x, do.call(grid::gList, stereo_panel_children_3d(x, stereo))))
  }
  x$panel_params$coord_params$light <- panel_lights_3d(x$panel_params$coord_params$light, x$panel_params)
  x$packets <- lapply(x$packets, light_material_packet_3d, x$panel_params$coord_params$light)
  outer <- panel_outer_viewport_3d(x$panel_params)
  if (any(vapply(x$packets, function(p) length(attr(p, "splats")) > 0L, logical(1)))) outer$dpi <- backend$dpi
  if (identical(backend$type, "raymarch")) {
    rendered <- render_thurston_panel_3d(x, outer, backend)
    background <- ggplot2::element_render(x$theme, "panel.background")
    border <- ggplot2::element_render(x$theme, "panel.border", fill = NA)
    x$inner_viewport <- x$outer_viewport <- outer
    return(grid::setChildren(x, do.call(grid::gList, c(list(background), x$underlay, list(rendered, border)))))
  }
  furniture <- panel_furniture_3d(x$panel_params, x$theme, outer, x$eye_group %or3d% as.list(x$frame_group),
    fit_cache = attr(x$frame_group, "fit_cache"))
  x$packets <- resolve_draw_packets_3d(x$packets, furniture$camera, furniture$viewport)
  x$packets <- resolve_glyph_packets_3d(x$packets, furniture$camera, furniture$viewport)
  visible_frame <- frame_in_front_3d(furniture$overlay$frame %or3d% FrameBox, furniture$camera,
    frame_basis_3d(furniture$camera, furniture$viewport))
  frame_guide <- seq_along(x$packets) <= (x$frame_packets %or3d% 0L)
  pre <- furniture$camera$pre %or3d% diag(4)
  project <- furniture_projector_3d(furniture, behind = "na")
  halo <- panel_fill_3d(x$theme)
  labelled <- clear_scene_labels_3d(x$packets, frame_guide, project, pre, halo)
  x$packets <- labelled$packets; marks <- labelled$marks; occupied <- labelled$occupied
  obstacles <- if (visible_frame) marks else matrix(numeric(), 0L, 4L)
  furniture$packet <- clear_text_3d(furniture$packet, project, obstacles, halo, pre)
  x$packets[frame_guide] <- lapply(x$packets[frame_guide], clear_text_3d, project = project, obstacles = obstacles, halo = halo, pre = pre)
  if (!is.null(furniture$split)) furniture$split <- lapply(furniture$split,
    clear_text_3d, project = project, obstacles = obstacles, halo = halo, pre = pre)
  furniture <- shadow_furniture_3d(furniture, x$packets, x$panel_params)
  x$packets <- depth_cue_packets_3d(x$packets, x$panel_params, furniture$camera, furniture$viewport, x$theme)
  if (!is.null(x$panel_params$coord_params$light$ao) && !backend$type %in% c("pathtrace", "plotter")) {
    light <- x$panel_params$coord_params$light
    x$panel_params$coord_params$light <- ambient_light_3d(
      merge_scene_packets(x$packets, x$panel_params$panel_id), furniture$camera, furniture$viewport, light)
  }
  if (!backend$type %in% c("pathtrace", "plotter") && !is.null(x$panel_params$coord_params$light) &&
      any(vapply(x$packets, function(p) any(p$materials$lighting %in% "vertex"), logical(1)))) {
    resolved <- scene_compile(new_scene_packet(), furniture$camera, furniture$viewport)$camera
    x$packets <- lapply(x$packets, vertex_lit_packet_3d, resolved, x$panel_params$coord_params$light, furniture$camera$pre)
  }
  if (identical(backend$type, "pathtrace")) {
    result <- render_pathtrace_panel_3d(x, furniture, backend)
    scene <- result$scene
    rendered <- result$grob
  } else if (identical(backend$type, "raster")) {
    if (!is.null(furniture$split)) {
      x$packets <- c(x$packets, list(device_text_metrics_3d(furniture$split$scene)))
      furniture$packet <- furniture$split$fixed
    }
    result <- render_raster_panel_3d(x, furniture, backend)
    scene <- result$scene
    rendered <- result$grob
  } else if (identical(backend$type, "hybrid") || (!identical(backend$type, "plotter") &&
      (length(raster_traced_specs_3d(x$packets)) || any(vapply(x$packets, function(p) length(attr(p, "splats")) > 0L, logical(1)))))) {
    result <- render_hybrid_panel_3d(x, furniture, backend)
    scene <- result$scene
    rendered <- result$grob
  } else {
    packet <- device_text_metrics_3d(merge_scene_packets(c(list(furniture$packet), x$packets), x$panel_params$panel_id))
    vector_marker_limit_3d(packet)
    stable <- isTRUE(x$panel_params$coord_params$stable_partition)
    scene <- if (identical(backend$type, "plotter"))
      compile_plotter_scene_3d(packet, furniture$camera, furniture$viewport, stable_partition = stable) else
      scene_compile(packet, furniture$camera, furniture$viewport, stable_partition = stable, centreline_strokes = TRUE)
    rendered <- render_scene_grid(scene, furniture$viewport, light = x$panel_params$coord_params$light,
      strokes_only = identical(backend$type, "plotter"))
  }
  fit <- furniture$overlay$fit
  rendered$vp <- grid::viewport(x = grid::unit(fit$origin[1L], "mm"), y = grid::unit(fit$origin[2L], "mm"),
    width = grid::unit(furniture$viewport$width_mm, "mm"), height = grid::unit(furniture$viewport$height_mm, "mm"),
    just = c("left", "bottom"), clip = if (x$panel_params$camera$clip) "on" else "off", name = "scene-inner-3d")
  decorations <- furniture_overlay_3d(furniture, scene, x$theme, obstacles)
  background <- ggplot2::element_render(x$theme, "panel.background")
  border <- ggplot2::element_render(x$theme, "panel.border", fill = NA)
  context <- list(project = furniture_projector_3d(furniture), width_mm = outer$width_mm,
    height_mm = outer$height_mm,
    bounds = c(fit$origin[1L], fit$origin[1L] + furniture$viewport$width_mm,
      fit$origin[2L], fit$origin[2L] + furniture$viewport$height_mm),
    obstacles = rbind(if (length(decorations$bounds)) do.call(rbind, decorations$bounds) else matrix(numeric(), 0, 4), occupied),
    state = x$panel_params$coord_params$label_state)
  overlay <- lapply(x$overlay, place_overlay_3d, context)
  children <- c(list(background), x$underlay, list(rendered, decorations, border), overlay)
  if (!is.null(x$ink)) children <- lapply(children, ink_grob_3d, filter = x$ink)
  x$scene <- scene; x$furniture <- decorations; x$inner_viewport <- furniture$viewport; x$outer_viewport <- outer
  x$device_origin_in <- unlist(grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE), use.names = FALSE)
  grid::setChildren(x, do.call(grid::gList, children))
}

# Physical panel size at the backend's raster resolution or device resolution.
panel_outer_viewport_3d <- function(panel_params) {
  backend <- panel_params$coord_params$backend
  dpi <- if (backend$type %in% c("raster", "hybrid", "pathtrace", "raymarch")) backend$dpi else mean(grDevices::dev.size("px") / grDevices::dev.size("in"))
  new_scene_viewport(grid::unit(1, "npc"), grid::unit(1, "npc"), dpi)
}

# Device text metrics are authoritative at the physical-size boundary.
device_text_metrics_3d <- function(packet) {
  if (!length(packet$text$style_id)) return(packet)
  rows <- match(packet$text$style_id, packet$styles$style_id)
  measured <- which(!(packet$styles$.anchor[rows] %in% TRUE))
  if (length(measured)) {
    extent <- text_room_3d(text_extent_mm_3d(packet$styles[rows[measured], , drop = FALSE]))
    packet$text$width_mm[measured] <- extent[, 1L]
    packet$text$height_mm[measured] <- extent[, 2L]
  }
  packet
}

# Vector compilation and drawing grow faster than linearly in the marker
# count: on bench/point-backends.R a 6 in, 150 dpi PNG of N points took 2.7 s
# at 3e4, 7.8 s at 5e4 and 31 s at 1e5, against 0.3 to 0.5 s raster.
vector_marker_limit_3d <- function(packet) {
  limit <- getOption("ggplot3d.vector_markers", 50000)
  if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) || limit < 0 ||
      (is.finite(limit) && limit != trunc(limit))) {
    stop("option ggplot3d.vector_markers must be a nonnegative whole number or Inf.", call. = FALSE)
  }
  n <- length(packet$markers$offset)
  if (n > limit) stop(sprintf(paste0(
    "The vector backend draws at most %s markers per panel and this panel has %s. ",
    "Use coord_3d(backend = backend_3d(\"raster\")) or backend_3d(\"hybrid\") with geom_point_3d(render = \"splat\", raster = TRUE), ",
    "bin the points, or raise options(ggplot3d.vector_markers = )."),
    format(limit, big.mark = ",", scientific = FALSE), format(n, big.mark = ",", scientific = FALSE)), call. = FALSE)
  invisible(n)
}

style_value_3d <- function(styles, name, default) {
  value <- .subset2(styles, name)
  if (is.null(value)) return(rep_len(default, .row_names_info(styles, 2L)))
  if (is.list(value)) return(lapply(value, function(x) {
    if (length(x) == 1L && is.atomic(x) && is.na(x)) return(default[[1L]])
    x
  }))
  missing <- is.na(value)
  value[missing] <- if (length(default) == length(value)) default[missing] else default
  value
}

text_label_3d <- function(styles) {
  label <- style_value_3d(styles, "label", "")
  if (is.list(label)) label <- as.expression(lapply(label, function(x) if (is.expression(x)) x[[1L]] else x))
  label
}

label_padding_3d <- function(styles) {
  padding <- style_value_3d(styles, "label_padding", NA_real_)
  ifelse(is.finite(padding), padding, 0)
}

# Room that layout reserves for text of the given measured extent: the extent
# times option ggplot3d.text_scale, for output whose text is later drawn
# larger than the device measured it.
text_room_3d <- function(extent) {
  extent * check_positive_3d(getOption("ggplot3d.text_scale", 1), "option ggplot3d.text_scale")
}

# Measured width and height in mm of each text style, label box included.
text_extent_mm_3d <- function(styles) {
  if (!nrow(styles)) return(matrix(numeric(), 0L, 2L))
  padding <- label_padding_3d(styles)
  # Rows with the same label and font have the same extent and are measured
  # once.
  label <- style_value_3d(styles, "label", "")
  if (is.list(label)) label <- vapply(label, function(x) paste(deparse(x), collapse = "\n"), character(1))
  key <- paste(label, style_value_3d(styles, "fontsize", 11), style_value_3d(styles, "family", ""),
    style_value_3d(styles, "fontface", 1), padding, sep = "\001")
  first <- which(!duplicated(key))
  measured <- t(vapply(first, function(i) {
    s <- styles[i, , drop = FALSE]
    g <- grid::textGrob(text_label_3d(s), gp = material_gp_3d(s, 1, 4L))
    c(grid::convertWidth(grid::grobWidth(g), "mm", TRUE), grid::convertHeight(grid::grobHeight(g), "mm", TRUE)) + 2 * padding[i]
  }, numeric(2)))
  measured[match(key, key[first]), , drop = FALSE]
}

# The colour behind a panel's data: the panel background fill, else the plot
# background fill, else white; a transparent fill does not count.
panel_fill_3d <- function(theme) {
  for (name in c("panel.background", "plot.background")) {
    element <- tryCatch(ggplot2::calc_element(name, theme), error = function(e) NULL)
    fill <- if (inherits(element, "element_rect") || inherits(element, "ggplot2::element_rect")) element$fill else NULL
    if (length(fill) == 1L && !is.na(fill) && grDevices::col2rgb(fill, alpha = TRUE)[4L] > 0) return(fill)
  }
  "white"
}

# Halo radius in mm of each text style: halo_r (default 0.1) times the height
# of a capital X in the style's font, as ggrepel's bg.r; NA without a halo
# colour.
text_halo_mm_3d <- function(styles) {
  colour <- style_value_3d(styles, "halo_colour", NA_character_)
  ratio <- style_value_3d(styles, "halo_r", 0.1)
  vapply(seq_len(nrow(styles)), function(i) {
    if (is.na(colour[i]) || !is.finite(ratio[i]) || ratio[i] <= 0) return(NA_real_)
    g <- grid::textGrob("X", gp = material_gp_3d(styles[i, , drop = FALSE], 1, 4L))
    ratio[i] * grid::convertHeight(grid::grobHeight(g), "mm", TRUE)
  }, numeric(1))
}

# Halo behind text over busy geometry: sixteen copies of each label in its halo
# colour, offset around a circle of the halo radius (the shadow text of
# ggrepel and shadowtext). NULL when no row has a halo.
text_halo_grob_3d <- function(styles, label, x, y, hjust, vjust, rot, opacity, rows) {
  radius <- text_halo_mm_3d(styles)
  rows <- which(rows & is.finite(radius))
  if (!length(rows)) return(NULL)
  n <- length(label)
  if (!grid::is.unit(x)) x <- grid::unit(x, "npc")
  if (!grid::is.unit(y)) y <- grid::unit(y, "npc")
  x <- x[rows]; y <- y[rows]
  gp <- material_gp_3d(styles[rows, , drop = FALSE], rep_len(opacity, n)[rows], 4L)
  gp$col <- styles$halo_colour[rows]
  radius <- radius[rows]
  copies <- lapply(seq(pi / 8, 2 * pi, length.out = 16L), function(theta) {
    grid::textGrob(label[rows], x + grid::unit(cos(theta) * radius, "mm"), y + grid::unit(sin(theta) * radius, "mm"),
      hjust = rep_len(hjust, n)[rows], vjust = rep_len(vjust, n)[rows], rot = rep_len(rot, n)[rows], gp = gp)
  })
  grid::gTree(children = do.call(grid::gList, copies), vp = grid::viewport(clip = "off"))
}

# Text at npc anchors. A label is a viewport of the measured box, turned by the
# text angle about its justified anchor, holding a rounded rectangle and the
# text inset by the padding. Halos of unboxed labels are drawn first, so no
# halo covers another label's text.
text_grob_3d <- function(styles, x, y, hjust, vjust, rot, opacity) {
  gp <- material_gp_3d(styles, opacity, 4L)
  label <- text_label_3d(styles)
  boxed <- is.finite(style_value_3d(styles, "label_padding", NA_real_))
  halo <- text_halo_grob_3d(styles, label, x, y, hjust, vjust, rot, opacity, !boxed)
  if (!any(boxed)) {
    text <- grid::textGrob(label, x, y, hjust = hjust, vjust = vjust, rot = rot, gp = gp, vp = grid::viewport(clip = "off"))
    return(if (is.null(halo)) text else grid::gTree(children = grid::gList(halo, text)))
  }
  n <- length(x)
  hjust <- rep_len(hjust, n); vjust <- rep_len(vjust, n); rot <- rep_len(rot, n); opacity <- rep_len(opacity, n)
  extent <- text_extent_mm_3d(styles)
  padding <- label_padding_3d(styles)
  radius <- style_value_3d(styles, "label_r", 0)
  border <- style_value_3d(styles, "border_colour", NA_character_)
  linewidth <- style_value_3d(styles, "linewidth", 0)
  children <- lapply(seq_len(n), function(i) {
    s <- styles[i, , drop = FALSE]
    text_gp <- material_gp_3d(s, opacity[i], 4L)
    if (!boxed[i]) return(grid::textGrob(label[i], x[i], y[i], hjust = hjust[i], vjust = vjust[i], rot = rot[i], gp = text_gp,
      vp = grid::viewport(clip = "off")))
    box <- grid::roundrectGrob(r = grid::unit(radius[i], "mm"), gp = grid::gpar(fill = s$fill, col = if (linewidth[i] > 0) border[i] else NA,
      lwd = linewidth[i] * 72.27 / 25.4, lty = text_gp$lty, alpha = opacity[i]))
    inner <- extent[i, ] - 2 * padding[i]
    text <- grid::textGrob(label[i], grid::unit(padding[i] + hjust[i] * inner[1L], "mm"),
      grid::unit(padding[i] + vjust[i] * inner[2L], "mm"), hjust = hjust[i], vjust = vjust[i], gp = text_gp)
    grid::gTree(children = grid::gList(box, text), vp = grid::viewport(x[i], y[i],
      width = grid::unit(extent[i, 1L], "mm"), height = grid::unit(extent[i, 2L], "mm"),
      just = c(hjust[i], vjust[i]), angle = rot[i], clip = "off"))
  })
  grid::gTree(children = do.call(grid::gList, c(if (!is.null(halo)) list(halo), children)))
}

material_gp_3d <- function(styles, opacity, kind, fill = NULL) {
  colour <- if (is.null(styles$colour)) rep(NA_character_, nrow(styles)) else styles$colour
  if (is.null(fill)) fill <- if (is.null(styles$fill)) rep(NA_character_, nrow(styles)) else styles$fill
  lty <- style_value_3d(styles, "linetype", 1)
  if (is.character(lty)) {
    number <- match(lty, as.character(0:6))
    lty[!is.na(number)] <- c("blank", "solid", "dashed", "dotted", "dotdash", "longdash", "twodash")[number[!is.na(number)]]
  }
  metrics <- paint_metrics_3d(styles)
  grid::gpar(col = colour, fill = fill, alpha = opacity,
    lwd = if (kind == 3L) metrics$point_lwd else metrics$line_lwd,
    lty = lty, fontsize = if (kind == 3L) metrics$fontsize else style_value_3d(styles, "fontsize", 11),
    fontfamily = style_value_3d(styles, "family", ""), fontface = style_value_3d(styles, "fontface", 1))
}

# Antialiasing is computed per path, so equal-colour unoutlined faces of a run
# share one compound path. Differently coloured opaque faces of which no two
# overlap on screen (one seam group) are underlaid by the union of
# its faces as one compound path in their mean colour, then, when the faces
# differ in colour, by one compound path per colour. Every face is wound
# counter-clockwise so overlapping rings never cancel. The faces cover the
# union right after, so a shared edge blends the two faces' colours with at
# most a sixteenth of the mean colour and nothing of what lies behind.
seam_underlay_3d <- function(x, y, id, fill) {
  ring <- counter_clockwise_3d(x, y, id); x <- ring$x; y <- ring$y
  colours <- unique(fill)
  mean_fill <- grDevices::rgb(t(rowMeans(grDevices::col2rgb(fill))), maxColorValue = 255)
  boundary <- grid_union_paths_cpp(x, y, as.integer(id))
  if (!length(boundary$x)) return(grid::gList(grid::nullGrob()))
  union <- grid::pathGrob(boundary$x, boundary$y, id = boundary$id, rule = "winding", gp = grid::gpar(fill = mean_fill, col = NA))
  if (length(colours) == 1L) {
    union$gp$fill <- colours
    return(grid::gList(union))
  }
  path <- match(fill, colours)[id]
  order <- order(path, method = "radix")
  grid::gList(union, grid::pathGrob(x[order], y[order], id = id[order], pathId = path[order],
    rule = "winding", gp = grid::gpar(fill = colours, col = NA)))
}

# Rings `id` rewound counter-clockwise, so a nonzero-winding compound path of
# them fills their union. Each ring's vertices sit in consecutive rows, in
# order around the ring.
counter_clockwise_3d <- function(x, y, id) {
  i <- seq_along(id)
  first <- match(id, id); last <- length(id) + 1L - match(id, rev(id))
  nxt <- ifelse(i == last, first, i + 1L)
  area <- rowsum(x * y[nxt] - x[nxt] * y, id, reorder = FALSE)[, 1L]
  flip <- which(area[match(id, unique(id))] < 0)
  if (length(flip)) {
    reversed <- first[flip] + last[flip] - flip
    x[flip] <- x[reversed]; y[flip] <- y[reversed]
  }
  list(x = x, y = y)
}

# Faces k of a face run as polygon x/y/id, ids renumbered 1..length(k).
select_faces_3d <- function(x, y, id, k) {
  keep <- id %in% k
  list(x = x[keep], y = y[keep], id = match(id[keep], k))
}

# Equal-colour faces share one compound path. Differently coloured opaque
# faces cover their run's union underlay; translucent groups composite once.
seam_group_grob_3d <- function(x, y, id, fill, gp, opacity, caps) {
  if (!is.character(gp$fill)) return(grid::polygonGrob(x, y, id = id, gp = gp))
  paths <- seam_underlay_3d(x, y, id, fill)
  if (inherits(paths[[1L]], "null")) return(paths[[1L]])
  if (length(unique(fill)) == 1L) {
    paths[[1L]]$gp$alpha <- opacity
    return(paths[[1L]])
  }
  faces <- grid::polygonGrob(x, y, id = id, gp = gp)
  if (opacity == 1) grid::grobTree(children = grid::gList(paths, faces)) else translucent_seam_3d(paths, opacity, caps)
}

# alpha_mode = "surface": each sheet (a connected set of faces of the layer,
# such as one isosurface level) is painted as one translucent film, which
# hides its own pieces behind its nearer pieces and lets the other sheets show
# through. A sheet of one colour is the union of its faces as one compound
# path at the layer's opacity, on every device. A sheet of several colours is
# painted opaque, seam group by seam group in draw order, inside an isolated
# group that is composited once through a uniform alpha mask (Murrell 2021, R
# Journal RJ-2023-072); devices without the Porter-Duff "over" group or alpha
# masks, pdf() among them, paint it face by face. Sheets are composited in the
# order in which their last faces are drawn, the painter's position of their
# nearest piece.
# Sheet key of each face for alpha_mode = "surface": faces of one layer and
# one sheet share a positive key; faces composited one by one take 0. Only
# translucent faces with a fill and no border form sheets. Shadow films are
# furniture (layer 0) sheets. `styles` holds the style row of each face,
# `fill` and `sheet` its own fill and sheet.
surface_sheets_3d <- function(styles, fill, sheet, layer_id, opacity) {
  surface <- opacity < 1 & is.na(style_value_3d(styles, "colour", NA_character_)) & !is.na(fill) &
    style_value_3d(styles, "alpha_mode", "face") == "surface"
  if (!any(surface, na.rm = TRUE)) return(integer(length(surface)))
  key <- paste(layer_id, sheet)
  ifelse(surface, match(key, unique(key[surface])), 0L)
}

translucent_sheets_3d <- function(x, y, id, fill, seam_group, sheet, opacity, caps) {
  sheets <- unique(sheet)
  sheets <- sheets[order(vapply(sheets, function(s) max(which(sheet == s)), integer(1)))]
  grobs <- lapply(sheets, function(s) {
    k <- which(sheet == s)
    faces <- select_faces_3d(x, y, id, k)
    colours <- unique(fill[k])
    if (length(colours) == 1L) {
      ring <- counter_clockwise_3d(faces$x, faces$y, faces$id)
      return(grid::pathGrob(ring$x, ring$y, id = faces$id, rule = "winding",
        gp = grid::gpar(fill = colours, col = NA, alpha = opacity)))
    }
    isolated <- isTRUE(caps$group_over)
    paint_opacity <- if (isolated) 1 else opacity
    segment <- cumsum(c(TRUE, diff(seam_group[k]) != 0L))
    parts <- lapply(split(seq_along(k), segment), function(j) {
      part <- select_faces_3d(faces$x, faces$y, faces$id, j)
      seam_group_grob_3d(part$x, part$y, part$id, fill[k[j]],
        grid::gpar(fill = fill[k[j]], col = NA, alpha = paint_opacity), paint_opacity, caps)
    })
    painted <- grid::gTree(children = do.call(grid::gList, unname(parts)))
    if (!isolated) return(painted)
    mask <- grid::rectGrob(gp = grid::gpar(fill = grDevices::rgb(0, 0, 0, opacity), col = NA))
    grid::grobTree(getExportedValue("grid", "groupGrob")(painted), vp = grid::viewport(mask = mask))
  })
  grid::gTree(children = do.call(grid::gList, grobs))
}

# A translucent seam group must cover each pixel once, with the coverage of
# the union of its faces. Faces painted over their union cover an edge pixel
# twice, so the group is painted from the compound paths alone. One colour: the
# union at the group's opacity. Several colours, on a device with Porter-Duff
# groups and alpha masks: the colour paths composited atop the union inside an
# isolated group, which keeps the union's coverage, and the group composited
# once through a uniform alpha mask. Otherwise each colour path at the group's
# opacity, which blends twice only where two colours meet.
translucent_seam_3d <- function(paths, opacity, caps) {
  if (length(paths) == 1L) {
    paths[[1L]]$gp$alpha <- opacity
    return(paths[[1L]])
  }
  if (!isTRUE(caps$group_atop)) {
    paths[[2L]]$gp$alpha <- opacity
    return(paths[[2L]])
  }
  group <- getExportedValue("grid", "groupGrob")(paths[[2L]], op = "atop", dst = paths[[1L]])
  mask <- grid::rectGrob(gp = grid::gpar(fill = grDevices::rgb(0, 0, 0, opacity), col = NA))
  grid::grobTree(group, vp = grid::viewport(mask = mask))
}

# Smooth faces with borders, face by face: the fill grob of face k from
# `fill(k)`, then the face outline unfilled.
bordered_smooth_faces_3d <- function(x, y, id, styles, opacity, fill) {
  children <- lapply(seq_len(max(id)), function(k) {
    outline <- material_gp_3d(styles[k, , drop = FALSE], opacity[k], 1L)
    outline$fill <- NA
    grid::grobTree(fill(k), grid::polygonGrob(x[id == k], y[id == k], gp = outline))
  })
  grid::gTree(children = do.call(grid::gList, children))
}

# Shapes of face k of painted smooth faces (smooth_face_paint_3d()).
painted_face_3d <- function(painted, k) {
  shapes <- which(painted$face == k)
  keep <- painted$id %in% shapes
  list(x_mm = painted$x_mm[keep], y_mm = painted$y_mm[keep], id = match(painted$id[keep], shapes),
    face = painted$face[shapes], flat = painted$flat[shapes], gradient = painted$gradient[shapes],
    paint = painted$paint[shapes])
}

mask_path_3d <- function(scene, rows) {
  f <- scene$fragments
  rows <- rows[!duplicated(paste(f$mask_offset[rows], f$mask_count[rows], sep = ":"))]
  counts <- f$mask_count[rows]
  i <- rep(f$mask_offset[rows], counts) + sequence(counts) - 1L
  ring <- paste(rep(seq_along(rows), counts), scene$masks$ring[i], sep = ":")
  grid::pathGrob(scene$masks$x_npc[i], scene$masks$y_npc[i],
    id = match(ring, unique(ring)), rule = "evenodd")
}

# Fill rules of a footprint for grid_clip_paths_cpp(): even-odd, nonzero
# winding, or the union of its rings whatever their orientation.
clip_rule_3d <- function(rule) match(rule, c("evenodd", "winding", "union")) - 1L

# Closed painted paths clipped to a visible footprint, in physical units.
# `cuts` holds, per path, the directions in millimetres along which its ends
# are cut (stroke_cuts_3d()).
clipped_path_grob_3d <- function(x, y, id, clip, viewport, gp, width = 0, cap = 0L, join = 0L, mitre = 10,
                                 cache = NULL, key = NULL, radii = NULL, fill = gp$col[1L], clip_rule = "evenodd",
                                 cuts = NULL) {
  outline <- if (!is.null(cache)) cache[[key]] else NULL
  paths <- grid_clip_paths_cpp(x * viewport$width_mm, y * viewport$height_mm, as.integer(id),
    as.numeric(clip$x) * viewport$width_mm, as.numeric(clip$y) * viewport$height_mm, as.integer(clip$id),
    width, as.integer(cap), as.integer(join), mitre, 25.4 / (viewport$dpi * 4096), outline, radii,
    if (width > 0) min(0.01, 2.54 / viewport$dpi) else 0, clip_rule_3d(clip_rule), cuts)
  if (!is.null(cache)) cache[[key]] <- paths$outline
  if (!paths$supported) return(NULL)
  if (!length(paths$x)) return(grid::nullGrob())
  keep <- compact_path_points_3d(paths$x, paths$y, paths$id,
    if (width > 0) min(0.01, 2.54 / viewport$dpi) else min(0.001, 0.254 / viewport$dpi), closed = TRUE)
  paths <- lapply(paths[c("x", "y", "id", "path_id")], `[`, keep)
  if (!length(paths$x)) return(grid::nullGrob())
  grid::pathGrob(paths$x / viewport$width_mm, paths$y / viewport$height_mm, id = paths$id,
    pathId = if (width > 0 && isTRUE(gp$alpha[1L] == 1)) rep(1L, length(paths$id)) else paths$path_id,
    rule = "winding", gp = grid::gpar(fill = fill, col = NA, alpha = gp$alpha[1L]))
}

# Filled point footprints use the same physical outlines as scene visibility.
masked_marker_grob_3d <- function(styles, x, y, clip, viewport, gp, cache = NULL, key = NULL) {
  shape <- style_value_3d(styles, "shape", 19)[1L]
  if (!is.numeric(shape) || !shape %in% c(1, 15:21)) return(NULL)
  footprint <- marker_footprints_3d(styles)
  if (footprint$footprints$kind[1L] == 1L) {
    radius <- footprint$footprints$radius_x_mm[1L]
    if (radius == 0) return(grid::nullGrob())
    metrics <- paint_metrics_3d(styles)
    body <- metrics$body_radius_mm[1L]; border <- metrics$border_mm[1L]
    draw <- function(outer, inner, suffix, colour = gp$col[1L]) {
      paint <- gp; paint$col <- colour
      clipped_path_grob_3d(x, y, 1L, clip, viewport, paint,
        cache = cache, key = paste0(key, suffix), radii = c(outer, inner))
    }
    colour <- if (shape == 1) NA_character_ else if (shape == 21) gp$fill[1L] else gp$col[1L]
    fill <- if (is.na(colour)) grid::nullGrob() else draw(body, 0, ":body", colour)
    if (border == 0) return(fill)
    return(grid::grobTree(fill, draw(body + border, max(0, body - border), ":border")))
  }
  xy <- cbind(footprint$vertices$x_mm, footprint$vertices$y_mm)
  clipped_path_grob_3d(x + xy[, 1L] / viewport$width_mm,
    y + xy[, 2L] / viewport$height_mm, rep(1L, nrow(xy)), clip, viewport, gp, cache = cache, key = key)
}

dash_pattern_3d <- function(lty, width_mm) {
  named <- c(blank = "0", solid = "1", dashed = "44", dotted = "13", dotdash = "1343", longdash = "73", twodash = "2262")
  key <- as.character(lty)
  if (key %in% names(named)) key <- named[[key]]
  else if (key %in% as.character(0:6)) key <- unname(named[as.integer(key) + 1L])
  if (key == "0") return(numeric())
  if (key == "1") return(Inf)
  chars <- strsplit(toupper(key), "", fixed = TRUE)[[1L]]
  digits <- match(chars, c(as.character(0:9), LETTERS[1:6])) - 1L
  if (anyNA(digits) || length(digits) %% 2L || any(digits == 0)) stop("Invalid line dash pattern.", call. = FALSE)
  digits * if (width_mm > 0) width_mm else 25.4 / 96
}

dash_segments_3d <- function(x, y, start, pattern, viewport) {
  if (!length(pattern)) return(list(x = numeric(), y = numeric(), count = integer()))
  if (is.infinite(pattern[1L])) return(list(x = x, y = y, count = length(x)))
  distance <- sqrt(diff(x * viewport$width_mm)^2 + diff(y * viewport$height_mm)^2)
  cumulative <- c(0, cumsum(distance)); total <- sum(distance)
  if (total == 0) return(list(x = numeric(), y = numeric(), count = integer()))
  period <- sum(pattern); phase <- start %% period
  j <- which(cumsum(pattern) > phase)[1L]
  cursor <- 0; remaining <- cumsum(pattern)[j] - phase
  xx <- yy <- numeric(); counts <- integer()
  while (cursor < total) {
    end <- min(total, cursor + remaining)
    if (j %% 2L == 1L && end > cursor) {
      at <- c(cursor, cumulative[cumulative > cursor & cumulative < end], end)
      xx <- c(xx, stats::approx(cumulative, x, at, ties = "ordered")$y)
      yy <- c(yy, stats::approx(cumulative, y, at, ties = "ordered")$y)
      counts <- c(counts, length(at))
    }
    cursor <- end; j <- j %% length(pattern) + 1L; remaining <- pattern[j]
  }
  list(x = xx, y = yy, count = counts)
}

arrow_heads_3d <- function(scene, rows, styles, viewport, strokes_only = FALSE) {
  f <- scene$fragments
  arrow <- style_value_3d(styles[1L, , drop = FALSE], "arrow", list(NULL))[[1L]]
  if (is.null(arrow)) return(grid::nullGrob())
  materials <- rep(seq_along(rows), each = 2L)
  start <- rep(c(TRUE, FALSE), length(rows))
  keep <- ifelse(start, f$arrow_start[rows[materials]], f$arrow_end[rows[materials]])
  materials <- materials[keep]; start <- start[keep]
  if (!length(materials)) return(grid::nullGrob())
  source <- rows[materials]
  tip <- f$offset[source] + ifelse(start, 0L, f$count[source] - 1L)
  adjacent <- tip + ifelse(start, 1L, -1L)
  x <- scene$vertices$x_npc[tip] * viewport$width_mm
  y <- scene$vertices$y_npc[tip] * viewport$height_mm
  dx <- x - scene$vertices$x_npc[adjacent] * viewport$width_mm
  dy <- y - scene$vertices$y_npc[adjacent] * viewport$height_mm
  magnitude <- sqrt(dx^2 + dy^2)
  keep <- magnitude > 0
  if (!any(keep)) return(grid::nullGrob())
  x <- x[keep]; y <- y[keep]; dx <- dx[keep] / magnitude[keep]; dy <- dy[keep] / magnitude[keep]
  materials <- materials[keep]
  length <- grid::convertWidth(arrow$length, "mm", TRUE)
  angle <- arrow$angle * pi / 180
  bx <- x - dx * length * cos(angle); by <- y - dy * length * cos(angle)
  xx <- as.vector(t(cbind(bx - dy * length * sin(angle), x, bx + dy * length * sin(angle))))
  yy <- as.vector(t(cbind(by + dx * length * sin(angle), y, by - dx * length * sin(angle))))
  gp <- material_gp_3d(slice_rows_3d(styles, materials), f$opacity[rows[materials]], 2L)
  gp$lty <- 1
  id <- rep(seq_along(materials), each = 3L)
  if (arrow$type == 2L) {
    if (strokes_only) {
      indices <- unlist(lapply(split(seq_along(xx), id), function(i) c(i, i[1L])))
      return(grid::polylineGrob(xx[indices], yy[indices], default.units = "mm", id = id[indices], gp = gp))
    }
    gp$fill <- style_value_3d(slice_rows_3d(styles, materials), "arrow_fill", "black")
    grid::polygonGrob(xx, yy, default.units = "mm", id = id, gp = gp)
  } else grid::polylineGrob(xx, yy, default.units = "mm", id = id, gp = gp)
}

# Fill of face fragments `rows` (their faces' fill by default), shaded by the
# panel light where their style asks for it.
face_fill_3d <- function(scene, rows, styles, light, fill = fragment_face_fill_3d(scene, rows)) {
  s <- slice_rows_3d(styles, rows)
  shade <- style_value_3d(s, "shade", FALSE)
  if (any(shade)) fill[shade] <- shade_fill_3d(fill[shade], scene$fragments, rows[shade], scene$camera, light, s[shade, , drop = FALSE],
    fragment_centres_3d(scene, rows[shade]), scene$materials, fragment_face_normals_3d(scene, rows[shade]))
  fill
}

# Opaque paint split across several runs, with other primitives between its
# pieces: the first run of a primitive, or of a smooth surface layer, paints its later pieces
# underneath, which the later runs paint over again. A later piece's
# antialiased edges then blend with the primitive's own colour instead of
# opening a seam onto what lies behind; the extra paint is always covered,
# since a piece drawn later lies in front of everything drawn before it.
# `eligible` marks fragments that may be painted ahead; `key` identifies
# fragments sharing one continuous underlay.
split_underlays_3d <- function(f, runs, eligible, key = f$kind * 1e9 + f$parent_primitive_id) {
  out <- vector("list", length(runs))
  rows <- unlist(runs, use.names = FALSE)
  run <- rep.int(seq_along(runs), lengths(runs))[eligible[rows]]
  rows <- rows[eligible[rows]]
  if (!length(rows)) return(out)
  # Underlays precede every later piece and its boundary strokes.
  first <- run[match(key[rows], key[rows])]
  later <- run > first
  groups <- split(rows[later], first[later])
  out[as.integer(names(groups))] <- unname(groups)
  out
}

# Clips a run's grob to its fragment mask, to a region, or to both: the mask
# as clipping path and the region as alpha mask, since a nested clipping path
# replaces the outer one instead of intersecting it. Where masks cannot hold
# scene-sized content, the two are intersected into one clipping path.
clip_grob_3d <- function(g, clip = NULL, region = NULL, caps = grid_capabilities_3d()) {
  if (is.null(clip) && is.null(region)) return(g)
  if (!caps$clipping_paths) stop("The vector device does not support clipping paths required by scene fragment masks.", call. = FALSE)
  if (!is.null(clip) && !is.null(region) && isFALSE(caps$large_definitions)) {
    clip <- intersect_clips_3d(clip, region)
    region <- NULL
    if (is.null(clip)) return(grid::nullGrob())
  }
  vp <- if (is.null(region)) grid::viewport(clip = clip) else if (is.null(clip)) grid::viewport(clip = region) else
    grid::viewport(clip = clip, mask = region)
  if (is.null(g$vp)) { g$vp <- vp; g } else grid::grobTree(g, vp = vp)
}

# One clipping path covering the intersection of two clip paths in npc, each
# read with its own fill rule; NULL when they do not meet. Rings of `a` must
# not overlap one another, as for mask rings and union boundaries.
intersect_clips_3d <- function(a, b) {
  ids <- function(p) as.integer(p$id %or3d% rep(1L, length(p$x)))
  p <- grid_clip_paths_cpp(as.numeric(a$x), as.numeric(a$y), ids(a), as.numeric(b$x), as.numeric(b$y), ids(b),
    0, 0L, 0L, 10, 1, NULL, NULL, 0, clip_rule_3d(b$rule %or3d% "winding"))
  if (!length(p$x)) return(NULL)
  grid::pathGrob(p$x, p$y, id = p$id, rule = "winding")
}

# Cut directions of the paths of a stroke polyline grob `g` drawn for the
# source polylines `source`: a matrix with one row per path (start x, start y,
# end x, end y, in millimetres, NA for a capped end), or NULL when no path
# starts or ends where a source polyline with a cut starts or ends.
stroke_cuts_3d <- function(scene, source, g, viewport) {
  tab <- scene$source$polylines
  if (is.null(tab$cut_start) || !inherits(g, "polyline")) return(NULL)
  source <- unique(source)
  source <- source[tab$cut_start[source] > 0L | tab$cut_end[source] > 0L]
  if (!length(source)) return(NULL)
  vertex <- scene$source$corners$vertex
  ends <- rbind(cbind(vertex[tab$offset[source]], tab$cut_start[source], 1L),
    cbind(vertex[tab$offset[source] + tab$count[source] - 1L], tab$cut_end[source], 2L))
  ends <- ends[ends[, 2L] > 0L, , drop = FALSE]
  v <- scene$source$vertices
  xyzw <- cbind(v$x, v$y, v$z, v$w)
  camera <- scene$camera_input
  mm <- screen_positions_homogeneous_3d(xyzw[c(ends[, 1L], ends[, 2L]), , drop = FALSE], camera,
    frame_basis_3d(camera, viewport)) * rep(c(viewport$width_mm, viewport$height_mm), each = 2L * nrow(ends))
  at <- mm[seq_len(nrow(ends)), , drop = FALSE]
  direction <- mm[nrow(ends) + seq_len(nrow(ends)), , drop = FALSE] - at
  x <- as.numeric(g$x) * viewport$width_mm; y <- as.numeric(g$y) * viewport$height_mm
  id <- g$id %or3d% rep(1L, length(x))
  last <- cumsum(rle(id)$lengths); first <- c(1L, utils::head(last, -1L) + 1L)
  cuts <- matrix(NA_real_, length(first), 4L)
  tolerance <- 1e-6 * max(viewport$width_mm, viewport$height_mm)
  for (k in seq_len(nrow(ends))) {
    if (!all(is.finite(c(at[k, ], direction[k, ]))) || all(direction[k, ] == 0)) next
    for (side in 1:2) {
      point <- if (side == 1L) first else last
      hit <- abs(x[point] - at[k, 1L]) <= tolerance & abs(y[point] - at[k, 2L]) <= tolerance
      if (ends[k, 3L] == 1L) hit <- hit & (side == 1L) else hit <- hit & (side == 2L)
      cuts[hit, 2L * side - 1:0] <- rep(direction[k, ], each = sum(hit))
    }
  }
  if (all(is.na(cuts))) NULL else cuts
}

# Polylines of a run of stroke fragments `rows`, with the stroke's paint:
# solid strokes as one path per continued chain of fragments, dashed ones as
# one path per dash.
stroke_run_grob_3d <- function(scene, rows, s, x, y, counts, starts, viewport) {
  f <- scene$fragments; tab <- scene$source$polylines; source <- f$source_index[rows]
  lty <- style_value_3d(s, "linetype", 1)
  widths <- source
  if (all(lty %in% c("solid", "1") & !f$hidden[rows])) {
    # Consecutive fragments of one path that continue where the previous
    # one ended are drawn as one polyline, so their joint takes the line
    # join instead of two line ends.
    n <- length(rows); previous <- rows[-n]; current <- rows[-1L]
    join <- c(FALSE, f$parent_primitive_id[current] == f$parent_primitive_id[previous] &
      f$style_id[current] == f$style_id[previous] & f$opacity[current] == f$opacity[previous] &
      abs(f$path_start_mm[current] - f$path_end_mm[previous]) <= 1e-9 * pmax(1, abs(f$path_end_mm[previous])))
    path <- cumsum(!join); lead <- which(!join)
    repeated <- rep(join, counts) & sequence(counts) == 1L
    path_x <- x[!repeated]; path_y <- y[!repeated]
    path_counts <- as.vector(rowsum(counts - join, path))
    # A path whose style changes along it (a colour gradient) splits into
    # polylines that meet end to end; their butt ends meet at a hairline that
    # antialiasing paints with the background. Each end that meets an end of
    # another polyline of the run, in either direction, is drawn on by half a
    # device pixel along its path, so the two overlap there.
    ends <- cumsum(path_counts); begins <- ends - path_counts + 1L
    key <- function(i) paste(round(path_x[i] * 1e9), round(path_y[i] * 1e9))
    keys <- c(key(begins), key(ends))
    shared <- keys %in% keys[duplicated(keys)]
    k <- length(path_counts)
    if (any(shared)) {
      reach <- 0.5 * 25.4 / viewport$dpi
      extend <- function(at, from) {
        dx <- (path_x[at] - path_x[from]) * viewport$width_mm
        dy <- (path_y[at] - path_y[from]) * viewport$height_mm
        len <- sqrt(dx^2 + dy^2); ok <- len > 0
        path_x[at[ok]] <<- path_x[at[ok]] + dx[ok] / len[ok] * reach / viewport$width_mm
        path_y[at[ok]] <<- path_y[at[ok]] + dy[ok] / len[ok] * reach / viewport$height_mm
      }
      first <- which(shared[seq_len(k)]); last <- which(shared[k + seq_len(k)])
      extend(begins[first], begins[first] + 1L)
      extend(ends[last], ends[last] - 1L)
    }
    npaths <- rep.int(1L, length(lead)); widths <- source[lead]
    gp <- material_gp_3d(slice_rows_3d(s, lead), f$opacity[rows[lead]], 2L)
  } else {
    paths <- lapply(seq_along(rows), function(j) {
      i <- seq.int(starts[j], length.out = counts[j])
      pattern <- if (f$hidden[rows[j]] && tab$hidden[source[j]] == 1L) "dashed" else lty[j]
      dash_segments_3d(x[i], y[i], f$path_start_mm[rows[j]], dash_pattern_3d(pattern, tab$width_mm[source[j]]), viewport)
    })
    npaths <- vapply(paths, function(p) length(p$count), integer(1))
    path_x <- unlist(lapply(paths, `[[`, "x")); path_y <- unlist(lapply(paths, `[[`, "y"))
    path_counts <- unlist(lapply(paths, `[[`, "count"))
    gp <- material_gp_3d(slice_rows_3d(s, rep(seq_along(rows), npaths)), rep(f$opacity[rows], npaths), 2L)
  }
  gp$lty <- 1; gp$lwd <- rep(tab$width_mm[widths] * 96 / 25.4, npaths)
  gp$lineend <- c("butt", "round", "square")[tab$cap[source[1L]] + 1L]
  gp$linejoin <- c("round", "mitre", "bevel")[tab$join[source[1L]] + 1L]
  gp$linemitre <- tab$mitre_limit[source[1L]]
  if (!sum(npaths)) return(grid::nullGrob())
  grid::polylineGrob(path_x, path_y, default.units = "npc", id = rep(seq_len(sum(npaths)), path_counts), gp = gp)
}

# Masked stroke runs drawn as ordinary strokes along the visible intervals
# of their centrelines (object-space hidden-line removal, Appel 1967) instead
# of filled outlines clipped to the visible footprint. Each run draws the
# centreline inside its own footprint piece; pieces of one polyline that meet
# across the centreline end square at the same point and tile the stroke.
# Pieces that split the stroke along its length cannot be drawn as strokes,
# since each holds part of the width at its own place in the draw order. The
# polyline's visible
# footprint is the union of its pieces, and the strokes depart from it only
# where the visible centreline ends (a stroke ends square to the centreline,
# the footprint along an occluding edge) and where the footprint boundary
# comes closer to the centreline than the stroke's reach. A polyline is drawn
# as strokes when every such departure, measured as the Hausdorff distance
# between the two paints, is at most `tolerance_mm`; otherwise all its runs
# keep the clipped outline.
masked_stroke_runs_3d <- function(scene, runs, styles, viewport, geometry,
                                  tolerance_mm = min(0.1, 12.7 / viewport$dpi), centreline = FALSE) {
  f <- scene$fragments; tab <- scene$source$polylines
  n <- length(runs)
  out <- list(polylines = vector("list", n), intervals = vector("list", n), segments = logical(n), clips = vector("list", n))
  first <- vapply(runs, `[`, integer(1), 1L)
  masked <- which(f$kind[first] == 2L & f$mask_count[first] > 0L)
  masked <- masked[tab$width_mm[f$source_index[first[masked]]] > 0]
  if (!length(masked)) return(out)
  width <- viewport$width_mm; height <- viewport$height_mm
  intervals_of <- function(polyline, clip, source, pieces) grid_stroke_intervals_cpp(
    as.numeric(polyline$x) * width, as.numeric(polyline$y) * height, polyline$id,
    as.numeric(clip$x) * width, as.numeric(clip$y) * height, as.integer(clip$id),
    tab$width_mm[source], tab$cap[source], tab$join[source], tab$mitre_limit[source], pieces,
    if (centreline && !pieces) tab$width_mm[source] / 2 else 0)
  clips <- vector("list", n)
  for (run in masked) {
    g <- geometry(runs[[run]])
    rows <- g$rows
    polyline <- stroke_run_grob_3d(scene, rows, slice_rows_3d(styles, rows), g$x, g$y, g$counts, g$starts, viewport)
    out$polylines[[run]] <- polyline
    if (inherits(polyline, "null")) next
    clips[[run]] <- mask_path_3d(scene, runs[[run]])
    out$intervals[[run]] <- intervals_of(polyline, clips[[run]], f$source_index[rows[1L]], TRUE)
  }
  out$clips <- clips
  drawn <- masked[!vapply(out$polylines[masked], inherits, logical(1), "null")]
  if (!length(drawn)) return(out)
  # Runs that draw the same geometry of one polyline, in different places of
  # the draw order, are judged together on the union of their footprints.
  r <- first[drawn]
  group <- paste(f$source_index[r], f$parent_primitive_id[r], f$style_id[r], f$path_start_mm[r],
    f$path_end_mm[r], f$count[r], f$hidden[r])
  ends <- list(); worst <- list()
  for (members in split(drawn, group)) {
    source <- f$source_index[first[members[1L]]]
    ids <- lapply(seq_along(members), function(k) paste(k, clips[[members[k]]]$id))
    union <- list(x = unlist(lapply(clips[members], `[[`, "x")), y = unlist(lapply(clips[members], `[[`, "y")),
      id = match(unlist(ids), unique(unlist(ids))))
    visible <- intervals_of(out$polylines[[members[1L]]], union, source, FALSE)
    if (centreline) {
      out$intervals[[members[1L]]] <- visible
      for (run in members[-1L]) out$intervals[[run]] <- list(x = numeric(), y = numeric(), id = integer())
      out$segments[members] <- TRUE
      next
    }
    worst[[length(worst) + 1L]] <- data.frame(source = source, deviation = max(c(0, visible$lateral, visible$uncovered)))
    if (!length(visible$id)) next
    last <- cumsum(rle(visible$id)$lengths); start <- c(1L, utils::head(last, -1L) + 1L)
    ends[[length(ends) + 1L]] <- data.frame(source = source, group = members[1L],
      x = c(visible$x[start], visible$x[last]), y = c(visible$y[start], visible$y[last]),
      kind = c(visible$start_kind, visible$end_kind),
      deviation = c(visible$start_deviation, visible$end_deviation))
  }
  if (centreline) return(out)
  # A piece whose footprint boundary runs within the half width of its own
  # centreline holds part of the stroke's width only: the rest is painted by
  # another piece, at another place in the draw order.
  worst <- rbind(do.call(rbind, worst), data.frame(source = f$source_index[first[drawn]],
    deviation = vapply(out$intervals[drawn], function(i) max(c(0, i$lateral)), numeric(1))))
  if (length(ends)) {
    ends <- do.call(rbind, ends)
    # A cut end that meets an end of another drawn piece of the same polyline
    # (another geometry, or an unmasked fragment) continues the stroke.
    plain <- intersect(which(f$kind == 2L & f$mask_count == 0L & f$source_index %in% ends$source), scene$draw_order)
    at <- c(f$offset[plain], f$offset[plain] + f$count[plain] - 1L)
    others <- rbind(ends[c("source", "group", "x", "y")], data.frame(source = rep(f$source_index[plain], 2L), group = rep(0L, length(at)),
      x = scene$vertices$x_npc[at] * width, y = scene$vertices$y_npc[at] * height))
    scale <- 1e-7 * (1 + abs(ends$x) + abs(ends$y))
    continued <- vapply(seq_len(nrow(ends)), function(i) ends$kind[i] == 1L && any(others$source == ends$source[i] &
      others$group != ends$group[i] & abs(others$x - ends$x[i]) <= scale[i] & abs(others$y - ends$y[i]) <= scale[i]),
      logical(1))
    radius <- tab$width_mm[ends$source] / 2
    deviation <- ifelse(continued, ifelse(tab$cap[ends$source] == 0L, 0, radius), ends$deviation)
    worst <- rbind(worst, data.frame(source = ends$source, deviation = deviation))
  }
  worst <- tapply(worst$deviation, worst$source, max)
  out$segments[drawn] <- worst[as.character(f$source_index[first[drawn]])] <= tolerance_mm
  out
}

# Visible stroke intervals as one polyline grob, with the run's paint.
stroke_intervals_grob_3d <- function(intervals, gp, viewport) {
  if (!length(intervals$x)) return(grid::nullGrob())
  for (field in c("col", "lwd", "alpha", "fill"))
    if (length(gp[[field]]) > 1L) gp[[field]] <- gp[[field]][intervals$path]
  grid::polylineGrob(intervals$x / viewport$width_mm, intervals$y / viewport$height_mm,
    default.units = "npc", id = intervals$id, gp = gp)
}

# Within an uninterrupted block of opaque paths, equal styles share one
# paint. Later coverage is removed from intervening styles before coalescing.
compact_painted_grobs_3d <- function(grobs) {
  out <- list()
  eligible <- function(g) inherits(g, "pathgrob") && is.null(g$vp) &&
    identical(g$rule, "winding") && isTRUE(g$gp$alpha == 1) && all(is.na(g$gp$col)) &&
    is.character(g$gp$fill) && length(g$gp$fill) == 1L && !is.na(g$gp$fill) &&
    all(grid::unitType(g$x) == "npc") && all(grid::unitType(g$y) == "npc") &&
    grDevices::col2rgb(g$gp$fill, alpha = TRUE)[4L, 1L] == 255
  block <- list()
  flush <- function() {
    if (!length(block)) return()
    if (length(block) == 1L) {
      out[[length(out) + 1L]] <<- block[[1L]]
      block <<- list()
      return()
    }
    styles <- list(); key <- integer(length(block))
    for (i in seq_along(block)) {
      same <- which(vapply(styles, identical, logical(1), block[[i]]$gp))
      if (!length(same)) { styles[[length(styles) + 1L]] <- block[[i]]$gp; same <- length(styles) }
      key[i] <- same[1L]
    }
    paths <- lapply(block, function(g) list(x = as.numeric(g$x), y = as.numeric(g$y),
      id = as.integer(g$id %or3d% rep(1L, length(g$x)))))
    merged <- grid_coalesce_paths_cpp(paths, key)
    for (path in merged) if (length(path$x)) {
      g <- block[[match(path$style, key)]]
      g$x <- grid::unit(path$x, "npc"); g$y <- grid::unit(path$y, "npc")
      g$id <- path$id; g$pathId <- NULL
      out[[length(out) + 1L]] <<- g
    }
    block <<- list()
  }
  for (g in grobs) {
    if (eligible(g)) block[[length(block) + 1L]] <- g else {
      flush()
      out[[length(out) + 1L]] <- g
    }
  }
  flush()
  out
}

# Draw order with strokes moved past the opaque faces that follow them.
# Coverage removes the parts of a stroke's centreline that opaque faces hide,
# so a stroke drawn after the faces it lies on or in front of paints its full
# width along its visible centreline (object-space hidden-line removal, Appel
# 1967), and its weight no longer depends on which neighbouring face the depth
# order draws last. A stroke stays before every face that hides part of it
# within its reach (the engine's `occluders`), so where it passes behind a
# face its width ends under that face. It moves past opaque faces only, never
# past translucent faces, quadrics, markers, text or strokes that stay in
# place, and moved strokes keep their order among themselves. The footprint
# pieces of one visible centreline move together to one place no earlier than
# the last of them, or stay, and the centreline is drawn once. Moved strokes
# that meet at one place are ordered along their paths within each paint, so
# that the pieces of a polyline join. Returns the new order and the fragments
# that moved, which are drawn without masks.
postpone_strokes_3d <- function(scene, order, arrowed, region_id) {
  f <- scene$fragments; lines <- scene$source$polylines; faces <- scene$source$faces
  src <- f$source_index
  stroke <- f$kind == 2L & !arrowed
  stroke[stroke] <- lines$partition[src[stroke]] == 1L & lines$width_mm[src[stroke]] > 0 &
    lines$mask_width_mm[src[stroke]] <= lines$width_mm[src[stroke]]
  wall <- f$kind == 1L
  opaque_face <- faces$partition == 1L & faces$opacity == 1
  if (!is.null(faces$coverage_opaque)) opaque_face <- opaque_face & faces$coverage_opaque
  wall[wall] <- opaque_face[src[wall]]
  if (!any(stroke[order]) || !any(wall[order])) return(list(order = order, moved = integer()))
  centreline <- row_groups_3d(list(src, f$parent_primitive_id, f$style_id, f$path_start_mm, f$path_end_mm, f$count, f$hidden))$id
  centreline[f$mask_count == 0L] <- -which(f$mask_count == 0L)
  n <- length(order)
  position <- integer(length(f$kind)); position[order] <- seq_len(n)
  # The first position after each stroke fragment of a face that hides part of
  # it: positions sorted by primitive, then searched past the stroke's own.
  limit <- rep(n + 1L, length(f$kind))
  occ <- scene$occluders
  if (length(occ$fragment)) {
    primitive <- f$kind[order] * 1e9 + src[order]
    sorted <- order(primitive, method = "radix")
    keys <- unique(primitive[sorted])
    rank <- match(primitive[sorted], keys)
    from <- position[occ$fragment]
    wanted <- match(occ$kind * 1e9 + occ$source_index, keys)
    ok <- which(from > 0L & !is.na(wanted))
    next_at <- findInterval(wanted[ok] * (n + 1) + from[ok], rank * (n + 1) + sorted) + 1L
    hit <- next_at <= n
    hit[hit] <- rank[next_at[hit]] == wanted[ok][hit]
    at <- sorted[next_at[hit]]; fragment <- occ$fragment[ok][hit]
    latest_first <- order(-at)
    limit[fragment[latest_first]] <- at[latest_first]
  }
  cls <- ifelse(stroke[order], 2L, ifelse(wall[order], 1L, 0L))
  repeat {
    moving <- which(cls == 2L)
    if (!length(moving)) return(list(order = order, moved = integer()))
    other <- which(cls == 0L)
    stop <- pmin(c(other, n + 1L)[findInterval(moving, other) + 1L], limit[order[moving]])
    stop <- rev(cummin(rev(stop)))
    line <- centreline[order[moving]]
    place <- group_extreme_3d(stop, line)
    stay <- moving[place <= group_extreme_3d(moving, line, maximum = TRUE)]
    if (!length(stay)) break
    cls[stay] <- 0L
  }
  rows <- order[moving]
  at <- seq_len(n) + 0; at[moving] <- place - 0.5
  ranked <- order(place, moving)
  paint <- row_groups_3d(list(place, f$style_id[rows], f$opacity[rows], f$hidden[rows], region_id[rows]))$id[ranked]
  run <- integer(length(moving))
  run[ranked] <- cumsum(c(TRUE, paint[-1L] != paint[-length(paint)]))
  run_at <- path_source <- path_parent <- integer(n); path_start <- numeric(n)
  run_at[moving] <- run; path_source[moving] <- src[rows]
  path_parent[moving] <- f$parent_primitive_id[rows]; path_start[moving] <- f$path_start_mm[rows]
  keep <- rep(TRUE, n)
  keep[moving] <- !duplicated(centreline[rows])
  new <- order(at, run_at, path_source, path_parent, path_start, seq_len(n))
  new <- new[keep[new]]
  list(order = order[new], moved = rows[keep[moving]])
}

# `regions`: optional list(id, grobs). Fragment i is clipped to grobs[[id[i]]]
# when id[i] > 0.
render_scene_grid <- function(scene, viewport, light = NULL, regions = NULL, strokes_only = FALSE) {
  if (strokes_only && !isTRUE(scene$plotter_visible) && length(scene$source$faces$primitive_id)) {
    packet <- scene$source
    packet$styles <- scene$styles; packet$materials <- scene$materials
    scene <- compile_plotter_scene_3d(packet, scene$camera_input, viewport)
  }
  f <- scene$fragments; order <- scene$draw_order
  styles <- scene$styles[match(f$style_id, scene$styles$style_id), , drop = FALSE]
  if (is.null(styles$colour)) styles$colour <- rep(NA_character_, nrow(styles))
  anchors <- if (is.null(styles$.anchor)) rep(FALSE, nrow(styles)) else !is.na(styles$.anchor) & styles$.anchor
  order <- order[!anchors[order]]
  caps <- grid_capabilities_3d()
  lines <- which(f$kind == 2L)
  arrowed <- logical(length(f$kind))
  if (!length(order)) return(grid::gTree(children = grid::gList(), fragment_runs = list(), capabilities = caps))
  # Properties that grid cannot vectorise terminate a compatible run.
  key <- as.character(f$kind)
  if (length(lines)) {
    source <- f$source_index[lines]; tab <- scene$source$polylines
    arrows <- style_value_3d(scene$styles, "arrow", list(NULL))
    arrow_key <- vapply(arrows, function(arrow) {
      if (is.null(arrow)) "" else paste(c(arrow$angle, as.character(arrow$length), arrow$type), collapse = ",")
    }, character(1))
    key[lines] <- paste(key[lines], tab$cap[source], tab$join[source], tab$mitre_limit[source],
      f$arrow_start[lines], f$arrow_end[lines], arrow_key[match(f$style_id[lines], scene$styles$style_id)], sep = ":")
    lty <- style_value_3d(styles, "linetype", 1)
    key[lines] <- paste(key[lines], lty[lines] %in% c("solid", "1") & !f$hidden[lines], sep = ":")
    arrowed <- !vapply(arrows, is.null, logical(1))[match(f$style_id, scene$styles$style_id)]
    if (strokes_only) key[lines] <- paste(key[lines], source, sep = ":source:")
  }
  region_id <- if (is.null(regions)) integer(length(key)) else regions$id
  if (!strokes_only && isTRUE(scene$capabilities$centreline_strokes)) {
    late <- postpone_strokes_3d(scene, order, arrowed, region_id)
    order <- late$order
    f$mask_count[late$moved] <- 0L
    scene$fragments$mask_count <- f$mask_count
  }
  text <- which(f$kind == 4L)
  key[text] <- paste(key[text], scene$source$text$angle[f$source_index[text]], sep = ":")
  quadric <- which(f$kind == 5L)
  quadric_info <- NULL
  if (length(quadric)) {
    quadric_info <- quadric_fragment_info_3d(scene, quadric)
    key[quadric] <- paste(key[quadric], f$source_index[quadric], quadric_info$part[quadric], quadric_info$back[quadric], sep = ":")
  }
  # Adjacent pieces of one glyph share one paint operation over their disjoint masks.
  masked <- which(f$mask_count > 0L)
  key[masked] <- paste0(key[masked], ":mask:", f$mask_offset[masked], ":", f$mask_count[masked])
  glyphs <- which(f$mask_count > 0L & f$kind %in% 2:4)
  key[glyphs] <- paste(f$kind[glyphs], "glyph", f$parent_primitive_id[glyphs], f$style_id[glyphs], f$source_index[glyphs], sep = ":")
  masked_lines <- intersect(glyphs, lines)
  key[masked_lines] <- paste(key[masked_lines], f$path_start_mm[masked_lines], f$path_end_mm[masked_lines], f$count[masked_lines], f$hidden[masked_lines], sep = ":")
  face <- f$kind == 1L
  if (!is.null(styles$hatch_angle)) {
    hatch <- intersect(names(styles), c("hatch_angle", "hatch_spacing", "hatch_cross", "hatch_tone",
      "hatch_colour", "hatch_linewidth", "hatch_alpha"))
    key[face] <- paste(key[face], do.call(paste, c(styles[face, hatch, drop = FALSE], sep = ":")), sep = ":")
  }
  sheet_style <- style_value_3d(styles, "alpha_mode", "face") == "surface"
  attributes <- scene_linear_attributes_3d(scene)
  smooth <- smooth_fragments_3d(scene, attributes, styles, light)
  textures <- panel_textures_3d(styles)
  uv <- scene_vertex_attributes_3d(scene, c("u", "v"))
  textured <- face & textures$index > 0L & !is.null(uv) & ncol(uv %or3d% matrix(0, 0, 0)) == 2L
  smooth <- smooth & !textured
  face_rows <- which(face)
  own_fill <- own_sheet <- rep(NA, length(f$kind))
  own_fill[face_rows] <- fragment_face_fill_3d(scene, face_rows)
  own_sheet[face_rows] <- face_sheets_3d(scene$source$faces, f$source_index[face_rows])
  # Translucent seam groups paint from flat compound paths only.
  seam <- face & (f$layer_id > 0L | sheet_style) & f$mask_count == 0L & is.na(styles$colour) & !is.na(own_fill) &
    !(smooth & f$opacity < 1) & !textured
  surface <- seam & surface_sheets_3d(styles, own_fill, own_sheet, f$layer_id, f$opacity) > 0L
  smooth_run <- seam & smooth & f$opacity >= 1 & smooth_vector_mode_3d() == "auto"
  smooth_layer <- ifelse(smooth_run, f$layer_id, NA_integer_)
  image_run <- smooth_run & (duplicated(smooth_layer) | duplicated(smooth_layer, fromLast = TRUE))
  key[face] <- paste(key[face], seam[face], ifelse(seam[face],
    paste(ifelse(smooth_run[face], "smooth", f$layer_id[face]),
      ifelse(surface[face], "surface", ifelse(smooth_run[face], "smooth", f$seam_group[face])),
      f$opacity[face]), 0L), sep = ":")
  key[textured] <- paste(key[textured], "texture", textures$index[textured], sep = ":")
  key <- paste(key, region_id, sep = ":region:")
  # Adjacent footprint pieces of the same stroke carry disjoint paint, so
  # visible and hidden pieces can each share a compound footprint.
  block <- paste(f$kind, f$source_index, f$style_id, f$opacity, f$path_start_mm,
    f$path_end_mm, f$count, region_id, f$mask_count > 0L)
  blocks <- cumsum(c(TRUE, block[order][-1L] != head(block[order], -1L)))
  order <- unlist(lapply(split(order, blocks), function(rows) {
    if (f$kind[rows[1L]] == 2L && f$mask_count[rows[1L]] > 0L)
      rows[order(f$hidden[rows])] else rows
  }), use.names = FALSE)
  run_id <- cumsum(c(TRUE, key[order][-1L] != head(key[order], -1L)))
  runs <- unname(split(order, run_id))
  path_cache <- new.env(parent = emptyenv())
  face_fill <- character(length(f$kind))
  if (length(face_rows)) face_fill[face_rows] <- face_fill_3d(scene, face_rows, styles, light, own_fill[face_rows])
  varied <- logical(length(f$kind))
  for (rows in split(which(seam), f$layer_id[seam]))
    varied[rows] <- length(unique(face_fill[rows])) > 1L
  underlay_key <- ifelse(seam & f$layer_id > 0L, -f$layer_id, f$kind * 1e9 + f$parent_primitive_id)
  underlay <- split_underlays_3d(f, runs, (f$kind == 5L & f$opacity >= 1) | (seam & (smooth | varied) & !surface & f$opacity >= 1), underlay_key)
  geometry <- function(masks) {
    rows <- if (f$kind[masks[1L]] %in% 2:4 && f$mask_count[masks[1L]] > 0L) masks[1L] else masks
    counts <- f$count[rows]
    indices <- rep(f$offset[rows], counts) + sequence(counts) - 1L
    list(rows = rows, counts = counts, starts = cumsum(c(1L, head(counts, -1L))),
         x = scene$vertices$x_npc[indices], y = scene$vertices$y_npc[indices])
  }
  strokes <- masked_stroke_runs_3d(scene, runs, styles, viewport, geometry, centreline = strokes_only)
  grobs <- lapply(seq_along(runs), function(run) {
    masks <- runs[[run]]
    rows <- masks
    kind <- f$kind[rows[1L]]
    clip <- NULL
    if (kind != 5L) {
      run_geometry <- geometry(masks)
      rows <- run_geometry$rows; counts <- run_geometry$counts; starts <- run_geometry$starts
      x <- run_geometry$x; y <- run_geometry$y
      s <- slice_rows_3d(styles, rows)
      gp <- material_gp_3d(s, f$opacity[rows], kind)
      if (f$mask_count[rows[1L]] > 0L) clip <- strokes$clips[[run]] %or3d% mask_path_3d(scene, masks)
      if (kind == 4L) clip <- NULL
    }
    if (strokes_only && kind %in% c(1L, 3L, 5L)) {
      g <- grid::nullGrob()
      clip <- NULL
    } else if (kind == 5L) {
      g <- quadric_run_grob_3d(scene, rows, quadric_info, styles, light, viewport, c(rows, underlay[[run]]))
      clip <- NULL
    } else if (kind == 1L && textured[rows[1L]]) {
      g <- texture_lighting_grob_3d(scene, rows, viewport, light, paste0("scene-run-", run))
      if (any(!is.na(s$colour))) {
        outline <- material_gp_3d(s, f$opacity[rows], 1L); outline$fill <- NA
        id <- rep(seq_along(counts), counts)
        g <- grid::grobTree(g, grid::polygonGrob(x, y, id = id, gp = outline))
      }
      if (!is.null(clip) && !isFALSE(caps$large_definitions)) {
        clip$gp <- grid::gpar(fill = "white", col = NA, alpha = 1)
        g <- grid::grobTree(g, vp = grid::viewport(mask = grid::as.mask(clip, type = caps$mask_type %or3d% "alpha")))
        clip <- NULL
      }
    } else if (kind == 1L) {
      later <- underlay[[run]]
      fill <- face_fill[rows]
      gp$fill <- fill
      id <- rep(seq_along(counts), counts)
      if (any(smooth[rows])) {
        vertex <- fragment_vertex_linear_3d(scene, rows, s, attributes, light)
        x_mm <- x * viewport$width_mm; y_mm <- y * viewport$height_mm
        bordered <- any(!is.na(s$colour))
        if (any(image_run[rows]) || smooth_image_needed_3d(x_mm, y_mm, id, vertex$linear, caps$gradients)) {
          outer <- if (!is.null(clip)) clip else if (region_id[rows[1L]] > 0L) regions$grobs[[region_id[rows[1L]]]]
          if (!bordered && length(later)) {
            paint_rows <- c(later, rows)
            paint_geometry <- geometry(paint_rows)
            paint_vertex <- fragment_vertex_linear_3d(scene, paint_rows, slice_rows_3d(styles, paint_rows), attributes, light)
            g <- smooth_image_faces_3d(paint_geometry$x, paint_geometry$y,
              rep(seq_along(paint_rows), paint_geometry$counts), paint_vertex, f$opacity[paint_rows], viewport, outer, caps)
            later <- integer()
          } else {
            image <- function(k) smooth_image_faces_3d(x, y, id, vertex, f$opacity[rows], viewport, outer, caps, k)
            g <- if (bordered) bordered_smooth_faces_3d(x, y, id, s, f$opacity[rows], image) else image(seq_along(rows))
          }
        } else {
          painted <- smooth_face_paint_3d(x_mm, y_mm, id, vertex$linear, caps$gradients, pixel_mm = 25.4 / viewport$dpi)
          g <- if (bordered) bordered_smooth_faces_3d(x, y, id, s, f$opacity[rows],
              function(k) smooth_face_grob_3d(painted_face_3d(painted, k), s, f$opacity[rows], viewport, FALSE, caps)) else
            smooth_face_grob_3d(painted, s, f$opacity[rows], viewport, all(seam[rows]), caps)
        }
      } else g <- if (all(surface[rows])) translucent_sheets_3d(x, y, id, fill, f$seam_group[rows],
          own_sheet[rows], f$opacity[rows[1L]], caps) else
        if (all(seam[rows])) seam_group_grob_3d(x, y, id, fill, gp, f$opacity[rows[1L]], caps) else
          grid::polygonGrob(x, y, id = id, gp = gp)
      hatched <- hatch_face_grob_3d(scene, rows, styles, light, x, y, id)
      if (!is.null(hatched)) g <- grid::grobTree(g, hatched)
      if (length(later)) {
        paint_rows <- c(rows, later)
        n <- f$count[paint_rows]
        at <- rep(f$offset[paint_rows], n) + sequence(n) - 1L
        paths <- seam_underlay_3d(scene$vertices$x_npc[at], scene$vertices$y_npc[at],
          rep(seq_along(paint_rows), n), face_fill[paint_rows])
        g <- grid::grobTree(children = do.call(grid::gList, c(as.list(paths), list(g))))
      }
    } else if (kind == 2L) {
      tab <- scene$source$polylines; source <- f$source_index[rows]
      g <- if (is.null(strokes$polylines[[run]])) stroke_run_grob_3d(scene, rows, s, x, y, counts, starts, viewport) else
        strokes$polylines[[run]]
      gp <- g$gp
      # A path with a cut end is drawn as its outline, cut along the edge it
      # ends on.
      cuts <- stroke_cuts_3d(scene, source, g, viewport)
      if (!is.null(cuts) && !strokes_only && tab$width_mm[source[1L]] > 0) {
        if (is.null(clip)) clip <- grid::pathGrob(c(-1, 2, 2, -1), c(-1, -1, 2, 2), id = rep(1L, 4L))
        strokes$segments[run] <- FALSE
      } else cuts <- NULL
      if (!is.null(clip) && isTRUE(strokes$segments[run])) {
        g <- stroke_intervals_grob_3d(strokes$intervals[[run]], gp, viewport)
        clip <- NULL
      }
      if (!is.null(clip) && (inherits(g, "null") || tab$width_mm[source[1L]] > 0)) {
        if (inherits(g, "null")) clip <- NULL else {
          painted <- clipped_path_grob_3d(as.numeric(g$x), as.numeric(g$y), g$id %or3d% rep(1L, length(g$x)),
            clip, viewport, gp, tab$width_mm[source[1L]], tab$cap[source[1L]],
            tab$join[source[1L]], tab$mitre_limit[source[1L]], if (is.null(cuts)) path_cache, key[rows[1L]], cuts = cuts)
          if (!is.null(painted)) { g <- painted; clip <- NULL } else if (!is.null(caps$mask_type) && !isFALSE(caps$large_definitions)) {
            clip$gp <- grid::gpar(fill = "white", col = NA, alpha = 1)
            g <- grid::grobTree(g, vp = grid::viewport(mask = grid::as.mask(clip, type = caps$mask_type)))
            clip <- NULL
          }
        }
      }
      heads <- if (any(arrowed[masks])) arrow_heads_3d(scene, masks, slice_rows_3d(styles, masks), viewport, strokes_only) else grid::nullGrob()
      if (!inherits(heads, "null")) {
        if (!is.null(clip)) { g <- clip_grob_3d(g, clip, caps = caps); clip <- NULL }
        g <- grid::grobTree(g, heads)
      }
    } else if (kind == 3L) {
      g <- grid::pointsGrob(x, y, default.units = "npc", pch = style_value_3d(s, "shape", 19), gp = gp)
      if (!is.null(clip)) {
        marker <- masked_marker_grob_3d(s, x, y, clip, viewport, gp, path_cache, key[rows[1L]])
        if (!is.null(marker)) { g <- marker; clip <- NULL }
      }
    } else {
      tab <- scene$source$text; source <- f$source_index[rows]
      g <- text_grob_3d(s, x, y, tab$hjust[source], tab$vjust[source], tab$angle[source[1L]], f$opacity[rows])
    }
    region <- if (region_id[rows[1L]] > 0L) regions$grobs[[region_id[rows[1L]]]] else NULL
    g <- clip_grob_3d(g, clip, region, caps)
    g$name <- paste0("scene-run-", run)
    g
  })
  if (strokes_only) return(plotter_strokes_grob_3d(grobs, runs, scene, viewport))
  grobs <- compact_painted_grobs_3d(grobs)
  if (caps$clipping_paths) grobs <- c(grobs, see_through_windows_3d(scene, viewport, light))
  grid::gTree(children = do.call(grid::gList, grobs), fragment_runs = runs, capabilities = caps, name = "scene-vector-3d")
}

# Opacity of the faces in front of a see-through label, within its window.
see_through_opacity_3d <- 0.3

# Windows of see-through labels whose anchor faces hide: the scene drawn
# again, clipped to the label's box widened by 1.5 mm, with the faces in front
# of the anchor (the label's occluders) at a third of their opacity, so the
# label and what lies behind it read through them. The label, drawn last in
# the scene, ends each window.
see_through_windows_3d <- function(scene, viewport, light) {
  f <- scene$fragments; occ <- scene$occluders
  labels <- which(f$kind == 4L & f$hidden)
  if (!length(labels) || !length(occ$fragment)) return(list())
  tab <- scene$source$text
  windows <- lapply(labels, function(i) {
    mine <- occ$fragment == i
    if (!any(mine)) return(NULL)
    front <- (f$kind == 1L & f$source_index %in% occ$source_index[mine & occ$kind == 1L]) |
      (f$kind == 5L & f$source_index %in% occ$source_index[mine & occ$kind == 5L])
    faded <- scene
    faded$fragments$opacity[front] <- faded$fragments$opacity[front] * see_through_opacity_3d
    faded$fragments$hidden[i] <- FALSE
    others <- which(f$kind == 4L & seq_along(f$kind) != i & f$hidden)
    faded$draw_order <- faded$draw_order[!faded$draw_order %in% others]
    source <- f$source_index[i]
    v <- f$offset[i]
    box <- see_through_box_3d(scene$vertices$x_npc[v], scene$vertices$y_npc[v], tab$width_mm[source],
      tab$height_mm[source], tab$hjust[source], tab$vjust[source], tab$angle[source], viewport, pad = 1.5)
    inner <- render_scene_grid(faded, viewport, light)
    grid::gTree(children = grid::gList(inner), vp = grid::viewport(clip = box), name = paste0("see-through-", i))
  })
  Filter(Negate(is.null), windows)
}

# The box of a text label of width w and height h mm, justified at its anchor
# (x, y in npc) and turned by `angle` degrees, widened by `pad` mm, as a
# polygon in npc.
see_through_box_3d <- function(x, y, w, h, hjust, vjust, angle, viewport, pad = 0) {
  u <- c(-hjust * w - pad, (1 - hjust) * w + pad); v <- c(-vjust * h - pad, (1 - vjust) * h + pad)
  corners <- cbind(u[c(1L, 2L, 2L, 1L)], v[c(1L, 1L, 2L, 2L)])
  a <- angle * pi / 180
  turned <- cbind(corners[, 1L] * cos(a) - corners[, 2L] * sin(a), corners[, 1L] * sin(a) + corners[, 2L] * cos(a))
  grid::polygonGrob(x + turned[, 1L] / viewport$width_mm, y + turned[, 2L] / viewport$height_mm)
}
