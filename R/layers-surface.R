#' Triangulated surfaces in three dimensions
#'
#' Grid surfaces estimate vertex normals from height differences along each
#' axis and split each cell along the diagonal from its corner at the larger x
#' and smaller y to the corner at the smaller x and larger y, as rgl does. With `shading = "flat"` lighting uses the normalised mean of each
#' face's vertex normals and a numeric fill is averaged over each face. With
#' `shading = "smooth"` the vertex normals are interpolated across each face
#' (Phong 1975) and a fill that varies between vertices, numeric or given as
#' colours such as `fill = I(hex)`, is interpolated in linear light (Gouraud
#' 1971), as MATLAB's `lighting gouraud` with `FaceColor = "interp"` and rgl's
#' `smooth` material. A discrete fill splits the rows into groups, so
#' `group = 1` keeps one surface.
#' Binned fill and colour scales split faces at the scalar iso-lines, using
#' linear interpolation of the mapped variable between vertices. Scale
#' transformations place the breaks in the variable's original units.
#' Each piece has one band colour, with normals interpolated across its edges.
#' A grid surface trains a continuous fill scale on the values at its grid
#' points, so the scale reaches the extremes of the data under flat shading
#' too; a Delaunay surface with `shading = "flat"` trains it on the face
#' means.
#' @section Computed variables:
#' \describe{
#'   \item{z_mean}{Mean transformed height of each triangle. A Delaunay
#'     surface returns one row per triangle corner, with `.face`, `.corner`
#'     and `z_mean`. A grid surface returns one row per grid point used by a
#'     triangle, with the vertex normals `nx`, `ny` and `nz`; it computes
#'     `z_mean` and turns into corner rows only when a mapping refers to it,
#'     such as `fill = after_stat(z_mean)`.}
#' }
#' @param mapping,data,stat,position,...,na.rm,show.legend,inherit.aes Standard ggplot2 layer arguments.
#' @param method `"grid"` connectivity or `"delaunay"` triangulation.
#' @param max_edge One positive number, allowing `Inf` (default), for the
#'   maximum triangle edge length in transformed x/y units.
#' @param shade Whether to apply lighting.
#' @param wireframe Whether to draw the cell edges (the grid lines of a grid
#'   surface, the triangle edges of a Delaunay surface) without the faces. A
#'   `colour` strokes the same edges over the faces.
#' @param hidden Hidden stroke policy.
#' @param outline Feature lines from [outline_3d()]; NULL takes
#'   `coord_3d(outline = )`, FALSE draws none.
#' @param edges Mesh lines from [edges_3d()] drawn over the faces; NULL takes
#'   `coord_3d(edges = )`, FALSE draws none.
#' @param material Surface material from [material_3d()]: ambient, diffuse
#'   and specular strengths, shininess, an optional back-side colour and an
#'   illustrative style (toon, Gooch, normal colours). NULL reflects ambient
#'   and diffuse light fully, with no highlight.
#' @param hatch Hatching from [hatch_3d()], or NULL for none.
#' @param shading `"flat"` lights and fills each face uniformly; `"smooth"`
#'   interpolates vertex normals and vertex fills across faces. The raster
#'   backend and the [view_3d()] viewer interpolate per sample, perspective
#'   correctly. The vector backend draws an isolated triangle whose colour
#'   varies along one direction as one linear gradient, with stops that follow the sRGB
#'   curve within the option `ggplot3d.shading_tolerance` (default 2 / 255 in
#'   encoded sRGB), and a triangle whose colour stays within that tolerance as
#'   one flat polygon. Adjacent smooth triangles and triangles whose colour
#'   varies in two directions are drawn as one image per drawing-order run,
#'   with per-sample lighting, clipped to the faces' union. The image uses
#'   sixteen samples per pixel, at the device resolution
#'   and at least `options(ggplot3d.smooth_dpi)` (default 150) dots per inch.
#'   `options(ggplot3d.smooth_vector = "subdivide")` splits such triangles
#'   into flat overlapping pieces instead, at most four times (256 pieces per
#'   triangle) and not into pieces narrower than a device pixel, so large
#'   faces with distant colours show steps. The layers that draw surfaces
#'   ([stat_isosurface_3d()], [geom_mesh_3d()] and others) accept it too.
#' @param texture An image draped over the faces: a [texture_3d()] object or
#'   anything it accepts. Texture coordinates come from the `u` and `v`
#'   aesthetics when mapped, and otherwise from x and y, spread over the
#'   texture's extent (default the range of the layer). [stat_parametric_3d()]
#'   surfaces use their parameters and rgl meshes their `texcoords`, whose
#'   `texture` file is read when this is `NULL`. Each face shows the image
#'   over its fill; `fill = NA` shows the image alone. The layers that draw
#'   surfaces accept it too.
#' @param alpha_mode How a translucent surface composites.
#'   `"face"` blends every face over what lies behind it, so a surface seen
#'   through itself darkens where it folds over. `"surface"` paints each sheet
#'   (a connected set of faces sharing vertices, such as one isosurface level)
#'   as one translucent film: other sheets show through it, its own pieces
#'   behind its nearer pieces do not. A sheet of several fill colours needs a
#'   device with Porter-Duff groups and alpha masks (ragg, cairo_pdf, svg);
#'   other devices, pdf() among them, paint it as `"face"`. The raster and
#'   hybrid backends keep, per sample, the nearest piece of each sheet and
#'   composite the sheets in depth order, with any fill colours; so does the
#'   [view_3d()] viewer. The layers
#'   that draw surfaces ([stat_isosurface_3d()], [stat_parametric_3d()],
#'   [geom_mesh_3d()] and others) accept it too.
#' @return A ggplot2 layer.
#' @examples
#' d <- expand.grid(x = seq(-1, 1, length.out = 6),
#'                  y = seq(-1, 1, length.out = 6))
#' d$z <- with(d, x^2 + y^2)
#' p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z))
#' p + geom_surface_3d(fill = "steelblue") + coord_3d()
#' p + stat_surface_3d() + coord_3d()
#' p + geom_surface_3d(ggplot2::aes(fill = z), shading = "smooth") + coord_3d()
#' @export
geom_surface_3d <- function(mapping = NULL, data = NULL, stat = StatSurface3D,
                             position = "identity", ..., method = "grid", max_edge = Inf,
                             shade = TRUE, wireframe = FALSE, hidden = "hide", outline = NULL, edges = NULL,
                             alpha_mode = "face", shading = "flat", material = NULL, hatch = NULL,
                             texture = NULL, na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  make_layer_3d(GeomSurface3D, mapping, data, stat, position,
    c(list(method = method, max_edge = max_edge, shade = shade, wireframe = wireframe,
           hidden = hidden, outline = outline, edges = edges, alpha_mode = check_choice_3d(alpha_mode, c("face", "surface"), "alpha_mode"),
           shading = check_choice_3d(shading, c("flat", "smooth"), "shading"), material = material_argument_3d(material), hatch = hatch_argument_3d(hatch),
           texture = texture_argument_3d(texture), na.rm = na.rm), list(...)),
    material_legend_3d(material, show.legend), inherit.aes)
}

#' @rdname geom_surface_3d
#' @param geom Geom prototype used to draw the computed triangles.
#' @export
stat_surface_3d <- function(mapping = NULL, data = NULL, geom = GeomSurface3D,
                             position = "identity", ..., method = "grid", max_edge = Inf,
                             na.rm = FALSE, show.legend = NA, inherit.aes = TRUE) {
  make_layer_3d(geom, mapping, data, StatSurface3D, position,
    c(list(method = method, max_edge = max_edge, na.rm = na.rm), list(...)), show.legend, inherit.aes)
}

surface_lattice_3d <- function(data) {
  axis <- function(x) {
    codes <- value_codes_cpp(as.double(x))
    match(codes$values, sort(codes$values))[codes$index]
  }
  list(i = axis(data$x), j = axis(data$y))
}

# Two triangles per grid cell whose four corners have finite z, cells in order
# of i, then j; a later row at a grid position replaces an earlier one.
lattice_triangles_3d <- function(lattice, z) {
  lattice_triangles_cpp(as.integer(lattice$i), as.integer(lattice$j), as.double(z))
}

surface_triangles_3d <- function(data, method, max_edge, lattice = surface_lattice_3d(data)) {
  check_lattice_unique_3d(lattice)
  if (method == "grid") {
    triangles <- lattice_triangles_3d(lattice, data$z)
  } else {
    good <- which(is.finite(data$z))
    triangles <- matrix(good[delaunay_triangles_3d(as.matrix(data[good, c("x", "y")]))], ncol = 3L)
  }
  if (is.finite(max_edge) && nrow(triangles)) {
    next_corner <- triangles[, c(2L, 3L, 1L), drop = FALSE]
    lengths <- sqrt((data$x[triangles] - data$x[next_corner])^2 +
                      (data$y[triangles] - data$y[next_corner])^2)
    triangles <- triangles[rowSums(matrix(lengths <= max_edge, ncol = 3L)) == 3L, , drop = FALSE]
  }
  triangles
}

# Faces of surface vertex rows: each row is the first corner of at most two
# triangles, given by their ids (numbered per group, in drawing order) and the
# .vertex ids of their second and third corners.
surface_face_columns_3d <- c(".face1", ".face1_2", ".face1_3", ".face2", ".face2_2", ".face2_3")

surface_vertex_rows_3d <- function(data) !is.null(data[[".face1"]])

check_lattice_unique_3d <- function(lattice) {
  tryCatch(lattice_check_unique_cpp(as.integer(lattice$i), as.integer(lattice$j)),
    error = function(e) stop(conditionMessage(e), call. = FALSE))
}

# One row per grid point used by a grid triangle with no edge longer than
# max_edge, in grid order (x, then y), with .vertex ids numbered from 1 per
# group in that order and the face columns above, so that ids do not depend
# on the order of the input rows. Normals come from the whole grid, so points
# next to a missing height keep their normals.
surface_vertex_table_3d <- function(data, lattice, max_edge) {
  grid <- tryCatch(surface_vertex_grid_cpp(as.integer(lattice$i), as.integer(lattice$j),
      as.double(data$x), as.double(data$y), as.double(data$z), as.double(max_edge)),
    error = function(e) stop(conditionMessage(e), call. = FALSE))
  used <- grid$rows
  if (!length(used)) return(data.frame())
  out <- lapply(data, `[`, used)
  out[c("nx", "ny", "nz")] <- grid$normals
  out <- lattice_columns_3d(out, lattice$i[used] - 1L, lattice$j[used] - 1L)
  out$.vertex <- seq_along(used)
  out[surface_face_columns_3d] <- grid$faces
  structure(out, class = "data.frame", row.names = .set_row_names(length(used)))
}

# Triangles of surface vertex rows as rows of `data`, three per face, ordered
# by panel and group as the rows are and by face id within a group, with the
# face ids and the block (panel and group, numbered from 1) of each row.
surface_vertex_faces_3d <- function(data) {
  n <- nrow(data)
  panel <- as.integer(data$PANEL %or3d% rep(1L, n))
  group <- data$group %or3d% rep(1L, n)
  groups <- unique(group)
  pair <- (panel - 1) * length(groups) + match(group, groups)
  block <- match(pair, unique(pair))
  out <- tryCatch(surface_vertex_faces_cpp(block, as.integer(data[[".vertex"]]),
      lapply(data[surface_face_columns_3d], as.integer)),
    error = function(e) stop(conditionMessage(e), call. = FALSE))
  out$block <- block
  out
}

# One row per triangle corner, the layout of the other surface stats: .face
# and .corner keys, the face-mean height z_mean and, under flat shading, a
# numeric fill averaged over each face.
surface_corner_table_3d <- function(data, triangles, face, shading) {
  rows <- as.vector(t(triangles))
  out <- lapply(data, `[`, rows)
  out <- structure(out, class = "data.frame", row.names = .set_row_names(length(rows)))
  out$.face <- rep(face, each = 3L)
  out$.corner <- rep.int(1:3, nrow(triangles))
  out$z_mean <- rep(face_means_3d(data$z, triangles), each = 3L)
  face_fill_samples_3d(out, out$.face, shading,
    rep(face_means_3d(data$fill, triangles), each = 3L))
}

# Grid surfaces leave the stat as vertex rows. corner_rows() turns them into
# corner rows for a geom whose emitter reads corners, and for mappings that
# refer to a per-face variable (face_variables) after the stat.
StatSurface3D <- ggplot2::ggproto("StatSurface3D", ggplot2::Stat,
  required_aes = c("x", "y"),
  optional_aes = c("z", "fill", "u", "v"),
  extra_params = c("na.rm", "method", "max_edge"),
  face_variables = "z_mean",
  is_vertex_rows = function(data) surface_vertex_rows_3d(data),
  corner_rows = function(data, params) {
    faces <- surface_vertex_faces_3d(data)
    data <- data[setdiff(names(data), c(".vertex", surface_face_columns_3d))]
    surface_corner_table_3d(data, faces$faces, faces$id, params$shading %or3d% "flat")
  },
  setup_params = function(data, params) {
    if (is.null(data$z)) stop("A surface requires a z aesthetic.", call. = FALSE)
    params$method <- check_choice_3d(params$method %or3d% "grid", c("grid", "delaunay"), "method")
    params$max_edge <- check_positive_3d(params$max_edge %or3d% Inf, "max_edge", infinite = TRUE)
    params
  },
  # The output of a group keeps every input column, so for a single group
  # ggplot2's per-group recycling of constant columns has nothing to add.
  compute_panel = function(self, data, scales, ...) {
    if (length(unique(data$group)) != 1L) return(ggplot2::ggproto_parent(ggplot2::Stat, self)$compute_panel(data, scales, ...))
    out <- self$compute_group(data, scales, ...)
    if (!nrow(out)) return(ggplot2::ggproto_parent(ggplot2::Stat, self)$compute_panel(data, scales, ...))
    out
  },
  compute_group = function(data, scales, method = "grid", max_edge = Inf, shading = "flat") {
    if (any(vapply(scales[c("x", "y", "z")], function(s) s$is_discrete(), logical(1)))) stop("Surfaces require continuous x/y/z scales.", call. = FALSE)
    lattice <- surface_lattice_3d(data)
    if (method == "grid") return(surface_vertex_table_3d(data, lattice, max_edge))
    triangles <- surface_triangles_3d(data, method, max_edge, lattice)
    if (!length(triangles)) return(data.frame())
    surface_corner_table_3d(data, triangles, seq_len(nrow(triangles)), shading)
  }
)

GeomSurface3D <- ggplot2::ggproto("GeomSurface3D", ggplot2::GeomPolygon,
  required_aes = c("x", "y", "z"),
  optional_aes = c(".face", ".corner", "nx", "ny", "nz", "u", "v", ".texture_u", ".texture_v"),
  default_aes = ggplot2::aes(colour = NA, fill = "grey70", linewidth = 0.3, linetype = 1, alpha = NA)
)

# Faces of surface vertex rows, or of corner rows keyed by .face and .corner.
# Faces with a corner at a missing position are dropped. Under flat shading a
# numeric fill of vertex rows (.fill_value, kept through scale mapping) is
# averaged over each face and mapped through the fill scale, unless a binned
# or stepped fill scale splits the faces at its breaks; a stroked edge takes
# the fill of the first face that has it, so that it shares that face's style.
emit_surface_3d <- function(data, params, panel_params) {
  valid <- valid_rows_3d(data, params)
  vertex_rows <- surface_vertex_rows_3d(data)
  if (vertex_rows) {
    vertex_faces <- surface_vertex_faces_3d(data)
    faces <- vertex_faces$faces
    if (!all(valid)) faces <- faces[rowSums(matrix(valid[faces], ncol = 3L)) == 3L, , drop = FALSE]
  } else faces <- surface_corner_faces_3d(data, valid)
  fill <- NULL
  value <- data$.fill_value %or3d% if (is.numeric(data$fill)) data$fill
  banded <- "fill" %in% names(params$.band_scales) && ".band_fill" %in% names(data)
  if (vertex_rows && !identical(params$shading, "smooth") && !is.null(value) && !banded) {
    average <- face_means_3d(value, faces)
    scale <- params$.key_context$fill_scale
    fill <- if (is.null(scale)) average else colour_scale_map_3d(scale, average)
  }
  check_face_materials_3d(data, as.vector(t(faces)), rep(seq_len(nrow(faces)), each = 3L), params, "Surface",
    if (!is.null(fill)) "fill" else character())
  edges <- matrix(integer(), ncol = 2L)
  if (isTRUE(params$wireframe) || any(!is.na(data$colour))) edges <- surface_edges_3d(data, faces)
  if (vertex_rows && all(valid) && !nrow(edges) && surface_lattice_ready_3d(data, params)) {
    packet <- surface_lattice_packet_3d(data, faces, vertex_faces$block, fill, params, panel_params)
    if (!is.null(packet)) return(packet)
  }
  edge_fill <- if (!is.null(fill)) fill[attr(edges, "face")]
  surface_strokes_3d(packet_from_faces_edges_3d(data, faces, edges, params, panel_params, fill, edge_fill), data, faces, params, panel_params)
}

# Whether the faces of surface vertex rows can travel as lattices: flat faces
# with nothing that rebuilds them from rows (texture, bands, a coordinate
# space, projection, surface sheets) or adds strokes to them.
surface_lattice_ready_3d <- function(data, params) {
  all(c(".lattice_i", ".lattice_j") %in% names(data)) && !isTRUE(params$wireframe) &&
    !identical(params$shading, "smooth") && !identical(params$alpha_mode, "surface") &&
    is.null(params$texture) && !length(params$.band_scales) && is.null(params$.space_context) &&
    is.null(params$.project) && is.null(params$.vertex_key) && is.null(params$edges) &&
    is.null(params$outline) && !(inherits(params$hatch, "ggplot3d_hatch") && params$hatch$space == "model")
}

# The packet of triangles `faces` of surface vertex rows (blocks `block` per
# row) as lattices: the packet packet_from_faces_edges_3d() makes, with its
# faces given by lattice cells, or NULL when the faces do not share one style,
# opacity and layer or are not lattice triangles of rows in lattice order.
surface_lattice_packet_3d <- function(data, faces, block, fill, params, panel_params) {
  keep <- painted_faces_3d(faces, data, fill)
  if (!all(keep)) { faces <- faces[keep, , drop = FALSE]; fill <- fill[keep] }
  if (!nrow(faces)) return(NULL)
  first <- faces[, 1L]
  material <- layer_styles_3d(data, first, "faces", params, fill)
  layer <- data$.layer[first]
  if (any(material$index != material$index[1L]) || any(material$opacity != material$opacity[1L]) ||
      any(layer != layer[1L])) return(NULL)
  used <- compact_rows_cpp(as.vector(faces), nrow(data))$rows
  i <- as.integer(data$.lattice_i); j <- as.integer(data$.lattice_j)
  blocks <- unique(block[used])
  if (is.unsorted(block[used]) || is.unsorted(block[first])) return(NULL)
  rows <- vapply(blocks, function(b) max(i[used[block[used] == b]]) + 1L, integer(1))
  columns <- vapply(blocks, function(b) max(j[used[block[used] == b]]) + 1L, integer(1))
  slot <- match(block, blocks)
  point <- i[used] * columns[slot[used]] + j[used]
  same <- slot[used][-1L] == slot[used][-length(used)]
  if (any(same & diff(point) <= 0L)) return(NULL)
  code <- lattice_codes_cpp(faces, slot[first], i, j, columns)
  if (is.null(code)) return(NULL)
  vertex_count <- tabulate(slot[used], length(blocks))
  cell_count <- tabulate(slot[first], length(blocks))
  points <- list(point = as.integer(point), source_row = as.integer(data$.source[used]))
  if (all(c("nx", "ny", "nz") %in% names(data)))
    points[c("normal_x", "normal_y", "normal_z")] <- lapply(data[c("nx", "ny", "nz")], function(column) as.double(column[used]))
  cells <- c(list(cell = code), face_fill_table_3d(material$face_fill, alpha = FALSE))
  grids <- list(primitive_id = as.integer(1L + c(0L, cumsum(cell_count))[seq_along(blocks)]),
    layer_id = rep(layer[1L], length(blocks)), style_id = rep(material$index[1L], length(blocks)),
    partition = rep(layer_partition_3d(params), length(blocks)), opacity = rep(material$opacity[1L], length(blocks)),
    rows = rows, columns = columns, vertex_offset = as.integer(1L + c(0L, cumsum(vertex_count))[seq_along(blocks)]),
    vertex_count = vertex_count, cell_count = cell_count)
  vertices <- lapply(data[c("x", "y", "z")], function(column) as.double(column[used]))
  if (!is.null(data$.w)) vertices$w <- as.double(data$.w[used])
  scene_packet_3d(vertices = vertices, styles = material$styles, panel_id = panel_params$panel_id,
    materials = material_table_3d(params$material), lattices = list(grids = grids, points = points, cells = cells))
}

surface_corner_faces_3d <- function(data, valid) {
  if (is.null(data[[".face"]]) || is.null(data[[".corner"]]))
    stop("Surfaces require .face and .corner keys, or the vertex rows of stat_surface_3d().", call. = FALSE)
  rows <- order(data$group, data$.face, data$.corner)
  first <- c(TRUE, data$group[head(rows, -1L)] != data$group[tail(rows, -1L)] |
                    data$.face[head(rows, -1L)] != data$.face[tail(rows, -1L)])[seq_along(rows)]
  counts <- diff(c(which(first), length(rows) + 1L))
  bad <- c(0L, cumsum(!valid[rows]))
  keep <- diff(bad[c(which(first), length(rows) + 1L)]) == 0L
  rows <- rows[rep.int(keep, counts)]
  counts <- counts[keep]
  if (any(counts != 3L)) stop("Surface faces require three keyed corners.", call. = FALSE)
  faces <- matrix(rows, ncol = 3L, byrow = TRUE)
  corner <- matrix(data$.corner[faces], ncol = 3L)
  if (any(corner[, 1L] == corner[, 2L] | corner[, 2L] == corner[, 3L] | corner[, 1L] == corner[, 3L])) stop("Surface faces require three keyed corners.", call. = FALSE)
  faces
}

# Materials of the corner rows (rows, in face order, with face ids) must be
# constant per face, except a fill under smooth shading, which is
# interpolated across the face from its corner colours, and the materials
# named in per_face, which the caller gives per face.
check_face_materials_3d <- function(data, rows, face, params, label, per_face = character()) {
  same <- NULL
  for (name in intersect(c("fill", "colour", "alpha", "linewidth", "linetype"), names(data))) {
    if (paste0(".band_", name) %in% names(data) || name %in% per_face) next
    if (name == "fill" && identical(params$shading, "smooth")) next
    if (constant_column_3d(data[[name]])) next
    if (is.null(same)) same <- face[-1L] == face[-length(face)]
    value <- data[[name]][rows]
    a <- value[-1L]; b <- value[-length(value)]
    # Neighbours differ as match() tells values apart: NA equals NA, NaN only NaN.
    differ <- (a != b) %in% TRUE | xor(is.na(a), is.na(b))
    if (is.double(value)) differ <- differ | xor(is.nan(a), is.nan(b))
    if (any(same & differ)) stop(label, " materials must be constant per face; a fill that varies per vertex needs shading = \"smooth\".", call. = FALSE)
  }
  invisible(TRUE)
}


# Delaunay triangles of the x/y positions as a three-column matrix of row
# indices, counterclockwise (native Bowyer-Watson with exact predicates).
delaunay_triangles_3d <- function(xy) {
  if (nrow(xy) < 3L) return(matrix(integer(), ncol = 3L))
  triangles <- geometry_delaunay_cpp(xy)
  if (!nrow(triangles)) stop("Delaunay surface coordinates are collinear.", call. = FALSE)
  triangles
}

register_geom_3d(GeomSurface3D, emit_surface_3d, parameters = surface_parameters_3d, vertex_rows = TRUE)
