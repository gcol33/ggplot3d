mesh_face_sets <- function(m) {
  faces <- split(m[order(m$.face, m$.corner), c("x", "y", "z")], m$.face[order(m$.face, m$.corner)])
  sort(vapply(faces, function(f) paste(sort(paste(f$x, f$y, f$z)), collapse = ";"), character(1)))
}

test_that("OBJ reads n-gons, mixed references, relative indices and groups", {
  m <- read_mesh_fixture("cube.obj")
  expect_s3_class(m, "ggplot3d_mesh")
  expect_equal(length(unique(m$.face)), 6L)
  expect_true(all(table(m$.face) == 4L))
  expect_equal(nrow(unique(m[c("x", "y", "z")])), 8L)
  expect_equal(unique(m$group), c("cube", "sides"))
  # Every edge of the closed cube is shared by two faces.
  rows <- order(m$.face, m$.corner); v <- m$.vertex[rows]; f <- m$.face[rows]
  nxt <- ave(v, f, FUN = function(x) c(x[-1L], x[1L]))
  expect_true(all(table(paste(pmin(v, nxt), pmax(v, nxt))) == 2L))
  s <- stats_scene(ggplot2::ggplot() + geom_mesh_3d(data = m) + coord_3d())
  expect_length(s$packet$faces$primitive_id, 12L)
})

test_that("ASCII and binary STL agree and weld shared corners", {
  a <- read_mesh_fixture("tetra-ascii.stl"); b <- read_mesh_fixture("tetra-binary.stl")
  expect_equal(length(unique(a$.vertex)), 4L); expect_equal(length(unique(b$.vertex)), 4L)
  expect_equal(mesh_face_sets(a), mesh_face_sets(b), ignore_attr = TRUE)
  expect_equal(nrow(a), 12L)
})

test_that("ASCII and binary PLY read geometry and colours", {
  a <- read_mesh_fixture("cube-ascii.ply"); b <- read_mesh_fixture("cube-binary.ply")
  expect_equal(mesh_face_sets(a), mesh_face_sets(b), ignore_attr = TRUE)
  expect_equal(nrow(unique(a[c("x", "y", "z")])), 8L)
  expect_equal(a$vertex_colour[a$x == 1 & a$y == 0 & a$z == 0][1L], "#00FF00")
  expect_equal(unique(b$face_colour), grDevices::rgb(200, 100, 50, maxColorValue = 255))
  expect_null(a$face_colour)
  expect_error(read_mesh_3d(tempfile(fileext = ".obj")), "existing file")
  bad <- tempfile(fileext = ".off"); writeLines("OFF", bad)
  expect_error(read_mesh_3d(bad), "No mesh reader")
})

test_that("PLY colours stored as unsigned bytes keep their 0 to 255 range when all are dark", {
  header <- c("ply", "format ascii 1.0", "element vertex 3", "property float x", "property float y", "property float z",
    "property uchar red", "property uchar green", "property uchar blue",
    "element face 1", "property list uchar int vertex_indices", "property uchar red", "property uchar green",
    "property uchar blue", "end_header")
  path <- tempfile(fileext = ".ply")
  writeLines(c(header, "0 0 0 1 0 0", "1 0 0 0 1 0", "1 1 0 0 0 1", "3 0 1 2 1 1 0"), path)
  m <- read_mesh_3d(path)
  expect_equal(m$vertex_colour, c("#010000", "#000100", "#000001"))
  expect_equal(unique(m$face_colour), "#010100")
  expect_equal(read_points_3d(path)$colour, c("#010000", "#000100", "#000001"))
  # Floating point channels are still judged by their values.
  writeLines(c(sub("uchar (red|green|blue)", "float \\1", header), "0 0 0 1 0 0", "1 0 0 0 1 0", "1 1 0 0 0 1", "3 0 1 2 1 1 0"), path)
  expect_equal(read_mesh_3d(path)$vertex_colour, c("#FF0000", "#00FF00", "#0000FF"))
})

test_that("meshes without vertices or faces are refused by name", {
  v <- data.frame(x = c(0, 1, 0), y = c(0, 0, 1), z = 0)
  expect_error(mesh_3d(v, matrix(integer(), 0L, 3L)), "at least one face")
  expect_error(mesh_3d(v, data.frame(.face = integer(), .corner = integer(), .vertex = integer())), "at least one face")
  expect_error(mesh_3d(v[0L, ], matrix(1:3, 1L)), "at least one vertex")
  stl <- tempfile(fileext = ".stl")
  writeBin(c(raw(80), writeBin(0L, raw(), size = 4L, endian = "little")), stl)
  expect_error(read_mesh_3d(stl), "no triangles")
  ply <- tempfile(fileext = ".ply")
  writeLines(c("ply", "format ascii 1.0", "element vertex 0", "property float x", "property float y", "property float z",
    "element face 0", "property list uchar int vertex_indices", "end_header"), ply)
  expect_error(read_mesh_3d(ply), "at least one vertex")
})
