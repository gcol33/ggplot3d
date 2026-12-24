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

test_that("PLY channels span their declared type and are judged by value without one", {
  element <- function(types = NULL, value = 1) {
    d <- list(red = c(value, 0), green = c(0, value), blue = c(0, 0))
    if (!is.null(types)) attr(d, "types") <- stats::setNames(rep_len(types, 3L), names(d))
    d
  }
  unit <- c("#FF0000", "#00FF00")
  dark <- c("#010000", "#000100")
  expect_equal(ply_colour_3d(element()), unit)
  expect_equal(ply_colour_3d(element("float")), unit)
  expect_equal(ply_colour_3d(element(c("uchar", "float", "uchar"))), unit)
  expect_equal(ply_colour_3d(element("uchar")), dark)
  expect_equal(ply_colour_3d(element(c("uchar", "uint8", "uchar"))), dark)
  expect_equal(ply_colour_3d(element("ushort", 257)), dark)
  expect_equal(ply_colour_3d(element("uint16", 65535)), unit)
})

test_that("fractions in ASCII PLY channels declared as unsigned bytes are unit-range colours", {
  write_ply <- function(colours, type = "uchar") {
    path <- tempfile(fileext = ".ply")
    writeLines(c("ply", "format ascii 1.0", "element vertex 3", "property float x", "property float y", "property float z",
      paste("property", type, c("red", "green", "blue")), "element face 1", "property list uchar int vertex_indices",
      "end_header", paste(c("0 0 0", "1 0 0", "1 1 0"), colours), "3 0 1 2"), path)
    path
  }
  fractions <- c("1 0 0", "0 0.2 0", "0 0 0.6")
  for (type in c("uchar", "ushort", "float")) {
    path <- write_ply(fractions, type)
    expect_equal(read_mesh_3d(path)$vertex_colour, c("#FF0000", "#003300", "#000099"))
    expect_equal(read_points_3d(path)$colour, c("#FF0000", "#003300", "#000099"))
  }
  expect_equal(read_mesh_3d(write_ply(c("1 0 0", "0 0.5 0", "0 0 102")))$vertex_colour[3L], "#000066")
  expect_equal(read_mesh_3d(write_ply(c("1 0 0", "0 0.5 0", "0 0 26214"), "ushort"))$vertex_colour[3L], "#000066")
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

test_that("ASCII STL solid names may hold keywords, with or without line breaks", {
  facet <- function(z) c("facet normal 0 0 1", "outer loop", paste("vertex 0 0", z), paste("vertex 1 0", z),
    paste("vertex 0 1", z), "endloop", "endfacet")
  path <- tempfile(fileext = ".stl")
  plain <- c("solid part", facet(0), facet(1), "endsolid part")
  writeLines(plain, path)
  expected <- read_mesh_3d(path)
  expect_equal(nrow(expected), 6L)
  for (name in c("vertex", "a vertex of facet 1 2 3", "solid", "endsolid", "outer loop vertex", "the maker's vertex")) {
    writeLines(c(paste("solid", name), facet(0), facet(1), paste("endsolid", name)), path)
    expect_identical(read_mesh_3d(path), expected, info = name)
  }
  writeLines(paste(plain, collapse = " "), path)
  expect_identical(read_mesh_3d(path), expected)
  writeLines(paste(c("solid vertex 1", facet(0), "endsolid vertex 1", "solid vertex 2", facet(1), "endsolid vertex 2"),
    collapse = " "), path)
  expect_identical(read_mesh_3d(path), expected)
  writeLines(c("  solid vertex", paste0("\t", facet(0)), facet(1), "endsolid"), path)
  expect_identical(read_mesh_3d(path), expected)
})

test_that("ASCII STL loops that are not triangles are refused", {
  path <- tempfile(fileext = ".stl")
  quad <- c("facet normal 0 0 1", "outer loop", "vertex 0 0 0", "vertex 1 0 0", "vertex 1 1 0", "vertex 0 1 0",
    "endloop", "endfacet")
  writeLines(c("solid quads", quad, quad, quad, "endsolid quads"), path)
  expect_error(read_mesh_3d(path), "whole triangles")
  writeLines(c("solid none", "endsolid none"), path)
  expect_error(read_mesh_3d(path), "whole triangles")
  writeLines(character(), path)
  expect_error(read_mesh_3d(path), "whole triangles")
})

test_that("OBJ vertex colours are fractions unless a value exceeds one", {
  path <- tempfile(fileext = ".obj")
  writeLines(c("v 0 0 0 1 0 0", "v 1 0 0 0 1 0", "v 0 1 0 0 0 1", "f 1 2 3"), path)
  expect_equal(read_mesh_3d(path)$vertex_colour, c("#FF0000", "#00FF00", "#0000FF"))
  writeLines(c("v 0 0 0 0.5 0 0", "v 1 0 0 0 0.25 0", "v 0 1 0 0 0 1.0", "f 1 2 3"), path)
  expect_equal(read_mesh_3d(path)$vertex_colour, grDevices::rgb(c(0.5, 0, 0), c(0, 0.25, 0), c(0, 0, 1)))
  writeLines(c("v 0 0 0 255 0 0", "v 1 0 0 0 128 0", "v 0 1 0 0 0 1", "f 1 2 3"), path)
  expect_equal(read_mesh_3d(path)$vertex_colour, c("#FF0000", "#008000", "#000001"))
})
