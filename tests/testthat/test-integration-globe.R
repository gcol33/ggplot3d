test_that("globe charts, height and intrinsic geodesics agree analytically", {
  s <- coord_globe_3d(radius = 2, exaggeration = 3)$space
  X <- s$to_canonical(data.frame(x = c(0, 90), y = 0, z = c(0, 1)), "lonlat")
  expect_equal(unname(s$from_canonical(X, "embedded")), rbind(c(2, 0, 0), c(0, 5, 0)), tolerance = 1e-14)
  m <- s$geodesic(X[1,,drop=FALSE], X[2,,drop=FALSE], 0.5)
  expect_equal(unname(m), matrix(c(1/sqrt(2), 1/sqrt(2), 0, 3.5), 1), tolerance = 1e-14)
  expect_equal(unname(s$distance(X[1,,drop=FALSE], X[2,,drop=FALSE])), sqrt(pi^2+9))
  expect_error(sphere_slerp_3d(matrix(c(1,0,0),1), matrix(c(-1,0,0),1), .5), "Antipodal")
  expect_error(s$to_canonical(data.frame(x=0,y=91,z=0), "lonlat"), "Latitude")
})

test_that("globe paths follow the surface and furniture shares the adapter", {
  skip_on_cran()
  d <- data.frame(x = c(170,-170), y = c(0,0), z = 0.05)
  p <- ggplot2::ggplot(d, ggplot2::aes(x,y,z=z)) + geom_path_3d() +
    coord_globe_3d(inner = FALSE, graticule = c(0,0), zlim = c(0,.1))
  out <- stats_scene(p)$packet
  xyz <- scene_vertices_xyz_3d(out$vertices) * 2.2 - 1.1
  expect_gt(nrow(xyz),2)
  expect_equal(sqrt(rowSums(xyz^2)), rep(1.05,nrow(xyz)), tolerance = 1e-10)
  expect_true(all(xyz[,1] < -1))
  p@coordinates <- coord_globe_3d()
  out <- stats_scene(p)$packet
  expect_gt(length(out$faces$offset), 100)
  expect_gt(length(out$polylines$offset), 10)
  expect_silent(validate_scene_packet(out))
})

test_that("globe sf data are reprojected to longitude latitude", {
  skip_if_not_installed("sf")
  d <- sf::st_as_sf(data.frame(x=c(0,10),y=c(0,20)), coords=c("x","y"), crs=4326)
  d <- sf::st_transform(d,3857)
  p <- ggplot2::ggplot(d) + geom_sf_3d() + coord_globe_3d(inner=FALSE,graticule=c(0,0))
  b <- ggplot2::ggplot_build(p)
  expect_equal(b$data[[1]]$x,c(0,10),tolerance=1e-8)
  expect_equal(b$data[[1]]$y,c(0,20),tolerance=1e-8)
  expect_equal(b$data[[1]]$z,c(0,0))
  expect_silent(stats_scene(p))
})

test_that("a globe path seen edge-on stays above the sphere along its chords", {
  # The great circle from London to Johannesburg passes close to the viewing
  # direction, so the route is nearly a straight line on the page.
  d <- data.frame(lon = c(-0.1, 28), lat = c(51, -26), height = 0.02)
  p <- ggplot2::ggplot(d, ggplot2::aes(lon, lat, z = height)) + geom_path_3d() + coord_globe_3d(centre = c(15, 15))
  s <- stats_scene(p)$packet
  v <- cbind(s$vertices$x, s$vertices$y, s$vertices$z)
  radius <- function(m) sqrt(rowSums(sweep(m, 2L, c(0.5, 0.5, 0.5))^2))
  face_rows <- unlist(lapply(seq_along(s$faces$offset), function(f) seq.int(s$faces$offset[f], length.out = s$faces$count[f])))
  sphere <- max(radius(v[s$corners$vertex[face_rows], , drop = FALSE]))
  route <- which(s$polylines$layer_id == 1L)
  expect_length(route, 1L)
  path <- v[s$corners$vertex[seq.int(s$polylines$offset[route], length.out = s$polylines$count[route])], , drop = FALSE]
  chords <- (path[-1L, , drop = FALSE] + path[-nrow(path), , drop = FALSE]) / 2
  expect_gt(min(radius(chords)), sphere)
})
