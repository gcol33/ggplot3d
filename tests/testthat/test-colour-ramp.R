test_that("the sRGB step table gives the power function's byte around every step", {
  steps <- srgb_steps_cpp()
  expect_length(steps, 245L)
  offsets <- seq(-6000, 6000)
  near <- unlist(lapply(steps, function(t) t * (1 + offsets * .Machine$double.eps / 2)))
  set.seed(11)
  r <- c(near, runif(2e5, -0.5, 4.5), runif(2e4, 0.003, 0.0032), 0.0031308, 4, 4 + 1e-12, 10^runif(1e4, -300, 300))
  bytes <- srgb_bytes_cpp(r)
  expect_identical(bytes[, 1L], bytes[, 2L])
})

test_that("Lab colours encode as farver encodes them", {
  skip_if_not_installed("farver")
  set.seed(12)
  n <- 2e5
  lab <- rbind(cbind(runif(n, -20, 120), runif(n, -250, 250), runif(n, -250, 250)),
    cbind(runif(n, 0, 100), rnorm(n, 0, 20), rnorm(n, 0, 20)),
    c(NA, 0, 0), c(50, Inf, 0), c(50, 1e300, 0), c(NaN, 1, 1), c(-5, 0, 0), c(105, 0, 0))
  codes <- lab_codes_cpp(lab[, 1L], lab[, 2L], lab[, 3L], farver_d65_3d())
  expect_false(anyDuplicated(codes$colours) > 0L)
  expect_identical(codes$colours[codes$index], farver::encode_colour(lab, from = "lab"))
})

test_that("gradient scales map as scale$map() maps them", {
  set.seed(13)
  x <- c(rnorm(2e4), NA, NaN, Inf, -Inf, 5, -5, 0)
  scales <- list(ggplot2::scale_fill_gradient(),
    ggplot2::scale_fill_gradient(limits = c(-1, 1), na.value = "red"),
    ggplot2::scale_fill_gradient(limits = c(-1, 1), oob = scales::oob_squish),
    ggplot2::scale_fill_gradient2(),
    ggplot2::scale_fill_gradientn(colours = c("red", "green", "blue"), values = c(0, 0.2, 1)),
    ggplot2::scale_fill_viridis_c(), ggplot2::scale_fill_distiller(),
    ggplot2::scale_colour_gradient(low = "white", high = "black"))
  for (s in scales) {
    s$train(x[is.finite(x)])
    expect_false(is.null(gradient_ramp_3d(s)))
    expect_identical(colour_scale_map_3d(s, x), s$map(x))
    codes <- colour_scale_codes_3d(s, x)
    expect_identical(codes$colours[codes$index], s$map(x))
  }
  copy <- ggplot2::ggproto(NULL, ggplot2::ggproto(NULL, scales[[1L]]))
  expect_false(is.null(gradient_ramp_3d(copy)))
  translucent <- ggplot2::scale_fill_gradient(low = "#FF000080", high = "blue")
  translucent$train(range(x, finite = TRUE))
  expect_null(gradient_ramp_3d(translucent))
  expect_identical(colour_scale_map_3d(translucent, x), translucent$map(x))
})
