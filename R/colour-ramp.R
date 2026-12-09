# Colours of continuous values x, as scale$map(x) gives them. A scale with
# ggplot2's own map() and a scales gradient palette (pal_gradient_n(), behind
# scale_*_gradient(), gradient2(), gradientn() and viridis_c()) over an opaque
# ramp is mapped here in one pass: the scale's own oob and rescale, the
# palette's own interpolation in Lab, and lab_codes_cpp() for farver's Lab to
# sRGB encoding. Each value is mapped on its own, which is what map() does
# for its distinct values.
colour_scale_map_3d <- function(scale, x) colour_codes_values_3d(colour_scale_codes_3d(scale, x))

# The colours colour_scale_map_3d() gives, as colour codes.
colour_scale_codes_3d <- function(scale, x) {
  ramp <- gradient_ramp_3d(scale)
  if (is.null(ramp)) return(as_colour_codes_3d(scale$map(x)))
  ramp_codes_3d(scale, ramp, x, scale$get_limits())
}

# A scale whose map() is ramp_map_3d() when gradient_ramp_3d() recognises it.
native_colour_scale_3d <- function(scale) {
  ramp <- gradient_ramp_3d(scale)
  if (is.null(ramp)) return(scale)
  ggplot2::ggproto(NULL, scale, map = function(self, x, limits = self$get_limits()) ramp_map_3d(self, ramp, x, limits))
}

ramp_map_3d <- function(scale, ramp, x, limits) colour_codes_values_3d(ramp_codes_3d(scale, ramp, x, limits))

# Values without a colour take the ramp's missing-value colour, else the
# scale's na.value.
ramp_codes_3d <- function(scale, ramp, x, limits) {
  x <- scale$rescale(scale$oob(x, range = limits), limits)
  if (!is.null(ramp$values)) x <- stats::approxfun(ramp$values, seq(0, 1, length.out = length(ramp$values)))(x)
  codes <- lab_codes_cpp(ramp$l(x), ramp$a(x), ramp$b(x), farver_d65_3d())
  missing <- is.na(codes$index)
  if (any(missing)) {
    codes$colours <- c(codes$colours, if (is.na(ramp$na_colour)) scale$na.value else ramp$na_colour)
    codes$index[missing] <- length(codes$colours)
  }
  colour_codes_3d(codes$colours, codes$index)
}

# The Lab interpolation of a scale whose map() and palette are those of
# ggplot2 and scales, or NULL. Translucent ramps, other palettes and
# missing-value colours other than a string or NA are left to the scale.
gradient_ramp_3d <- function(scale) {
  if (!inherits(scale, "ScaleContinuous") || inherits(scale, "ScaleContinuousIdentity")) return(NULL)
  if (!identical(body(ggproto_function_3d(scale$map)), body(ggproto_function_3d(ggplot2::ScaleContinuous$map)))) return(NULL)
  palette <- ggproto_function_3d(scale$palette)
  if (!is.function(palette) || !identical(body(palette), body(scales::pal_gradient_n(c("black", "white"))))) return(NULL)
  ramp <- environment(palette)$ramp
  if (!is.function(ramp) || !identical(body(ramp), body(scales::colour_ramp(c("black", "white"))))) return(NULL)
  e <- environment(ramp)
  if (!is.null(body(e$alpha_interp))) return(NULL)
  na <- scale$na.value
  if (length(na) != 1L || !(is.character(na) || is.na(na)) || length(e$na.color) != 1L) return(NULL)
  values <- environment(palette)$values
  list(values = values, l = e$l_interp, a = e$u_interp, b = e$v_interp, na_colour = e$na.color)
}

# The function a ggproto method calls, through methods of copied objects
# that wrap their parent's method.
ggproto_function_3d <- function(f) {
  while (inherits(f, "ggproto_method")) f <- environment(f)$f
  f
}

# farver's default white reference, D65 from its CIE 1931 chromaticity as
# farver::encode_colour() takes it.
farver_d65_3d <- function() {
  chromaticity <- c(0.31271, 0.32902)
  scale <- 100 / chromaticity[2L]
  c(scale * chromaticity[1L], 100, scale * (1 - sum(chromaticity)))
}
