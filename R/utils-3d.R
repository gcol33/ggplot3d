# Row-wise cross products of two n x 3 matrices.
cross_rows_3d <- function(u, v) {
  cbind(u[, 2L] * v[, 3L] - u[, 3L] * v[, 2L], u[, 3L] * v[, 1L] - u[, 1L] * v[, 3L], u[, 1L] * v[, 2L] - u[, 2L] * v[, 1L])
}

# Rows scaled to unit length. Rows of length zero are set to `zero`: the zero
# vector by default, or NaN to mark them as undefined directions.
unit_rows_3d <- function(m, zero = 0) {
  length <- sqrt(rowSums(m^2))
  out <- m / length
  out[which(length == 0), ] <- zero
  out
}

# Rows of a data frame, sliced column by column without the checks of
# `[.data.frame`: the backends take a few style rows per draw run, thousands of
# times per panel.
slice_rows_3d <- function(df, rows) {
  out <- lapply(unclass(df), `[`, rows)
  n <- length(out[[1L]] %or3d% rows)
  attr(out, "row.names") <- if (n) c(NA_integer_, -n) else integer()
  class(out) <- "data.frame"
  out
}

# Minimum (or maximum) of x within each group of `group`, for every element.
group_extreme_3d <- function(x, group, maximum = FALSE) {
  o <- order(group, if (maximum) -x else x, method = "radix")
  first <- !duplicated(group[o])
  x[o][first][match(group, group[o][first])]
}

# A single string from `choices`. `shown` lists the accepted values in the
# error message, which may name forms (TRUE, a mesh) handled by the caller.
check_choice_3d <- function(value, choices, name, shown = paste0('"', choices, '"')) {
  if (!is.character(value) || length(value) != 1L || is.na(value) || !value %in% choices) {
    listed <- if (length(shown) > 1L) paste(paste(shown[-length(shown)], collapse = ", "), "or", shown[length(shown)]) else shown
    stop(name, " must be one of ", listed, ".", call. = FALSE)
  }
  value
}

check_flag_3d <- function(value, name) {
  if (!is.logical(value) || length(value) != 1L || is.na(value)) stop(name, " must be TRUE or FALSE.", call. = FALSE)
  value
}

check_integer_3d <- function(value, name, min = 0, max = .Machine$integer.max) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
      value != trunc(value) || value < min || value > max) {
    stop(name, " must be a representable integer between ", min, " and ", max, ".", call. = FALSE)
  }
  as.integer(value)
}

check_choices_3d <- function(value, choices, name) {
  if (!is.character(value) || anyNA(value)) check_choice_3d(value, choices, name)
  for (item in value) check_choice_3d(item, choices, name)
  unique(value)
}

# Box fractions to model units: the camera aspect scaled so its largest
# side is 1.
model_scale_3d <- function(panel_params) {
  aspect <- panel_params$camera$aspect %or3d% c(1, 1, 1)
  aspect / max(aspect)
}

# Groups of identical rows over equal-length columns: per row its group,
# numbered in order of first occurrence, and the first row of each group in
# increasing order. Values compare as match() compares them: NA equals NA,
# NaN only NaN, list elements by value.
row_groups_3d <- function(columns) {
  n <- length(columns[[1L]])
  # Columns other than logical, integer, double and character vectors (lists
  # among them) are compared through their match() codes.
  columns <- lapply(unname(columns), function(column) {
    if (is.null(column) || ((is.logical(column) || is.numeric(column) || is.character(column)) && !is.list(column))) column
    else match(column, unique(column))
  })
  row_groups_cpp(Filter(Negate(is.null), columns), n)
}

# rowMeans(matrix(x[faces], ncol = ncol(faces))) for a numeric or logical x
# and a matrix of row indices, one face per row.
face_means_3d <- function(x, faces) {
  if (!is.numeric(x) && !is.logical(x)) stop("'x' must be numeric", call. = FALSE)
  if (!is.integer(faces)) storage.mode(faces) <- "integer"
  face_means_cpp(as.double(x), faces)
}

# unique(x) as `values` and match(x, values) as `index`.
value_codes_3d <- function(x) {
  if (is.atomic(x) && typeof(x) %in% c("logical", "integer", "double", "character")) {
    codes <- value_codes_cpp(x)
    values <- if (is.object(x)) unname(x)[codes$first] else codes$values
    return(list(values = values, index = codes$index))
  }
  values <- unique(x)
  list(values = values, index = match(x, values))
}

# Colours as codes: distinct colours `colours` (NA for no colour) and per
# element the one-based position `index` of its colour among them.
colour_codes_3d <- function(colours, index) structure(list(colours = colours, index = index), class = "colour_codes_3d")

as_colour_codes_3d <- function(x) {
  if (inherits(x, "colour_codes_3d")) return(x)
  codes <- value_codes_3d(x)
  colour_codes_3d(codes$values, codes$index)
}

colour_codes_values_3d <- function(codes) codes$colours[codes$index]

# Whether every element equals the first, as match() compares: NA equals NA,
# NaN only NaN.
constant_column_3d <- function(x) {
  if (length(x) < 2L) return(TRUE)
  first <- x[1L]
  if (is.na(first)) all(is.na(x)) && (!is.double(x) || all(is.nan(x) == is.nan(first)))
  else !anyNA(x) && all(x == first)
}
