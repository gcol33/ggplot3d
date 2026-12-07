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
  # List columns, and columns with missing values (which ordering leaves
  # interleaved with NaN), are compared through their match() codes.
  columns <- lapply(columns, function(column) if (is.list(column) || anyNA(column)) match(column, unique(column)) else column)
  n <- length(columns[[1L]])
  # A column with one value throughout cannot split a group.
  columns <- columns[!vapply(columns, constant_column_3d, logical(1))]
  if (!length(columns)) return(list(id = rep.int(1L, n), first = if (n) 1L else integer()))
  o <- do.call(order, c(unname(columns), list(method = "radix")))
  same <- rep(TRUE, max(0L, n - 1L))
  for (column in columns) {
    sorted <- column[o]
    same <- same & sorted[-1L] == sorted[-n]
  }
  first <- c(TRUE, !same)[seq_len(n)]
  representative <- o[first]
  id <- integer(n)
  id[o] <- rank(representative, ties.method = "first")[cumsum(first)]
  list(id = id, first = sort(representative))
}

# Whether every element equals the first, as match() compares: NA equals NA,
# NaN only NaN.
constant_column_3d <- function(x) {
  if (length(x) < 2L) return(TRUE)
  first <- x[1L]
  if (is.na(first)) all(is.na(x)) && (!is.double(x) || all(is.nan(x) == is.nan(first)))
  else !anyNA(x) && all(x == first)
}
