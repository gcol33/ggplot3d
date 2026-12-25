# base R has this operator from version 4.4.0; the package supports 4.1.0.
`%||%` <- function(x, y) if (is.null(x)) y else x
