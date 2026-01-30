# R/utils.R
# Utility functions for fmriprepper

#' @noRd
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}
