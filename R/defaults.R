# R/defaults.R
# Global defaults system for fmriprepper

#' Deep merge two lists
#'
#' Recursively merges two lists, with values in y overriding values in x.
#'
#' @param x Base list
#' @param y Override list
#' @return Merged list
#' @keywords internal
.fmriprep_deep_merge <- function(x, y) {
  if (is.null(x)) return(y)
  if (is.null(y)) return(x)
  if (!is.list(x) || !is.list(y)) return(y)

  out <- x
  for (nm in names(y)) {
    if (nm %in% names(out) && is.list(out[[nm]]) && is.list(y[[nm]])) {
      out[[nm]] <- .fmriprep_deep_merge(out[[nm]], y[[nm]])
    } else {
      out[[nm]] <- y[[nm]]
    }
  }
  out
}

#' Package defaults
#'
#' Internal baseline defaults for fmriprep plans.
#' Users can override via options(fmriprep.defaults = ...)
#' @keywords internal
.fmriprep_pkg_defaults <- list(
  engine = list(
    type = "singularity",
    runtime = "apptainer",
    image = NULL,
    binary = "fmriprep",
    docker_wrapper = "fmriprep-docker"
  ),
  paths = list(
    bids = NULL,
    out = "derivatives/fmriprep",
    work = "work/fmriprep"
  ),
  args = list(
    notrack = TRUE,
    `output-layout` = "bids"
  ),

  binds = character(),
  env = list()
)

#' Get effective defaults for fmriprep plans
#'
#' Returns the effective defaults by merging package defaults with any
#' user-specified overrides from `options("fmriprep.defaults")`.
#'
#' @return A nested list with keys: engine, paths, args, binds, env
#' @export
#' @examples
#' # View current defaults
#' fmriprep_defaults()
#'
#' # After setting custom defaults
#' options(fmriprep.defaults = list(args = list(nprocs = 16)))
#' fmriprep_defaults()$args$nprocs
fmriprep_defaults <- function() {
  user <- getOption("fmriprep.defaults", list())
  .fmriprep_deep_merge(.fmriprep_pkg_defaults, user)
}

#' Set global defaults for fmriprep plans
#'
#' Merges the provided settings into the current user defaults.
#' These defaults will be applied to all new `fmriprep()` plans.
#'
#' @param ... Named fields to merge into defaults
#' @param .list Optional list of defaults (merged after ...)
#' @return The updated defaults (invisibly)
#' @export
#' @examples
#' # Set resource defaults
#' fmriprep_defaults_set(args = list(nprocs = 16, mem = 32000))
#'
#' # Set engine defaults
#' fmriprep_defaults_set(
#'   engine = list(type = "singularity", image = "/images/fmriprep.sif")
#' )
fmriprep_defaults_set <- function(..., .list = NULL) {
  upd <- list(...)
  if (!is.null(.list)) {
    if (!is.list(.list)) stop(".list must be a list")
    upd <- .fmriprep_deep_merge(upd, .list)
  }

  cur <- getOption("fmriprep.defaults", list())
  options(fmriprep.defaults = .fmriprep_deep_merge(cur, upd))
  invisible(getOption("fmriprep.defaults"))
}

#' Reset user defaults
#'
#' Clears all user-specified defaults, reverting to package defaults.
#'
#' @return invisible(TRUE)
#' @export
#' @examples
#' fmriprep_defaults_set(args = list(nprocs = 16))
#' fmriprep_defaults()$args$nprocs
#' fmriprep_defaults_reset()
#' fmriprep_defaults()$args$nprocs
fmriprep_defaults_reset <- function() {
  options(fmriprep.defaults = NULL)
  invisible(TRUE)
}

#' Temporarily override defaults for an expression
#'
#' Applies temporary defaults for the duration of the expression,
#' then restores the original defaults.
#'
#' @param ... Named fields to merge into defaults
#' @param .list Optional list of defaults (merged after ...)
#' @param expr An expression to evaluate with the temporary defaults
#' @return The result of evaluating expr
#' @export
#' @examples
#' \dontrun{
#' with_fmriprep_defaults(
#'   args = list(nprocs = 4, mem = 8000),
#'   expr = {
#'     plan <- fmriprep()$bids("/data/test_bids")
#'     plan$run(dry_run = TRUE)
#'   }
#' )
#' }
with_fmriprep_defaults <- function(..., .list = NULL, expr) {
  expr <- substitute(expr)
  old <- getOption("fmriprep.defaults", list())
  on.exit(options(fmriprep.defaults = old), add = TRUE)
  fmriprep_defaults_set(..., .list = .list)
  eval(expr, parent.frame())
}
