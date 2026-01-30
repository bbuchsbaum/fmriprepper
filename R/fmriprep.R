# R/fmriprep.R
# Package entry point for fmriprepper

#' Create an fMRIPrep plan
#'
#' Creates a new FmriprepPlan object with a fluent API for configuring
#' and executing fMRIPrep preprocessing workflows.
#'
#' @return A new FmriprepPlan instance initialized with effective defaults
#' @export
#' @examples
#' # Basic plan
#' plan <- fmriprep()
#'
#' # Fluent configuration
#' plan <- fmriprep()$
#'   engine_singularity(image = "/images/fmriprep.sif")$
#'   bids("/data/bids")$
#'   out("/derivatives/fmriprep")$
#'   work("/work/fmriprep")
#'
#' # Generate commands
#' cmds <- plan$commands(batch = TRUE)
fmriprep <- function() {
  FmriprepPlan$new()
}
