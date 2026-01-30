# Tests for defaults system

test_that("fmriprep_defaults returns package defaults when no user options set", {
  fmriprep_defaults_reset()
  d <- fmriprep_defaults()

  expect_type(d, "list")
  expect_equal(d$engine$type, "singularity")
  expect_equal(d$engine$runtime, "apptainer")
  expect_null(d$engine$image)
  expect_equal(d$engine$binary, "fmriprep")
  expect_null(d$paths$bids)
  expect_equal(d$paths$out, "derivatives/fmriprep")
  expect_equal(d$paths$work, "work/fmriprep")
  expect_true(d$args$notrack)
  expect_equal(d$args[["output-layout"]], "bids")
})

test_that("fmriprep_defaults_set merges user settings correctly", {
  fmriprep_defaults_reset()

  fmriprep_defaults_set(args = list(nprocs = 16, mem = 32000))
  d <- fmriprep_defaults()

  expect_equal(d$args$nprocs, 16)
  expect_equal(d$args$mem, 32000)
  # Original defaults still present
 expect_true(d$args$notrack)

  fmriprep_defaults_reset()
})

test_that("fmriprep_defaults_reset clears user options", {
  fmriprep_defaults_set(args = list(nprocs = 8))
  expect_equal(fmriprep_defaults()$args$nprocs, 8)

  fmriprep_defaults_reset()
  expect_null(fmriprep_defaults()$args$nprocs)
})

test_that("with_fmriprep_defaults restores options after expression", {
  fmriprep_defaults_reset()

  result <- with_fmriprep_defaults(
    args = list(nprocs = 4),
    expr = {
      fmriprep_defaults()$args$nprocs
    }
  )

  expect_equal(result, 4)
  expect_null(fmriprep_defaults()$args$nprocs)
})

test_that("deep merge correctly handles nested lists", {
  x <- list(a = list(b = 1, c = 2), d = 3)
  y <- list(a = list(b = 10), e = 5)

  result <- fmriprepper:::.fmriprep_deep_merge(x, y)

  expect_equal(result$a$b, 10)  # Overridden
  expect_equal(result$a$c, 2)   # Preserved
  expect_equal(result$d, 3)     # Preserved
  expect_equal(result$e, 5)     # Added
})

test_that("deep merge handles NULL inputs", {
  expect_null(fmriprepper:::.fmriprep_deep_merge(NULL, NULL))
  expect_equal(fmriprepper:::.fmriprep_deep_merge(NULL, list(a = 1)), list(a = 1))
  expect_equal(fmriprepper:::.fmriprep_deep_merge(list(a = 1), NULL), list(a = 1))
})
