# Tests for as_code() method

test_that("as_code returns character string", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  code <- plan$as_code()

  expect_type(code, "character")
  expect_length(code, 1)
})

test_that("as_code uses specified variable name", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  code <- plan$as_code(var = "my_plan")

  expect_true(grepl("^my_plan <-", code))
})

test_that("as_code wraps in local()", {

  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  code <- plan$as_code()

  expect_true(grepl("local\\(", code))
})

test_that("as_code produces executable R code", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    nprocs(16)

  code <- plan$as_code(var = "reconstructed")

  # Parse and evaluate the code
  expect_silent(eval(parse(text = code)))

  # Check that it created a valid plan
  expect_s3_class(reconstructed, "FmriprepPlan")
  expect_equal(reconstructed$args$nprocs, 16L)
})

test_that("as_code includes library() when requested with package name", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native()$bids("/bids")$out("/out")$work("/work")

  code <- plan$as_code(include_library = TRUE, package = "fmriprepper")

  expect_true(grepl("^library\\(fmriprepper\\)", code))
})
test_that("as_code includes comment when library requested without package", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native()$bids("/bids")$out("/out")$work("/work")

  code <- plan$as_code(include_library = TRUE)

  expect_true(grepl("# NOTE:", code))
})

test_that("as_code fails with empty var name", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native()

  expect_error(plan$as_code(var = ""), "non-empty")
})

test_that("as_code handles complex plans", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif", runtime = "apptainer")$
    bids("/data/bids")$
    out("/out")$
    work("/work/sub-{subject}")$
    participant_labels(c("01", "02"))$
    nprocs(16)$
    mem_mb(32000)$
    output_spaces(c("MNI152NLin2009cAsym", "T1w"))$
    bind("/extra:/extra")$
    env_set("MY_VAR", "value")

  code <- plan$as_code(var = "complex_plan")

  # Should be parseable
  expect_silent(parse(text = code))

  # Should mention key components
  expect_true(grepl("singularity", code))
  expect_true(grepl("nprocs", code))
  expect_true(grepl("bind", code))
})

test_that("as_code round-trip preserves plan state", {
  fmriprep_defaults_reset()

  original <- fmriprep()$
    engine_docker(image = "nipreps/fmriprep:23.0.0")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    nprocs(8)$
    set("custom-flag", "custom-value")

  code <- original$as_code(var = "restored")
  eval(parse(text = code))

  expect_equal(restored$engine$type, "docker")
  expect_equal(restored$engine$image, "nipreps/fmriprep:23.0.0")
  expect_equal(restored$args$nprocs, 8L)
  expect_equal(restored$args[["custom-flag"]], "custom-value")
})

test_that("as_code width parameter affects output", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/very/long/path/to/bids/directory")$
    out("/very/long/path/to/output/directory")$
    work("/very/long/path/to/work/directory")

  code_wide <- plan$as_code(width = 120)
  code_narrow <- plan$as_code(width = 40)

  # Narrow width should produce more lines
  lines_wide <- strsplit(code_wide, "\n")[[1]]
  lines_narrow <- strsplit(code_narrow, "\n")[[1]]

  expect_true(length(lines_narrow) >= length(lines_wide))
})
