# Tests for validate_runtime() method

test_that("validate_runtime returns structured result", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native()

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_type(result, "list")
  expect_true("ok" %in% names(result))
  expect_true("engine" %in% names(result))
  expect_true("errors" %in% names(result))
  expect_true("warnings" %in% names(result))
  expect_true("info" %in% names(result))
})

test_that("validate_runtime detects missing bids path", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    out("/out")$
    work("/work")

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  expect_true(any(grepl("bids.*not set", result$errors)))
})

test_that("validate_runtime detects non-existent bids directory", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/nonexistent/bids/path/12345")$
    out("/out")$
    work("/work")

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  expect_true(any(grepl("bids.*does not exist", result$errors)))
})

test_that("validate_runtime detects missing out path", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  dir.create(tmp_bids)
  on.exit(unlink(tmp_bids, recursive = TRUE))

  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    work("/work")

  # Clear out path to test detection
  plan$paths$out <- NULL

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  expect_true(any(grepl("out.*not set", result$errors)))
})

test_that("validate_runtime detects missing work path", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    out(tmp_out)

  # Clear work path to test detection
  plan$paths$work <- NULL

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  expect_true(any(grepl("work.*not set", result$errors)))
})

test_that("validate_runtime errors on non-existent out dir for singularity", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  dir.create(tmp_bids)
  on.exit(unlink(tmp_bids, recursive = TRUE))

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids(tmp_bids)$
    out("/nonexistent/out/12345")$
    work("/work")

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  # Should be an error for singularity (not just warning)
  expect_true(any(grepl("output_dir does not exist.*Apptainer", result$errors)))
})

test_that("validate_runtime warns on non-existent out dir for docker", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_work)
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_docker(image = "nipreps/fmriprep:latest")$
    bids(tmp_bids)$
    out("/nonexistent/out/12345")$
    work(tmp_work)

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  # Should be a warning for docker (not error)
  expect_true(any(grepl("output_dir does not exist", result$warnings)))
})

test_that("validate_runtime detects missing singularity image", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_singularity(image = "/nonexistent/image/12345.sif")$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  expect_true(any(grepl("image file does not exist", result$errors)))
})

test_that("validate_runtime accepts URI-style singularity images", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_singularity(image = "docker://nipreps/fmriprep:latest")$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  # URI images should produce info, not error
  expect_true(any(grepl("image is a URI", result$info)))
  # Should not error on image (may have other errors like missing runtime)
  expect_false(any(grepl("image file does not exist", result$errors)))
})

test_that("validate_runtime detects missing docker image setting", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  plan <- fmriprep()$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)

  # Force docker engine without image
  plan$engine <- list(type = "docker", image = NULL)

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  expect_true(any(grepl("Docker engine: image is not set", result$errors)))
})

test_that("validate_runtime throws in strict mode", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native()

  expect_error(
    plan$validate_runtime(strict = TRUE, verbose = FALSE),
    "Runtime validation failed"
  )
})

test_that("validate_runtime verbose output includes engine", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native()

  expect_output(
    plan$validate_runtime(strict = FALSE, verbose = TRUE),
    "engine: native"
  )
})

test_that("validate_runtime warns on missing bind paths", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  # Create a fake image file
  tmp_img <- tempfile(fileext = ".sif")
  file.create(tmp_img)
  on.exit(unlink(tmp_img), add = TRUE)

  plan <- fmriprep()$
    engine_singularity(image = tmp_img)$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)$
    bind("/nonexistent/bind/path/12345:/container")

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_true(any(grepl("Bind host path does not exist", result$warnings)))
})

test_that("validate_runtime resolves templated work paths", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(file.path(tmp_bids, "sub-01"))
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
  })

  # Create fake image
  tmp_img <- tempfile(fileext = ".sif")
  file.create(tmp_img)
  on.exit(unlink(tmp_img), add = TRUE)

  plan <- fmriprep()$
    engine_singularity(image = tmp_img)$
    bids(tmp_bids)$
    out(tmp_out)$
    work("/nonexistent/work/sub-{subject}")$
    participant_labels("01")

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  # Should detect that the resolved work dir doesn't exist
  expect_true(any(grepl("work_dir does not exist", result$errors)))
  # And it should have resolved the template
  expect_true(any(grepl("sub-01", result$errors)))
})

test_that("validate_runtime uses sample subject for template resolution", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  # Create some subjects
  dir.create(file.path(tmp_bids, "sub-ABC"))
  dir.create(file.path(tmp_bids, "sub-DEF"))
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
  })

  # Create fake image
  tmp_img <- tempfile(fileext = ".sif")
  file.create(tmp_img)
  on.exit(unlink(tmp_img), add = TRUE)

  plan <- fmriprep()$
    engine_singularity(image = tmp_img)$
    bids(tmp_bids)$
    out(tmp_out)$
    work("/nonexistent/work/sub-{subject}")

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  # Should have resolved using discovered subject (ABC or DEF)
  expect_true(any(grepl("sub-(ABC|DEF)", result$errors)))
})

test_that("validate_runtime detects unknown engine type", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    bids("/bids")$
    out("/out")$
    work("/work")

  plan$engine$type <- "unknown_engine"

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  expect_false(result$ok)
  expect_true(any(grepl("Unknown engine type", result$errors)))
})

test_that("validate_runtime passes for valid setup with existing paths", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  # Create fake singularity image
  tmp_img <- tempfile(fileext = ".sif")
  file.create(tmp_img)
  on.exit(unlink(tmp_img), add = TRUE)

  plan <- fmriprep()$
    engine_singularity(image = tmp_img)$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)

  result <- plan$validate_runtime(strict = FALSE, verbose = FALSE)

  # May still have errors if apptainer not on PATH, but path-related should pass
  expect_false(any(grepl("bids.*does not exist", result$errors)))
  expect_false(any(grepl("output_dir does not exist", result$errors)))
  expect_false(any(grepl("work_dir does not exist", result$errors)))
  expect_false(any(grepl("image file does not exist", result$errors)))
})
