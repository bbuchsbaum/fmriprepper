# Tests for BIDS validation

test_that("validate_bids_light fails when bids path not set", {
  fmriprep_defaults_reset()
  plan <- fmriprep()$engine_native()

  expect_error(plan$validate_bids_light(), "bids.*not set")
})

test_that("validate_bids_light fails when bids directory doesn't exist", {
  fmriprep_defaults_reset()
  plan <- fmriprep()$
    engine_native()$
    bids("/nonexistent/bids/path")

  expect_error(plan$validate_bids_light(), "does not exist")
})

test_that("validate_bids_light detects missing dataset_description.json", {
  fmriprep_defaults_reset()

  # Create minimal BIDS structure without dataset_description.json
  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)

  expect_error(plan$validate_bids_light(strict = TRUE), "dataset_description")
  expect_warning(plan$validate_bids_light(strict = FALSE, verbose = FALSE), "dataset_description")
})

test_that("validate_bids_light detects malformed dataset_description.json", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  # Missing required fields
  writeLines('{"Name": "Test"}', file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)

  expect_error(plan$validate_bids_light(strict = TRUE), "BIDSVersion")
})

test_that("validate_bids_light detects missing T1w files", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  # No T1w, only BOLD
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)

  expect_error(plan$validate_bids_light(strict = TRUE), "T1w")
})

test_that("validate_bids_light detects missing BOLD files in non-anat-only mode", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  # T1w present but no BOLD
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)

  expect_error(plan$validate_bids_light(strict = TRUE), "BOLD")
})

test_that("validate_bids_light skips BOLD check with anat-only flag", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$
    engine_native()$
    bids(tmp)$
    set("anat-only", TRUE)

  # Should pass without BOLD files
  result <- plan$validate_bids_light(strict = TRUE, verbose = FALSE)
  expect_s3_class(result, "data.frame")
  expect_true(is.na(result$has_bold[1]))
})

test_that("validate_bids_light passes for valid BIDS structure", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-02", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-02", "func"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  file.create(file.path(tmp, "sub-02", "anat", "sub-02_T1w.nii.gz"))
  file.create(file.path(tmp, "sub-02", "func", "sub-02_task-rest_bold.nii.gz"))
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)

  result <- plan$validate_bids_light(strict = TRUE, verbose = FALSE)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 2)
  expect_true(all(result$has_t1w))
  expect_true(all(result$has_bold))
})

test_that("validate_bids_light returns correct file counts", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "ses-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  # Multiple T1w from different sessions
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  file.create(file.path(tmp, "sub-01", "ses-01", "anat", "sub-01_ses-01_T1w.nii.gz"))
  # Multiple BOLD runs
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_run-01_bold.nii.gz"))
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_run-02_bold.nii.gz"))
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)
  result <- plan$validate_bids_light(strict = TRUE, verbose = FALSE)

  expect_equal(result$n_t1w[1], 2)
  expect_equal(result$n_bold[1], 2)
})

test_that("validate_bids_light excludes derivatives and sourcedata", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  dir.create(file.path(tmp, "derivatives", "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sourcedata", "sub-01", "anat"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  # These should be excluded
  file.create(file.path(tmp, "derivatives", "sub-01", "anat", "sub-01_T1w.nii.gz"))
  file.create(file.path(tmp, "sourcedata", "sub-01", "anat", "sub-01_T1w.nii.gz"))
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)
  result <- plan$validate_bids_light(strict = TRUE, verbose = FALSE)

  # Should only count the one T1w in the main subject directory
  expect_equal(result$n_t1w[1], 1)
})

test_that("validate_bids_light validates only specified subjects", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  for (sub in c("01", "02", "03")) {
    dir.create(file.path(tmp, paste0("sub-", sub), "anat"), recursive = TRUE)
    dir.create(file.path(tmp, paste0("sub-", sub), "func"), recursive = TRUE)
    file.create(file.path(tmp, paste0("sub-", sub), "anat",
                          paste0("sub-", sub, "_T1w.nii.gz")))
    file.create(file.path(tmp, paste0("sub-", sub), "func",
                          paste0("sub-", sub, "_task-rest_bold.nii.gz")))
  }
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$
    engine_native()$
    bids(tmp)$
    participant_labels(c("01", "03"))

  result <- plan$validate_bids_light(strict = TRUE, verbose = FALSE)

  expect_equal(nrow(result), 2)
  expect_equal(result$subject, c("01", "03"))
})

test_that("validate_bids_light detects missing subject directories", {
  skip_if_not_installed("jsonlite")
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  writeLines('{"Name": "Test", "BIDSVersion": "1.9.0"}',
             file.path(tmp, "dataset_description.json"))
  on.exit(unlink(tmp, recursive = TRUE))

  # Request subject that doesn't exist
  plan <- fmriprep()$
    engine_native()$
    bids(tmp)$
    participant_labels(c("01", "99"))

  expect_error(plan$validate_bids_light(strict = TRUE), "99")
})
