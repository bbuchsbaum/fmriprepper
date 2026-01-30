# Tests for subject discovery and completion checking

test_that("discover_subjects fails when bids not set", {
  fmriprep_defaults_reset()
  plan <- fmriprep()$engine_native()

  expect_error(plan$discover_subjects(), "bids.*must be set")
})

test_that("discover_subjects finds subjects with valid format", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01"))
  dir.create(file.path(tmp, "sub-02"))
  dir.create(file.path(tmp, "sub-ABC123"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)
  subs <- plan$discover_subjects()

  expect_true("01" %in% subs)
  expect_true("02" %in% subs)
  expect_true("ABC123" %in% subs)
})

test_that("discover_subjects ignores non-subject directories", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01"))
  dir.create(file.path(tmp, "derivatives"))
  dir.create(file.path(tmp, "sourcedata"))
  dir.create(file.path(tmp, "code"))
  dir.create(file.path(tmp, "sub-"))  # Invalid: no label
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)
  subs <- plan$discover_subjects()

  expect_equal(subs, "01")
})

test_that("discover_subjects returns empty for empty bids", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)
  subs <- plan$discover_subjects()

  expect_length(subs, 0)
})

test_that("is_completed returns FALSE when out not set", {
  fmriprep_defaults_reset()
  plan <- fmriprep()$engine_native()

  expect_false(plan$is_completed("01"))
})

test_that("is_completed detects HTML report at output root", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  file.create(file.path(tmp, "sub-01.html"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$out(tmp)

  expect_true(plan$is_completed("01"))
  expect_false(plan$is_completed("02"))
})

test_that("is_completed detects HTML report in fmriprep subdir", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(file.path(tmp, "fmriprep"), recursive = TRUE)
  file.create(file.path(tmp, "fmriprep", "sub-01.html"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$out(tmp)

  expect_true(plan$is_completed("01"))
})

test_that("is_completed detects subject derivative directory", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(file.path(tmp, "sub-01"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$out(tmp)

  expect_true(plan$is_completed("01"))
})

test_that("subject_status returns correct counts", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  for (sub in c("01", "02", "03")) {
    dir.create(file.path(tmp_bids, paste0("sub-", sub)))
  }
  # Mark only 01 as completed
  file.create(file.path(tmp_out, "sub-01.html"))
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    out(tmp_out)

  st <- plan$subject_status()

  expect_equal(st$total, 3)
  expect_equal(st$completed, 1)
  expect_equal(st$pending, 2)
  expect_equal(length(st$subjects), 3)
  expect_true(st$completed_vec[1])  # 01 is completed
  expect_false(st$completed_vec[2]) # 02 is not
  expect_false(st$completed_vec[3]) # 03 is not
})

test_that("subject_status uses participant_labels when set", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  for (sub in c("01", "02", "03", "04", "05")) {
    dir.create(file.path(tmp_bids, paste0("sub-", sub)))
  }
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
  })

  # Only request 3 subjects
  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    out(tmp_out)$
    participant_labels(c("01", "03", "05"))

  st <- plan$subject_status()

  expect_equal(st$total, 3)
  expect_equal(st$subjects, c("01", "03", "05"))
})

test_that("subject_status returns zero counts when no subjects", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)$out(tmp)

  st <- plan$subject_status()

  expect_equal(st$total, 0)
  expect_equal(st$completed, 0)
  expect_equal(st$pending, 0)
})

test_that("subject_status handles missing bids gracefully", {
  fmriprep_defaults_reset()
  plan <- fmriprep()$engine_native()

  # Should not error, just return zeros
  st <- plan$subject_status()
  expect_equal(st$total, 0)
})

test_that("commands with skip_completed filters subjects", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(file.path(tmp_bids, "sub-01", "anat"), recursive = TRUE)
  dir.create(file.path(tmp_bids, "sub-02", "anat"), recursive = TRUE)
  dir.create(file.path(tmp_bids, "sub-03", "anat"), recursive = TRUE)
  # Mark 01 and 02 as completed
  file.create(file.path(tmp_out, "sub-01.html"))
  file.create(file.path(tmp_out, "sub-02.html"))
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    out(tmp_out)$
    work("/work")

  cmds_all <- plan$commands(batch = TRUE, skip_completed = FALSE)
  cmds_pending <- plan$commands(batch = TRUE, skip_completed = TRUE)

  expect_length(cmds_all, 3)
  expect_length(cmds_pending, 1)
  expect_true(grepl("03", cmds_pending[1]))
})
