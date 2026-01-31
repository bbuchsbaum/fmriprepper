# Tests for new convenience features

# ---- Output Space Shortcuts ----

test_that("spaces_volumetric sets MNI space", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$spaces_volumetric()

  expect_equal(plan$args[["output-spaces"]], "MNI152NLin2009cAsym:res-2")
})

test_that("spaces_volumetric accepts custom resolution", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$spaces_volumetric(res = "1")

  expect_equal(plan$args[["output-spaces"]], "MNI152NLin2009cAsym:res-1")
})

test_that("spaces_surface sets fsaverage and fsLR", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$spaces_surface()
  spaces <- plan$args[["output-spaces"]]

  expect_length(spaces, 2)
  expect_true(any(grepl("fsaverage", spaces)))
  expect_true(any(grepl("fsLR", spaces)))
})

test_that("spaces_native sets T1w and fsnative", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$spaces_native()
  spaces <- plan$args[["output-spaces"]]

  expect_true("T1w" %in% spaces)
  expect_true("fsnative" %in% spaces)
})

test_that("spaces_all sets comprehensive spaces", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$spaces_all()
  spaces <- plan$args[["output-spaces"]]

  expect_true(length(spaces) >= 5)
  expect_true(any(grepl("MNI152NLin2009cAsym", spaces)))
  expect_true("T1w" %in% spaces)
  expect_true("fsnative" %in% spaces)
  expect_true(any(grepl("fsaverage", spaces)))
  expect_true(any(grepl("fsLR", spaces)))
})

test_that("spaces methods return self for chaining", {
  fmriprep_defaults_reset()

  plan <- fmriprep()
  expect_identical(plan$spaces_volumetric(), plan)
  expect_identical(plan$spaces_surface(), plan)
  expect_identical(plan$spaces_native(), plan)
  expect_identical(plan$spaces_all(), plan)
})

# ---- Discovery Methods ----

test_that("discover_sessions finds sessions in BIDS", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "ses-baseline"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-01", "ses-followup"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-02", "ses-baseline"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$bids(tmp)
  sessions <- plan$discover_sessions()

  expect_equal(sort(sessions), c("baseline", "followup"))
})

test_that("discover_sessions returns empty for no sessions", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "anat"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$bids(tmp)
  sessions <- plan$discover_sessions()

  expect_length(sessions, 0)
})

test_that("discover_tasks finds tasks from BOLD files", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-nback_bold.nii.gz"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$bids(tmp)
  tasks <- plan$discover_tasks()

  expect_equal(sort(tasks), c("nback", "rest"))
})

# ---- Filter Method ----

test_that("filter sets subjects", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$filter(subjects = c("01", "02"))

  expect_equal(plan$args[["participant-label"]], c("01", "02"))
})

test_that("filter sets sessions", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$filter(sessions = c("baseline", "followup"))

  expect_equal(plan$args[["session-label"]], c("baseline", "followup"))
})

test_that("filter sets tasks", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$filter(tasks = c("rest", "nback"))

  expect_equal(plan$args[["task-id"]], c("rest", "nback"))
})

test_that("filter sets runs", {
  fmriprep_defaults_reset()

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  old <- Sys.getenv("FMRIPREPPER_FILTER_DIR", unset = NA_character_)
  Sys.setenv(FMRIPREPPER_FILTER_DIR = tmp_dir)
  on.exit({
    if (!is.na(old)) Sys.setenv(FMRIPREPPER_FILTER_DIR = old) else Sys.unsetenv("FMRIPREPPER_FILTER_DIR")
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  plan <- fmriprep()$filter(runs = 1:3)

  path <- plan$args[["bids-filter-file"]]
  expect_true(nzchar(path))
  expect_true(file.exists(path))
  txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_true(grepl("\"run\"", txt, fixed = TRUE))
  expect_true(grepl("\"1\"", txt) || grepl("\"01\"", txt))
})

test_that("filter combines multiple filters", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$filter(
    subjects = "01",
    sessions = "baseline",
    tasks = "rest"
  )

  expect_equal(plan$args[["participant-label"]], "01")
  expect_equal(plan$args[["session-label"]], "baseline")
  expect_equal(plan$args[["task-id"]], "rest")
})

test_that("filter validates run numbers", {
  fmriprep_defaults_reset()

  expect_error(fmriprep()$filter(runs = -1), "positive integers")
  expect_error(fmriprep()$filter(runs = c(1, NA)), "positive integers")
})

test_that("filter returns self for chaining", {
  fmriprep_defaults_reset()

  plan <- fmriprep()
  expect_identical(plan$filter(subjects = "01"), plan)
})

# ---- Batch Waves ----

test_that("batch_waves splits subjects into groups", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/bids")$
    out("/out")$
    work("/work")$
    participant_labels(sprintf("%02d", 1:25))

  waves <- plan$batch_waves(size = 10)

  expect_length(waves, 3)
  expect_equal(length(waves[[1]]), 10)
  expect_equal(length(waves[[2]]), 10)
  expect_equal(length(waves[[3]]), 5)
  expect_equal(names(waves), c("wave_1", "wave_2", "wave_3"))
})

test_that("batch_waves handles single wave", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02", "03"))

  waves <- plan$batch_waves(size = 10)

  expect_length(waves, 1)
  expect_equal(waves[[1]], c("01", "02", "03"))
})

test_that("batch_waves respects skip_completed", {
  fmriprep_defaults_reset()

  tmp_out <- tempfile()
  dir.create(tmp_out)
  file.create(file.path(tmp_out, "sub-01.html"))
  file.create(file.path(tmp_out, "sub-02.html"))
  on.exit(unlink(tmp_out, recursive = TRUE))

  plan <- fmriprep()$
    engine_native()$
    bids("/bids")$
    out(tmp_out)$
    work("/work")$
    participant_labels(sprintf("%02d", 1:5))

  waves <- plan$batch_waves(size = 10, skip_completed = TRUE)

  expect_length(waves, 1)
  expect_equal(waves[[1]], c("03", "04", "05"))
})

test_that("batch_waves returns empty for no subjects", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/bids")$
    out("/out")$
    work("/work")$
    participant_labels(character(0))

  waves <- plan$batch_waves()

  expect_length(waves, 0)
})

test_that("batch_waves validates size", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01"))

  expect_error(plan$batch_waves(size = 0), "size")
  expect_error(plan$batch_waves(size = NA), "size")
})

test_that("write_wave_manifests restores participant labels on error", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  dir.create(file.path(tmp_bids, "sub-01", "anat"), recursive = TRUE)
  file.create(file.path(tmp_bids, "sub-01", "anat", "sub-01_T1w.nii.gz"))
  on.exit(unlink(c(tmp_bids, tmp_out, tmp_work), recursive = TRUE))

  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)$
    participant_labels(c("01"))$
    nprocs(1)$
    omp_nthreads(1)$
    mem_mb(1000)

  original <- plan$args[["participant-label"]]
  expect_error(
    plan$write_wave_manifests(file.path(tempfile(), "wave{wave}.tsv")),
    "Output directory does not exist"
  )
  expect_identical(plan$args[["participant-label"]], original)
})

# ---- Dry Run ----

test_that("dry_run returns structured results", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  dir.create(file.path(tmp_bids, "sub-01"))
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)$
    participant_labels("01")

  result <- plan$dry_run(verbose = FALSE)

  expect_type(result, "list")
  expect_true("ok" %in% names(result))
  expect_true("checks" %in% names(result))
  expect_true("n_subjects" %in% names(result))
})

test_that("dry_run detects missing BIDS directory", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/nonexistent/bids")$
    out("/out")$
    work("/work")

  result <- plan$dry_run(verbose = FALSE)

  expect_false(result$ok)
})

test_that("dry_run generates sample command structure", {
  fmriprep_defaults_reset()

  tmp_bids <- tempfile()
  tmp_out <- tempfile()
  tmp_work <- tempfile()
  dir.create(tmp_bids)
  dir.create(tmp_out)
  dir.create(tmp_work)
  dir.create(file.path(tmp_bids, "sub-01"))
  on.exit({
    unlink(tmp_bids, recursive = TRUE)
    unlink(tmp_out, recursive = TRUE)
    unlink(tmp_work, recursive = TRUE)
  })

  plan <- fmriprep()$
    engine_native()$
    bids(tmp_bids)$
    out(tmp_out)$
    work(tmp_work)$
    participant_labels("01")

  result <- plan$dry_run(verbose = FALSE)

  # sample_command should be present in result structure
  expect_true("sample_command" %in% names(result))
  # n_subjects should reflect our setup
  expect_equal(result$n_subjects, 1)
})

# ---- Estimate Resources ----

test_that("estimate_resources analyzes dataset", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  dir.create(file.path(tmp, "sub-01", "func"), recursive = TRUE)
  dir.create(file.path(tmp, "sub-02", "func"), recursive = TRUE)
  file.create(file.path(tmp, "sub-01", "func", "sub-01_task-rest_bold.nii.gz"))
  file.create(file.path(tmp, "sub-02", "func", "sub-02_task-rest_bold.nii.gz"))
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$bids(tmp)
  result <- plan$estimate_resources(verbose = FALSE)

  expect_type(result, "list")
  expect_equal(result$n_subjects, 2)
  expect_true("recommendations" %in% names(result))
  expect_true("nprocs" %in% names(result$recommendations))
  expect_true("mem_mb" %in% names(result$recommendations))
})

test_that("estimate_resources requires BIDS directory", {
  fmriprep_defaults_reset()

  plan <- fmriprep()

  expect_error(plan$estimate_resources(), "bids\\(\\)")
})

# ---- Configuration Profiles ----

test_that("save_profile and load_profile round-trip", {
  fmriprep_defaults_reset()

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    nprocs(16)$
    mem_mb(32000)$
    bind("/data:/data")

  suppressMessages(plan$save_profile("test_profile", path = tmp_dir))

  # Create new plan and load profile
  plan2 <- fmriprep()
  suppressMessages(plan2$load_profile("test_profile", path = tmp_dir))

  expect_equal(plan2$engine$image, "/img.sif")
  expect_equal(plan2$args$nprocs, 16L)
  expect_equal(plan2$args$mem, 32000L)
  expect_true(any(grepl("/data:/data", plan2$binds)))
})

test_that("list_profiles finds saved profiles", {
  fmriprep_defaults_reset()

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  plan <- fmriprep()$engine_native()
  suppressMessages(plan$save_profile("profile1", path = tmp_dir))
  suppressMessages(plan$save_profile("profile2", path = tmp_dir))

  profiles <- plan$list_profiles(path = tmp_dir)

  expect_true("profile1" %in% profiles)
  expect_true("profile2" %in% profiles)
})

test_that("save_profile validates name", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native()

  expect_error(plan$save_profile(""), "non-empty")
  expect_error(plan$save_profile("bad name"), "alphanumeric")
  expect_error(plan$save_profile("bad/name"), "alphanumeric")
})

test_that("save_profile respects overwrite flag", {
  fmriprep_defaults_reset()

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  plan <- fmriprep()$engine_native()
  suppressMessages(plan$save_profile("test", path = tmp_dir))

  expect_error(plan$save_profile("test", path = tmp_dir), "already exists")
  expect_message(plan$save_profile("test", path = tmp_dir, overwrite = TRUE), "saved")
})

test_that("load_profile with merge=FALSE replaces config", {
  fmriprep_defaults_reset()

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  # Save a profile with specific settings
  plan1 <- fmriprep()$
    engine_native()$
    nprocs(8)
  suppressMessages(plan1$save_profile("minimal", path = tmp_dir))

  # Create plan with different settings
  plan2 <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    nprocs(32)$
    bind("/extra:/extra")

  # Load with merge=FALSE
  suppressMessages(plan2$load_profile("minimal", path = tmp_dir, merge = FALSE))

  expect_equal(plan2$args$nprocs, 8L)
  # Engine should be replaced
  expect_equal(plan2$engine$type, "native")
})

test_that("load_profile errors for missing profile", {
  fmriprep_defaults_reset()

  plan <- fmriprep()

  expect_error(plan$load_profile("nonexistent"), "not found")
})

# ---- Chaining verification ----

test_that("all new methods support chaining", {
  fmriprep_defaults_reset()

  plan <- fmriprep()

  # These should all return self
  expect_identical(plan$spaces_volumetric(), plan)
  expect_identical(plan$spaces_surface(), plan)
  expect_identical(plan$spaces_native(), plan)
  expect_identical(plan$spaces_all(), plan)
  expect_identical(plan$filter(subjects = "01"), plan)
})
