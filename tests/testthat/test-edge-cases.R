# Tests for edge cases and error handling

test_that("command() fails when multiple subjects set", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02"))

  expect_error(plan$command(), "exactly one")
})

test_that("commands(batch=FALSE) fails without exactly one subject", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  # No subjects
  expect_error(plan$commands(batch = FALSE), "exactly one")

  # Multiple subjects
  plan$participant_labels(c("01", "02"))
  expect_error(plan$commands(batch = FALSE), "exactly one")
})

test_that("run() returns commands in dry_run mode", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02"))

  cmds <- plan$run(dry_run = TRUE)

  expect_type(cmds, "character")
  expect_length(cmds, 2)
  expect_true(grepl("01", cmds[1]))
  expect_true(grepl("02", cmds[2]))
})

test_that("run() fails without processx in non-dry mode", {
  skip_if(requireNamespace("processx", quietly = TRUE))
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  expect_error(plan$run(dry_run = FALSE), "processx")
})

test_that("session_labels sets correct argument", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$session_labels(c("01", "02"))

  expect_equal(plan$args[["session-label"]], c("01", "02"))
})

test_that("task_id sets correct argument", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$task_id("rest")

  expect_equal(plan$args[["task-id"]], "rest")
})

test_that("fs_license sets path and normalizes", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$fs_license("/path/to/license.txt")

  expect_true(grepl("license.txt", plan$args[["fs-license-file"]]))
})

test_that("fs_subjects_dir sets path and normalizes", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$fs_subjects_dir("/path/to/subjects")

  expect_true(grepl("subjects", plan$args[["fs-subjects-dir"]]))
})

test_that("output_spaces handles vector input", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$output_spaces(c("MNI152NLin2009cAsym", "T1w", "fsnative"))

  expect_equal(plan$args[["output-spaces"]],
               c("MNI152NLin2009cAsym", "T1w", "fsnative"))
})

test_that("output_spaces appears in rendered command", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")$
    output_spaces(c("MNI152NLin2009cAsym", "T1w"))

  cmd <- plan$command()

  expect_true(grepl("--output-spaces", cmd))
  expect_true(grepl("MNI152NLin2009cAsym", cmd))
  expect_true(grepl("T1w", cmd))
})

test_that("print method outputs without error", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02"))

  expect_output(print(plan), "FmriprepPlan")
  expect_output(print(plan), "singularity")
  expect_output(print(plan), "bids")
})

test_that("print method handles native engine", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native(binary = "/usr/bin/fmriprep")

  expect_output(print(plan), "native")
  expect_output(print(plan), "/usr/bin/fmriprep")
})

test_that("participant_labels coerces to character", {
  fmriprep_defaults_reset()

  # Numeric inputs should be coerced
  plan <- fmriprep()$participant_labels(c(1, 2, 3))

  expect_type(plan$args[["participant-label"]], "character")
  expect_equal(plan$args[["participant-label"]], c("1", "2", "3"))
})

test_that("participant_labels rejects invalid/unsafe labels", {
  fmriprep_defaults_reset()

  expect_error(fmriprep()$participant_labels("../etc"), "invalid subject label")
  expect_error(fmriprep()$participant_labels("01/02"), "invalid subject label")
  expect_error(fmriprep()$participant_labels("sub-01/../../x"), "invalid subject label")
  expect_error(fmriprep()$participant_labels("01;rm -rf /"), "invalid subject label")
})

test_that("multiple bind calls accumulate", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    bind("/a:/a")$
    bind("/b:/b")$
    bind("/c:/c")

  expect_length(plan$binds, 3)
})

test_that("duplicate binds are deduplicated", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    bind("/a:/a")$
    bind("/b:/b")$
    bind("/a:/a")$  # Duplicate
    bind("/b:/b")   # Duplicate

  expect_length(plan$binds, 2)
})

test_that("env_set requires non-empty name", {
  fmriprep_defaults_reset()

  expect_error(fmriprep()$env_set("", "value"), "non-empty")
})

test_that("env_set rejects invalid/unsafe variable names", {
  fmriprep_defaults_reset()

  expect_error(fmriprep()$env_set("A;B", "x"), "Invalid environment variable name")
  expect_error(fmriprep()$env_set("A=B", "x"), "Invalid environment variable name")
  expect_error(fmriprep()$env_set("A B", "x"), "Invalid environment variable name")
  expect_error(fmriprep()$env_set("$(id)", "x"), "Invalid environment variable name")
})

test_that("env_unset removes variable", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    env_set("VAR1", "value1")$
    env_set("VAR2", "value2")$
    env_unset("VAR1")

  expect_null(plan$env$VAR1)
  expect_equal(plan$env$VAR2, "value2")
})

test_that("resource setters reject non-positive values", {
  fmriprep_defaults_reset()

  expect_error(fmriprep()$nprocs(0), "positive")
  expect_error(fmriprep()$nprocs(-1), "positive")
  expect_error(fmriprep()$omp_nthreads(0), "positive")
  expect_error(fmriprep()$omp_nthreads(-2), "positive")
  expect_error(fmriprep()$mem_mb(0), "positive")
  expect_error(fmriprep()$mem_mb(-100), "positive")
})

test_that("set strips -- prefix from flags", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$set("--my-flag", "value")

  expect_equal(plan$args[["my-flag"]], "value")
  expect_null(plan$args[["--my-flag"]])
})

test_that("work directory template with {sub} alias works", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work/{sub}")$
    participant_labels("ABC")

  cmd <- plan$command()

  expect_true(grepl("ABC", cmd))
})

test_that("assert_ready passes for complete native plan", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  expect_silent(plan$assert_ready())
})

test_that("assert_ready fails for docker without image", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  # Force docker engine without image
  plan$engine <- list(type = "docker", image = NULL)

  expect_error(plan$assert_ready(), "image")
})

test_that("templateflow_home sets bind and both env vars", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$templateflow_home("/cache/templateflow", "/tf")

  expect_true(any(grepl("/cache/templateflow:/tf", plan$binds)))
  expect_equal(plan$env$SINGULARITYENV_TEMPLATEFLOW_HOME, "/tf")
  expect_equal(plan$env$APPTAINERENV_TEMPLATEFLOW_HOME, "/tf")
})

test_that("manifest includes all required columns", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  df <- plan$manifest()

  required_cols <- c("subject", "completed", "engine", "image",
                     "bids_dir", "output_dir", "work_dir", "command")
  expect_true(all(required_cols %in% names(df)))
})

test_that("manifest with include_completed=FALSE filters", {
  fmriprep_defaults_reset()

  tmp_out <- tempfile()
  dir.create(tmp_out)
  file.create(file.path(tmp_out, "sub-01.html"))
  on.exit(unlink(tmp_out, recursive = TRUE))

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out(tmp_out)$
    work("/work")$
    participant_labels(c("01", "02"))

  df_all <- plan$manifest(include_completed = TRUE)
  df_pending <- plan$manifest(include_completed = FALSE)

  expect_equal(nrow(df_all), 2)
  expect_equal(nrow(df_pending), 1)
  expect_equal(df_pending$subject, "02")
})

test_that("empty manifest works", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(character(0))

  df <- plan$manifest()

  expect_equal(nrow(df), 0)
  expect_true("subject" %in% names(df))
})
