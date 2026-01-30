# Additional robustness tests

test_that("plan handles special characters in paths", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/path with spaces/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd <- plan$command()

  # Path with spaces should be quoted

  expect_true(grepl("path with spaces", cmd))
})

test_that("plan handles numeric-like subject labels", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("001", "002", "010"))

  cmds <- plan$commands(batch = TRUE)

  expect_length(cmds, 3)
  # Leading zeros should be preserved
  expect_true(grepl("001", cmds[1]))
  expect_true(grepl("010", cmds[3]))
})

test_that("fluent API returns self for chaining", {
  fmriprep_defaults_reset()

  plan <- fmriprep()

  # Each method should return self
  expect_identical(plan$bids("/bids"), plan)
  expect_identical(plan$out("/out"), plan)
  expect_identical(plan$work("/work"), plan)
  expect_identical(plan$nprocs(8), plan)
  expect_identical(plan$engine_native(), plan)
  expect_identical(plan$bind("/a:/b"), plan)
  expect_identical(plan$env_set("VAR", "val"), plan)
  expect_identical(plan$set("flag", TRUE), plan)
})

test_that("as_call handles empty binds and env", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  # Clear binds and env
  plan$binds <- character(0)
  plan$env <- list()

  expr <- plan$as_call()
  plan2 <- eval(expr)

  expect_length(plan2$binds, 0)
  expect_length(plan2$env, 0)
})

test_that("as_call round-trips Docker engine", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_docker(image = "nipreps/fmriprep:23.0.0", wrapper_binary = "/custom/wrapper")$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  plan2 <- eval(plan$as_call())

  expect_equal(plan2$engine$type, "docker")
  expect_equal(plan2$engine$image, "nipreps/fmriprep:23.0.0")
  expect_equal(plan2$engine$docker_wrapper, "/custom/wrapper")
})

test_that("as_call round-trips Singularity engine", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif", runtime = "singularity")$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  plan2 <- eval(plan$as_call())

  expect_equal(plan2$engine$type, "singularity")
  expect_equal(plan2$engine$image, "/img.sif")
  expect_equal(plan2$engine$runtime, "singularity")
})

test_that("as_call round-trips session and task filters", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    session_labels(c("01", "02"))$
    task_id("rest")

  plan2 <- eval(plan$as_call())

  expect_equal(plan2$args[["session-label"]], c("01", "02"))
  expect_equal(plan2$args[["task-id"]], "rest")
})

test_that("as_call round-trips FreeSurfer paths", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    fs_license("/license.txt")$
    fs_subjects_dir("/subjects")

  plan2 <- eval(plan$as_call())

  expect_true(grepl("license.txt", plan2$args[["fs-license-file"]]))
  expect_true(grepl("subjects", plan2$args[["fs-subjects-dir"]]))
})

test_that("defaults are applied at construction time", {
  fmriprep_defaults_reset()
  fmriprep_defaults_set(args = list(nprocs = 32))

  plan <- fmriprep()

  expect_equal(plan$args$nprocs, 32)

  fmriprep_defaults_reset()
})

test_that("explicit settings override defaults", {
  fmriprep_defaults_reset()
  fmriprep_defaults_set(args = list(nprocs = 32))

  plan <- fmriprep()$nprocs(8)

  expect_equal(plan$args$nprocs, 8L)

  fmriprep_defaults_reset()
})

test_that("with_fmriprep_defaults is isolated", {
  fmriprep_defaults_reset()
  fmriprep_defaults_set(args = list(nprocs = 10))

  outer_nprocs <- fmriprep_defaults()$args$nprocs

  inner_result <- with_fmriprep_defaults(
    args = list(nprocs = 50),
    expr = {
      fmriprep_defaults()$args$nprocs
    }
  )

  after_nprocs <- fmriprep_defaults()$args$nprocs

  expect_equal(outer_nprocs, 10)
  expect_equal(inner_result, 50)
  expect_equal(after_nprocs, 10)

  fmriprep_defaults_reset()
})

test_that("write_manifest respects batch=FALSE", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp <- tempfile(fileext = ".tsv")
  on.exit(unlink(tmp))

  # batch=FALSE with exactly one subject should work
  plan$write_manifest(tmp, format = "tsv", batch = FALSE)

  df <- read.table(tmp, header = TRUE, sep = "\t", stringsAsFactors = FALSE,
                   colClasses = c(subject = "character"))
  expect_equal(nrow(df), 1)
})

test_that("commands handles mixed completed/pending subjects correctly", {
  fmriprep_defaults_reset()

  tmp_out <- tempfile()
  dir.create(tmp_out)
  # Mark subjects 01, 03, 05 as completed
  file.create(file.path(tmp_out, "sub-01.html"))
  file.create(file.path(tmp_out, "sub-03.html"))
  file.create(file.path(tmp_out, "sub-05.html"))
  on.exit(unlink(tmp_out, recursive = TRUE))

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out(tmp_out)$
    work("/work")$
    participant_labels(c("01", "02", "03", "04", "05"))

  cmds <- plan$commands(batch = TRUE, skip_completed = TRUE)

  expect_length(cmds, 2)  # Only 02 and 04
  expect_true(grepl("02", cmds[1]))
  expect_true(grepl("04", cmds[2]))
})

test_that("multiple output_spaces are rendered correctly", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")$
    output_spaces(c("MNI152NLin2009cAsym:res-2", "T1w", "fsaverage:den-10k"))

  cmd <- plan$command()

  expect_true(grepl("--output-spaces", cmd))
  # Each space should appear
  expect_true(grepl("MNI152NLin2009cAsym:res-2", cmd))
  expect_true(grepl("T1w", cmd))
  expect_true(grepl("fsaverage:den-10k", cmd))
})

test_that("boolean flag FALSE is omitted from command", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")$
    set("some-flag", FALSE)

  cmd <- plan$command()

  expect_false(grepl("--some-flag", cmd))
})

test_that("NULL values in args are omitted from command", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  plan$args[["null-arg"]] <- NULL

  cmd <- plan$command()

  expect_false(grepl("null-arg", cmd))
})

test_that("discover_subjects handles various naming patterns", {
  fmriprep_defaults_reset()

  tmp <- tempfile()
  dir.create(tmp)
  # Various valid subject naming patterns
  dir.create(file.path(tmp, "sub-01"))
  dir.create(file.path(tmp, "sub-A1"))
  dir.create(file.path(tmp, "sub-CTRL01"))
  dir.create(file.path(tmp, "sub-patient001"))
  # Invalid patterns (should be ignored)
  dir.create(file.path(tmp, "sub-"))        # No label
  dir.create(file.path(tmp, "subject-01"))  # Wrong prefix
  # Note: Sub-01 (case difference) not tested due to case-insensitive filesystems
  on.exit(unlink(tmp, recursive = TRUE))

  plan <- fmriprep()$engine_native()$bids(tmp)
  subs <- plan$discover_subjects()

  expect_equal(sort(subs), sort(c("01", "A1", "CTRL01", "patient001")))
})

test_that("preset_hpc binds templateflow when env var set", {
  fmriprep_defaults_reset()

  tmp_tf <- tempfile()
  dir.create(tmp_tf)
  # Normalize to match how preset_hpc normalizes the path
  tmp_tf_norm <- normalizePath(tmp_tf, mustWork = FALSE)
  on.exit(unlink(tmp_tf, recursive = TRUE))

  old <- Sys.getenv("TEMPLATEFLOW_HOME")
  Sys.setenv(TEMPLATEFLOW_HOME = tmp_tf)
  on.exit(Sys.setenv(TEMPLATEFLOW_HOME = old), add = TRUE)

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    preset_hpc(work_per_subject = FALSE, resource_monitor = FALSE,
               infer_slurm_cpus = FALSE, bind_templateflow_from_env = TRUE,
               fs_license_from_env = FALSE)

  expect_true(any(grepl(tmp_tf_norm, plan$binds, fixed = TRUE)))
  expect_false(is.null(plan$env$SINGULARITYENV_TEMPLATEFLOW_HOME))
  expect_false(is.null(plan$env$APPTAINERENV_TEMPLATEFLOW_HOME))
})

test_that("preset_hpc sets fs_license from env", {
  fmriprep_defaults_reset()

  tmp_license <- tempfile()
  writeLines("license content", tmp_license)
  on.exit(unlink(tmp_license))

  old <- Sys.getenv("FS_LICENSE")
  Sys.setenv(FS_LICENSE = tmp_license)
  on.exit(Sys.setenv(FS_LICENSE = old), add = TRUE)

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    preset_hpc(work_per_subject = FALSE, resource_monitor = FALSE,
               infer_slurm_cpus = FALSE, bind_templateflow_from_env = FALSE)

  expect_true(grepl(basename(tmp_license), plan$args[["fs-license-file"]]))
})
