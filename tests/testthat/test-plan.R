# Tests for FmriprepPlan class

test_that("fmriprep() creates a plan object", {
  fmriprep_defaults_reset()
  plan <- fmriprep()

  expect_s3_class(plan, "FmriprepPlan")
  expect_equal(plan$engine$type, "singularity")
  expect_true(plan$args$notrack)
})

test_that("fluent API chaining works correctly", {
  fmriprep_defaults_reset()
  plan <- fmriprep()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    nprocs(16)

  expect_s3_class(plan, "FmriprepPlan")
  expect_true(grepl("bids$", plan$paths$bids) || grepl("/data/bids", plan$paths$bids))
  expect_equal(plan$args$nprocs, 16L)
})

test_that("engine_native sets correct engine type", {
  plan <- fmriprep()$engine_native(binary = "/usr/local/bin/fmriprep")

  expect_equal(plan$engine$type, "native")
  expect_equal(plan$engine$binary, "/usr/local/bin/fmriprep")
})

test_that("engine_docker sets correct engine type", {
  plan <- fmriprep()$engine_docker(image = "nipreps/fmriprep:23.0.0")

  expect_equal(plan$engine$type, "docker")
  expect_equal(plan$engine$image, "nipreps/fmriprep:23.0.0")
})

test_that("engine_singularity sets correct engine type", {
  plan <- fmriprep()$engine_singularity(image = "/images/fmriprep.sif", runtime = "apptainer")

  expect_equal(plan$engine$type, "singularity")
  expect_equal(plan$engine$image, "/images/fmriprep.sif")
  expect_equal(plan$engine$runtime, "apptainer")
})

test_that("participant_labels sets correct argument", {
  plan <- fmriprep()$participant_labels(c("01", "02", "03"))

  expect_equal(plan$args[["participant-label"]], c("01", "02", "03"))
})

test_that("resource arguments convert to integer", {
  plan <- fmriprep()$
    nprocs(16.5)$
    omp_nthreads(8.9)$
    mem_mb(32000.1)

  expect_equal(plan$args$nprocs, 16L)
  expect_equal(plan$args[["omp-nthreads"]], 8L)
  expect_equal(plan$args$mem, 32000L)
})

test_that("output_layout validates input", {
  plan <- fmriprep()$output_layout("bids")
  expect_equal(plan$args[["output-layout"]], "bids")

  plan <- fmriprep()$output_layout("legacy")
  expect_equal(plan$args[["output-layout"]], "legacy")

  expect_error(fmriprep()$output_layout("invalid"))
})

test_that("set() allows arbitrary flags", {
  plan <- fmriprep()$
    set("custom-flag", "value")$
    set("bool-flag", TRUE)

  expect_equal(plan$args[["custom-flag"]], "value")
  expect_true(plan$args[["bool-flag"]])
})

test_that("set() strips -- prefix", {
  plan <- fmriprep()$set("--my-flag", 42)

  expect_equal(plan$args[["my-flag"]], 42)
  expect_null(plan$args[["--my-flag"]])
})

test_that("bind() accumulates unique binds", {
  plan <- fmriprep()$
    bind("/host1:/container1")$
    bind("/host2:/container2")$
    bind("/host1:/container1")  # Duplicate

  expect_length(plan$binds, 2)
  expect_true("/host1:/container1" %in% plan$binds)
  expect_true("/host2:/container2" %in% plan$binds)
})

test_that("session_labels() validates and strips ses- prefix", {
  plan <- fmriprep()$session_labels(c("ses-01", "02"))
  expect_equal(plan$args[["session-label"]], c("01", "02"))
  expect_error(fmriprep()$session_labels("bad-01"), "invalid session label")
})

test_that("task_id() validates and strips task- prefix", {
  plan <- fmriprep()$task_id("task-rest")
  expect_equal(plan$args[["task-id"]], "rest")
  expect_error(fmriprep()$task_id("bad-rest"), "invalid task id")
})

test_that("bind() validates bind spec format", {
  expect_error(fmriprep()$bind("no_colon"), "invalid bind spec")
  expect_error(fmriprep()$bind("/host:container"), "container path must be absolute")
  expect_error(fmriprep()$bind("/host:/container:badopt"), "invalid bind spec options")
})

test_that("env_set and env_unset manage environment", {
  plan <- fmriprep()$
    env_set("MY_VAR", "value1")$
    env_set("OTHER_VAR", "value2")

  expect_equal(plan$env$MY_VAR, "value1")
  expect_equal(plan$env$OTHER_VAR, "value2")

  plan$env_unset("MY_VAR")
  expect_null(plan$env$MY_VAR)
  expect_equal(plan$env$OTHER_VAR, "value2")
})

test_that("env_set requires non-empty name", {
  expect_error(fmriprep()$env_set("", "value"), "non-empty")
})

test_that("templateflow_home sets bind and both env vars", {
  plan <- fmriprep()$templateflow_home("/cache/templateflow")

  expect_true(any(grepl("/cache/templateflow", plan$binds)))
  expect_false(is.null(plan$env$SINGULARITYENV_TEMPLATEFLOW_HOME))
  expect_false(is.null(plan$env$APPTAINERENV_TEMPLATEFLOW_HOME))
})

test_that("assert_ready fails when bids path not set", {
  fmriprep_defaults_reset()
  # Clear defaults to ensure clean state
  old_opts <- options(fmriprep.defaults = list(paths = list(bids = NULL, out = NULL, work = NULL)))
  on.exit(options(old_opts))

  plan <- fmriprep()$engine_singularity(image = "/img.sif")

  expect_error(plan$assert_ready(), "bids")

  plan$bids("/data/bids")
  expect_error(plan$assert_ready(), "out")

  plan$out("/out")
  expect_error(plan$assert_ready(), "work")

  plan$work("/work")
  expect_silent(plan$assert_ready())
})

test_that("assert_ready fails when container image not set", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    bids("/data/bids")$
    out("/out")$
    work("/work")

  # Default is singularity with no image
  expect_error(plan$assert_ready(), "image")

  plan$engine_native()
  expect_silent(plan$assert_ready())
})

test_that("subject_status always includes completed_vec", {
  fmriprep_defaults_reset()
  st <- fmriprep()$subject_status()
  expect_true("completed_vec" %in% names(st))
  expect_type(st$completed_vec, "logical")
})

test_that("can_render is non-throwing and reflects readiness", {
  fmriprep_defaults_reset()
  expect_false(fmriprep()$can_render())

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")
  expect_true(plan$can_render())
})

test_that("get_subjects and n_subjects work with explicit labels", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$participant_labels(c("01", "02"))
  expect_equal(plan$get_subjects(batch = FALSE), c("01", "02"))
  expect_equal(plan$n_subjects(batch = FALSE), 2L)
})

test_that("get_subjects can filter completed subjects when out() is set", {
  fmriprep_defaults_reset()

  outdir <- tempfile("fmriprepper-out-")
  dir.create(outdir)
  on.exit(unlink(outdir, recursive = TRUE))

  file.create(file.path(outdir, "sub-01.html"))

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out(outdir)$
    work("/work")$
    participant_labels(c("01", "02"))

  expect_equal(plan$get_subjects(batch = FALSE, include_completed = FALSE), "02")
  expect_equal(plan$n_subjects(batch = FALSE, include_completed = FALSE), 1L)
})
