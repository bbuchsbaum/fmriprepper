# Tests for engine-specific rendering

test_that("native engine uses specified binary", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native(binary = "/opt/fmriprep/bin/fmriprep")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd <- plan$command()

  # Binary is not quoted (only args are), so check it's at the start
  expect_true(grepl("^/opt/fmriprep/bin/fmriprep ", cmd))
})

test_that("native engine includes all positional args", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("/data/bids", cmd))
  expect_true(grepl("/out", cmd))
  expect_true(grepl("participant", cmd))
})

test_that("docker engine uses wrapper", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_docker(image = "nipreps/fmriprep:23.0.0", wrapper_binary = "/usr/local/bin/fmriprep-docker")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("fmriprep-docker", cmd))
  expect_true(grepl("-i", cmd))
  expect_true(grepl("nipreps/fmriprep:23.0.0", cmd))
})

test_that("docker engine passes work directory", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_docker(image = "nipreps/fmriprep:23.0.0")$
    bids("/data/bids")$
    out("/out")$
    work("/my/work")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("-w", cmd))
  expect_true(grepl("/my/work", cmd))
})

test_that("singularity engine uses correct runtime", {
  fmriprep_defaults_reset()

  # Apptainer
  plan <- fmriprep()$
    engine_singularity(image = "/img.sif", runtime = "apptainer")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd <- plan$command()
  expect_true(grepl("apptainer", cmd))

  # Singularity
  plan2 <- fmriprep()$
    engine_singularity(image = "/img.sif", runtime = "singularity")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd2 <- plan2$command()
  expect_true(grepl("'singularity'", cmd2))
})

test_that("singularity engine includes --cleanenv", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("--cleanenv", cmd))
})

test_that("singularity engine creates bind mounts for paths", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/my/bids")$
    out("/my/out")$
    work("/my/work")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("-B", cmd))
  expect_true(grepl("/my/bids", cmd))
  expect_true(grepl(":ro", cmd))  # BIDS is read-only
  expect_true(grepl("/my/out", cmd))
  expect_true(grepl("/my/work", cmd))
})

test_that("singularity engine maps paths inside container", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/host/bids")$
    out("/host/out")$
    work("/host/work")$
    participant_labels("01")

  cmd <- plan$command()

  # Inside container, paths should be /data, /out, /work
  expect_true(grepl("'/data'", cmd))
  expect_true(grepl("'/out'", cmd))
  expect_true(grepl("'/work'", cmd))
})

test_that("singularity engine includes custom binds", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    bind("/extra/path:/extra")$
    bind("/license:/license:ro")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("/extra/path:/extra", cmd))
  expect_true(grepl("/license:/license:ro", cmd))
})

test_that("singularity engine includes environment variables", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    env_set("MY_VAR", "my_value")$
    env_set("OTHER_VAR", "other value")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("MY_VAR=", cmd))
  expect_true(grepl("my_value", cmd))
  expect_true(grepl("OTHER_VAR=", cmd))
})

test_that("engine_singularity validates runtime argument", {
  fmriprep_defaults_reset()

  expect_error(
    fmriprep()$engine_singularity(image = "/img.sif", runtime = "invalid"),
    "arg"
  )
})

test_that("engine_docker stores all configuration", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_docker(
    image = "nipreps/fmriprep:23.0.0",
    wrapper_binary = "/custom/wrapper"
  )

  expect_equal(plan$engine$type, "docker")
  expect_equal(plan$engine$image, "nipreps/fmriprep:23.0.0")
  expect_equal(plan$engine$docker_wrapper, "/custom/wrapper")
})

test_that("engine_native stores all configuration", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_native(binary = "/custom/fmriprep")

  expect_equal(plan$engine$type, "native")
  expect_equal(plan$engine$binary, "/custom/fmriprep")
})

test_that("engine_singularity stores all configuration", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$engine_singularity(
    image = "/images/fmriprep_23.0.0.sif",
    runtime = "apptainer"
  )

  expect_equal(plan$engine$type, "singularity")
  expect_equal(plan$engine$image, "/images/fmriprep_23.0.0.sif")
  expect_equal(plan$engine$runtime, "apptainer")
})

test_that("switching engines preserves common settings", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/data/bids")$
    out("/out")$
    nprocs(16)

  # Switch to native
  plan$engine_native(binary = "fmriprep")

  expect_equal(plan$engine$type, "native")
  expect_equal(plan$args$nprocs, 16L)
  expect_true(grepl("bids", plan$paths$bids))
})

test_that("per-subject work directory resolves in all engines", {
  fmriprep_defaults_reset()

  for (engine_type in c("native", "docker", "singularity")) {
    plan <- fmriprep()$
      bids("/data/bids")$
      out("/out")$
      work("/work/sub-{subject}")$
      participant_labels(c("01", "02"))

    if (engine_type == "native") {
      plan$engine_native()
    } else if (engine_type == "docker") {
      plan$engine_docker(image = "nipreps/fmriprep:latest")
    } else {
      plan$engine_singularity(image = "/img.sif")
    }

    cmds <- plan$commands(batch = TRUE)

    expect_true(grepl("sub-01", cmds[1]), info = paste("Engine:", engine_type))
    expect_true(grepl("sub-02", cmds[2]), info = paste("Engine:", engine_type))
  }
})
