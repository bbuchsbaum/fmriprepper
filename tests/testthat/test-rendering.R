# Tests for command rendering

test_that("native command rendering produces valid shell commands", {
  plan <- fmriprep()$
    engine_native(binary = "fmriprep")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")$
    nprocs(16)$
    notrack(TRUE)

  cmd <- plan$command()

  expect_type(cmd, "character")
  expect_length(cmd, 1)
  expect_true(grepl("^fmriprep", cmd))
  expect_true(grepl("/data/bids", cmd))
  expect_true(grepl("participant", cmd))
  expect_true(grepl("--nprocs", cmd))
  expect_true(grepl("--notrack", cmd))
  expect_true(grepl("--participant-label", cmd))
})

test_that("docker command rendering uses wrapper syntax", {
  plan <- fmriprep()$
    engine_docker(image = "nipreps/fmriprep:23.0.0")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  cmd <- plan$command()

  expect_true(grepl("fmriprep-docker", cmd))
  expect_true(grepl("-i", cmd))
  expect_true(grepl("nipreps/fmriprep:23.0.0", cmd))
})

test_that("singularity command rendering includes binds and env", {
  plan <- fmriprep()$
    engine_singularity(image = "/images/fmriprep.sif", runtime = "apptainer")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")$
    bind("/extra:/extra")$
    env_set("MY_VAR", "myvalue")

  cmd <- plan$command()

  expect_true(grepl("MY_VAR=", cmd))
  expect_true(grepl("apptainer", cmd))
  expect_true(grepl("run", cmd))
  expect_true(grepl("--cleanenv", cmd))
  expect_true(grepl("-B", cmd))
  expect_true(grepl("/data:ro", cmd))
  expect_true(grepl("/out", cmd))
  expect_true(grepl("/work", cmd))
  expect_true(grepl("/extra:/extra", cmd))
  expect_true(grepl("/images/fmriprep.sif", cmd))
})

test_that("commands() returns vector for batch", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02", "03"))

  cmds <- plan$commands(batch = TRUE)

  expect_type(cmds, "character")
  expect_length(cmds, 3)
  expect_true(grepl("01", cmds[1]))
  expect_true(grepl("02", cmds[2]))
  expect_true(grepl("03", cmds[3]))
})

test_that("work directory template is resolved", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work/sub-{subject}")$
    participant_labels(c("01", "02"))

  cmds <- plan$commands(batch = TRUE)

  expect_true(grepl("sub-01", cmds[1]))
  expect_true(grepl("sub-02", cmds[2]))
})

test_that("{sub} template also works", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work/sub-{sub}")$
    participant_labels("ABC")

  cmd <- plan$command()

  expect_true(grepl("sub-ABC", cmd))
})

test_that("boolean flags rendered without values", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")$
    notrack(TRUE)$
    skip_bids_validation(TRUE)

  cmd <- plan$command()

  expect_true(grepl("--notrack", cmd))
  expect_true(grepl("--skip_bids_validation", cmd))
  # Should not have values after these flags (e.g., not "--notrack TRUE")
  expect_false(grepl("--notrack 'TRUE'", cmd))
  expect_false(grepl("--notrack TRUE", cmd))
})

test_that("FALSE flags are omitted", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")$
    notrack(FALSE)

  cmd <- plan$command()

  expect_false(grepl("--notrack", cmd))
})
