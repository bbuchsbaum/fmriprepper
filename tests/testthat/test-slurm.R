# Tests for Slurm array job generation

test_that("write_slurm_array creates valid bash script", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02", "03"))

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest)

  expect_true(file.exists(tmp_script))

  script <- readLines(tmp_script)
  script_text <- paste(script, collapse = "\n")

  # Check shebang
  expect_equal(script[1], "#!/usr/bin/env bash")

  # Check SBATCH directives
  expect_true(any(grepl("#SBATCH --job-name=fmriprep", script)))
  expect_true(any(grepl("#SBATCH --cpus-per-task=16", script)))
  expect_true(any(grepl("#SBATCH --mem=32G", script)))
  expect_true(any(grepl("#SBATCH --time=24:00:00", script)))
  expect_true(any(grepl("#SBATCH --array=1-3", script)))  # 3 subjects

  # Check manifest variable
  expect_true(grepl("MANIFEST=", script_text))

  # Check command extraction
  expect_true(grepl("cmd_col", script_text))
  expect_true(grepl("SLURM_ARRAY_TASK_ID", script_text))
})

test_that("write_slurm_array uses custom job parameters", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  plan$write_slurm_array(
    tmp_script,
    manifest_path = tmp_manifest,
    job_name = "my_fmriprep",
    cpus_per_task = 8,
    mem = "64G",
    time = "48:00:00",
    partition = "gpu",
    log_dir = "my_logs"
  )

  script <- readLines(tmp_script)

  expect_true(any(grepl("#SBATCH --job-name=my_fmriprep", script)))
  expect_true(any(grepl("#SBATCH --cpus-per-task=8", script)))
  expect_true(any(grepl("#SBATCH --mem=64G", script)))
  expect_true(any(grepl("#SBATCH --time=48:00:00", script)))
  expect_true(any(grepl("#SBATCH --partition=gpu", script)))
  expect_true(any(grepl("my_logs", script)))
})

test_that("write_slurm_array includes skip_completed logic by default", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, skip_completed = TRUE)

  script_text <- paste(readLines(tmp_script), collapse = "\n")

  expect_true(grepl("completed_col", script_text))
  expect_true(grepl("done_flag", script_text))
  expect_true(grepl("Completed=TRUE", script_text))
})

test_that("write_slurm_array omits skip logic when disabled", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, skip_completed = FALSE)

  script_text <- paste(readLines(tmp_script), collapse = "\n")

  expect_false(grepl("done_flag", script_text))
})

test_that("write_slurm_array refuses to overwrite without flag", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest)

  expect_error(plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest), "exists")
  expect_silent(plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, overwrite = TRUE))
})

test_that("write_slurm_array handles single subject", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest)

  script <- readLines(tmp_script)
  expect_true(any(grepl("#SBATCH --array=1-1", script)))
})

test_that("write_slurm_array rejects unsafe job parameters", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")

  expect_error(
    plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, job_name = "bad\nname"),
    "newlines"
  )

  expect_error(
    plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, job_name = "bad name"),
    "whitespace"
  )

  expect_error(
    plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, cpus_per_task = 0),
    "positive"
  )
})

test_that("write_slurm_array refuses symlink manifest by default", {
  fmriprep_defaults_reset()
  skip_if_not(.Platform$OS.type == "unix")

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_link <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_link)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  ok <- file.symlink(tmp_manifest, tmp_link)
  skip_if_not(isTRUE(ok))

  expect_error(
    plan$write_slurm_array(tmp_script, manifest_path = tmp_link),
    "symlink"
  )

  expect_silent(
    plan$write_slurm_array(tmp_script, manifest_path = tmp_link, allow_untrusted_manifest = TRUE, overwrite = TRUE)
  )
})

test_that("write_slurm_array errors on manifest with header only", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  writeLines("subject\tcommand\tcompleted", tmp_manifest)
  expect_error(plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest), "no data rows")
})

test_that("write_slurm_array script normalizes CRLF when parsing manifest", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  # Force CRLF line endings
  lines <- readLines(tmp_manifest, warn = FALSE)
  writeLines(paste0(lines, "\r"), tmp_manifest, sep = "\n")

  plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest)
  script_text <- paste(readLines(tmp_script, warn = FALSE), collapse = "\n")
  expect_true(grepl("tr -d \\$'\\\\r'", script_text))
})

test_that("write_slurm_array supports packed mode to fill a node", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    nprocs(25)$
    participant_labels(sprintf("%02d", 1:5))

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, cpus_per_task = 100, pack = TRUE)

  script <- readLines(tmp_script, warn = FALSE)
  script_text <- paste(script, collapse = "\n")

  # 5 subjects, 4 per job => 2 array tasks
  expect_true(any(grepl("#SBATCH --array=1-2", script)))
  expect_true(grepl("CHUNK_SIZE=4", script_text))
  expect_true(grepl("PARALLEL=4", script_text))
  expect_true(grepl("CPUS_PER_SUBJECT=25", script_text))
  expect_true(grepl("LAUNCHER='srun'", script_text))
  expect_true(grepl("srun --exclusive", script_text))
})

test_that("write_slurm_array packed mode requires cpus_per_subject", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp_manifest <- tempfile(fileext = ".tsv")
  tmp_script <- tempfile(fileext = ".sh")
  on.exit({
    unlink(tmp_manifest)
    unlink(tmp_script)
  })

  plan$write_manifest(tmp_manifest, format = "tsv")
  expect_error(
    plan$write_slurm_array(tmp_script, manifest_path = tmp_manifest, cpus_per_task = 100, pack = TRUE),
    "cpus_per_subject"
  )
})
