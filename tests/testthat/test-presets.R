# Tests for presets

test_that("preset_hpc sets notrack", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    preset_hpc(work_per_subject = FALSE, resource_monitor = FALSE,
               infer_slurm_cpus = FALSE, bind_templateflow_from_env = FALSE,
               fs_license_from_env = FALSE)

  expect_true(plan$args$notrack)
})

test_that("preset_hpc adds {subject} template to work path", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    work("/work/fmriprep")$
    preset_hpc(resource_monitor = FALSE, infer_slurm_cpus = FALSE,
               bind_templateflow_from_env = FALSE, fs_license_from_env = FALSE)

  expect_true(grepl("\\{subject\\}", plan$paths$work))
})

test_that("preset_hpc does not modify already-templated work path", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    work("/work/custom-{subject}-dir")$
    preset_hpc(resource_monitor = FALSE, infer_slurm_cpus = FALSE,
               bind_templateflow_from_env = FALSE, fs_license_from_env = FALSE)

  expect_equal(plan$paths$work, normalizePath("/work/custom-{subject}-dir", mustWork = FALSE))
})

test_that("preset_hpc sets resource_monitor flag", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    preset_hpc(work_per_subject = FALSE, infer_slurm_cpus = FALSE,
               bind_templateflow_from_env = FALSE, fs_license_from_env = FALSE)

  expect_true(plan$args[["resource-monitor"]])
})

test_that("preset_hpc infers nprocs from SLURM_CPUS_PER_TASK", {
  fmriprep_defaults_reset()

  # Set env var temporarily
  old <- Sys.getenv("SLURM_CPUS_PER_TASK")
  Sys.setenv(SLURM_CPUS_PER_TASK = "24")
  on.exit(Sys.setenv(SLURM_CPUS_PER_TASK = old))

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    preset_hpc(work_per_subject = FALSE, resource_monitor = FALSE,
               bind_templateflow_from_env = FALSE, fs_license_from_env = FALSE)

  expect_equal(plan$args$nprocs, 24L)
})

test_that("preset_hpc does not override existing nprocs", {
  fmriprep_defaults_reset()

  old <- Sys.getenv("SLURM_CPUS_PER_TASK")
  Sys.setenv(SLURM_CPUS_PER_TASK = "24")
  on.exit(Sys.setenv(SLURM_CPUS_PER_TASK = old))

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    nprocs(8)$  # Set before preset
    preset_hpc(work_per_subject = FALSE, resource_monitor = FALSE,
               bind_templateflow_from_env = FALSE, fs_license_from_env = FALSE)

  expect_equal(plan$args$nprocs, 8L)  # Should not change
})

test_that("preset_reports_only sets --reports-only flag", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$preset_reports_only()

  expect_true(plan$args[["reports-only"]])
  expect_true(plan$args$skip_bids_validation)
})

test_that("preset_reports_only can skip BIDS validation optionally", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$preset_reports_only(skip_bids_validation = FALSE)

  expect_true(plan$args[["reports-only"]])
  expect_null(plan$args$skip_bids_validation)  # Not set
})
