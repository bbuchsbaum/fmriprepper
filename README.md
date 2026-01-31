# fmriprepper

`fmriprepper` is an R package that provides a fluent R6 API to construct, validate, render, and batch-run [fMRIPrep](https://fmriprep.org) commands across native, Docker, and Apptainer/Singularity execution environments.

## Install

From GitHub:

```r
install.packages("remotes")
remotes::install_github("bbuchsbaum/fmriprepper")
```

## Quick start

```r
library(fmriprepper)

plan <- fmriprep()$
  engine_singularity(image = "/path/to/fmriprep.sif", runtime = "apptainer")$
  bids("/path/to/bids")$
  out("/path/to/derivatives/fmriprep")$
  work("/path/to/work/{subject}")$
  participant_labels(c("01", "02"))$
  session_labels(c("01", "02"))$
  task_id("rest")$
  nprocs(16)$
  omp_nthreads(8)$
  mem_mb(32000)

plan$validate_runtime(strict = TRUE, verbose = TRUE)
plan$validate_bids_light(strict = TRUE, verbose = TRUE)

cmds <- plan$commands(batch = TRUE, skip_completed = TRUE)
cat(cmds, sep = "\n")
```

## Manifests and Slurm

Write a manifest (TSV/CSV/JSON) for reproducible batch execution:

```r
manifest_path <- tempfile(fileext = ".tsv")
plan$write_manifest(manifest_path, format = "tsv", overwrite = TRUE)
```

Generate a Slurm array script from a manifest:

```r
slurm_script <- tempfile(fileext = ".sh")
plan$write_slurm_array(slurm_script, manifest_path = manifest_path, overwrite = TRUE)
```

## Documentation

- Vignette: `vignettes/getting-started.Rmd`
- Help: `?fmriprep`
