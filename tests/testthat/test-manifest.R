# Tests for manifest generation

test_that("manifest returns correct data frame structure", {
  plan <- fmriprep()$
    engine_singularity(image = "/images/fmriprep.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02"))

  df <- plan$manifest(batch = TRUE, include_completed = TRUE, include_commands = TRUE)

  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 2)
  expect_true(all(c("subject", "completed", "engine", "image", "bids_dir",
                    "output_dir", "work_dir", "command") %in% names(df)))
  expect_equal(df$subject, c("01", "02"))
  expect_equal(df$engine, c("singularity", "singularity"))
  expect_equal(df$image, c("/images/fmriprep.sif", "/images/fmriprep.sif"))
})

test_that("manifest work_dir resolves templates per subject", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work/sub-{subject}")$
    participant_labels(c("01", "02"))

  df <- plan$manifest(include_commands = FALSE)

  expect_true(grepl("sub-01", df$work_dir[1]))
  expect_true(grepl("sub-02", df$work_dir[2]))
})

test_that("manifest with include_commands=FALSE has NA commands", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  df <- plan$manifest(include_commands = FALSE)

  expect_true(is.na(df$command[1]))
})

test_that("write_manifest creates TSV file", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02"))

  tmp <- tempfile(fileext = ".tsv")
  on.exit(unlink(tmp))

  result <- plan$write_manifest(tmp, format = "tsv")

  expect_equal(result, tmp)
  expect_true(file.exists(tmp))

  # Read it back - preserve character type
  df <- utils::read.table(tmp, header = TRUE, sep = "\t", stringsAsFactors = FALSE,
                          colClasses = c(subject = "character"))
  expect_equal(nrow(df), 2)
  expect_equal(df$subject, c("01", "02"))
})

test_that("write_manifest creates CSV file", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))

  plan$write_manifest(tmp, format = "csv")

  df <- utils::read.csv(tmp, stringsAsFactors = FALSE, colClasses = c(subject = "character"))
  expect_equal(df$subject, "01")
})

test_that("write_manifest refuses to overwrite without flag", {
  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels("01")

  tmp <- tempfile(fileext = ".tsv")
  on.exit(unlink(tmp))

  plan$write_manifest(tmp, format = "tsv")
  expect_error(plan$write_manifest(tmp, format = "tsv"), "exists")
  expect_silent(plan$write_manifest(tmp, format = "tsv", overwrite = TRUE))
})

test_that("write_manifest creates JSON file", {
  skip_if_not_installed("jsonlite")

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    participant_labels(c("01", "02"))

  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp))

  plan$write_manifest(tmp, format = "json")

  # Read as array of objects
  data <- jsonlite::fromJSON(tmp, simplifyVector = FALSE)
  expect_equal(length(data), 2)
  expect_equal(data[[1]]$subject, "01")
  expect_equal(data[[2]]$subject, "02")
})
