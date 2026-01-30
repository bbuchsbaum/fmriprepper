# Tests for plan serialization

test_that("as_list returns complete plan state", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/images/fmriprep.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    nprocs(16)$
    bind("/extra:/extra")$
    env_set("MY_VAR", "value")

  lst <- plan$as_list()

  expect_type(lst, "list")
  expect_equal(lst$spec_version, 1L)
  expect_equal(lst$engine$type, "singularity")
  expect_equal(lst$engine$image, "/images/fmriprep.sif")
  expect_true(grepl("bids", lst$paths$bids))
  expect_equal(lst$args$nprocs, 16L)
  expect_true("/extra:/extra" %in% lst$binds)
  expect_equal(lst$env$MY_VAR, "value")
})

test_that("as_call produces valid R expression", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native(binary = "fmriprep")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    nprocs(16)

  expr <- plan$as_call()

  expect_type(expr, "language")
  expect_true(is.call(expr))

  # Check it can be deparsed
  code <- deparse(expr)
  expect_type(code, "character")
  expect_true(any(grepl("fmriprep", code)))
  expect_true(any(grepl("nprocs", code)))
})

test_that("eval(as_call()) recreates equivalent plan", {
  fmriprep_defaults_reset()

  plan1 <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    nprocs(16)$
    mem_mb(32000)$
    notrack(TRUE)

  expr <- plan1$as_call()
  plan2 <- eval(expr)

  expect_s3_class(plan2, "FmriprepPlan")
  expect_equal(plan2$engine$type, plan1$engine$type)
  expect_equal(plan2$args$nprocs, plan1$args$nprocs)
  expect_equal(plan2$args$mem, plan1$args$mem)
  expect_equal(plan2$args$notrack, plan1$args$notrack)
})

test_that("as_call handles custom args via set()", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_native()$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    set("custom-flag", "custom-value")

  expr <- plan$as_call()
  plan2 <- eval(expr)

  expect_equal(plan2$args[["custom-flag"]], "custom-value")
})

test_that("as_call handles binds and env", {
  fmriprep_defaults_reset()

  plan <- fmriprep()$
    engine_singularity(image = "/img.sif")$
    bids("/data/bids")$
    out("/out")$
    work("/work")$
    bind("/host:/container")$
    env_set("MY_VAR", "myvalue")

  plan2 <- eval(plan$as_call())

  expect_true("/host:/container" %in% plan2$binds)
  expect_equal(plan2$env$MY_VAR, "myvalue")
})
