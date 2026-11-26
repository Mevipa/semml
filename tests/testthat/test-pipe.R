hs_factors <- list(c("x1", "x2", "x3"), c("x4", "x5", "x6"), c("x7", "x8", "x9"))

test_that("lavaan_syntax() ends the model syntax with a line break", {
  # needed by lavaan 0.6-17 and older when the syntax ends with a comment line
  expect_true(endsWith(lavaan_syntax(build_cfa_model(hs_factors)), "# fac2 ~~ 0*fac3\n"))
})

test_that("pipe() checks its inputs before doing any work", {
  hs <- lavaan::HolzingerSwineford1939
  expect_error(pipe(as.matrix(hs), hs_factors), "must be a data frame")
  expect_error(pipe(hs, c("x1", "x2")), "must be a list")
  expect_error(pipe(hs, list(c("x1", "nope"), c("x4", "x5"))), "not columns of `data`: nope")
  hs_bad <- hs
  names(hs_bad)[names(hs_bad) == "x1"] <- "item 1"
  expect_error(pipe(hs_bad, list(c("item 1", "x2", "x3"), c("x4", "x5", "x6"))),
               "Rename these columns of `data`: item 1")
  names(hs_bad)[names(hs_bad) == "item 1"] <- "fac2"
  expect_error(pipe(hs_bad, list(c("fac2", "x2", "x3"), c("x4", "x5", "x6"))),
               "not be named like the factors")
  expect_error(pipe(hs, list(c("x1", "x2"), c("x2", "x3"))), "Assigned more than once: x2")
  expect_error(pipe(hs, hs_factors, items_to_recode = "x10"), "not in `factors`: x10")
  expect_error(pipe(hs, hs_factors, items_to_recode = "x1"), "Provide `max_value`")
  expect_error(pipe(hs, list(c("x1", "x2", "x3"))), "one-factorial CFA model")
  expect_error(pipe(hs, as.list(paste0("x", 1:9))), "at most 8 factors")
})

test_that("pipe() reports missing model files clearly", {
  expect_error(pipe(lavaan::HolzingerSwineford1939, hs_factors, models = tempdir()),
               "Cannot find ML-model-misspec.json")
})

test_that("models_ready() is FALSE for a folder without models", {
  expect_false(models_ready(tempdir()))
})

# The model files are not part of the package. This test uses the folder in
# the environment variable SEMML_MODEL_DIR if it is set, otherwise the models
# downloaded with download_ml_models(); without either, it is skipped. It is
# also skipped on CRAN, because it fails whenever an update of lavaan or psych
# changes a feature.
test_that("pipe() reproduces the results of the original analysis script", {
  skip_on_cran()
  model_dir <- Sys.getenv("SEMML_MODEL_DIR")
  if (model_dir == "") {
    skip_if_not(models_ready(), "no models downloaded and SEMML_MODEL_DIR is not set")
    model_dir <- models_dir()
  }

  result <- suppressWarnings(
    pipe(lavaan::HolzingerSwineford1939, hs_factors, models = model_dir)
  )

  expect_s3_class(result, "semml")
  expect_equal(ncol(result$features), 173)
  expect_equal(result$prediction$misspec[["residual_correlations"]], 0.9907619, tolerance = 1e-6)
  expect_equal(result$prediction$nrc[["3"]], 0.7109840, tolerance = 1e-6)
  expect_null(result$prediction$ncl)
  expect_output(print(result), "residual correlations with a probability of 99.07619%")
})
