no_differences <- list(features = character(0), prediction = FALSE)

# The tests that compare against the reference results fail whenever an update
# of lavaan or psych changes a feature. They are skipped on CRAN and run in the
# GitHub Actions check, which also runs every Monday with the latest CRAN
# packages.

test_that("self_check() is silent when the features match the reference", {
  skip_on_cran()
  expect_no_warning(result <- self_check())
  expect_equal(result, list(hs = no_differences, via = no_differences,
                            via_acquiescence = no_differences))
})

test_that("self_check() warns when features differ from the reference", {
  skip_on_cran()
  reference <- semml_reference
  reference$examples$hs$features$gfi <- 0.5
  expect_warning(result <- self_check(reference = reference),
                 "the features of the 'hs' example \\(gfi\\) differ")
  expect_equal(result$hs$features, "gfi")
  expect_equal(result$via, no_differences)
})

test_that("self_check() compares the predictions of the models from OSF", {
  skip_on_cran()
  skip_if_not(models_ready(), "no models downloaded")
  models <- load_ml_models()
  expect_true(attr(models, "official"))
  expect_no_warning(self_check(models))

  # the acquiescence example is the one that uses the cross-loadings model
  reference <- semml_reference
  expect_false(is.null(reference$examples$via_acquiescence$prediction$ncl))
  reference$examples$via_acquiescence$prediction$ncl <-
    rev(reference$examples$via_acquiescence$prediction$ncl)
  expect_warning(self_check(models, reference = reference),
                 "the predictions for the 'via_acquiescence' example")
})

test_that("self_check() skips the predictions of other models", {
  skip_on_cran()
  reference <- semml_reference
  reference$examples$hs$prediction$misspec <- rev(reference$examples$hs$prediction$misspec)
  other_models <- structure(list(), class = "semml_models", official = FALSE)
  expect_no_warning(self_check(other_models, reference = reference))
})

test_that("self_check_once() runs only once per session and can be switched off", {
  old <- .self_check$done
  on.exit(.self_check$done <- old)

  .self_check$done <- NULL
  op <- options(semml.self_check = FALSE)
  self_check_once(NULL)
  options(op)
  expect_null(.self_check$done)

  self_check_once(NULL)
  expect_true(.self_check$done)
})
