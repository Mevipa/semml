hs_factors <- list(c("x1", "x2", "x3"), c("x4", "x5", "x6"), c("x7", "x8", "x9"))
hs <- prepare_data(lavaan::HolzingerSwineford1939, hs_factors)

# The reference values (see data-raw/semml_reference.R) were computed with
# versions that give the results the ML models were validated with. This test
# fails when an update of lavaan or psych changes how a feature is computed
# (as lavaan 0.7 did for GFI). It is skipped on CRAN and runs in the GitHub
# Actions check, which also runs every Monday with the latest CRAN packages.
test_that("features match the reference values", {
  skip_on_cran()
  examples <- reference_examples()
  for (name in names(semml_reference$examples)) {
    features <- run_reference_example(examples[[name]])$features
    # as in the self-check, the tolerance allows for small differences in where
    # lavaan's optimizer stops (about 1e-5 for the VIA examples with lavaan 0.7)
    expect_equal(
      features,
      semml_reference$examples[[name]]$features,
      tolerance = 1e-4,
      label = paste("features of the", name, "example")
    )
  }
})

test_that("features do not depend on the item names", {
  # an adjusted model with a cross-loading and a residual correlation, fitted
  # once with the item names and once with the internal labels
  labels <- item_labels(hs_factors)
  model <- "fac1 =~ x1 + x2 + x3
            fac2 =~ x4 + x5 + x6
            fac3 =~ x7 + x8 + x9 + x1
            x5 ~~ x6"
  labelled_model <- "fac1 =~ i1f1 + i2f1 + i3f1
                     fac2 =~ i1f2 + i2f2 + i3f2
                     fac3 =~ i1f3 + i2f3 + i3f3 + i1f1
                     i2f2 ~~ i3f2"
  hs_labelled <- stats::setNames(hs, labels[names(hs)])

  features <- compute_features(hs, lavaan::cfa(model, hs, missing = "ML"), labels)
  labelled_features <- compute_features(hs_labelled,
                                        lavaan::cfa(labelled_model, hs_labelled, missing = "ML"),
                                        labels)
  expect_identical(features, labelled_features)
})

test_that("features do not depend on the names of other latent variables", {
  # a method factor whose name contains "i" or "fac" must not be counted as an
  # item or as a substantive factor
  example <- reference_examples()$via_acquiescence
  data <- prepare_data(example$data,
                       example$factors,
                       example$items_to_recode,
                       example$max_value)
  features_for <- function(name) {
    model <- gsub("acqui", name, example$cfa_model, fixed = TRUE)
    fit <- suppressWarnings(lavaan::cfa(lavaan_syntax(model), data, missing = "ML"))
    compute_features(data, fit, item_labels(example$factors))
  }
  ars <- features_for("ARS")
  expect_equal(features_for("acqui"), ars)
  expect_equal(features_for("methfac"), ars)
})

test_that("features fc.max for factors are symmetric for both factors involved and zero for uninvolved", {


  model <- paste0(semml::build_cfa_model(hs_factors), "\nfac1 ~~ 0*fac2\n")

  fit <- lavaan::cfa(model, hs, missing = "ML")
  features <- semml:::compute_features(hs,
                                       fit, semml:::item_labels(hs_factors))


  expect_equal(unname(features[["mi.fc.max.f2"]]), unname(features[["mi.fc.max.f1"]]))
  expect_equal(unname(features[["mi.fc.max.f3"]]),0)
})
