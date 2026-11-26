test_that("build_cfa_model() writes loadings and commented factor correlations", {
  model <- build_cfa_model(list(c("a", "b", "c"), c("d", "e")))
  expect_equal(model, paste(
    "fac1 =~ a + b + c",
    "fac2 =~ d + e",
    "# fac1 ~~ 0*fac2",
    sep = "\n"
  ))
})

test_that("build_cfa_model() works for a single factor", {
  expect_equal(build_cfa_model(list(c("a", "b", "c"))), "fac1 =~ a + b + c")
})
