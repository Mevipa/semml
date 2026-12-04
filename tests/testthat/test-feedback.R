# A result of pipe() with made-up probabilities, so that these tests need no
# ML models
fake_result <- function(most_likely, ncl = NULL, nrc = NULL) {
  types <- c("correct", "neglected_factor", "cross_loadings",
             "factor_correlations", "residual_correlations")
  misspec <- stats::setNames(ifelse(types == most_likely, 0.9, 0.025), types)
  structure(list(prediction = list(misspec = misspec, ncl = ncl, nrc = nrc)),
            class = "semml")
}

# Probabilities of 0 to `max` neglected parameters, with `n` the most likely
counts <- function(n, max) {
  stats::setNames(ifelse(0:max == n, 0.9, 0.1 / max), 0:max)
}

# Printed output as one line, so that the checks don't depend on line wrapping
squish <- function(lines) {
  gsub("\\s+", " ", paste(lines, collapse = " "))
}

test_that("feedback_case() picks the recommendations for the most likely result", {
  case <- function(...) feedback_case(fake_result(...)$prediction)
  expect_equal(case("correct"), "correct")
  expect_equal(case("neglected_factor"), "neglected_factor")
  expect_equal(case("factor_correlations"), "factor_correlations")

  expect_equal(case("cross_loadings", ncl = counts(0, 7)), "correct")
  expect_equal(case("cross_loadings", ncl = counts(1, 7)), "cross_loadings_1_2")
  expect_equal(case("cross_loadings", ncl = counts(2, 7)), "cross_loadings_1_2")
  expect_equal(case("cross_loadings", ncl = counts(3, 7)), "cross_loadings_3_4")
  expect_equal(case("cross_loadings", ncl = counts(4, 7)), "cross_loadings_3_4")
  expect_equal(case("cross_loadings", ncl = counts(5, 7)), "cross_loadings_5_7")
  expect_equal(case("cross_loadings", ncl = counts(7, 7)), "cross_loadings_5_7")

  expect_equal(case("residual_correlations", nrc = counts(0, 10)), "correct")
  expect_equal(case("residual_correlations", nrc = counts(1, 10)), "residual_correlations_1_3")
  expect_equal(case("residual_correlations", nrc = counts(3, 10)), "residual_correlations_1_3")
  expect_equal(case("residual_correlations", nrc = counts(4, 10)), "residual_correlations_4_6")
  expect_equal(case("residual_correlations", nrc = counts(6, 10)), "residual_correlations_4_6")
  expect_equal(case("residual_correlations", nrc = counts(7, 10)), "residual_correlations_7_10")
  expect_equal(case("residual_correlations", nrc = counts(10, 10)), "residual_correlations_7_10")
})

test_that("every result has recommendations", {
  cases <- c("correct", "neglected_factor", "cross_loadings_1_2", "cross_loadings_3_4",
             "cross_loadings_5_7", "factor_correlations", "residual_correlations_1_3",
             "residual_correlations_4_6", "residual_correlations_7_10")
  for (case in cases) {
    expect_length(feedback_text(case, n = 2), 2)
  }
})

test_that("the first sentence names the most probable number of neglected parameters", {
  first_paragraph <- function(...) {
    prediction <- fake_result(...)$prediction
    feedback_text(feedback_case(prediction), most_likely_count(prediction))[[1]]
  }
  start <- "^The ML pipeline suggests that your model neglects "
  expect_match(first_paragraph("cross_loadings", ncl = counts(2, 7)),
               paste0(start, "few cross-loadings \\(most probably 2\\)\\. This points"))
  expect_match(first_paragraph("cross_loadings", ncl = counts(4, 7)),
               paste0(start, "some cross-loadings \\(most probably 4\\)\\. This points"))
  expect_match(first_paragraph("cross_loadings", ncl = counts(6, 7)),
               paste0(start, "several cross-loadings \\(most probably 6\\)\\. This points"))
  expect_match(first_paragraph("residual_correlations", nrc = counts(3, 10)),
               paste0(start, "few residual correlations \\(most probably 3\\)\\. This points"))
  expect_match(first_paragraph("residual_correlations", nrc = counts(5, 10)),
               paste0(start, "some residual correlations \\(most probably 5\\)\\. This points"))
  expect_match(first_paragraph("residual_correlations", nrc = counts(8, 10)),
               paste0(start, "several residual correlations \\(most probably 8\\)\\. This points"))
  expect_null(most_likely_count(fake_result("neglected_factor")$prediction))
})

test_that("the sentences after the first one are in the singular for 1", {
  one_cl <- feedback_text("cross_loadings_1_2", n = 1)[[1]]
  expect_match(one_cl, "neglects few cross-loadings (most probably 1). This", fixed = TRUE)
  expect_match(one_cl, "large model with a small neglected cross-loading). As", fixed = TRUE)
  expect_match(one_cl, "size of the neglected cross-loading by means", fixed = TRUE)
  expect_match(one_cl, "you might estimate this cross-loading freely", fixed = TRUE)
  expect_match(one_cl, "if you deem it negligible", fixed = TRUE)

  two_cl <- feedback_text("cross_loadings_1_2", n = 2)[[1]]
  expect_match(two_cl, "large model with small neglected cross-loadings). As", fixed = TRUE)
  expect_match(two_cl, "size of the neglected cross-loadings by means", fixed = TRUE)
  expect_match(two_cl, "you might estimate these few cross-loadings freely", fixed = TRUE)
  expect_match(two_cl, "if you deem them negligible", fixed = TRUE)

  one_rc <- feedback_text("residual_correlations_1_3", n = 1)[[1]]
  expect_match(one_rc, "neglects few residual correlations (most probably 1). This", fixed = TRUE)
  expect_match(one_rc, "many items and a small neglected residual correlation). As", fixed = TRUE)
  expect_match(one_rc, "size of the neglected residual correlation by means", fixed = TRUE)
  expect_match(one_rc, "you might estimate this residual correlation freely", fixed = TRUE)
  expect_match(one_rc, "if you deem it negligible", fixed = TRUE)

  two_rc <- feedback_text("residual_correlations_1_3", n = 2)[[1]]
  expect_match(two_rc, "many items and small neglected residual correlations). As", fixed = TRUE)
  expect_match(two_rc, "size of the neglected residual correlations by means", fixed = TRUE)
  expect_match(two_rc, "you might estimate these few residual correlations freely", fixed = TRUE)
  expect_match(two_rc, "if you deem them negligible", fixed = TRUE)
})

test_that("the recommendations appear below the probabilities", {
  my_result <- fake_result("residual_correlations", nrc = counts(3, 10))
  output <- squish(capture.output(print(my_result)))
  probabilities <- regexpr("neglects 10 residual correlations with a probability", output,
                           fixed = TRUE)
  recommendations <- regexpr("neglects few residual correlations (most probably 3).", output,
                             fixed = TRUE)
  expect_gt(probabilities, 0)
  expect_gt(recommendations, probabilities)
})

test_that("headings introduce the probabilities and the recommendations", {
  my_result <- fake_result("residual_correlations", nrc = counts(3, 10))
  output <- capture.output(print(my_result))
  expect_equal(output[[1]], "RESULT:")
  expect_match(output[[2]], "^Your model is correctly specified")
  heading <- which(output == "RECOMMENDATION:")
  expect_length(heading, 1)
  expect_equal(output[[heading - 1]], "")
  expect_match(output[[heading + 1]], "^The ML pipeline suggests")
  expect_false("INFO:" %in% output)
})

test_that("the hint for an unassigned result has its own heading", {
  output <- capture.output(print(fake_result("neglected_factor")))
  expect_equal(output[[1]], "RESULT:")
  info <- which(output == "INFO:")
  heading <- which(output == "RECOMMENDATION:")
  expect_length(info, 1)
  expect_length(heading, 1)
  expect_lt(info, heading)
  expect_match(output[[info + 1]], "^To run the commands below")
  expect_match(output[[heading + 1]], "^The ML pipeline suggests")
})

test_that("the commands use the name the result was assigned to", {
  my_result <- fake_result("correct")
  output <- squish(capture.output(print(my_result)))
  expect_match(output, "lavaan::modindices(my_result$fit, sort. = TRUE)", fixed = TRUE)
  expect_no_match(output, "first assign the output", fixed = TRUE)
})

test_that("an unassigned result gets a hint and `result` in the commands", {
  output <- squish(capture.output(print(fake_result("neglected_factor"))))
  expect_match(output, "first assign the output of pipe() to a name, e.g.", fixed = TRUE)
  expect_match(output, "result <- pipe(...)", fixed = TRUE)
  expect_match(output, 'lavaan::fitMeasures(result$fit, c("cfi", "tli", "rmsea", "srmr"))',
               fixed = TRUE)
  expect_match(output, "result$features$ekc", fixed = TRUE)
})

test_that("result_name() finds the name of a result that R prints automatically", {
  r <- fake_result("correct")
  env <- new.env()
  assign("hs_result", r, envir = env)
  assign("other", fake_result("neglected_factor"), envir = env)
  # R passes an automatically printed result to print() as `x`
  expect_equal(result_name(quote(x), r, env, search_env = env), "hs_result")
  # a result that wasn't assigned to a name
  expect_null(result_name(quote(x), fake_result("factor_correlations"), env, search_env = env))
})

test_that("result_name() prefers the name passed to print()", {
  r <- fake_result("correct")
  env <- new.env()
  assign("a", r, envir = env)
  assign("b", r, envir = env)
  expect_equal(result_name(quote(b), r, env, search_env = env), "b")
  # a result inside a function, not in the global environment
  local_env <- new.env()
  assign("res", r, envir = local_env)
  expect_equal(result_name(quote(res), r, local_env, search_env = new.env()), "res")
})

test_that("result_name() puts non-syntactic names in backticks", {
  r <- fake_result("correct")
  env <- new.env()
  assign("my result", r, envir = env)
  expect_equal(result_name(quote(x), r, env, search_env = env), "`my result`")
})

test_that("wrap_paragraph() never splits code across lines", {
  text <- "You can use the function `lavaan::modindices({name}$fit, sort. = TRUE)` to print them."
  lines <- strsplit(wrap_paragraph(text, "res", width = 20), "\n")[[1]]
  expect_true("lavaan::modindices(res$fit, sort. = TRUE)" %in% lines)
  other_lines <- lines[lines != "lavaan::modindices(res$fit, sort. = TRUE)"]
  expect_true(all(nchar(other_lines) <= 20))
  expect_false(any(grepl("`", lines, fixed = TRUE)))
})
