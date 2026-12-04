# The recommendations that print.semml() shows below the predicted
# probabilities: what the most likely result means and how to proceed. The
# works they cite are listed in the References section of ?pipe.

# Prints the recommendations for the most likely result. `name` is the name the
# result of pipe() was assigned to, used in the commands; NULL if there is none.
print_feedback <- function(prediction, name) {
  paragraphs <- feedback_text(feedback_case(prediction), most_likely_count(prediction))
  if (length(paragraphs) == 0) {
    return(invisible())
  }
  if (is.null(name)) {
    name <- "result"
    hint <- paste("To run the commands below, first assign the output of pipe()",
                  "to a name, e.g. `result <- pipe(...)`.")
    cat("\nINFO:\n", wrap_paragraph(hint, name), "\n", sep = "")
  }
  wrapped <- vapply(paragraphs, wrap_paragraph, character(1), name = name,
                    USE.NAMES = FALSE)
  cat("\nRECOMMENDATION:\n", paste(wrapped, collapse = "\n\n"), "\n", sep = "")
}

# Which recommendations apply: those for the most likely type of
# misspecification and, for cross-loadings and residual correlations, for the
# range that contains the most likely number of them. If that number is 0, the
# recommendations for a correctly specified model apply.
feedback_case <- function(prediction) {
  n <- most_likely_count(prediction)
  if (!is.null(prediction$ncl)) {
    if (n == 0) return("correct")
    if (n <= 2) return("cross_loadings_1_2")
    if (n <= 4) return("cross_loadings_3_4")
    return("cross_loadings_5_7")
  }
  if (!is.null(prediction$nrc)) {
    if (n == 0) return("correct")
    if (n <= 3) return("residual_correlations_1_3")
    if (n <= 6) return("residual_correlations_4_6")
    return("residual_correlations_7_10")
  }
  names(which.max(prediction$misspec))
}

# The most likely number of neglected cross-loadings or residual correlations,
# or NULL if the ML pipeline didn't predict their number
most_likely_count <- function(prediction) {
  p <- if (!is.null(prediction$ncl)) prediction$ncl else prediction$nrc
  if (is.null(p)) {
    return(NULL)
  }
  as.integer(names(which.max(p)))
}

# The paragraphs of the recommendations. `n` is the most likely number of
# neglected cross-loadings or residual correlations (see most_likely_count()):
# it is shown in the first sentence, and if it is 1, the sentences after the
# first one are in the singular. Code is marked with backticks, and {name}
# stands for the name of the result (see wrap_paragraph()).
feedback_text <- function(case, n = NULL) {
  one <- !is.null(n) && n == 1
  guidance <- paste(
    "Partsch and Goretzko (2026) includes a chapter on \u201cSome Guidance in how",
    "to Implement the Feedback of the ML Pipeline\u201d and an illustration thereof.",
    "Furthermore, the vignette of the semml package illustrates the measurement",
    "model revision based on different examples."
  )
  dddfi <- paste(
    "The Direct Discrepancy Dynamic Fit Index (DDDFI) cutoffs by McNeish and Wolf",
    "(2024), that can be obtained from the R package dynamic (Wolf & McNeish, 2022),",
    "also provide feedback on the amount or severity of misfit in the model."
  )

  switch(case,
    correct = c(paste(
      "The ML pipeline suggests that your model is correctly specified. We",
      "therefore recommend accepting the model. Before doing so, we recommend",
      "cross-validating this result with another model fit evaluation method, such",
      "as the dynamic fit index cutoffs that can be obtained from the R package",
      "dynamic (Wolf & McNeish, 2022). If the ML pipeline suggests another",
      "misspecification with more than 5% probability, we suggest examining the",
      "modification indices (Whittaker, 2012) for the respective misspecification",
      "class. You can use the function",
      "`lavaan::modindices({name}$fit, sort. = TRUE)` to print them."
    ), guidance),

    neglected_factor = c(paste(
      "The ML pipeline suggests that your model neglects one factor. Thus, your",
      "model is probably severely misspecified. Likely, the resulting misfit is",
      "reflected in the fit index values. You can extract them with the function",
      '`lavaan::fitMeasures({name}$fit, c("cfi", "tli", "rmsea", "srmr"))`.',
      "Furthermore, we recommend cross-validating this result by returning to the",
      "exploratory factor analysis (EFA) stage and determining the number of",
      "factors that should be retained (see Goretzko, 2025). The Empirical Kaiser",
      "Criterion (EKC; Braeken & van Assen, 2017) is readily available and can be",
      "printed using `{name}$features$ekc`. As a next step, you need to probe the",
      "causes of the neglected factor. If it is reasonable to assume that it is",
      "attributable to method variance, such as acquiescence response style (ARS)",
      "variance, a method factor can be included into the measurement model (e.g.,",
      "Billiet & McClendon, 2000)."
    ), guidance),

    cross_loadings_1_2 = c(paste(
      "The ML pipeline suggests that your model neglects few cross-loadings",
      paste0("(most probably ", n, ")."),
      "This points to a rather mild misspecification in your model (especially in",
      "a rather large model with",
      if (one) "a small neglected cross-loading)." else "small neglected cross-loadings).",
      "As a next step, we therefore recommend cross-validating this result with",
      "another model fit evaluation method.", dddfi,
      "Additionally, you can localize and examine the size of the neglected",
      if (one) "cross-loading" else "cross-loadings",
      "by means of modification indices (Whittaker, 2012) using the function",
      "`lavaan::modindices({name}$fit, sort. = TRUE)`. If other methods corroborate",
      "that the misspecification is rather mild, you might estimate",
      if (one) "this cross-loading" else "these few cross-loadings",
      "freely. Alternatively, if you deem", if (one) "it" else "them",
      "negligible, you may decide to accept your model without further adjustments."
    ), guidance),

    cross_loadings_3_4 = c(paste(
      "The ML pipeline suggests that your model neglects some cross-loadings",
      paste0("(most probably ", n, ")."),
      "This points to a moderate misspecification in your model. As",
      "a next step, we therefore recommend cross-validating this result with",
      "another model fit evaluation method.", dddfi,
      "Additionally, you can localize and examine the size of the neglected",
      "cross-loadings by means of modification indices (Whittaker, 2012) using the",
      "function `lavaan::modindices({name}$fit, sort. = TRUE)`. If other methods",
      "corroborate that the misspecification is moderate, one sensible next step",
      "would be to scrutinize the measurement instrument. For example, can the",
      "wording of cross-loading items be improved, so that they measure their",
      "intended target more distinctly?"
    ), guidance),

    cross_loadings_5_7 = c(paste(
      "The ML pipeline suggests that your model neglects several cross-loadings",
      paste0("(most probably ", n, ")."),
      "This points to a rather severe misspecification in your",
      "model. As a next step, we therefore recommend cross-validating this result",
      "with another model fit evaluation method.", dddfi,
      "Additionally, you can localize and examine the size of the neglected",
      "cross-loadings by means of modification indices (Whittaker, 2012) using the",
      "function `lavaan::modindices({name}$fit, sort. = TRUE)`. If other methods",
      "corroborate that the misspecification is rather severe, one sensible next",
      "step would be to revisit the theory underlying the measurement model. For",
      "example, many cross-loadings might be due to the fact that some constructs",
      "or facets of a construct (i.e., factors in the measurement model) cannot be",
      "distinguished."
    ), guidance),

    factor_correlations = c(paste(
      "The ML pipeline suggests that your model neglects one or more factor",
      "correlations. As a next step, we therefore recommend cross-validating this",
      "result by examining the modification indices (Whittaker, 2012) for the",
      "respective misspecification class using the function",
      "`lavaan::modindices({name}$fit, sort. = TRUE)`. If the modification indices",
      "corroborate that your model is misspecified by neglected factor",
      "correlations, you might estimate them freely (or accept your model without",
      "further adjustments, if you deem them negligible). However,",
      "if the orthogonality constraints have a strong theoretical foundation,",
      "simply lifting them is not advisable. The reason for the unexpected",
      "covariance between the factors might then be method variance from, for",
      "example, acquiescent or socially desirable responding."
    ), paste(
      "You can find more detailed guidance in how to account for different types",
      "of method variance in Partsch and Goretzko (2026; sections \u201cSome Guidance in",
      "how to Implement the Feedback of the ML Pipeline\u201d and \u201cIllustration\u201d)",
      "and in the vignette of the semml package."
    )),

    residual_correlations_1_3 = c(paste(
      "The ML pipeline suggests that your model neglects few residual correlations",
      paste0("(most probably ", n, ")."),
      "This points to a rather mild misspecification in your model (especially in",
      "a model with many items and",
      if (one) "a small neglected residual correlation)." else "small neglected residual correlations).",
      "As a next step, we therefore recommend cross-validating this result with",
      "another model fit evaluation method.", dddfi,
      "Additionally, you can localize and examine the size of the neglected",
      if (one) "residual correlation" else "residual correlations",
      "by means of modification indices (Whittaker, 2012) using the function",
      "`lavaan::modindices({name}$fit, sort. = TRUE)`. If other methods corroborate",
      "that the misspecification is rather mild, you might estimate",
      if (one) "this residual correlation" else "these few residual correlations",
      "freely. Alternatively, if you deem", if (one) "it" else "them",
      "negligible, you may decide to accept your model without further",
      "adjustments."
    ), guidance),

    residual_correlations_4_6 = c(paste(
      "The ML pipeline suggests that your model neglects some residual correlations",
      paste0("(most probably ", n, ")."),
      "This points to a moderate misspecification in your model. As",
      "a next step, we therefore recommend cross-validating this result with",
      "another model fit evaluation method.", dddfi,
      "Additionally, you can localize and examine the size of the neglected",
      "residual correlations by means of modification indices (Whittaker, 2012)",
      "using the function `lavaan::modindices({name}$fit, sort. = TRUE)`. If other",
      "methods corroborate that the misspecification is moderate, one sensible next",
      "step would be to scrutinize the measurement instrument. For example, do",
      "items with residual correlations share a common theme or context beyond what",
      "is shared with all items of the same factor? If so, ideally adjust or",
      "exchange some of the items by other content-valid items to remove additional",
      "common theme(s) or context."
    ), guidance),

    residual_correlations_7_10 = c(paste(
      "The ML pipeline suggests that your model neglects several residual",
      "correlations", paste0("(most probably ", n, ")."),
      "This points to a rather severe",
      "misspecification in your model. As a next step, we therefore recommend",
      "cross-validating this result with another model fit evaluation method.",
      dddfi,
      "Additionally, you can localize and examine the size of the neglected",
      "residual correlations by means of modification indices (Whittaker, 2012)",
      "using the function `lavaan::modindices({name}$fit, sort. = TRUE)`. If other",
      "methods corroborate that the misspecification is rather severe, one sensible",
      "next step would be to revisit the theory underlying the measurement model.",
      "For example, many residual correlations could hint at neglected latent",
      "sub-facets or minor factors."
    ), guidance),

    NULL
  )
}

# Wraps a paragraph to the width of the console. Code (marked with backticks)
# is never split across lines, and the backticks are removed. In the code,
# {name} is replaced by `name`.
wrap_paragraph <- function(text, name, width = getOption("width", 80) - 1) {
  words <- regmatches(text, gregexpr("(`[^`]*`|[^ `])+", text))[[1]]
  words <- gsub("{name}", name, gsub("`", "", words, fixed = TRUE), fixed = TRUE)
  lines <- character()
  line <- ""
  for (word in words) {
    if (line == "") {
      line <- word
    } else if (nchar(line, type = "width") + 1 + nchar(word, type = "width") <= width) {
      line <- paste(line, word)
    } else {
      lines <- c(lines, line)
      line <- word
    }
  }
  paste(c(lines, line), collapse = "\n")
}

# The name the result of pipe() was assigned to, for the commands in the
# recommendations, or NULL if there is none (e.g., when the user typed
# pipe(...) without assigning the result). `expr` is what the user passed to
# print(), `env` the environment print() was called from. When R prints a
# result automatically because the user typed its name, print() gets it as `x`,
# so the name is looked up in the global environment (`search_env`).
result_name <- function(expr, x, env, search_env = globalenv()) {
  candidates <- character()
  for (candidate in ls(search_env, all.names = TRUE)) {
    object <- get0(candidate, envir = search_env, inherits = FALSE)
    if (inherits(object, "semml") && identical(object, x)) {
      candidates <- c(candidates, candidate)
    }
  }
  symbol <- if (is.name(expr) && !identical(expr, quote(x))) as.character(expr) else ""
  name <- if (symbol %in% candidates) {
    symbol
  } else if (length(candidates) > 0) {
    candidates[[1]]
  } else if (symbol != "" && identical(get0(symbol, envir = env), x)) {
    symbol
  } else {
    return(NULL)
  }
  if (make.names(name) != name) {
    name <- paste0("`", name, "`")
  }
  name
}
