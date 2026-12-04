#' Detect and classify misspecifications in a multifactorial CFA measurement model
#'
#' `pipe()` runs the complete machine learning (ML) pipeline in one call:
#' 1. it assigns items to their `factors` and reverse-codes the items
#'    in `items_to_recode`,
#' 2. it fits the CFA model (by default the model built by
#'    [build_cfa_model()]) with `lavaan::cfa(missing = "ML")`,
#' 3. it extracts 173 features from the data and the fitted model (fit
#'    indices, loadings, modification indices, reliabilities, and more), and
#' 4. it uses pre-trained 'xgboost' models to predict whether and how the
#'    measurement model is misspecified: it is correctly specified, or it
#'    neglects a factor, cross-loadings, factor correlations, or residual
#'    correlations. If neglected cross-loadings or neglected residual
#'    correlations are the most likely misspecification, it also predicts how
#'    many of them are neglected.
#'
#' The ML pipeline supports up to 8 factors.
#'
#' The ML models are too large to be part of the package. The first time they
#' are needed, `pipe()` downloads them from OSF
#' (<https://osf.io/38ed5/>, about 200 MB, see
#' [download_ml_models()]) and stores them on your computer, so later calls
#' (also in new R sessions) use the stored copy.
#'
#' The first time `pipe()` runs in an R session, it checks that your installed
#' versions of 'lavaan', 'psych' and 'xgboost' reproduce the results the ML models were
#' validated with: it analyses three examples (based on the Holzinger-Swineford data and the VIA
#' data from <https://osf.io/pdntc/files/bc2mj>) and compares the features and
#' predictions with stored reference values. Updates of these packages can
#' change how a feature is computed, which would silently change the
#' predictions of the ML pipeline; in that case you get a warning. The check takes a few
#' seconds. Set `options(semml.self_check = FALSE)` to skip it.
#'
#' Note that attaching semml masks the base R function [base::pipe()] (used to
#' open pipe connections). Use `base::pipe()` if you need that function.
#'
#' @param data A data frame with one column per item and one row per
#'   respondent.
#' @param factors A list with one character vector per factor, holding the
#'   names of the items (columns of `data`) that load on that factor, e.g.,
#'   `list(c("x1", "x2", "x3"), c("x4", "x5", "x6"))`. Each item can be
#'   assigned to one factor only. Item names must be valid R names (letters,
#'   digits, dots and underscores, not starting with a digit or underscore),
#'   because they are used in the lavaan model syntax.
#' @param items_to_recode Optional character vector with the names of
#'   inversely (negatively) coded items. They are recoded as
#'   `max_value + 1 - x`, which assumes integer data (e.g., a Likert scale)
#'   starting at 1.
#' @param max_value The maximum value of the response scale. Required when
#'   `items_to_recode` is given.
#' @param cfa_model Optional lavaan syntax of the measurement model, using the
#'   item names and the factor names `fac1`, `fac2`, ... By default,
#'   `build_cfa_model(factors)` is used. To adjust it, start from
#'   `cat(build_cfa_model(factors))` and keep the factor names.
#' @param models `NULL` (default) to use the models downloaded from OSF
#'   (downloading them first if needed), a folder that contains the three
#'   model files, or models already loaded with [load_ml_models()].
#'
#' @return An object of class `semml`, printed as the predicted probabilities,
#'   followed by recommendations on how to proceed with the most likely result.
#'   It is a list with elements
#'   * `prediction`: a list with the predicted probabilities: `misspec` (type
#'     of misspecification), `ncl` (number of neglected cross-loadings, or
#'     `NULL`) and `nrc` (number of neglected residual correlations, or
#'     `NULL`),
#'   * `features`: a one-row data frame with the 173 features,
#'   * `fit`: the fitted lavaan model,
#'   * `data`: the data used to fit the model (the items in `factors`, with
#'     `items_to_recode` reverse-coded), and
#'   * `cfa_model`: the lavaan model syntax that was used.
#'
#' @references
#' Billiet, J. B., & McClendon, M. J. (2000). Modeling acquiescence in
#' measurement models for two balanced sets of items. *Structural Equation
#' Modeling*, *7*(4), 608–628. \doi{10.1207/S15328007SEM0704_5}
#'
#' Braeken, J., & van Assen, M. A. L. M. (2017). An empirical Kaiser
#' criterion. *Psychological Methods*, *22*(3), 450–466.
#' \doi{10.1037/met0000074}
#'
#' Goretzko, D. (2025). How many factors to retain in exploratory factor
#' analysis? A critical overview of factor retention methods. *Psychological
#' Methods*. \doi{10.1037/met0000733}
#'
#' McNeish, D., & Wolf, M. G. (2024). Direct Discrepancy Dynamic Fit Index
#' Cutoffs for Arbitrary Covariance Structure Models. *Structural Equation
#' Modeling: A Multidisciplinary Journal*, *31*(5), 835–862.
#' \doi{10.1080/10705511.2024.2308005}
#'
#' Partsch, M. V., & Goretzko, D. (2026). *A machine learning pipeline to
#' classify the type and severity of misspecifications in latent measurement
#' models* (84ftk_v3). PsyArXiv. <https://osf.io/preprints/psyarxiv/84ftk_v3/>
#'
#' Whittaker, T. A. (2012). Using the Modification Index and Standardized
#' Expected Parameter Change for Model Modification. *The Journal of
#' Experimental Education*, *80*(1), 26–44.
#' \doi{10.1080/00220973.2010.531299}
#'
#' Wolf, M. G., & McNeish, D. (2022). *dynamic: DFI Cutoffs for Latent
#' Variable Models* (Version 1.1.0) \[Computer software\].
#' <https://github.com/melissagwolf/dynamic>
#' @export
#'
#' @examples
#' \dontrun{
#' data(HolzingerSwineford1939, package = "lavaan")
#' result <- pipe(
#'   data = HolzingerSwineford1939,
#'   factors = list(c("x1", "x2", "x3"), c("x4", "x5", "x6"), c("x7", "x8", "x9"))
#' )
#' result
#' result$prediction$misspec
#'
#' # Adjust the model: print the default syntax, edit it, and pass it back
#' cat(build_cfa_model(list(c("x1", "x2", "x3"), c("x4", "x5", "x6"), c("x7", "x8", "x9"))))
#' my_model <- "
#'   fac1 =~ x1 + x2 + x3
#'   fac2 =~ x4 + x5 + x6
#'   fac3 =~ x7 + x8 + x9
#'   x7 ~~ x8
#' "
#' pipe(
#'   data = HolzingerSwineford1939,
#'   factors = list(c("x1", "x2", "x3"), c("x4", "x5", "x6"), c("x7", "x8", "x9")),
#'   cfa_model = my_model
#' )
#' }
pipe <- function(data, factors, items_to_recode = NULL, max_value = NA,
                 cfa_model = NULL, models = NULL) {
  check_inputs(data, factors, items_to_recode, max_value)
  if (!inherits(models, "semml_models")) {
    models <- load_ml_models(models)
  }
  self_check_once(models)

  data <- prepare_data(data, factors, items_to_recode, max_value)
  if (is.null(cfa_model)) {
    cfa_model <- build_cfa_model(factors)
  }

  fit <- lavaan::cfa(lavaan_syntax(cfa_model), data, missing = "ML")
  features <- compute_features(data, fit, item_labels(factors))
  prediction <- predict_misspec(features, models)

  structure(
    list(prediction = prediction, features = features, fit = fit,
         data = data, cfa_model = cfa_model),
    class = "semml"
  )
}

# The model syntax as passed to lavaan. lavaan 0.6-17 and older cannot parse
# syntax that ends with a comment line, as the output of build_cfa_model()
# does, unless a line break follows it; newer versions ignore the line break.
lavaan_syntax <- function(cfa_model) {
  paste0(cfa_model, "\n")
}

check_inputs <- function(data, factors, items_to_recode, max_value) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  if (!is.list(factors) || length(factors) == 0 ||
      !all(vapply(factors, function(x) is.character(x) && length(x) > 0, logical(1)))) {
    stop("`factors` must be a list with one character vector of item names per factor.",
         call. = FALSE)
  }
  if (length(factors) < 2) {
    stop("The ML pipeline cannot be used to evaluate the fit of a one-factorial CFA model.",
         call. = FALSE)
  }
  if (length(factors) > 8) {
    stop("The ML models support at most 8 factors; `factors` has ", length(factors), ".",
         call. = FALSE)
  }
  items <- unlist(factors, use.names = FALSE)
  unknown <- setdiff(items, names(data))
  if (length(unknown) > 0) {
    stop("These items are not columns of `data`: ", paste(unknown, collapse = ", "),
         call. = FALSE)
  }
  invalid_names <- items[make.names(items) != items]
  if (length(invalid_names) > 0) {
    stop("Item names must be valid R names (letters, digits, dots and underscores, ",
         "not starting with a digit or underscore), so that they can be used in ",
         "lavaan model syntax. Rename these columns of `data`: ",
         paste(invalid_names, collapse = ", "),
         "\nFor example: names(data) <- make.names(names(data))", call. = FALSE)
  }
  factor_like <- items[grepl("^fac[0-9]+$", items)]
  if (length(factor_like) > 0) {
    stop("Items must not be named like the factors (fac1, fac2, ...). Rename these ",
         "columns of `data`: ", paste(factor_like, collapse = ", "), call. = FALSE)
  }
  duplicated_items <- unique(items[duplicated(items)])
  if (length(duplicated_items) > 0) {
    stop("Each item can be assigned to one factor only. Assigned more than once: ",
         paste(duplicated_items, collapse = ", "),
         "\nAdd cross-loadings via `cfa_model` instead.", call. = FALSE)
  }
  not_in_factors <- setdiff(items_to_recode, items)
  if (length(not_in_factors) > 0) {
    stop("These `items_to_recode` are not in `factors`: ",
         paste(not_in_factors, collapse = ", "), call. = FALSE)
  }
  if (length(items_to_recode) > 0 && (length(max_value) != 1 || is.na(max_value))) {
    stop("Provide `max_value` (the maximum of the response scale) to recode `items_to_recode`.",
         call. = FALSE)
  }
  invisible(TRUE)
}

#' @export
print.semml <- function(x, ...) {
  name <- result_name(substitute(x), x, parent.frame())

  p <- x$prediction$misspec * 100
  cat("RESULT:\n",
      sprintf("Your model is correctly specified with a probability of %.5f%%.\n", p[["correct"]]),
      sprintf("Your model neglects one factor with a probability of %.5f%%.\n", p[["neglected_factor"]]),
      sprintf("Your model neglects one or more cross-loadings with a probability of %.5f%%.\n", p[["cross_loadings"]]),
      sprintf("Your model neglects one or more factor correlations with a probability of %.5f%%.\n", p[["factor_correlations"]]),
      sprintf("Your model neglects one or more residual correlations with a probability of %.5f%%.\n", p[["residual_correlations"]]),
      sep = "")

  if (!is.null(x$prediction$ncl)) {
    p <- x$prediction$ncl * 100
    cat("\n", sprintf("Your model is correctly specified with a probability of %.5f%%.\n", p[["0"]]), sep = "")
    for (n in 1:7) {
      cat(sprintf("Your model neglects %d cross-loading%s with a probability of %.5f%%.\n",
                  n, if (n == 1) "" else "s", p[[as.character(n)]]))
    }
  }

  if (!is.null(x$prediction$nrc)) {
    p <- x$prediction$nrc * 100
    cat("\n", sprintf("Your model is correctly specified with a probability of %.5f%%.\n", p[["0"]]), sep = "")
    for (n in 1:10) {
      cat(sprintf("Your model neglects %d residual correlation%s with a probability of %.5f%%.\n",
                  n, if (n == 1) "" else "s", p[[as.character(n)]]))
    }
  }

  print_feedback(x$prediction, name)

  invisible(x)
}
