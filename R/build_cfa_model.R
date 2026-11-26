#' Build the lavaan syntax of a CFA measurement model
#'
#' Creates lavaan model syntax in which every item loads on its respective factor. Factors
#' are labelled `fac1`, `fac2`, ... (in the order of `factors`) and items keep
#' their names. Lines that would fix factor correlations to zero are included
#' as comments.
#'
#' Use this function to see the default model of [pipe()], copy it, adjust it
#' (for example, add either a cross-loading or a residual correlation, or uncomment
#' factor correlations that should be zero), and pass the adjusted syntax to
#' the `cfa_model` argument of [pipe()]. Do not rename the factors: `fac1` must
#' remain the factor of the first element of `factors`, etc.
#' Note that measurement models with both cross-loadings and residual correlations
#' should not be evaluated with [pipe()].
#' Furthermore, [pipe()] should not be used for iterative model adjustments (i.e.,
#' freeing parameter(s), evaluating the fit, and then again freeing parameter(s),
#' and so on).
#'
#' Method factors may be added, but must not be named like the substantive factors (e.g., `fac5` when fitting a four-factorial model).
#' In this way, they extract (i.e., "remove") the method variance, while the
#' model fit is evaluated based on the substantive part of the measurement
#' model (i.e., a first-order correlated factor model).
#'
#' @param factors A list with one character vector per factor, holding the
#'   names of the items that load on that factor.
#'
#' @return A single string with lavaan model syntax.
#' @export
#'
#' @examples
#' factors <- list(c("x1", "x2", "x3"), c("x4", "x5", "x6"))
#' cat(build_cfa_model(factors))
build_cfa_model <- function(factors) {
  model_lines <- c()
  factor_count <- length(factors)

  # Build loadings like fac1 =~ item_a + item_b + item_c
  for (f in seq_along(factors)) {
    factor_label <- paste0("fac", f)
    loading_line <- paste0(factor_label, " =~ ", paste(factors[[f]], collapse = " + "))
    model_lines <- c(model_lines, loading_line)
  }

  # Add commented out orthogonal factor correlations
  if (factor_count > 1) {
    for (i in 1:(factor_count - 1)) {
      for (j in (i + 1):factor_count) {
        line <- paste0("# fac", i, " ~~ 0*fac", j)
        model_lines <- c(model_lines, line)
      }
    }
  }

  paste(model_lines, collapse = "\n")
}
