# Use the ML models to predict type and severity of misspecification from the
# features. Probabilities are returned as named vectors, most benign class first.
predict_misspec <- function(features, models) {
  newdata <- xgboost::xgb.DMatrix(data.matrix(features), missing = NA)
  predict_probs <- function(model) as.numeric(stats::predict(model, newdata = newdata))

  # Model output order: residual correlations, factor correlations,
  # cross-loadings, neglected factor, correctly specified
  p <- predict_probs(models$misspec)
  prediction <- list(
    misspec = stats::setNames(rev(p), c("correct", "neglected_factor", "cross_loadings",
                                        "factor_correlations", "residual_correlations")),
    ncl = NULL,
    nrc = NULL
  )

  # Model output order: 7, 6, ..., 0 neglected cross-loadings
  if (which.max(p) == 3) {
    prediction$ncl <- stats::setNames(rev(predict_probs(models$ncl)), 0:7)
  }
  # Model output order: 10, 9, ..., 0 neglected residual correlations
  if (which.max(p) == 1) {
    prediction$nrc <- stats::setNames(rev(predict_probs(models$nrc)), 0:10)
  }

  prediction
}
