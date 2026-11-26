# Checks that semml's predictions can be computed from the JSON model files in
# plain R, without xgboost, as a fallback in case a future xgboost version can
# no longer read them. It reads the trees from the JSON files, computes the
# predictions (walk every tree to a leaf, sum the leaf values per class, add
# base_score, apply softmax), and compares them with xgboost's predictions for
# the reference examples and for 200 perturbed feature rows per model.
#
# Run it in the package folder after the models have been downloaded
# (download_ml_models()). Reading the JSON files takes about 1.5 minutes.
#
# Result in November 2026, compared with xgboost 3.1.3.1: largest differences
# 3.1e-07 (misspec), 6.8e-07 (ncl) and 1.0e-06 (nrc), the same most likely
# class in all 609 rows, and the reference predictions reproduced within
# 1.3e-07. The remaining differences arise because xgboost sums in 32-bit
# floats. Missing values are not tested; semml never passes any to the models.

devtools::load_all(quiet = TRUE)
dir <- models_dir()

# xgboost stores thresholds and feature values as 32-bit floats
f32 <- function(x) readBin(writeBin(as.double(x), raw(), size = 4), "double", size = 4, n = length(x))

read_model <- function(file) {
  t0 <- Sys.time()
  json <- jsonlite::fromJSON(file, simplifyVector = TRUE, simplifyDataFrame = FALSE)
  model <- json$learner$gradient_booster$model
  trees <- lapply(model$trees, function(t) list(
    left = t$left_children, right = t$right_children, feature = t$split_indices + 1L,
    threshold = f32(t$split_conditions), default_left = t$default_left == 1
  ))
  cat(sprintf("  read %s: %d trees, %s classes, objective %s, xgboost %s (%.0f s)\n",
              basename(file), length(trees), json$learner$learner_model_param$num_class,
              json$learner$objective$name, paste(json$version, collapse = "."),
              as.numeric(Sys.time() - t0, units = "secs")))
  list(trees = trees, class = model$tree_info + 1L,
       num_class = as.integer(json$learner$learner_model_param$num_class),
       base_score = as.numeric(json$learner$learner_model_param$base_score))
}

# Predicted class probabilities: walk every tree from the root to a leaf (left
# if value < threshold, the default direction if missing), sum the leaf values
# per class, add base_score, apply softmax
predict_json <- function(model, x) {
  x <- matrix(f32(x), nrow = nrow(x))
  margin <- matrix(model$base_score, nrow(x), model$num_class)
  for (i in seq_along(model$trees)) {
    t <- model$trees[[i]]
    node <- rep(0L, nrow(x))
    repeat {
      inner <- t$left[node + 1L] != -1L
      if (!any(inner)) break
      n <- node[inner] + 1L
      v <- x[cbind(which(inner), t$feature[n])]
      go_left <- ifelse(is.na(v), t$default_left[n], v < t$threshold[n])
      node[inner] <- ifelse(go_left, t$left[n], t$right[n])
    }
    k <- model$class[i]
    margin[, k] <- margin[, k] + t$threshold[node + 1L]   # leaves store their value here
  }
  p <- exp(margin - apply(margin, 1, max))
  p / rowSums(p)
}

predict_xgb <- function(file, x) {
  m <- xgboost::xgb.load(file)
  p <- stats::predict(m, newdata = xgboost::xgb.DMatrix(x, missing = NA))
  matrix(p, nrow = nrow(x), byrow = !is.matrix(p))
}

# Inputs: the reference features of the three examples, plus 200 perturbed rows
ref <- semml_reference$examples
x_ref <- do.call(rbind, lapply(ref, function(e) data.matrix(e$features)))
set.seed(1)
x_pert <- x_ref[sample(3, 200, replace = TRUE), ] * matrix(runif(200 * ncol(x_ref), 0.5, 1.5), 200)
x_pert[sample(length(x_pert), 2000)] <- 0

cat("xgboost used for comparison:", as.character(packageVersion("xgboost")), "\n")
for (name in c("misspec", "ncl", "nrc")) {
  file <- file.path(dir, model_files[[name]])
  model <- read_model(file)
  for (set in c("reference", "perturbed")) {
    x <- if (set == "reference") x_ref else x_pert
    p_json <- predict_json(model, x)
    p_xgb <- predict_xgb(file, x)
    cat(sprintf("  %-8s %-9s rows: %3d | largest difference %.1e | same most likely class: %d of %d\n",
                name, set, nrow(x), max(abs(p_json - p_xgb)),
                sum(max.col(p_json) == max.col(p_xgb)), nrow(x)))
  }
  rm(model); invisible(gc())
}

# The stored reference predictions of the three examples, from the JSON alone
cat("\nReference predictions reproduced from the JSON files:\n")
models <- lapply(stats::setNames(nm = c("misspec", "ncl", "nrc")),
                 function(n) read_model(file.path(dir, model_files[[n]])))
for (name in names(ref)) {
  x <- data.matrix(ref[[name]]$features)
  p <- predict_json(models$misspec, x)[1, ]
  stored <- ref[[name]]$prediction
  line <- sprintf("  %-17s misspec: %.1e", name, max(abs(rev(p) - stored$misspec)))
  if (!is.null(stored$ncl)) {
    line <- paste(line, sprintf("| ncl: %.1e", max(abs(rev(predict_json(models$ncl, x)[1, ]) - stored$ncl))))
  }
  if (!is.null(stored$nrc)) {
    line <- paste(line, sprintf("| nrc: %.1e", max(abs(rev(predict_json(models$nrc, x)[1, ]) - stored$nrc))))
  }
  cat(line, "\n")
}
