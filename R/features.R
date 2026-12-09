# The 173 features the ML models were trained on, in the order the models expect
feature_names <- c(
  "FCone","N","OVneg","alpha.f1","alpha.f2","alpha.f3","alpha.f4","alpha.f5","alpha.f6","alpha.f7",
  "alpha.f8","alphamax","alphamean","alphamin","alphasd","ave.f1","ave.f2","ave.f3","ave.f4","ave.f5",
  "ave.f6","ave.f7","ave.f8","avemax","avemean","avemin","avesd","cfi","chisq","converged","df","ekc",
  "fcmax","fcmean","fcmin","fcsd","gfi","gini","lmax","lmax.f1","lmax.f2","lmax.f3","lmax.f4","lmax.f5",
  "lmax.f6","lmax.f7","lmax.f8","lmean","lmean.f1","lmean.f2","lmean.f3","lmean.f4","lmean.f5","lmean.f6",
  "lmean.f7","lmean.f8","lmin","lmin.f1","lmin.f2","lmin.f3","lmin.f4","lmin.f5","lmin.f6","lmin.f7",
  "lmin.f8","lsd","lsd.f1","lsd.f2","lsd.f3","lsd.f4","lsd.f5","lsd.f6","lsd.f7","lsd.f8","mi.fc.max.5.1",
  "mi.fc.max.5.2","mi.fc.max.5.3","mi.fc.max.5.4","mi.fc.max.5.5","mi.fc.max.f1","mi.fc.max.f2","mi.fc.max.f3",
  "mi.fc.max.f4","mi.fc.max.f5","mi.fc.max.f6","mi.fc.max.f7","mi.fc.max.f8","mi.fc.mean","mi.fc.sd",
  "mi.load.max.5.1","mi.load.max.5.2","mi.load.max.5.3","mi.load.max.5.4","mi.load.max.5.5","mi.load.max.f1",
  "mi.load.max.f2","mi.load.max.f3","mi.load.max.f4","mi.load.max.f5","mi.load.max.f6","mi.load.max.f7",
  "mi.load.max.f8","mi.load.mean","mi.load.sd","mi.rc.max.10.1","mi.rc.max.10.10","mi.rc.max.10.2",
  "mi.rc.max.10.3","mi.rc.max.10.4","mi.rc.max.10.5","mi.rc.max.10.6","mi.rc.max.10.7","mi.rc.max.10.8",
  "mi.rc.max.10.9","mi.rc.mean","mi.rc.sd","nLV","nMV","nfi","npar","pfc3","pfc5","pfc7","pl0.f1","pl0.f2",
  "pl0.f3","pl0.f4","pl0.f5","pl0.f6","pl0.f7","pl0.f8","pl3","pl3.f1","pl3.f2","pl3.f3","pl3.f4","pl3.f5",
  "pl3.f6","pl3.f7","pl3.f8","pl5","pl5.f1","pl5.f2","pl5.f3","pl5.f4","pl5.f5","pl5.f6","pl5.f7","pl5.f8",
  "pl7","pl7.f1","pl7.f2","pl7.f3","pl7.f4","pl7.f5","pl7.f6","pl7.f7","pl7.f8","psl2","psl3","psl4","pvalue",
  "rmsea","rmsea.ci.lower","rmsea.ci.upper","rmsea.notclose.pvalue","rmsea.pvalue","rvmax","rvmean","rvmin",
  "rvsd","srmr","tli")

# The n-th largest value of x (NA if x has fewer than n values)
nth_largest <- function(x, n) {
  sort(x, decreasing = TRUE, na.last = TRUE)[n]
}

# Extract and calculate the 173 features from the data and the fitted lavaan
# model. `labels` maps item names to the internal labels (see item_labels()),
# which the features below rely on. Returns a one-row data frame; missing
# features are set to 0.
compute_features <- function(data, fit, labels) {
  relabel <- function(x) {
    i <- match(x, names(labels))
    x[!is.na(i)] <- labels[i[!is.na(i)]]
    x
  }
  names(data) <- relabel(names(data))
  std <- lavaan::standardizedSolution(fit)
  std$lhs <- relabel(std$lhs)
  std$rhs <- relabel(std$rhs)
  fm <- lavaan::fitMeasures(fit)
  mod <- lavaan::modindices(fit, sort. = TRUE)
  mod$lhs <- relabel(mod$lhs)
  mod$rhs <- relabel(mod$rhs)

  f <- as.list(stats::setNames(rep(NA_real_, length(feature_names)), feature_names))
  fit_measure <- function(name) as.numeric(fm[name])
  # Items and factors are identified by their exact names (the item labels and
  # fac1, fac2, ...), so that other latent variables, such as method factors,
  # are never counted as items or factors, whatever they are called
  factor_names <- unique(paste0("fac", sub("^i[0-9]+f", "", labels)))
  is_fac <- function(x) x %in% factor_names
  is_item <- function(x) x %in% labels

  # standardized estimates and modification indices by parameter type
  loadings <- std$est.std[is_fac(std$lhs) & std$op == "=~"]
  fac_cors <- std$est.std[is_fac(std$lhs) & is_fac(std$rhs) & std$op == "~~" & std$lhs != std$rhs]
  res_vars <- std$est.std[is_item(std$lhs) & is_item(std$rhs) & std$op == "~~" & std$lhs == std$rhs]
  mi_fc <- mod$mi[is_fac(mod$lhs) & mod$op == "~~" & is_fac(mod$rhs)]
  mi_load <- mod$mi[is_fac(mod$lhs) & mod$op == "=~"]
  mi_rc <- mod$mi[is_item(mod$lhs) & mod$op == "~~" & is_item(mod$rhs)]

  # --- features per factor (alpha.f1, ave.f1, lmax.f1, ...) ---
  factor_ids <- regmatches(names(data), regexpr("f\\d+", names(data)))
  max_factors <- max(as.integer(substring(factor_ids, 2)))
  for (k in seq_len(max_factors)) {
    suffix <- paste0("f", k)
    factor_name <- paste0("fac", k)

    items <- data[, grepl(suffix, names(data), fixed = TRUE), drop = FALSE]
    if (ncol(items) > 0) {
      # discrete = FALSE skips the unused table of response frequencies, which
      # psych computes with its deprecated response.frequencies()
      f[[paste0("alpha.", suffix)]] <- psych::alpha(items, discrete = FALSE)$total$raw_alpha
    }

    l <- std$est.std[std$lhs == factor_name & std$op == "=~"]
    if (length(l) > 0) {
      f[[paste0("ave.", suffix)]] <- mean(l^2, na.rm = TRUE)
      f[[paste0("lmax.", suffix)]] <- max(abs(l), na.rm = TRUE)
      f[[paste0("lmean.", suffix)]] <- mean(abs(l), na.rm = TRUE)
      f[[paste0("lmin.", suffix)]] <- min(abs(l), na.rm = TRUE)
      f[[paste0("lsd.", suffix)]] <- stats::sd(abs(l), na.rm = TRUE)
      f[[paste0("pl0.", suffix)]] <- mean(l < 0, na.rm = TRUE)
      f[[paste0("pl3.", suffix)]] <- mean(abs(l) >= 0.3, na.rm = TRUE)
      f[[paste0("pl5.", suffix)]] <- mean(abs(l) >= 0.5, na.rm = TRUE)
      f[[paste0("pl7.", suffix)]] <- mean(abs(l) >= 0.7, na.rm = TRUE)
    }

    fc_max_candidates <- c(nth_largest(mod$mi[mod$lhs == factor_name & mod$op == "~~" & is_fac(mod$rhs) &  mod$lhs != mod$rhs], 1),
                           nth_largest(mod$mi[mod$rhs == factor_name & mod$op == "~~" & is_fac(mod$lhs) &  mod$lhs != mod$rhs], 1))
    if (all(is.na(fc_max_candidates)))
      fc_max <- NA
    else
      fc_max <- fc_max_candidates[which.max(abs(fc_max_candidates))]

    f[[paste0("mi.fc.max.", suffix)]] <-
      fc_max
    f[[paste0("mi.load.max.", suffix)]] <-
      nth_largest(mod$mi[mod$lhs == factor_name & mod$op == "=~"], 1)
  }

  # --- 1st to 5th (10th) largest modification indices ---
  for (k in 1:5) {
    f[[paste0("mi.fc.max.5.", k)]] <- nth_largest(mi_fc, k)
    f[[paste0("mi.load.max.5.", k)]] <- nth_largest(mi_load, k)
  }
  for (k in 1:10) {
    f[[paste0("mi.rc.max.10.", k)]] <- nth_largest(mi_rc, k)
  }

  # --- global features ---
  alphas <- unlist(f[grepl("alpha.f", names(f), fixed = TRUE)])
  aves <- unlist(f[grepl("ave.f", names(f), fixed = TRUE)])
  lambda <- lavaan::lavInspect(fit, "est")$lambda
  r <- stats::cor(data, use = "pairwise.complete.obs")

  f$FCone <- ifelse(any(abs(round(fac_cors, 3)) > 1), 1, 0)
  f$N <- lavaan::lavInspect(fit, "nobs")
  f$OVneg <- ifelse(any(res_vars < 0), 1, 0)
  f$alphamax <- max(alphas, na.rm = TRUE)
  f$alphamean <- mean(alphas, na.rm = TRUE)
  f$alphamin <- min(alphas, na.rm = TRUE)
  f$alphasd <- stats::sd(alphas, na.rm = TRUE)
  f$avemax <- max(aves, na.rm = TRUE)
  f$avemean <- mean(aves, na.rm = TRUE)
  f$avemin <- min(aves, na.rm = TRUE)
  f$avesd <- stats::sd(aves, na.rm = TRUE)
  f$cfi <- fit_measure("cfi")
  f$chisq <- fit_measure("chisq")
  if (!lavaan::lavInspect(fit, "post.check")) {
    f$converged <- 4
  } else if (lavaan::lavInspect(fit, "converged")) {
    f$converged <- 0
  } else {
    f$converged <- 1
  }
  f$df <- fit_measure("df")
  f$ekc <- EKC(data)
  f$fcmax <- max(abs(fac_cors), na.rm = TRUE)
  f$fcmean <- mean(abs(fac_cors), na.rm = TRUE)
  f$fcmin <- min(abs(fac_cors), na.rm = TRUE)
  f$fcsd <- stats::sd(abs(fac_cors), na.rm = TRUE)
  # The models were trained on the LISREL GFI, which lavaan >= 0.7 reports as
  # "gfi_lisrel" ("gfi" is a different statistic there) and lavaan 0.6 as "gfi"
  f$gfi <- if ("gfi_lisrel" %in% names(fm)) fit_measure("gfi_lisrel") else fit_measure("gfi")
  f$gini <- ineq::ineq(abs(r[lower.tri(r)]), type = "Gini")
  f$lmax <- max(abs(loadings), na.rm = TRUE)
  f$lmean <- mean(abs(loadings), na.rm = TRUE)
  f$lmin <- min(abs(loadings), na.rm = TRUE)
  f$lsd <- stats::sd(abs(loadings), na.rm = TRUE)
  f$mi.fc.mean <- if (length(mi_fc) >= 1) mean(mi_fc, na.rm = TRUE) else NA
  f$mi.fc.sd <- if (length(mi_fc) >= 1) stats::sd(mi_fc, na.rm = TRUE) else NA
  f$mi.load.mean <- if (length(mi_load) >= 1) mean(mi_load, na.rm = TRUE) else NA
  f$mi.load.sd <- if (length(mi_load) >= 1) stats::sd(mi_load, na.rm = TRUE) else NA
  f$mi.rc.mean <- if (length(mi_rc) >= 1) mean(mi_rc, na.rm = TRUE) else NA
  f$mi.rc.sd <- if (length(mi_rc) >= 1) stats::sd(mi_rc, na.rm = TRUE) else NA
  f$nLV <- sum(is_fac(colnames(lambda)))
  f$nMV <- nrow(lambda)
  f$nfi <- fit_measure("nfi")
  f$npar <- fit_measure("npar")
  f$pfc3 <- mean(abs(fac_cors) >= 0.3)
  f$pfc5 <- mean(abs(fac_cors) >= 0.5)
  f$pfc7 <- mean(abs(fac_cors) >= 0.7)
  f$pl3 <- mean(abs(loadings) >= 0.3)
  f$pl5 <- mean(abs(loadings) >= 0.5)
  f$pl7 <- mean(abs(loadings) >= 0.7)
  f$psl2 <- mean(loadings > -0.2 & loadings < 0.2)
  f$psl3 <- mean(loadings > -0.3 & loadings < 0.3)
  f$psl4 <- mean(loadings > -0.4 & loadings < 0.4)
  f$pvalue <- fit_measure("pvalue")
  f$rmsea <- fit_measure("rmsea")
  f$rmsea.ci.lower <- fit_measure("rmsea.ci.lower")
  f$rmsea.ci.upper <- fit_measure("rmsea.ci.upper")
  f$rmsea.notclose.pvalue <- fit_measure("rmsea.notclose.pvalue")
  f$rmsea.pvalue <- fit_measure("rmsea.pvalue")
  f$rvmax <- max(res_vars, na.rm = TRUE)
  f$rvmean <- mean(res_vars, na.rm = TRUE)
  f$rvmin <- min(res_vars, na.rm = TRUE)
  f$rvsd <- stats::sd(res_vars, na.rm = TRUE)
  f$srmr <- fit_measure("srmr")
  f$tli <- fit_measure("tli")

  f <- lapply(f, function(x) if (is.na(x)) 0 else x)
  data.frame(f, check.names = FALSE)
}
