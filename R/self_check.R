# The examples the self-check runs (see data-raw/semml_reference.R): the
# Holzinger-Swineford data with the default three-factor model, and the VIA
# data (`via_data`: three character strength scales with reverse-coded items)
# with the default model and with an acquiescence factor
reference_examples <- function(via = via_data) {
  via_factors <- list(c("for4", "zes3", "hop3", "cap2", "cap4", "gra4"),
                      c("pru4", "mod4", "int3", "equ2", "equ3", "kin1"),
                      c("jud4", "ori3", "per2", "val2", "lea1", "soc2"))
  via_recode <- c("for4", "cap4", "gra4", "int3", "equ2", "kin1", "val2", "lea1", "soc2")

  list(
    hs = list(
      data = lavaan::HolzingerSwineford1939,
      factors = list(c("x1", "x2", "x3"), c("x4", "x5", "x6"), c("x7", "x8", "x9")),
      items_to_recode = NULL, max_value = NA, cfa_model = NULL
    ),
    via = list(
      data = via, factors = via_factors, items_to_recode = via_recode, max_value = 5,
      cfa_model = NULL
    ),
    via_acquiescence = list(
      data = via, factors = via_factors, items_to_recode = via_recode, max_value = 5,
      cfa_model = "
        fac1 =~ for4 + zes3 + hop3 + cap2 + cap4 + gra4
        fac2 =~ pru4 + mod4 + int3 + equ2 + equ3 + kin1
        fac3 =~ jud4 + ori3 + per2 + val2 + lea1 + soc2
        acqui =~ (-1)*for4 + 1*zes3 + 1*hop3 + 1*cap2 + (-1)*cap4 + (-1)*gra4 +
                 1*pru4 + 1*mod4 + (-1)*int3 + (-1)*equ2 + 1*equ3 + (-1)*kin1 +
                 1*jud4 + 1*ori3 + 1*per2 + (-1)*val2 + (-1)*lea1 + (-1)*soc2
        acqui ~~ 0*fac1 + 0*fac2 + 0*fac3
      "
    )
  )
}

# Fits the model of a reference example and computes its features and, if
# models are given, its predictions
run_reference_example <- function(example, models = NULL) {
  data <- prepare_data(example$data, example$factors, example$items_to_recode, example$max_value)
  model <- if (is.null(example$cfa_model)) build_cfa_model(example$factors) else example$cfa_model
  fit <- suppressWarnings(lavaan::cfa(lavaan_syntax(model), data, missing = "ML"))
  features <- compute_features(data, fit, item_labels(example$factors))
  list(features = features,
       prediction = if (!is.null(models)) predict_misspec(features, models))
}

# Remembers whether the self-check has run in this R session
.self_check <- new.env(parent = emptyenv())

# Runs self_check() the first time pipe() is called in an R session, unless
# options(semml.self_check = FALSE) is set.
self_check_once <- function(models) {
  if (!isTRUE(getOption("semml.self_check", TRUE)) || isTRUE(.self_check$done)) {
    return(invisible(NULL))
  }
  .self_check$done <- TRUE
  tryCatch(self_check(models), error = function(e) {
    warning("semml's self-check could not be run: ", conditionMessage(e), call. = FALSE)
  })
  invisible(NULL)
}

# Checks that the installed versions of lavaan, psych and xgboost reproduce
# the reference results in `semml_reference`, which were computed with versions
# that give the results the ML models were validated with. Updates of these
# packages can change how a feature is computed (as lavaan 0.7 did for GFI) and
# thereby silently change the predictions. Predictions are only compared for
# the models published on OSF, for which the reference predictions hold.
# Returns, per example, the names of differing features and whether the
# predictions differ.
self_check <- function(models = NULL, reference = semml_reference) {
  official <- isTRUE(attr(models, "official"))
  examples <- reference_examples()
  # the tolerance allows for numerical differences between computers
  same <- function(x, y) isTRUE(all.equal(x, y, tolerance = 1e-4, check.attributes = FALSE))

  result <- lapply(stats::setNames(nm = names(reference$examples)), function(name) {
    run <- run_reference_example(examples[[name]], if (official) models)
    expected <- reference$examples[[name]]
    list(features = names(run$features)[!mapply(same, run$features, expected$features)],
         prediction = official && !same(run$prediction, expected$prediction))
  })

  differences <- unlist(lapply(names(result), function(name) {
    differing <- result[[name]]$features
    c(
      if (length(differing) > 0) {
        paste0("the features of the '", name, "' example (",
               paste(utils::head(differing, 5), collapse = ", "),
               if (length(differing) > 5) ", ...", ")")
      },
      if (result[[name]]$prediction) paste0("the predictions for the '", name, "' example")
    )
  }))

  if (length(differences) > 0) {
    installed <- vapply(names(reference$versions),
                        function(p) as.character(utils::packageVersion(p)), character(1))
    versions <- function(v) paste(names(v), v, collapse = ", ")
    warning("semml's self-check: with your package versions (", versions(installed), "), ",
            paste(differences, collapse = " and "), " differ from the results semml was ",
            "validated with (", versions(reference$versions), "). ",
            "The results of pipe() may therefore be inaccurate. Please check whether a newer ",
            "version of semml is available, or report this at ",
            "https://github.com/Mevipa/semml/issues", call. = FALSE)
  }

  invisible(result)
}
