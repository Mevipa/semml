model_files <- c(
  misspec = "ML-model-misspec.json",
  ncl = "ML-model-ncl.json",
  nrc = "ML-model-nrc.json"
)

# The zip file on OSF (https://osf.io/38ed5/files/v9apx) that contains the
# model files. The URL is pinned to one file version and the MD5 checksum is
# that of this version, so uploading a new zip to OSF does not change the
# models of installed semml versions. To publish new models: upload the new
# zip to the same OSF file, then update both values below (the MD5 is shown
# at https://api.osf.io/v2/files/v9apx/) and re-create the reference results
# of the self-check with data-raw/semml_reference.R.
models_url <- "https://osf.io/download/v9apx/?version=1"
models_md5 <- "7da416eb345e4036e5ed3aca28628f07"

# Loaded models are kept here so that they are read from disk only once per R session
.model_cache <- new.env(parent = emptyenv())

# Folder where the downloaded models are stored between R sessions
models_dir <- function() {
  tools::R_user_dir("semml", which = "cache")
}

# TRUE if `dir` holds the model files of the version given by models_md5
models_ready <- function(dir = models_dir()) {
  version_file <- file.path(dir, "VERSION")
  all(file.exists(file.path(dir, model_files))) &&
    file.exists(version_file) &&
    identical(readLines(version_file, warn = FALSE)[1], models_md5)
}

#' Download the machine learning models
#'
#' Downloads the pre-trained models that [pipe()] uses (a zip file of about
#' 200 MB, about 560 MB unpacked) from OSF (<https://osf.io/38ed5/>) and
#' stores them in a cache folder on your computer, so that they are
#' downloaded only once. You do not need to call this function yourself:
#' [pipe()] downloads the models when they are needed. Call it to download
#' the models in advance, for example before working offline.
#'
#' The cache folder is given by `tools::R_user_dir("semml", "cache")`. Use
#' [remove_ml_models()] to delete it.
#'
#' @param force Download the models again, even if they are already in the
#'   cache.
#' @param ask Ask for confirmation before downloading. By default, only in
#'   interactive R sessions.
#'
#' @return The path to the cache folder, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' download_ml_models()
#' }
download_ml_models <- function(force = FALSE, ask = interactive()) {
  dir <- models_dir()
  if (!force && models_ready(dir)) {
    return(invisible(dir))
  }

  if (ask) {
    answer <- utils::askYesNo(paste0(
      "semml needs to download its ML models once (about 200 MB) from OSF to\n",
      dir, "\nDownload now?"
    ))
    if (!isTRUE(answer)) {
      stop("The ML models are needed to run pipe(). Download them with ",
           "download_ml_models(), or pass a folder with the model files to `models`.",
           call. = FALSE)
    }
  }

  zip <- tempfile(fileext = ".zip")
  on.exit(unlink(zip), add = TRUE)
  # the default timeout of 60 seconds is too short for this download
  old_options <- options(timeout = max(3600, getOption("timeout")))
  on.exit(options(old_options), add = TRUE)

  message("Downloading the ML models from OSF (about 200 MB) ...")
  status <- tryCatch(
    utils::download.file(models_url, zip, mode = "wb", quiet = !interactive()),
    error = function(e) conditionMessage(e)
  )
  if (!is.numeric(status) || status != 0) {
    stop("Downloading the ML models from ", models_url, " failed",
         if (is.character(status)) paste0(": ", status), "\n",
         "Check your internet connection and try again with download_ml_models().",
         call. = FALSE)
  }
  if (!identical(unname(tools::md5sum(zip)), models_md5)) {
    stop("The downloaded file is incomplete or not the expected version. ",
         "Try again with download_ml_models().", call. = FALSE)
  }

  unlink(file.path(dir, "VERSION"))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  utils::unzip(zip, files = model_files, exdir = dir, junkpaths = TRUE)
  writeLines(models_md5, file.path(dir, "VERSION"))
  if (!models_ready(dir)) {
    stop("Unpacking the ML models into '", dir, "' failed.", call. = FALSE)
  }

  message("The ML models are stored in '", dir, "'.")
  invisible(dir)
}

#' Remove the downloaded machine learning models
#'
#' Deletes the models that [download_ml_models()] (or [pipe()]) stored in the
#' cache folder `tools::R_user_dir("semml", "cache")`. They are downloaded
#' again the next time they are needed.
#'
#' @return `NULL`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' remove_ml_models()
#' }
remove_ml_models <- function() {
  unlink(models_dir(), recursive = TRUE)
  rm(list = ls(.model_cache), envir = .model_cache)
  message("Removed the semml ML models from '", models_dir(), "'.")
  invisible(NULL)
}

#' Load the machine learning models
#'
#' Reads the three pre-trained 'xgboost' models that [pipe()] uses:
#' `ML-model-misspec.json` (type of misspecification), `ML-model-ncl.json`
#' (number of neglected cross-loadings) and `ML-model-nrc.json` (number of
#' neglected residual correlations).
#'
#' By default, the models are taken from the cache folder and downloaded from
#' OSF first if they are not there yet (see [download_ml_models()]).
#' Alternatively, `path` can point to a folder with the three model files.
#'
#' The models are read from disk only the first time; later calls in the same
#' R session return the already loaded models.
#'
#' @param path `NULL` (default) to use the downloaded models, or a folder that
#'   contains the three model files.
#'
#' @return A list of class `semml_models` with elements `misspec`, `ncl` and
#'   `nrc`, which can be passed to the `models` argument of [pipe()].
#' @export
#'
#' @examples
#' \dontrun{
#' models <- load_ml_models()
#' models <- load_ml_models("path/to/model/folder")
#' }
load_ml_models <- function(path = NULL) {
  if (is.null(path)) {
    path <- download_ml_models()
  }

  paths <- file.path(path, model_files)
  missing <- model_files[!file.exists(paths)]
  if (length(missing) > 0) {
    stop("Cannot find ", paste(missing, collapse = ", "), " in '",
         normalizePath(path, mustWork = FALSE), "'.\n",
         "Point `models` (or `path`) to the folder that contains the semml model files, ",
         "or leave it at NULL to use the models downloaded from OSF.",
         call. = FALSE)
  }

  key <- paste(normalizePath(paths), file.mtime(paths), collapse = "|")
  if (is.null(.model_cache[[key]])) {
    message("Loading the ML models (only needed once per R session) ...")
    models <- lapply(paths, xgboost::xgb.load)
    names(models) <- names(model_files)
    rm(list = ls(.model_cache), envir = .model_cache)
    .model_cache[[key]] <- structure(models, class = "semml_models")
  }

  models <- .model_cache[[key]]
  # mark the models published on OSF, for which the self-check knows the
  # reference predictions (see self_check())
  attr(models, "official") <- models_ready() &&
    identical(normalizePath(path), normalizePath(models_dir()))
  models
}
