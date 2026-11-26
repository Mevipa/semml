## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Examples

The examples of `pipe()`, `download_ml_models()` and `load_ml_models()` are
wrapped in `\dontrun{}` because they need the package's pre-trained machine
learning models. These models are too large to be included in the package (a
zip file of about 200 MB, about 560 MB unpacked). They are downloaded from OSF
the first time they are needed (after asking for confirmation in interactive
sessions) and stored in `tools::R_user_dir("semml", "cache")`. The example of
`remove_ml_models()` is wrapped in `\dontrun{}` because it deletes these stored
models.

## Vignette

The vignette is precomputed, because it needs the ML models and downloads
example data from OSF. Building it therefore needs neither the models nor
internet access.
