# semml – how this package is built

A short guide to what each file does and how to work on the package.
(This file is excluded from the built package via `.Rbuildignore`.)

## Using the package

```r
library(semml)

result <- pipe(
  data = my_data,
  factors = list(c("item_1", "item_2", "item_3"),
                 c("item_4", "item_5", "item_6")),
  items_to_recode = c("item_2"),   # optional
  max_value = 5                    # needed when items_to_recode is used
)
result                       # prints the probabilities and recommendations
result$prediction$misspec    # the probabilities as numbers
result$features              # the 173 features
summary(result$fit)          # the lavaan model

# To adjust the CFA model: print the default, edit it, pass it back
cat(build_cfa_model(factors))
pipe(my_data, factors, cfa_model = "fac1 =~ item_1 + item_2 + item_3 + item_4 ...")
```

The model syntax uses the item names from your data and the factor names
`fac1`, `fac2`, ... (in the order of `factors`); keep those factor names when
you adjust the model. Internally, semml computes the features with the labels
`i1f1`, `i2f1`, ... (item position within factor, factor position), because
the ML models were trained on features computed with these labels. Users never
see them.

### The ML models

The three `ML-model-*.json` files are **not inside the package** (≈560 MB, too
large for GitHub and CRAN). They live in `ML_Pipeline.zip` on OSF
(<https://osf.io/38ed5/files/v9apx>, ≈200 MB):

- The first time `pipe()` needs them, it downloads the zip (in RStudio it asks
  first), checks it against its MD5 checksum, and unpacks the models into a
  cache folder on the user's computer: `tools::R_user_dir("semml", "cache")`.
  From then on, also in new R sessions, the stored copy is used.
- Within an R session, the models are loaded into memory once and reused, so
  later `pipe()` calls are fast.
- `download_ml_models()` downloads in advance (e.g. before working offline),
  `remove_ml_models()` deletes the cache, and `pipe(..., models = "folder")`
  uses model files from a folder of your choice instead.

**Publishing new models.** The download URL in `R/models.R` is pinned to one
OSF *file version* (`?version=1`), together with that version's MD5 checksum.
Uploading a new zip to the same OSF file therefore does not affect installed
copies of semml. To switch to new models: upload the new zip as a new version
of the same OSF file, update `models_url` (version number) and `models_md5`
in `R/models.R` (the MD5 is listed at <https://api.osf.io/v2/files/v9apx/>),
re-create the reference results (see below), and release a new semml version.

### Versions of lavaan, psych and xgboost

The ML models were trained on features computed with specific package
versions. A newer lavaan, psych or xgboost can compute a feature differently
(lavaan 0.7 redefined GFI, for example), which silently changes the
predictions. semml guards against this in three ways:

- **Minimum versions** in `DESCRIPTION`: lavaan ≥ 0.6-13 (adds
  `rmsea.notclose.pvalue`, one of the features) and psych ≥ 2.3.12 (adds the
  `discrete` argument of `alpha()`). With an older version installed,
  `library(semml)` stops with a message that names the required version. R
  checks these versions only for packages semml imports in `NAMESPACE`, which
  is why `R/semml-package.R` imports one function from each.
- **Reference results** (`semml_reference` in `R/sysdata.rda`): the features
  and predictions of three examples, computed with lavaan 0.6-20, psych 2.5.6
  and xgboost 1.7.11.1: the Holzinger–Swineford data with the default model,
  and the VIA data (`via_data` in `R/sysdata.rda`) with the default model and
  with an acquiescence factor, which also uses the cross-loadings model. The
  script
  `data-raw/semml_reference.R` creates them; run it again only for new ML
  models, and only with package versions whose results have been checked.
- **Tests and a self-check** compare against these reference results:
  `tests/testthat/test-features.R` when you run the tests and in the GitHub
  Actions check (not on CRAN, where a lavaan or psych update would make
  semml's check fail), and
  the self-check on the user's computer the first time `pipe()` runs in an R
  session (about 3 seconds). If the results differ, the user gets a warning
  that names the example, the differing features and the package versions
  (switch off with `options(semml.self_check = FALSE)`).

## What the files are

| File / folder | Purpose |
|---|---|
| `DESCRIPTION` | The package's ID card: name, version, author, license, and the packages it needs (`Imports`). |
| `NAMESPACE` | Which functions users can call (`export`). **Generated** by roxygen – do not edit by hand. |
| `R/` | All package code. Every `.R` file in here is loaded; there is no `source()`. |
| `R/pipe.R` | `pipe()` (the whole pipeline), its input checks, and how a result is printed. |
| `R/features.R` | The 173 features (in the original scripts: `classify_misspec()` and `get_features_from_function.R`). |
| `R/predict.R` | The xgboost predictions. |
| `R/feedback.R` | The recommendations printed below the probabilities: which ones apply to the most likely result, their text, and how the name of the user's result gets into their commands. The works they cite are in the References section of `?pipe` (in `R/pipe.R`). |
| `R/models.R` | Downloading the models from OSF (`download_ml_models()`, `remove_ml_models()`) and loading them (`load_ml_models()`). |
| `R/self_check.R` | The self-check that `pipe()` runs once per R session. |
| `R/sysdata.rda` | Internal data: the reference results (`semml_reference`). **Generated** by `data-raw/semml_reference.R`. |
| `data-raw/` | Scripts that create package data; not part of the built package. |
| `dev/json_fallback_check.R` | Checks that the predictions can be computed from the JSON model files in plain R, without xgboost (a fallback if xgboost ever stops reading them); not part of the built package. |
| `R/build_cfa_model.R`, `R/prepare_data.R`, `R/ekc.R` | The helpers of the original `FUN_*.R` scripts (`prepare_data.R` was `FUN_rename_and_recode.R`). |
| `man/` | Help pages (`?pipe`). **Generated** by roxygen from the `#'` comments above each function. |
| `man/figures/` | The logo shown in the README, on GitHub and CRAN. Not generated. |
| `tests/testthat/` | Automatic tests. |
| `.Rbuildignore` | Files in this folder that are *not* part of the package (model files, renv.lock, data-raw). |
| `LICENSE.md` | The full GPL-3 license text, shown on GitHub. |
| `NEWS.md` | The changelog, shown on CRAN and GitHub. Add an entry for every new version. |
| `inst/CITATION` | What `citation("semml")` returns: the preprint (Partsch & Goretzko, 2026). |
| `cran-comments.md` | Notes for the CRAN team that `devtools::submit_cran()` sends with a submission (check results, why the examples are in `\dontrun{}`); not part of the built package. |
| `.github/workflows/R-CMD-check.yaml` | GitHub Actions: runs `R CMD check` with the latest CRAN packages on Windows, macOS and Linux on every push and every Monday, including the tests with the real models. |
| `semml.Rproj` | RStudio project; enables the *Build* pane. |

Functions with a `#' @export` comment are visible to users (`pipe`,
`build_cfa_model`, `download_ml_models`, `remove_ml_models`,
`load_ml_models`); the others are internal helpers.

## Changes compared with the script

The results are identical (all 173 features and all probabilities were compared
on the Holzinger–Swineford and Big Five examples). Under the hood:

- No more global variables (`<<-`). `pipe()` returns everything in one object.
- No `source()` and no `library()` calls: a package refers to other packages as
  `lavaan::cfa()` etc. and lists them in `DESCRIPTION`.
- Base R instead of tidyverse internally, so installing semml does not pull in
  the whole tidyverse. Dependencies: lavaan, psych, ineq, xgboost.
- Clear error messages for typos in item names, items assigned to two factors,
  more than 8 factors, or recoding without `max_value`.
- The model syntax uses the item names instead of `i1f1`, `i2f1`, ..., so
  `summary(result$fit)` also shows the item names.

## The development loop

Run these in R with the working directory set to this folder (opening
`semml.Rproj` in RStudio does that):

1. **Edit** code in `R/`.
2. `devtools::document()` – regenerates `NAMESPACE` and `man/` from the `#'` comments
   (RStudio: Ctrl+Shift+D).
3. `devtools::load_all()` – loads the current code as if the package were
   installed, to try things out (Ctrl+Shift+L).
4. `devtools::test()` – runs the tests (Ctrl+Shift+T). The test that uses the
   real models runs when the models have been downloaded (or when
   `Sys.setenv(SEMML_MODEL_DIR = "folder/with/models")` is set); otherwise it
   is skipped. Tests never download the models themselves.
5. `devtools::check()` – the full health check (Ctrl+Shift+E). Aim for
   0 errors, 0 warnings.
6. `devtools::install()` – installs the package so that `library(semml)` works
   in any R session (Ctrl+Shift+B).

When you change the package, raise `Version` in `DESCRIPTION`.

## License and sharing

- **License**: semml is licensed under GPL-3 (`License: GPL (>= 3)` in
  `DESCRIPTION`, full text in `LICENSE.md`), like lavaan and psych. Others may
  use, change and share it, as long as changed versions they distribute stay
  open source under the GPL.
- **License of the models**: the models on OSF have a license of their own,
  because the package license covers only the R code. They are licensed under
  CC BY-SA 4.0 (https://creativecommons.org/licenses/by-sa/4.0/). Others may
  use and share them, also commercially, as long as they give credit and
  share changed versions under the same license. OSF's list of licenses
  doesn't include CC BY-SA 4.0, so the OSF project uses "Other" with a
  license file.
- **Sharing**: once the package is on GitHub, others can install it with
  `remotes::install_github("Mevipa/semml")`; the models are then downloaded
  from OSF automatically.
