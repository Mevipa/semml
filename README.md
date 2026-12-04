<h1><code>semml</code> package <img align="right" src="man/figures/semml_2.2.png" width="110"></h1>

<!-- badges: start -->
[![R-CMD-check](https://github.com/Mevipa/semml/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Mevipa/semml/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

semml evaluates multifactorial confirmatory factor analysis (CFA) measurement models with the
machine learning (ML) pipeline of Partsch and Goretzko (2026). In one call,
`pipe()` fits the measurement model with [lavaan](https://lavaan.ugent.be/),
extracts 173 features from the data and the fitted model, and uses
pre-trained [xgboost](https://xgboost.readthedocs.io/) models to predict
whether the model is correctly specified or whether it neglects

- a factor,
- one or more cross-loadings (and, if so, how many: 1 to 7),
- one or more factor correlations, or
- one or more residual correlations (and, if so, how many: 1 to 10).

These predictions complement global fit indices, which tell how well a model
fits, and local modification indices, which point to single parameters: they
indicate the most likely *type* and *severity* of a misspecification.

## Installation

Install semml from GitHub:

```r
# install.packages("remotes")
remotes::install_github("Mevipa/semml", build_vignettes = TRUE)
```

The pre-trained ML models are too large to be part of the package. The first
time `pipe()` needs them, it downloads them from
[OSF](https://osf.io/38ed5/) (about 200 MB) and stores them on your computer,
so later calls, also in new R sessions, use the stored copy. Use
`download_ml_models()` to download them in advance (e.g., before working
offline) and `remove_ml_models()` to delete them.

## Example

The three-factor model for the Holzinger and Swineford (1939) data from the
[lavaan tutorial](https://lavaan.ugent.be/tutorial/cfa.html), with a *visual*,
a *textual*, and a *speed* factor:

```r
library(semml)

result <- pipe(
  data = lavaan::HolzingerSwineford1939,
  factors = list(c("x1", "x2", "x3"), c("x4", "x5", "x6"), c("x7", "x8", "x9"))
)
result
#> RESULT:
#> Your model is correctly specified with a probability of 0.01937%.
#> Your model neglects one factor with a probability of 0.02798%.
#> Your model neglects one or more cross-loadings with a probability of 0.87340%.
#> Your model neglects one or more factor correlations with a probability of 0.00305%.
#> Your model neglects one or more residual correlations with a probability of 99.07619%.
#> 
#> Your model is correctly specified with a probability of 11.52892%.
#> Your model neglects 1 residual correlation with a probability of 5.70079%.
#> Your model neglects 2 residual correlations with a probability of 10.31918%.
#> Your model neglects 3 residual correlations with a probability of 71.09840%.
#> Your model neglects 4 residual correlations with a probability of 1.33611%.
#> Your model neglects 5 residual correlations with a probability of 0.00839%.
#> Your model neglects 6 residual correlations with a probability of 0.00451%.
#> Your model neglects 7 residual correlations with a probability of 0.00046%.
#> Your model neglects 8 residual correlations with a probability of 0.00190%.
#> Your model neglects 9 residual correlations with a probability of 0.00091%.
#> Your model neglects 10 residual correlations with a probability of 0.00042%.
#> 
#> RECOMMENDATION:
#> The ML pipeline suggests that your model neglects few residual correlations
#> (most probably 3). This points to a rather mild misspecification in your model
#> (especially in a model with many items and small neglected residual
#> correlations). As a next step, we therefore recommend cross-validating this
#> result with another model fit evaluation method. The Direct Discrepancy Dynamic
#> Fit Index (DDDFI) cutoffs by McNeish and Wolf (2024), that can be obtained from
#> the R package dynamic (Wolf & McNeish, 2022), also provide feedback on the
#> amount or severity of misfit in the model. Additionally, you can localize and
#> examine the size of the neglected residual correlations by means of
#> modification indices (Whittaker, 2012) using the function
#> lavaan::modindices(result$fit, sort. = TRUE). If other methods corroborate that
#> the misspecification is rather mild, you might estimate these few residual
#> correlations freely. Alternatively, if you deem them negligible, you may decide
#> to accept your model without further adjustments.
#> 
#> Partsch and Goretzko (2026) includes a chapter on “Some Guidance in how to
#> Implement the Feedback of the ML Pipeline” and an illustration thereof.
#> Furthermore, the vignette of the semml package illustrates the measurement
#> model revision based on different examples.
```

The model most likely neglects residual correlations (99.08%), most likely
three of them (71.10%). Besides the predictions (`result$prediction`), the
result contains the 173 features (`result$features`), the fitted lavaan model
(`result$fit`), the data used to fit it (`result$data`), and the model syntax
(`result$cfa_model`).

`pipe()` labels the factors `fac1`, `fac2`, ... in the order of `factors`. To
evaluate an adjusted model, print the default syntax with
`cat(build_cfa_model(factors))`, adjust it while keeping the factor and item
names, and pass it to the `cfa_model` argument of `pipe()`. Method factors,
such as an acquiescence factor, may be added, as long as they are not named
like the substantive factors.

The vignette, `vignette("semml")`, works through this example and a second one
with character strength data, in which an acquiescence factor is added and the
neglected cross-loadings are located (also readable on GitHub:
[vignettes/semml.Rmd](vignettes/semml.Rmd)).

## Good to know

- The ML pipeline evaluates single-group CFA models with 2 to 8 factors, in
  which each item loads on one factor.
- It should not be used for iterative model adjustments and evaluations (i.e., freeing parameters, evaluating the fit, freeing parameters again, and so on); see
  `?build_cfa_model`.
- The ML models were trained on features computed with specific versions of
  lavaan, psych, and xgboost. The first time `pipe()` runs in an R session, it
  checks that your installed versions reproduce stored reference results and
  warns you if they do not (see `?pipe`).
- Attaching semml masks the base R function `base::pipe()`. Use
  `base::pipe()` if you need that function.

## Citation

If you use semml, please cite:

Partsch, M. V., & Goretzko, D. (2026). *A machine learning pipeline to
classify the type and severity of misspecifications in latent measurement
models* [Preprint]. PsyArXiv. <https://doi.org/10.31234/osf.io/84ftk_v3>

## License

semml is licensed under the GNU General Public License, version 3 or later
(see [LICENSE.md](LICENSE.md)).
