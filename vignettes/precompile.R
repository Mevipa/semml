# The vignette runs pipe(), which needs the ML models (about 200 MB, see
# download_ml_models()), and it downloads the VIA data from OSF. So that
# building and checking the package need neither, vignettes/semml.Rmd is
# computed in advance from vignettes/semml.Rmd.orig and contains the results
# as static text.
#
# After editing semml.Rmd.orig, or when the results may have changed (e.g.
# after changes to semml or updates of lavaan, psych or xgboost), run this file
# from the package folder:

devtools::load_all()
knitr::knit("vignettes/semml.Rmd.orig", output = "vignettes/semml.Rmd")
