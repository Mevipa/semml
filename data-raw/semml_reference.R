# Creates R/sysdata.rda with `semml_reference`: the features and predictions
# of the reference examples (see reference_examples() in R/self_check.R), and
# with `via_data`, the VIA data two of these examples use. The tests and the
# self-check of pipe() compare against these values.
#
# They must be computed with package versions that give the results the ML
# models were trained and validated with; this file was last run with
# lavaan 0.6-20, psych 2.5.6, xgboost 1.7.11.1 and the models of OSF file
# version 1. Run it again (from the package folder) when new ML models are
# published, and only with versions whose results have been checked.

devtools::load_all()

# The VIA data: COUNTRY 1 and STUDY 3 of VIA_merged_unfiltered.Rda on OSF
# (https://osf.io/pdntc/files/bc2mj), with the 18 items the examples use. The
# URL is pinned to file version 1, and the MD5 checksum ensures that the
# downloaded file is that version.
via_file <- tempfile(fileext = ".Rda")
utils::download.file("https://osf.io/download/bc2mj/?version=1", via_file, mode = "wb")
stopifnot(unname(tools::md5sum(via_file)) == "a731fec73512aeed9be9c6371533c854")
via <- get(load(via_file))
via_items <- unlist(reference_examples(via = NULL)$via$factors)
via_data <- via[via$COUNTRY == 1 & via$STUDY == 3, via_items]

models <- load_ml_models()
semml_reference <- list(
  examples = lapply(reference_examples(via = via_data), run_reference_example, models = models),
  versions = vapply(c("lavaan", "psych", "xgboost"),
                    function(p) as.character(utils::packageVersion(p)), character(1))
)
usethis::use_data(semml_reference, via_data, internal = TRUE, overwrite = TRUE)
