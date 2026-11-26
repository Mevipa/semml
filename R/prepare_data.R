# Keep only the items listed in `factors` and reverse-code the items in
# `items_to_recode` as max_value + 1 - x. Item names are kept.
prepare_data <- function(data, factors, items_to_recode = NULL, max_value = NA) {
  items <- unlist(factors, use.names = FALSE)
  data <- as.data.frame(data)[, items, drop = FALSE]

  recode_vars <- items[items %in% items_to_recode]
  data[recode_vars] <- lapply(data[recode_vars], function(x) max_value + 1 - x)

  data
}

# The internal labels of the items: i1f1, i2f1, ... (item position within
# factor, factor position), named by the item names. The features are computed
# with these labels, as in the data the ML models were trained on.
item_labels <- function(factors) {
  labels <- unlist(lapply(seq_along(factors), function(f) {
    paste0("i", seq_along(factors[[f]]), "f", f)
  }))
  stats::setNames(labels, unlist(factors, use.names = FALSE))
}
