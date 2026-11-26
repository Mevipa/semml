#' @keywords internal
"_PACKAGE"

# Importing one function from lavaan and psych makes R check their minimum
# versions in DESCRIPTION whenever semml is loaded; with `::` calls alone it
# would not. The code itself still calls lavaan::cfa(), psych::alpha() etc.
#' @importFrom lavaan cfa
#' @importFrom psych alpha
NULL
