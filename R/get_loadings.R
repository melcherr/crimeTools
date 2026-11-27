#' Get factor loadings, communalities, uniquenesses, and complexity
#'
#' Extracts the component information from a psych::fa() object, combining
#' loadings with communalities (h2), uniquenesses (u2), and complexity (com),
#' along with variance accounted for (Vaccounted). Optionally joins variable
#' names to the result.
#'
#' @param x A factor analysis object of class 'fa' (e.g., from psych::fa()).
#'
#' @return A data frame containing:
#'   - Variable names (from rownames)
#'   - Loadings for each factor column
#'   - h2 (communalities): variance shared by common factors
#'   - u2 (uniquenesses): unique or residual variance
#'   - com (complexity): proportion of variance that is communal but not perfectly correlated with any single factor
#'   - Vaccounted: percentage of total variance accounted for by the solution
#'
#' @examples
#' \dontrun{
#' library(psych)
#' library(tidyverse)
#'
#' # Perform factor analysis
#' fa_result <- HolzingerSwineford1939[, 7:15] |>
#'   cor() |>
#'   fa(factors = 4, rotate = "varimax")
#'
#' get_loadings(fa_result)
#' }
#' @export

get_loadings <- function(x) {
  if (!inherits(x, c("psych", "fa"))) {
    stop("x must be an object of class 'fa'")
  }

  unclass(x[["loadings"]])  |>
    as.data.frame() |>
    rownames_to_column(var = "var")  |>
    bind_cols(
      "h2" = x[["communalities"]],
      "u2" = x[["uniquenesses"]],
      "com" = x[["complexity"]]
    ) |>
    bind_rows(
      x[["Vaccounted"]]  |>
        as.data.frame() |>
        rownames_to_column(var = "var")
    )

}
