#' Calculate Weighted Moment (Skewness or Kurtosis)
#'
#' Internal helper function to calculate the weighted skewness or excess kurtosis
#' for a numeric vector given a set of weights.
#'
#' @param x A numeric vector of values.
#' @param w A numeric vector of weights (will be internally normalized to sum to 1).
#' @param stat A character string specifying which moment to calculate.
#'   Options are `"skewness"` (default) or `"kurtosis"` (excess kurtosis).
#'
#' @return A single numeric value representing the calculated weighted moment.
#'
#' @noRd
weighted_moment <- function(x, w, stat = c("skewness", "kurtosis")) {

  stat <- match.arg(stat)
  w <- w / sum(w)
  m <- sum(w * x)
  m2 <- sum(w * (x - m)^2)
  switch(stat,
         skewness = sum(w * (x - m)^3) / m2^1.5,
         kurtosis = sum(w * (x - m)^4) / m2^2 - 3)

}
