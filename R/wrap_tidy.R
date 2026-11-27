#' Wrapper around tidy()
#'
#' Returns a tibble with multiple confidence intervals from model fit.
#'
#' This function calls [broom.mixed::tidy()] on the input model and extracts
#' confidence intervals for each specified level, returning them in a
#' single tibble. Useful for comparing how estimates vary across different
#' confidence levels.
#'
#' @param model An object of class 'clm', 'clmm', 'lm', 'lmerMod' or 'mipo'.
#' @param include_intercept Logical. If `TRUE`, the intercept is included in the
#' along with the other coefficients; if `FALSE` (default), it is
#' dropped.
#' @param conf.level A numeric vector of confidence levels (e.g., c(0.90, 0.95, 0.99)).
#' @return A tibble with columns including term, estimate, p.value, and conf.low/high for each level.
#' @examples
#' wrap_tidy(model)
#' @export

wrap_tidy <- function (model, include_intercept = FALSE, conf.level = c(0.90, 0.95, 0.99)) {

  estimates <-
    purrr::map(.x = conf.level,
               function(x) {

                 if (!inherits(model, c("clm", "clmm", "lm", "lmerMod", "mipo"))) {

                   stop("model must be of class 'clm', 'clmm', 'lm', 'lmerMod' or 'mipo'")

                 }

                 low <- rlang::parse_expr(paste0("conf.low_", x))
                 high <- rlang::parse_expr(paste0("conf.high_", x))

                 broom.mixed::tidy(model, conf.int = TRUE, conf.level = x) |>
                   dplyr::rename({{low}} := conf.low, {{high}} := conf.high) |>
                   mutate(term = stringr::str_remove_all(term, "\n"))

               }) %>%
    purrr::reduce(dplyr::left_join) |>
    suppressMessages()

  if (inherits(model, "lmerMod")) {

    estimates |>
      dplyr::filter(effect == "fixed") |>
      dplyr::filter_out(!include_intercept & term == "(Intercept)") |>
      dplyr::select(-c(group, effect))

  } else if (inherits(model, c("clmm", "clm"))) {

    estimates |>
      dplyr::filter_out(!include_intercept & coef.type == "intercept") |>
      dplyr::select(-c(coef.type, p.value))

  } else if (inherits(model, c("lm", "mipo"))) {

    estimates |>
      dplyr::filter_out(!include_intercept & term == "(Intercept)") |>
      dplyr::select(-any_of(c("p.value", "b", "df", "dfcom", "fmi", "lambda",  "m", "riv", "ubar")))

  }

}
