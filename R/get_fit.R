#' Model Fit Summary as Markdown Text
#'
#' Collects the number of observations, the number of clusters and selected fit
#' statistics from [performance::model_performance()] and formats them as a
#' markdown/HTML string, e.g. for use as a plot caption rendered with
#' \pkg{ggtext}. Decimal marks are commas.
#'
#' @param model A model of class `lm`, `lmerMod` or `clmm`, or a pooled
#'   multiple-imputation result of class `mipo` (see [mice::pool()]).
#' @param statistics Named character vector. Names are the statistics to
#'   report, as named in the output of [performance::model_performance()];
#'   values are the labels shown (HTML allowed). Statistics not available for
#'   the model are skipped. The order of the vector determines the output order.
#' @param label_ob Label for the number of observations.
#' @param label_cluster Label for the number of clusters. Shown only for
#'   mixed models; with several grouping factors the counts are given in order,
#'   separated by `" / "`.
#' @param label_imp Label for the number of imputations. Shown only for `mipo`
#'   objects.
#'
#' @details
#' For `mipo` objects only statistics with an established pooling rule are
#' reported: the number of observations, the number of imputations and, for
#' models fitted with `lm()`, `R2` and `R2_adjusted` pooled with
#' [mice::pool.r.squared()] (Fisher z-transformation). Information criteria
#' (AIC, BIC) and mixed-model statistics (ICC, conditional/marginal R2,
#' clusters) are not reported because they cannot be pooled with Rubin's
#' rules.
#'
#' @return A single string, with entries separated by `<br>`.
#' @examples
#' get_fit(lm(mpg ~ wt, data = mtcars))
#'
#' \dontrun{
#' imp <- mice::mice(mice::nhanes, m = 5, printFlag = FALSE)
#' get_fit(mice::pool(with(imp, lm(chl ~ age + bmi))))
#' }
#' @export
get_fit <- function(model,
                    statistics = c("AIC" = "AIC",
                                   "BIC" = "BIC",
                                   "ICC" = "ICC",
                                   "R2" = "R<sup>2</sup>",
                                   "R2_adjusted" = "R<sup>2</sup><sub>Adjustiert</sub>",
                                   "R2_conditional" = "R<sup>2</sup><sub>Konditional</sub>",
                                   "R2_marginal" = "R<sup>2</sup><sub>Marginal</sub>"),
                    label_ob = "Observations",
                    label_cluster = "Cluster",
                    label_imp = "Imputations") {

  if (!inherits(model, c("lm", "lmerMod", "clmm", "mipo"))) {

    stop("'model' must be of class 'lm', 'lmerMod', 'clmm' or 'mipo'.", call. = FALSE)

  }

  if (is.null(names(statistics))) names(statistics) <- statistics

  as_text <- function(x, digits) {

    purrr::map2_chr(x, digits,
                    \(x, d) format(round(x, d), decimal.mark = ",", trim = TRUE))

  }

  if (inherits(model, "mipo")) {

    return(get_fit_mipo(model,
                        statistics = statistics,
                        label_ob = label_ob,
                        label_imp = label_imp,
                        as_text = as_text))

  }

  cluster <-

    if (inherits(model, "clmm")) {

      model$dims[["nlev.gf"]]

    } else if (inherits(model, "lmerMod")) {

      lme4::ngrps(model)

    }

  fit_stats <-
    performance::model_performance(model) |>
    dplyr::as_tibble() |>
    tidyr::pivot_longer(cols = dplyr::everything(),
                        values_transform = as.numeric) |>
    dplyr::filter(name %in% names(statistics)) |>
    dplyr::mutate(text = paste0("**", statistics[name], "** = ",
                                as_text(value, dplyr::if_else(name == "ICC", 3, 2)))) |>
    dplyr::arrange(match(name, names(statistics))) |>
    dplyr::pull(text)

  entries <- c(paste0("**", label_ob, "** = ", stats::nobs(model)),
               if (!is.null(cluster)) {
                 paste0("**", label_cluster, "** = ", paste(cluster, collapse = " / "))
               },
               fit_stats)

  if (inherits(model, "clmm") && "ICC" %in% names(statistics) &&
      !any(grepl("^\\*\\*ICC", fit_stats))) {

    icc <- performance::icc(model)[[1]]
    entries <- c(entries,
                 paste0("**", statistics[["ICC"]], "** = ", as_text(icc, 3)))

  }

  paste(entries, collapse = "<br>")

}

get_fit_mipo <- function(model, statistics, label_ob, label_imp, as_text) {

  if (!requireNamespace("mice", quietly = TRUE)) {

    stop("Package 'mice' is required for objects of class 'mipo'.", call. = FALSE)

  }

  glanced <- model$glanced

  n <- unique(glanced$nobs)
  n_text <- if (length(n) > 1) paste(range(n), collapse = "-") else n

  entries <- c(if (length(n) > 0) paste0("**", label_ob, "** = ", n_text),
               paste0("**", label_imp, "** = ", model$m))

  if ("r.squared" %in% names(glanced)) {

    r2 <- c(R2 = mice::pool.r.squared(model)[1, "est"],
            R2_adjusted = mice::pool.r.squared(model, adjusted = TRUE)[1, "est"])

    r2 <- r2[intersect(names(statistics), names(r2))]

    entries <- c(entries,
                 paste0("**", statistics[names(r2)], "** = ", as_text(r2, 2)))

  }

  paste(entries, collapse = "<br>")

}
