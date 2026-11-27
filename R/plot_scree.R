#' Plot Scree Diagram for Factor Analysis and Principal Component Analysis
#'
#' Creates a scree plot from the result of [psych::fa.parallel()]. Observed,
#' simulated and resampled eigenvalues are drawn for factor analysis (FA),
#' principal component analysis (PCA), or both. The dashed horizontal line marks
#' an eigenvalue of 1 (Kaiser criterion), and the number of factors/components
#' suggested by parallel analysis is printed in the plot.
#'
#' @param data Result of [psych::fa.parallel()], i.e. an object of class
#'   `"psych"` and `"parallel"`.
#' @param type Type of analysis to plot: `"both"` (default), `"fa"` (factor
#'   analysis only) or `"pc"` (principal component analysis only).
#' @param color Character vector of length 2 with the colors for the FA and PCA
#'   series (in this order). Only used when `type` is `"fa"` or `"pc"` or to
#'   color the lines in the legend; default is `c("blue", "red")`.
#' @param fa_label,pc_label Character labels for the FA and PCA series in the
#'   legend.
#' @param optnumfac_label,optnumcomp_label Character prefixes for the annotation
#'   showing the optimal number of factors and components.
#' @param category_labels Character vector of length 3 with legend labels for
#'   the observed data, the simulated data and the resampled data (in this
#'   order).
#' @param ylab,xlab Axis titles. Note that these are also used as internal
#'   column names.
#'
#' @return A [ggplot2::ggplot()] object.
#' @examples
#' \dontrun{
#' results <- psych::fa.parallel(
#'   lavaan::HolzingerSwineford1939[, 7:15],
#'   plot = FALSE
#' )
#' plot_scree(data = results)
#'
#' # Factor analysis only, with a custom label
#' plot_scree(data = results, type = "fa", fa_label = "FA Eigenvalues")
#'
#' # PCA only, with a custom label
#' plot_scree(data = results, type = "pc", pc_label = "PCA Eigenvalues")
#' }
#' @export
plot_scree <- function(
    data,
    type = c("both", "fa", "pc"),
    color = c("blue", "red"),
    fa_label = "Factor Analysis",
    pc_label = "Principal Component Analysis",
    optnumfac_label = "Optimal number of factors",
    optnumcomp_label = "Optimal number of components",
    category_labels = c("observed data", "simulated data", "data from resampling"),
    ylab = "Eigenvalue",
    xlab = "Factor/Component") {

  if (!inherits(data, "psych") || !inherits(data, "parallel")) {
    stop("'data' must be an object of class 'psych' and 'parallel'.",
         call. = FALSE)
  }

  type <- type[[1]]
  if (!type %in% c("fa", "pc", "both")) {
    stop("type must be 'fa', 'pc' or 'both'", call. = FALSE)
  }

  if (type == "both") {
    type <- "fa|pc"
  }

  result <- switch(
    type,
    "fa" = glue::glue("{optnumfac_label}: {data$nfact}"),
    "pc" = glue::glue("{optnumcomp_label}: {data$ncomp}"),
    "fa|pc" = glue::glue(
      "{optnumfac_label}: {data$nfact}\n{optnumcomp_label}: {data$ncomp}"
    )
  )

  color <- color |>
    setNames(c(fa_label, pc_label))

  data <-
    data[c(
      "fa.values",
      "pc.values",
      "pc.sim",
      "pc.simr",
      "fa.sim",
      "fa.simr"
    )] |>
    dplyr::bind_cols() |>
    dplyr::select(dplyr::matches(type)) |>
    tibble::rownames_to_column(var = xlab) |>
    dplyr::mutate(!!rlang::sym(xlab) := as.numeric(!!rlang::sym(xlab))) |>
    tidyr::pivot_longer(-!!rlang::sym(xlab), names_to = "Type", values_to = ylab) |>
    tidyr::separate_wider_delim(
      cols = Type,
      delim = ".",
      names = c("Analysis", "Category")
    ) |>
    dplyr::mutate(
      Analysis = factor(
        Analysis,
        levels = c("fa", "pc"),
        labels = c(fa_label, pc_label)
      ),
      Category = factor(
        Category,
        levels = c("values", "sim", "simr"),
        labels = category_labels
      )
    )

  ylims <- c(floor(min(data[[ylab]])), ceiling(max(data[[ylab]])))
  xlims <- range(data[[xlab]])

  color_toggle <- function() {
    if (type == "fa|pc") {
      "black"
    } else if (type == "fa") {
      color[[fa_label]]
    } else {
      color[[pc_label]]
    }
  }

  legend_toggle <- function() if (type == "fa|pc") guide_legend() else "none"

  data |>
    ggplot(aes(x = !!rlang::sym(xlab), y = !!rlang::sym(ylab), color = Analysis, linetype = Category)) +
    geom_line(linewidth = 0.5) +
    geom_point(aes(shape = Category), size = 2.5) +
    geom_hline(
      yintercept = 1,
      color = "darkred",
      linetype = "dashed",
      linewidth = 0.75
    ) +
    geom_text(
      x = xlims[[1]] * 1.2,
      y = ylims[[1]] * 0.8,
      label = result,
      color = "black",
      size = 4.5,
      hjust = 0,
      show.legend = FALSE
    ) +
    scale_x_continuous(
      limits = xlims,
      breaks = scales::pretty_breaks(xlims[[2]])
    ) +
    scale_y_continuous(limits = ylims, breaks = scales::pretty_breaks(6)) +
    scale_color_manual(values = color, guide = legend_toggle()) +
    scale_shape_manual(
      values = c(16, 17, 15),
      guide = guide_legend(override.aes = list(color = color_toggle()))
    ) +
    theme_minimal() +
    theme(
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black"),
      axis.text = element_text(color = "black", size = 14),
      axis.title = element_text(color = "black", size = 16),
      legend.text = element_text(color = "black", size = 14),
      legend.position = "bottom",
      legend.title = element_blank()
    ) +
    lemon::coord_capped_cart(bottom = "both", left = "both", ylim = ylims)
}
