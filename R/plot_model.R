#' Coefficient Plot for One or Several Regression Models
#'
#' Draws a coefficient plot (point estimates with nested confidence intervals)
#' for one or more models, or for a pre-computed data frame of coefficients.
#' Several models can be compared either within one panel (`group_by = "color"`)
#' or as separate panels combined with \pkg{patchwork}
#' (`group_by = "facet_col"` or `"facet_row"`).
#'
#' @param ... Either one or more model objects of class `clm`, `clmm`, `lm`, `lmerMod` or `mipo`, or a
#'   single data frame. A data frame must contain the columns `term`,
#'   `estimate`, `conf.low`, `conf.high` and `ci` (confidence level as a label,
#'   e.g. `"95,0%"`), and optionally `group` to compare several models. Models
#'   and data frames cannot be mixed.
#' @param group_by How multiple models are compared: `"color"` (one panel,
#'   models distinguished by colour and shape), `"facet_col"` (panels side by
#'   side) or `"facet_row"` (panels stacked). Ignored for a single model.
#' @param group_names Character vector with one name per model, used in the
#'   legend or panel titles. Defaults to `"Model 1"`, `"Model 2"`, ... Only
#'   used when models are supplied.
#' @param fit Logical. If `TRUE`, model fit statistics (see [get_fit()]) are
#'   added as a text box. Only used when models are supplied. For a data frame,
#'   a character string with the text to show can be given instead.
#' @param fit_args Named list of further arguments passed to [get_fit()], e.g.
#'   `list(statistics = c("AIC" = "AIC", "R2" = "R<sup>2</sup>"), label_ob = "Cases")`.
#' @param fit_boxargs Named list of arguments for
#'   [ggtext::element_textbox_simple()] that modify the fit text box. Only the
#'   supplied arguments are changed; all others keep their defaults (e.g.
#'   `fill = "white"`, `size = grid::unit(11, "pt")`,
#'   `maxwidth = grid::unit(5, "cm")`, `r = grid::unit(3, "pt")`). The default
#'   `box.color` is `stripbackground_color` for a single model and the model
#'   colour for several models. Example:
#'   `list(fill = "grey95", box.color = "black", size = grid::unit(9, "pt"))`.
#' @param conf.level Numeric vector of confidence levels passed to
#'   [wrap_tidy()]. Ideally of length 3, matching `range_alpha` and
#'   `range_linewidth`.
#' @param include_intercept Logical. If `TRUE`, the intercept is shown in the
#'   plot along with the other coefficients; if `FALSE` (default), it is
#'   dropped. Only used when models are supplied.
#' @param ci_color Interval colour. For several models with
#'   `group_by = "color"` a vector with one colour per model; if its length
#'   does not match the number of models, the `"Set2"` palette is used. For
#'   `group_by = "facet_*"` only the first colour is used (for all panels).
#' @param point_shape Point shape(s). For several models with
#'   `group_by = "color"` one shape per model (otherwise a default set of
#'   shapes is used); for `group_by = "facet_*"` only the first shape is used.
#' @param point_color Fill and outline colour of the point estimates.
#' @param point_size Size of the point estimates.
#' @param range_alpha,range_linewidth Length-2 numeric vectors giving the
#'   range of alpha and line width across confidence levels.
#' @param title,subtitle Plot title and subtitle.
#' @param legend_title Title of the alpha and line width legend.
#' @param legend_labels Character vector with the legend labels of the
#'   confidence levels. Defaults to the formatted confidence levels
#'   (see `as_percent`).
#' @param guide_legend Currently not used.
#' @param labels Optional data frame with the columns `term` and `label`
#'   (display names), and optionally `facet_group` to split the terms into
#'   facets. Row order determines the order of the terms from top to bottom.
#'   Terms not listed in `labels` are dropped from the plot. To insert an
#'   empty line between coefficients, add a row with a placeholder `term`
#'   (any value that is not a model term, e.g. `"empty1"`) and `label = NA`
#'   (or `""`). Any number of such rows is possible; each produces one blank
#'   line at its position. With `facet_group`, give blank rows the
#'   `facet_group` of the block they belong to.
#' @param xlab,ylab Axis labels.
#' @param as_percent Function used to format the confidence levels (e.g.
#'   `0.95`) as labels shown in the legend. Defaults to
#'   [scales::label_percent()] with English number formatting. Only used when
#'   models are supplied.
#' @param scale_x_limits Numeric vector of length 2 with the x-axis limits, or
#'   `NULL` for automatic limits.
#' @param scale_x_breaks Numeric vector of x-axis breaks, or `NULL` for the default.
#' @param scale_x_labels Labels for the x-axis breaks (a vector or function
#'   as accepted by [ggplot2::scale_x_continuous()]), or `NULL` for the default.
#' @param width Dodge width used to separate models within one panel.
#' @param facet_scales,facet_space Passed to [ggforce::facet_col()] when
#'   `labels` contains `facet_group`.
#' @param patchwork_color Colour of the panel title boxes
#'   (`group_by = "facet_*"`) and of the fit text box.
#' @param stripbackground_color Background colour of the facet strips and
#'   default border colour of the fit text box for a single model.
#' @param font_family Font family used for all text in the plot.
#' @param theme_args Named list of additional arguments passed to
#'   [ggplot2::theme()], applied last so they override the defaults.
#'
#' @return A \pkg{ggplot2} or \pkg{patchwork} object.
#' @examples
#' \dontrun{
#' m1 <- lm(mpg ~ wt + hp, data = mtcars)
#' m2 <- lm(mpg ~ wt + hp + qsec, data = mtcars)
#'
#' plot_model(m1)
#' plot_model(m1, m2, group_names = c("Basis", "Erweitert"))
#' plot_model(m1, m2, group_by = "facet_row")
#'
#' labels <- data.frame(term = c("wt", "hp"),
#'                      label = c("Gewicht", "PS"))
#' plot_model(m1, labels = labels, conf.level = c(0.9, 0.95, 0.99))
#'
#' # Empty lines between coefficients: placeholder terms with missing labels
#' labels <- data.frame(term = c("wt", "empty1", "hp", "empty2", "qsec"),
#'                      label = c("Gewicht", NA, "PS", NA, "Beschleunigung"))
#' plot_model(m2, labels = labels)
#' }
#' @export
plot_model <- function(...,
                        group_by = c("color", "facet_col", "facet_row"),
                        group_names = NULL,
                        include_intercept = FALSE,
                        fit = FALSE,
                        fit_args = list(),
                        fit_boxargs = list(),
                        conf.level = c(0.95, 0.99, 0.999),
                        ci_color = "#5a2a83",
                        point_shape = 16,
                        point_color = "white",
                        point_size = 1.5,
                        range_alpha = c(0.8, 0.2),
                        range_linewidth = c(1, 0.4),
                        title = NULL,
                        subtitle = NULL,
                        legend_title = NULL,
                        legend_labels = NULL,
                        guide_legend = NULL,
                        labels = NULL,
                        xlab = "Regression coefficients",
                        ylab = NULL,
                        as_percent = scales::label_percent(accuracy = 0.1,
                                                big.mark = ",",
                                                decimal.mark = "."),
                        scale_x_limits = NULL,
                        scale_x_breaks = NULL,
                        scale_x_labels = NULL,
                        width = 0.8,
                        facet_scales = "free_y",
                        facet_space = "free",
                        patchwork_color = "#b493d1",
                        stripbackground_color = "#d9cbe6",
                        font_family = "Arial",
                        theme_args = list()) {

  group_by <- match.arg(group_by)
  models <- list(...)

  if (!is.list(fit_boxargs) || (length(fit_boxargs) > 0 && is.null(names(fit_boxargs)))) {

    stop("'fit_boxargs' must be a named list.", call. = FALSE)

  }

  fit_box <- function(box_color) {

    defaults <- list(halign = 0,
                     hjust = 0,
                     margin = margin(0, 0, 0, 0),
                     padding = margin(5, 5, 5, 5),
                     lineheight = 1.35,
                     linetype = 1,
                     linewidth = 1.35,
                     size = grid::unit(11, "pt"),
                     maxwidth = grid::unit(5, "cm"),
                     box.color = box_color,
                     fill = "white",
                     r = grid::unit(3, "pt"))

    do.call(ggtext::element_textbox_simple,
            utils::modifyList(defaults, fit_boxargs))

  }

  is_df <- purrr::map_lgl(models, \(model) is.data.frame(model) && !inherits(model, "mipo"))
  is_model <- purrr::map_lgl(models, inherits, c("clm", "clmm", "lm", "lmerMod", "mipo"))

  if (length(models) == 0 || !all(is_df | is_model)) {

    stop("All arguments passed to '...' must be of class `clm`, `clmm`, 'lm', 'lmerMod', 'mipo' or 'data.frame'.", call. = FALSE)

  }

  if (any(is_df) && (!all(is_df) || length(models) > 1)) {

    stop("Pass either a single data frame or one or more models in '...', not a mix.", call. = FALSE)

  }

  if (!is.null(labels) && !all(c("term", "label") %in% names(labels))) {

    stop("'labels' must be a data frame containing the columns 'term' and 'label'.", call. = FALSE)

  }

  if (all(is_df)) {

    is_df_columns <-
      purrr::map_lgl(models,
                     \(data) {

                       all(c("term", "estimate", "conf.low", "conf.high", "ci") %in% colnames(data))

                     })

    if (!all(is_df_columns)) {

      stop("all data frames must contain the columns 'term', 'estimate', 'conf.low', 'conf.high' and 'ci'", call. = FALSE)

    }

    data <- models[[1]]

    if (!"group" %in% names(data)) data$group <- "Model 1"

    data$group <- factor(data$group, levels = unique(data$group))

    fit_list <-
      if (is.character(fit)) {
        rep_len(list(fit), nlevels(data$group))
      } else {
        rep_len(list(NULL), nlevels(data$group))
      }

  } else {

    if (is.null(group_names)) {

      group_names <- paste("Model", seq_along(models))

    } else if (length(group_names) != length(models)) {

      stop("Length of 'group_names' must match the number of arguments in '...'.", call. = FALSE)

    }

    if (!is.null(labels)) {

      labels_id <-
        labels |>
        dplyr::mutate(id = dplyr::row_number())

    }

    data <-
      purrr::map(models,
                 \(model) {

                   data <-
                     wrap_tidy(model = model,
                               conf.level = conf.level,
                               include_intercept = include_intercept)

                   if (!is.null(labels)) {

                     data <-
                       data |>
                       dplyr::right_join(labels_id, by = "term") |>
                       dplyr::arrange(dplyr::desc(id)) |>
                       dplyr::mutate(label = dplyr::if_else(is.na(label) | label == "",
                                                            strrep("\u200B", cumsum(is.na(label) | label == "")),
                                                            label),
                                     term = factor(term,
                                                   levels = term,
                                                   labels = label)) |>
                       dplyr::select(-label)


                     if ("facet_group" %in% names(labels)) {

                       data <-
                         data |>
                         dplyr::mutate(facet_group = factor(facet_group,
                                                            rev(unique(facet_group))))

                     }

                 }

                   data |>
                     tidyr::pivot_longer(cols = dplyr::starts_with("conf"),
                                         names_to = "confint") |>
                     tidyr::separate_wider_delim(confint,
                                                 delim = "_",
                                                 names = c("boundary", "ci")) |>
                     tidyr::pivot_wider(names_from = boundary,
                                        values_from = value) |>
                     dplyr::mutate(ci = as_percent(as.numeric(ci)))

                 }) |>
      setNames(group_names) |>
      purrr::list_rbind(names_to = "group") |>
      dplyr::mutate(group = factor(group, levels = group_names))

    fit_list <-
      if (isTRUE(fit)) {

        purrr::map(models, \(model) do.call(get_fit, c(list(model), fit_args)))

      } else {

        rep_len(list(NULL), length(models))

      }

  }

  n_groups <- nlevels(data$group)
  if (is.null(legend_labels)) legend_labels <- unique(data$ci)
  has_fit <- !all(purrr::map_lgl(fit_list, is.null))
  facet_by_group <- !is.null(labels) && "facet_group" %in% names(labels)
  fit_text <- NULL
  group <- expr(group)

  if (n_groups > 1) {

    if (group_by == "color") {

      if (length(ci_color) != n_groups) {

        ci_color <- unname(palette.colors(n = n_groups, palette = "Set2"))

      }

      if (length(point_shape) != n_groups) {

        point_shape <- rep_len(c(16, 17, 15, 18, 19, 8, 4), n_groups)

      }

      geom_plot <- list(
        geom_linerange(
          aes(xmax = conf.high,
              xmin = conf.low,
              alpha = ci,
              linewidth = ci,
              group = !!group,
              color = !!group,
              y = term),
          key_glyph = "path",
          position = position_dodge(width = width),
          na.rm = FALSE),
        geom_point(aes(y = term,
                       x = estimate,
                       group = !!group,
                       shape = !!group),
                   position = position_dodge(width = width),
                   size = point_size,
                   fill = point_color,
                   color = point_color),
        scale_color_manual("",
                           labels = legend_labels,
                           values = ci_color,
                           na.translate = FALSE,
                           guide = guide_legend),
        scale_shape_manual("",
                           values = point_shape,
                           na.translate = FALSE,
                           guide = guide_legend)
      )

    } else {

      data_split <- dplyr::group_split(data, !!group)
      names(data_split) <- levels(data$group)

      proportion <- purrr::map_dbl(data_split, nrow)

      # One single-group plot per panel
      shared_args <-
        list(labels = labels,
             ci_color = ci_color[1],
             point_shape = point_shape[1],
             point_color = point_color,
             point_size = point_size,
             range_alpha = range_alpha,
             range_linewidth = range_linewidth,
             legend_title = legend_title,
             legend_labels = legend_labels,
             guide_legend = guide_legend,
             xlab = xlab,
             ylab = ylab,
             scale_x_limits = scale_x_limits,
             scale_x_breaks = scale_x_breaks,
             width = width,
             facet_scales = facet_scales,
             facet_space = facet_space,
             patchwork_color = patchwork_color,
             stripbackground_color = stripbackground_color,
             font_family = font_family,
             fit_boxargs = fit_boxargs,
             theme_args = theme_args)

      p_wrap <-
        purrr::pmap(list(data = data_split,
                         group_name = names(data_split),
                         fit = fit_list),
                    \(data, group_name, fit) {

                      do.call(plot_model,
                              c(list(data),
                                shared_args,
                                list(title = group_name, fit = fit))) +
                        theme(plot.title.position = "panel",
                              plot.title = ggtext::element_textbox_simple(
                                size = 16,
                                lineheight = 1,
                                hjust = 0,
                                fill = patchwork_color,
                                padding = margin(5, 5, 5, 5),
                                margin = margin(0, 0, 10, 0)))

                    })

      if (group_by == "facet_row") {

        p_wrap[-n_groups] <-
          purrr::map(p_wrap[-n_groups],
                     \(x) x +
                       theme(axis.title.x = element_blank(),
                             axis.text.x.bottom = element_blank(),
                             axis.ticks.x.bottom = element_blank(),
                             axis.line.x.bottom = element_line(color = "transparent")))

      }

      p_wrap <-
        patchwork::wrap_plots(p_wrap,
                              ncol = if (group_by == "facet_row") 1 else n_groups,
                              nrow = if (group_by == "facet_col") 1 else n_groups,
                              heights = proportion / sum(proportion),
                              guides = "collect") +
        patchwork::plot_annotation(
          title = title,
          subtitle = subtitle,
          theme = theme(plot.title.position = "plot",
                        plot.title = element_text(size = 18, face = "bold"),
                        plot.subtitle = element_text(size = 16,
                                                     margin = margin(0, 0, 20, 0)))) &
        theme(legend.position = "bottom")

      return(p_wrap)

    }

  } else {

    fit_text <- fit_list[[1]]

    geom_plot <- list(
      geom_linerange(
        aes(xmax = conf.high,
            xmin = conf.low,
            alpha = ci,
            linewidth = ci,
            y = term),
        color = ci_color[1],
        key_glyph = "path",
        na.rm = FALSE),
      geom_point(aes(y = term,
                     x = estimate),
                 fill = point_color,
                 size = point_size,
                 shape = point_shape[1],
                 color = point_color)
    )

  }

  p <-
    ggplot(data) +
    geom_vline(xintercept = 0,
               color = "darkred",
               linetype = "dashed") +
    geom_plot +
    ggthemes::theme_tufte() +
    xlab(xlab) +
    ylab(ylab) +
    labs(title = title,
         subtitle = subtitle,
         caption = fit_text) +
    scale_alpha_discrete(legend_title,
                         labels = legend_labels,
                         range = range_alpha,
                         na.translate = FALSE,
                         guide = guide_legend) +
    scale_linewidth_discrete(legend_title,
                             labels = legend_labels,
                             range = range_linewidth,
                             na.translate = FALSE,
                             guide = guide_legend) +
    scale_x_continuous(limits = scale_x_limits,
                       breaks = if (is.null(scale_x_breaks)) ggplot2::waiver() else scale_x_breaks,
                       labels = if (is.null(scale_x_labels)) ggplot2::waiver() else scale_x_labels) +
    theme(text = element_text(family = font_family),
          axis.ticks.y = element_blank(),
          axis.text.x.bottom = ggtext::element_markdown(color = "black"),
          axis.text.y.left = ggtext::element_markdown(color = "black"),
          axis.line = element_line(),
          axis.line.y.left = element_blank(),
          plot.title = element_text(size = 18, face = "bold"),
          plot.subtitle = element_text(size = 16),
          plot.title.position = "plot",
          plot.margin = margin(0, 0, 0, 0),
          legend.position = "bottom",
          panel.border = element_blank(),
          panel.grid.major.x = element_line(linewidth = 0.1, color = "gray90"),
          panel.grid.major.y = element_blank(),
          strip.text = element_text(size = 12,
                                    hjust = 0,
                                    color = "grey10"),
          strip.background = element_rect(fill = stripbackground_color,
                                          colour = "transparent"),
          plot.caption.position = "plot",
          plot.caption = fit_box(stripbackground_color)) +
    do.call(theme, theme_args) +
    lemon::coord_capped_cart(bottom = "both")

  if (facet_by_group) {

    p <- p +
      ggforce::facet_col("facet_group",
                         space = facet_space,
                         scales = facet_scales,
                         drop = TRUE)

  }

  if (n_groups > 1 && has_fit) {

    fit_p <-
      patchwork::wrap_plots(
        purrr::map2(fit_list,
                    ci_color,
                    \(fit, color) {

                      ggplot() +
                        labs(caption = fit) +
                        theme_void() +
                        theme(plot.caption = fit_box(color),
                              plot.margin = margin(0, 0, 0, 0))

                    }),
        ncol = n_groups * 2)

    p <- patchwork::wrap_plots(list(p, fit_p),
                               ncol = 1,
                               nrow = 2,
                               heights = c(20, 1))

  }

  p

}
