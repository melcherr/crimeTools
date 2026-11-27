m1 <- lm(mpg ~ wt + hp, data = mtcars)
m2 <- lm(mpg ~ wt + hp + qsec, data = mtcars)
cl <- c(0.9, 0.95, 0.99)

labs_df <- data.frame(term = c("wt", "hp"),
                      label = c("Weight", "Power"))

coef_df <- data.frame(term = c("a", "b"),
                      estimate = c(0.5, -0.2),
                      conf.low = c(0.1, -0.6),
                      conf.high = c(0.9, 0.2),
                      ci = "95,0%")

quiet <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("single lm model returns a ggplot", {
  p <- quiet(plot_model(m1, conf.level = cl, guide_legend = guide_legend(order = 1,
                                                                          ncol = 1,
                                                                          nrow = 3)))
  expect_s3_class(p, "ggplot")
  expect_setequal(as.character(p$data$term), c("wt", "hp"))
  expect_equal(nlevels(p$data$group), 1)
})

test_that("single lmerMod model returns a ggplot", {
  skip_if_not_installed("lme4")
  lmm <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  p <- quiet(plot_model(lmm, conf.level = cl))
  expect_s3_class(p, "ggplot")
  expect_equal(as.character(unique(p$data$term)), "Days")
})

test_that("intercept is dropped by default and kept on request", {
  p <- quiet(plot_model(m1, conf.level = cl))
  expect_false("(Intercept)" %in% p$data$term)

  p_int <- quiet(plot_model(m1, conf.level = cl, include_intercept = TRUE))
  expect_true("(Intercept)" %in% p_int$data$term)
})

test_that("each confidence level yields one row per term", {
  p <- quiet(plot_model(m1, conf.level = cl))
  expect_equal(nrow(p$data), 2 * length(cl))
  expect_setequal(p$data$ci, c("90,0%", "95,0%", "99,0%"))
})

test_that("labels rename and order terms", {
  p <- quiet(plot_model(m1, labels = labs_df, conf.level = cl))
  expect_setequal(levels(p$data$term), c("Weight", "Power"))
  # First label is plotted at the top, i.e. last factor level
  expect_equal(levels(p$data$term)[nlevels(p$data$term)], "Weight")
})

test_that("facet_group in labels adds facets", {
  lab_f <- cbind(labs_df, facet_group = c("A", "B"))
  p <- quiet(plot_model(m1, labels = lab_f, conf.level = cl))
  expect_s3_class(p$facet, "FacetCol")
})

test_that("several models are combined with group_by = 'color'", {
  p <- quiet(plot_model(m1, m2, group_names = c("Small", "Large"),
                         conf.level = cl))
  expect_s3_class(p, "ggplot")
  expect_equal(levels(p$data$group), c("Small", "Large"))
})

test_that("group_by facet options return patchwork objects", {
  p_col <- quiet(plot_model(m1, m2, group_by = "facet_col", conf.level = cl))
  p_row <- quiet(plot_model(m1, m2, group_by = "facet_row", conf.level = cl))
  expect_s3_class(p_col, "patchwork")
  expect_s3_class(p_row, "patchwork")
})

test_that("fit = TRUE adds fit statistics", {
  p <- quiet(plot_model(m1, fit = TRUE, conf.level = cl))
  expect_match(p$labels$caption, "AIC")

  p_args <- quiet(plot_model(m1, fit = TRUE, conf.level = cl,
                              fit_args = list(label_ob = "Cases")))
  expect_match(p_args$labels$caption, "Cases")
})

test_that("a data frame is accepted as input", {
  p <- quiet(plot_model(coef_df))
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 2)
})

test_that("invalid input raises informative errors", {
  expect_error(plot_model(), "must be of class")
  expect_error(plot_model("a"), "must be of class")
  expect_error(plot_model(m1, coef_df), "not a mix")
  expect_error(plot_model(coef_df, coef_df), "not a mix")
  expect_error(plot_model(mtcars), "must contain the columns")
  expect_error(plot_model(m1, labels = list(term = "wt")), "'labels'")
  expect_error(plot_model(m1, m2, group_names = "only one"), "group_names")
  expect_error(plot_model(m1, group_by = "nonsense"))
})

test_that("theme_args override defaults", {
  p <- quiet(plot_model(m1, conf.level = cl,
                         theme_args = list(legend.position = "top")))
  expect_equal(p$theme$legend.position, "top")
})
