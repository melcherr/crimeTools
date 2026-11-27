m1 <- lm(mpg ~ wt + hp, data = mtcars)

test_that("get_fit handles lm models", {
  fit <- get_fit(m1)
  expect_type(fit, "character")
  expect_length(fit, 1)
  expect_match(fit, "**Observations** = 32", fixed = TRUE)
  expect_match(fit, "**R<sup>2</sup>** = ", fixed = TRUE)
  expect_no_match(fit, "Cluster")
})

test_that("get_fit handles lmerMod models", {
  skip_if_not_installed("lme4")
  lmm <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  fit <- get_fit(lmm)
  expect_match(fit, "**Cluster** = 18", fixed = TRUE)
  expect_match(fit, "**ICC** = ", fixed = TRUE)
})

test_that("get_fit handles clmm models and adds the ICC", {
  skip_if_not_installed("ordinal")
  d <- lme4::sleepstudy
  d$r <- cut(d$Reaction, 3, ordered_result = TRUE)
  cm <- ordinal::clmm(r ~ Days + (1 | Subject), data = d)
  fit <- suppressMessages(get_fit(cm))
  expect_match(fit, "**Cluster** = 18", fixed = TRUE)
  expect_match(fit, "**ICC** = ", fixed = TRUE)
})

test_that("statistics controls selection, labels and order", {
  fit <- get_fit(m1, statistics = c(R2 = "R2", AIC = "AIC"))
  entries <- strsplit(fit, "<br>", fixed = TRUE)[[1]]
  expect_length(entries, 3)
  expect_match(entries[2], "^\\*\\*R2\\*\\*")
  expect_match(entries[3], "^\\*\\*AIC\\*\\*")
})

test_that("numbers use a decimal comma", {
  fit <- get_fit(m1, statistics = c(AIC = "AIC"))
  expect_match(fit, "AIC\\*\\* = \\d+,\\d{2}$")
})

test_that("get_fit handles pooled lm results (mipo)", {
  skip_if_not_installed("mice")
  imp <- mice::mice(mice::nhanes, m = 3, printFlag = FALSE, seed = 5821)
  pooled <- mice::pool(with(imp, lm(chl ~ age + bmi)))
  fit <- get_fit(pooled, label_imp = "Imp")

  expect_match(fit, "**Observations** = 25", fixed = TRUE)
  expect_match(fit, "**Imp** = 3", fixed = TRUE)
  expect_match(fit, "**R<sup>2</sup>** = ", fixed = TRUE)
  expect_match(fit, "Adjustiert", fixed = TRUE)
  expect_no_match(fit, "AIC|BIC")

  r2 <- mice::pool.r.squared(pooled)[1, "est"]
  expect_match(fit, sub(".", ",", round(r2, 2), fixed = TRUE), fixed = TRUE)
})

test_that("mipo from mixed models reports only n and imputations", {
  skip_if_not_installed("mice")
  skip_if_not_installed("lme4")
  imp <- mice::mice(mice::nhanes, m = 3, printFlag = FALSE, seed = 5821)
  pooled <- mice::pool(with(imp, lme4::lmer(chl ~ bmi + (1 | age))))
  fit <- get_fit(pooled)
  expect_equal(fit, "**Observations** = 25<br>**Imputations** = 3")
})

test_that("unsupported classes raise an error", {
  expect_error(get_fit(mtcars), "must be of class")
})
