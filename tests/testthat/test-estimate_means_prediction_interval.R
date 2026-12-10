skip_on_cran()
skip_if_not_installed("marginaleffects")
skip_if_not_installed("emmeans")

test_that("estimate_means(predict = 'prediction') matches predict.lm()", {
  dat <- transform(mtcars, am = factor(am))
  m <- lm(mpg ~ am + wt, data = dat)
  ref <- predict(
    m,
    newdata = data.frame(am = factor(0:1), wt = mean(dat$wt)),
    interval = "prediction",
    level = 0.9
  )
  for (backend in c("marginaleffects", "emmeans")) {
    out <- estimate_means(m, "am", predict = "prediction", ci = 0.9, backend = backend)
    expect_equal(out$Mean, unname(ref[, "fit"]), tolerance = 1e-5)
    expect_equal(out$CI_low, unname(ref[, "lwr"]), tolerance = 1e-5)
    expect_equal(out$CI_high, unname(ref[, "upr"]), tolerance = 1e-5)
    se_mean <- estimate_means(m, "am", backend = backend)$SE
    expect_equal(out$SE, sqrt(se_mean^2 + sigma(m)^2), tolerance = 1e-5)
  }
  expect_match(
    paste(attr(out, "table_footer"), collapse = " "),
    "prediction intervals",
    fixed = TRUE
  )
})

test_that("estimate_means(predict = 'prediction') errors for other models", {
  m <- glm(am ~ wt, data = mtcars, family = binomial())
  expect_error(estimate_means(m, "wt", predict = "prediction"), "only available")
  m <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    estimate_means(m, "wt", predict = "prediction", estimate = "average"),
    "estimate"
  )
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Sepal.Length ~ Sepal.Width + (1 | Species), data = iris)
  expect_error(estimate_means(m, "Sepal.Width", predict = "prediction"), "only available")
})
