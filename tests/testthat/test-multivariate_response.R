skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")
skip_if_not_installed("lme4")

test_that("multivariate response", {
  data(cbpp, package = "lme4")
  gm1 <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = "binomial"
  )

  out <- estimate_expectation(gm1, by = "period", include_random = TRUE)
  expect_identical(dim(out), c(4L, 6L))

  out <- estimate_expectation(gm1, include_random = TRUE)
  expect_identical(dim(out), c(56L, 6L))

  # marginaleffects >= 1.0.0 returns standard errors for multivariate lm
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  fm1 <- lm(cbind(mpg, wt) ~ cyl + disp, data = mtcars)
  out <- estimate_expectation(fm1)
  expect_identical(dim(out), c(64L, 8L))
  expect_identical(
    colnames(out),
    c("Row", "Response", "cyl", "disp", "Predicted", "SE", "CI_low", "CI_high")
  )
  expect_equal(
    out$Predicted[out$Response == "mpg"],
    unname(stats::predict(fm1)[, "mpg"]),
    tolerance = 1e-4
  )

  out <- estimate_expectation(fm1, by = "cyl")
  expect_identical(dim(out), c(6L, 8L))
})
