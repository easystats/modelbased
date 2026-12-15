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

  # insight >= 1.7.0.10 returns standard errors and intervals for multivariate lm
  # (easystats/insight#1322)
  skip_if_not_installed("insight", minimum_version = "1.7.0.10")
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

test_that("estimate_means, multivariate lm", {
  skip_if_not_installed("marginaleffects")
  fm1 <- lm(cbind(mpg, wt) ~ cyl + disp, data = mtcars)
  out <- estimate_means(fm1, by = "cyl")
  expect_identical(nrow(out), 6L)
  expect_true(all(c("cyl", "Response", "Mean", "SE", "CI_low", "CI_high") %in% colnames(out)))

  # means are the predictions at the average of disp
  nd <- data.frame(cyl = out$cyl[out$Response == "mpg"], disp = mean(mtcars$disp))
  ref <- stats::predict(fm1, newdata = nd)
  expect_equal(out$Mean[out$Response == "mpg"], unname(ref[, "mpg"]), tolerance = 1e-6)
  expect_equal(out$Mean[out$Response == "wt"], unname(ref[, "wt"]), tolerance = 1e-6)

  # standard errors are the Wald standard errors of each response
  X <- stats::model.matrix(~ cyl + disp, data = nd)
  V <- stats::vcov(fm1)
  for (resp in c("mpg", "wt")) {
    idx <- startsWith(rownames(V), paste0(resp, ":"))
    se <- sqrt(diag(X %*% V[idx, idx] %*% t(X)))
    expect_equal(out$SE[out$Response == resp], unname(se), tolerance = 1e-5)
  }
})
