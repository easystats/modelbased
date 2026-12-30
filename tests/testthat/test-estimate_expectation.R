skip_if_not_installed("insight")

test_that("estimate_expectation", {
  skip_if_not_installed("lme4")
  model <- lme4::lmer(mpg ~ wt + factor(am) + (1 | cyl), data = mtcars)
  estim <- estimate_expectation(model)
  expect_identical(dim(estim), c(32L, 8L))
  expect_named(
    estim,
    c("wt", "am", "cyl", "Predicted", "SE", "CI_low", "CI_high", "Residuals")
  )

  m <- lm(mpg ~ 1, data = mtcars)
  estim <- estimate_expectation(m)
  expect_identical(dim(estim), c(32L, 5L))
  expect_named(estim, c("Predicted", "SE", "CI_low", "CI_high", "Residuals"))

  m <- lm(mpg ~ am, data = mtcars)
  estim <- estimate_expectation(m)
  expect_identical(dim(estim), c(32L, 6L))
  expect_named(estim, c("am", "Predicted", "SE", "CI_low", "CI_high", "Residuals"))
})


test_that("estimate_expectation - data-grid", {
  skip_if_not_installed("lme4")
  model <- lme4::lmer(mpg ~ wt + factor(am) + (1 | cyl), data = mtcars)
  estim <- estimate_expectation(model, data = "grid")
  expect_identical(dim(estim), c(12L, 7L))
  expect_named(estim, c("wt", "am", "cyl", "Predicted", "SE", "CI_low", "CI_high"))

  m <- lm(mpg ~ 1, data = mtcars)
  estim <- estimate_expectation(m, data = "grid")
  expect_identical(dim(estim), c(10L, 5L))
  expect_named(estim, c("Predicted", "SE", "CI_low", "CI_high", "Residuals"))

  m <- lm(mpg ~ cyl, data = mtcars)
  estim <- estimate_expectation(m, data = "grid")
  expect_identical(dim(estim), c(3L, 5L))
  expect_named(estim, c("cyl", "Predicted", "SE", "CI_low", "CI_high"))
  estim2 <- estimate_expectation(m, by = "cyl")
  expect_equal(estim$cyl, estim2$cyl, tolerance = 1e-4)
  expect_equal(estim$Predicted, estim2$Predicted, tolerance = 1e-4)

  m <- lm(mpg ~ factor(cyl), data = mtcars)
  estim <- estimate_expectation(m, data = "grid")
  expect_identical(dim(estim), c(3L, 5L))
  expect_named(estim, c("cyl", "Predicted", "SE", "CI_low", "CI_high"))
})


test_that("estimate_expectation - error", {
  m <- lm(mpg ~ cyl, data = mtcars)
  expect_error(estimate_expectation(m, data = mtcars, by = "cyl"), regex = "You can only")
})


test_that("estimate_relation and estimate specific", {
  skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")
  data(efc, package = "modelbased")
  efc <- datawizard::to_factor(efc, c("c161sex", "c172code", "e16sex", "e42dep"))
  fit <- lm(neg_c_7 ~ c12hour + barthtot + c161sex + e42dep + c172code, data = efc)
  out1 <- estimate_means(
    fit,
    "e42dep",
    estimate = "specific",
    backend = "marginaleffects"
  )
  out2 <- estimate_relation(fit, by = "e42dep")
  expect_equal(out1$Mean, out2$Predicted, tolerance = 1e-4)
})

test_that("estimate_expectation - random fields of sdmTMB models", {
  skip_on_cran()
  skip_if_not_installed("sdmTMB")
  data(pcod_2011, package = "sdmTMB")
  m <- sdmTMB::sdmTMB(
    present ~ depth_scaled,
    data = pcod_2011,
    mesh = sdmTMB::make_mesh(pcod_2011, c("X", "Y"), cutoff = 30),
    family = binomial()
  )
  nd <- pcod_2011[1:5, ]
  out <- estimate_expectation(m, data = nd, include_random = TRUE)
  expect_equal(
    out$Predicted,
    predict(m, newdata = nd, type = "response")$est,
    tolerance = 1e-6
  )
  out <- estimate_expectation(m, include_random = TRUE)
  expect_equal(out$Predicted, predict(m, type = "response")$est, tolerance = 1e-6)
  # without random fields
  out <- estimate_expectation(m, data = nd)
  expect_equal(
    out$Predicted,
    predict(m, newdata = nd, type = "response", re_form = NA)$est,
    tolerance = 1e-6
  )
})
