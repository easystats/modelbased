skip_on_cran()
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")
skip_on_os("mac")

test_that("estimate_slopes, bootstrapped", {
  data(iris)
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)

  expect_error(
    estimate_slopes(model, slope = "Petal.Length", iterations = 50),
    regex = "If bootstrapping",
    fixed = TRUE
  )
  expect_error(
    estimate_slopes(model, slope = "Petal.Length", method = "abc", iterations = 50),
    regex = "Invalid option",
    fixed = TRUE
  )

  set.seed(123)
  slopes <- estimate_slopes(
    model,
    slope = "Petal.Length",
    iterations = 50,
    method = "boot"
  )
  expect_equal(slopes$Coefficient, 0.33218, tolerance = 1e-3)

  set.seed(123)
  slopes <- estimate_slopes(
    model,
    slope = "Petal.Length",
    by = "Species",
    iterations = 50,
    method = "boot"
  )
  expect_equal(slopes$Coefficient, c(0.38787, 0.37431, 0.23435), tolerance = 1e-3)
})


test_that("estimate_means, bootstrapped", {
  data(iris)
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)

  expect_error(
    estimate_means(model, "Species", iterations = 50),
    regex = "If bootstrapping",
    fixed = TRUE
  )
  expect_error(
    estimate_means(model, "Species", method = "abc", iterations = 50),
    regex = "Invalid option",
    fixed = TRUE
  )

  set.seed(123)
  means <- estimate_means(model, "Species", iterations = 50, method = "boot")
  expect_equal(means$Coefficient, c(4.31856, 2.5821, 2.55358), tolerance = 1e-3)
})


test_that("estimate_means, bootstrapped, conf_type", {
  data(iris)
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)

  set.seed(123)
  means <- estimate_means(model, "Species", iterations = 50, method = "boot")
  expect_equal(means$CI_low, c(3.009, 2.4629, 2.14355), tolerance = 1e-3)

  set.seed(123)
  means <- estimate_means(
    model,
    "Species",
    iterations = 50,
    method = "boot",
    conf_type = "norm"
  )
  expect_equal(means$CI_low, c(3.04674, 2.47268, 2.23722), tolerance = 1e-3)
})
