skip_on_cran()
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")
skip_on_os("mac")

test_that("estimate_slopes, bootstrapped", {
  data(iris)
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)

  expect_error(
    estimate_slopes(model, slope = "Petal.Length", iterations = 20),
    regex = "If bootstrapping",
    fixed = TRUE
  )
  expect_error(
    estimate_slopes(model, slope = "Petal.Length", method = "abc", iterations = 20),
    regex = "Invalid option",
    fixed = TRUE
  )

  set.seed(123)
  slopes <- estimate_slopes(
    model,
    slope = "Petal.Length",
    iterations = 20,
    method = "boot"
  )
  expect_equal(slopes$Coefficient, 0.33218, tolerance = 1e-3)

  set.seed(123)
  slopes <- estimate_slopes(
    model,
    slope = "Petal.Length",
    by = "Species",
    iterations = 20,
    method = "boot"
  )
  expect_equal(slopes$Coefficient, c(0.38787, 0.37431, 0.23435), tolerance = 1e-3)
})


test_that("estimate_means, bootstrapped", {
  data(iris)
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)

  expect_error(
    estimate_means(model, "Species", iterations = 20),
    regex = "If bootstrapping",
    fixed = TRUE
  )
  expect_error(
    estimate_means(model, "Species", method = "abc", iterations = 20),
    regex = "Invalid option",
    fixed = TRUE
  )

  set.seed(123)
  means <- estimate_means(model, "Species", iterations = 20, method = "boot")
  expect_equal(means$Coefficient, c(4.31856, 2.5821, 2.55358), tolerance = 1e-3)
})


test_that("estimate_means, bootstrapped, conf_type", {
  data(iris)
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)

  set.seed(123)
  means <- estimate_means(model, "Species", iterations = 20, method = "boot")
  expect_equal(means$CI_low, c(3.20721, 2.47502, 2.24528), tolerance = 1e-3)

  set.seed(123)
  means <- estimate_means(
    model,
    "Species",
    iterations = 20,
    method = "boot",
    conf_type = "norm"
  )
  expect_equal(means$CI_low, c(3.32482, 2.46022, 2.25769), tolerance = 1e-3)

  expect_error(estimate_means(
    model,
    "Species",
    iterations = 20,
    method = "boot",
    conf_type = "noarm"
  ))
})


test_that("estimate_contrasts, bootstrapped", {
  data(iris)
  model <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)

  set.seed(123)
  emm <- estimate_contrasts(
    model,
    "Species",
    iterations = 20,
    method = "boot",
    estimate = "average"
  )
  expect_equal(emm$Coefficient, c(-0.658, -0.454, 0.204), tolerance = 1e-3)

  set.seed(123)
  out <- marginaleffects::avg_predictions(
    model,
    by = "Species",
    hypothesis = difference ~ pairwise
  )
  out <- marginaleffects::inferences(out, method = "boot", R = 20)
  expect_equal(out$estimate, emm$Coefficient, tolerance = 1e-4)
})


test_that("estimate_contrasts, context-effects, bootstrapped", {
  skip_if(getRversion() < "4.5.0")
  data(penguins, package = "datasets")
  d <- datawizard::demean(penguins, "bill_len", by = "species")
  m <- lm(bill_dep ~ bill_len_between + bill_len_within, data = d)

  set.seed(123)
  out <- estimate_contrasts(
    m,
    c("bill_len_between", "bill_len_within"),
    iterations = 20,
    method = "boot"
  )
  expect_equal(out$Coefficient, -0.40253, tolerance = 1e-3)
})
