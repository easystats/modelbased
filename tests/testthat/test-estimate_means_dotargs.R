skip_on_cran()
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")

test_that("estimate_means() - estimate = average", {
  data(mtcars)
  set.seed(123)
  mtcars$weight <- abs(rnorm(nrow(mtcars), 1, 0.3))
  mtcars$cyl <- as.factor(mtcars$cyl)
  m <- lm(mpg ~ wt + cyl + vs, data = mtcars, weights = weight)

  expect_warning(
    estimate_means(m, "cyl", weights = "weight"),
    regex = "Using weights is not possible"
  )

  out1 <- estimate_means(m, "cyl", weights = "weight", estimate = "average")
  out2 <- marginaleffects::avg_predictions(m, by = "cyl", wts = "weight")
  expect_equal(out1$Mean, out2$estimate, tolerance = 1e-4)
  out1 <- estimate_means(m, "cyl", estimate = "average")
  out2 <- marginaleffects::avg_predictions(m, by = "cyl")
  expect_equal(out1$Mean, out2$estimate, tolerance = 1e-4)
})


test_that("estimate_means() - estimate = population", {
  data(mtcars)
  set.seed(123)
  mtcars$weight <- abs(rnorm(nrow(mtcars), 1, 0.3))
  mtcars$cyl <- as.factor(mtcars$cyl)
  m <- lm(mpg ~ wt + cyl + vs, data = mtcars, weights = weight)
  out1 <- estimate_means(m, "cyl", weights = "weight", estimate = "population")
  out2 <- marginaleffects::avg_predictions(m, variables = "cyl", wts = "weight")
  expect_equal(out1$Mean, out2$estimate, tolerance = 1e-4)
  out1 <- estimate_means(m, "cyl", estimate = "population")
  out2 <- marginaleffects::avg_predictions(m, variables = "cyl")
  expect_equal(out1$Mean, out2$estimate, tolerance = 1e-4)
})


test_that("marginal means grid arguments follow the estimate mode", {
  grid <- data.frame(group = c("a", "b", "a"), value = c(1, 1, 2))
  grid_info <- list(at_specs = data.frame(varname = c("group", "value")))
  model <- lm(mpg ~ cyl, data = mtcars)
  original <- list(model = model, conf_level = 0.95)
  supplied <- data.frame(group = "supplied")

  for (estimate in c("specific", "typical")) {
    args <- .setup_marginalmeans_grid_args(
      original,
      model,
      estimate,
      grid,
      grid_info,
      list(),
      NULL
    )
    expect_identical(args$newdata, grid)
    expect_identical(args$by, c("group", "value"))

    args <- .setup_marginalmeans_grid_args(
      original,
      model,
      estimate,
      grid,
      grid_info,
      list(newdata = supplied),
      NULL
    )
    expect_false("newdata" %in% names(args))
  }

  args <- .setup_marginalmeans_grid_args(
    original,
    model,
    "average",
    grid,
    grid_info,
    list(),
    NULL
  )
  expect_false("newdata" %in% names(args))
  expect_identical(args$by, c("group", "value"))

  offset_model <- lm(mpg ~ cyl + offset(qsec), data = mtcars)
  args <- .setup_marginalmeans_grid_args(
    original,
    offset_model,
    "average",
    grid,
    grid_info,
    list(),
    5
  )
  expect_identical(args$variables, list(qsec = 5))

  args <- .setup_marginalmeans_grid_args(
    original,
    model,
    "population",
    grid,
    grid_info,
    list(newdata = supplied),
    NULL
  )
  expect_identical(args$variables, list(group = c("a", "b"), value = c(1, 2)))
  expect_false("by" %in% names(args))
  expect_false("newdata" %in% names(args))
  expect_error(
    .setup_marginalmeans_grid_args(
      original,
      model,
      "population",
      NULL,
      NULL,
      list(),
      NULL
    ),
    "Could not create data grid"
  )
})
