skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")

test_that("offset works", {
  skip_if_not_installed("MASS")
  set.seed(1)
  newdata <- data.frame(
    y = c(602, 38, 616, 256, 21, 723, 245, 176, 89, 1614, 31, 27, 313, 251, 345),
    x = as.factor(sample(letters[1:3], 15, replace = TRUE)),
    offset_1 = c(72, 50, 31, 30, 16, 25, 75, 16, 78, 40, 68, 25, 71, 52, 17)
  )

  m <- MASS::glm.nb(y ~ x, data = newdata)
  out1 <- estimate_means(m, "x")
  out2 <- estimate_means(m, "x", estimate = "average")
  expect_equal(out1$Mean, out2$Mean, tolerance = 1e-3)

  moff <- MASS::glm.nb(y ~ x + offset(log(offset_1)), data = newdata)
  expect_message(
    {
      out1 <- estimate_means(moff, "x")
    },
    regex = "which is set to"
  )
  expect_message(
    {
      out2 <- estimate_means(moff, "x", estimate = "average")
    },
    regex = "and you average"
  )
  expect_equal(out1$Mean, c(295.12035, 454.3339, 654.64225), tolerance = 1e-3)
  expect_equal(out2$Mean, c(295.78503, 360.70428, 760.80046), tolerance = 1e-3)

  expect_message(estimate_means(moff, "x"), regex = "We also found")

  expect_silent({
    out1 <- estimate_means(moff, "x", offset = 100)
  })
  expect_silent(estimate_means(
    moff,
    "x",
    estimate = "average",
    offset = 100,
    verbose = FALSE
  ))
  expect_message(
    {
      out2 <- estimate_means(moff, "x", estimate = "average", offset = 100)
    },
    regex = "Some confidence intervals"
  )
  expect_equal(out1$Mean, c(664.68547, 1023.27456, 1474.41949), tolerance = 1e-3)
  expect_equal(out2$Mean, c(664.68547, 1023.27456, 1474.41949), tolerance = 1e-3)

  # validate that offset works for estimate = "average"
  out1 <- marginaleffects::avg_predictions(
    moff,
    variables = list(offset_1 = 100),
    by = "x"
  )
  out2 <- estimate_means(moff, "x", estimate = "average", offset = 100)
  expect_equal(out1$estimate, out2$Mean, tolerance = 1e-4)

  # validate that offset works for estimate = "population"
  out1 <- marginaleffects::avg_predictions(
    moff,
    variables = list(x = c("a", "b", "c"), offset_1 = 100)
  )
  out2 <- estimate_means(moff, "x", estimate = "population", offset = 100)
  expect_equal(out1$estimate, out2$Mean, tolerance = 1e-4)

  expect_message(
    {
      out3 <- estimate_means(moff, c("x", "offset_1 = 100"), estimate = "population")
    },
    regex = "Some confidence intervals"
  )
  expect_equal(out3$Mean, out2$Mean, tolerance = 1e-4)

  set.seed(1)
  newdata <- data.frame(
    y = c(602, 38, 616, 256, 21, 723, 245, 176, 89, 1614, 31, 27, 313, 251, 345),
    x = as.factor(sample(letters[1:3], 15, replace = TRUE)),
    offset_1 = rep_len(50, 15)
  )
  moff <- MASS::glm.nb(y ~ x + offset(log(offset_1)), data = newdata)
  expect_silent({
    out1 <- estimate_means(moff, "x", verbose = FALSE)
  })
  expect_silent({
    out2 <- estimate_means(moff, "x", estimate = "average", verbose = FALSE)
  })
  expect_equal(out1$Mean, out2$Mean, tolerance = 1e-3)
})


test_that("offset works when not in formula", {
  set.seed(1)
  newdata <- data.frame(
    y = c(602, 38, 616, 256, 21, 723, 245, 176, 89, 1614, 31, 27, 313, 251, 345),
    x = as.factor(sample(letters[1:3], 15, replace = TRUE)),
    offset_1 = c(72, 50, 31, 30, 16, 25, 75, 16, 78, 40, 68, 25, 71, 52, 17)
  )
  moff <- glm(y ~ x, offset = log(offset_1), data = newdata, family = poisson())
  expect_message(
    {
      out <- estimate_means(moff, "x")
    },
    regex = "Model contains"
  )
  expect_identical(dim(out), c(3L, 4L))
  expect_equal(out$Mean, c(304.31461, 272.69787, 456.2186), tolerance = 1e-3)

  expect_message(
    {
      out <- estimate_means(moff, "x", estimate = "average")
    },
    regex = "and you average"
  )
  expect_equal(out$Mean, c(305, 216.5, 530.2), tolerance = 1e-3)

  expect_message(
    {
      out <- estimate_means(moff, "x", estimate = "average", predict = "inverse_link")
    },
    regex = "and you average"
  )
  expect_equal(out$Mean, c(264.40874, 173.47822, 493.28517), tolerance = 1e-3)

  expect_silent({
    out <- estimate_means(moff, "x", offset = 5)
  })
  expect_equal(out$Mean, c(34.26966, 30.70922, 51.37597), tolerance = 1e-3)
})


test_that("offset checks work", {
  set.seed(1)
  newdata <- data.frame(
    y = c(602, 38, 616, 256, 21, 723, 245, 176, 89, 1614, 31, 27, 313, 251, 345),
    x = as.factor(sample(letters[1:3], 15, replace = TRUE)),
    offset_1 = c(72, 50, 31, 30, 16, 25, 75, 16, 78, 40, 68, 25, 71, 52, 17)
  )
  moff <- glm(y ~ x, offset = log(offset_1), data = newdata, family = poisson())

  # offset term is in newdata, no message
  expect_silent(estimate_means(moff, "x", data = newdata))

  # offset term is explicitly specified, no message
  expect_silent(estimate_means(moff, "x", data = newdata, offset = 1))

  # offset term is neither in newdata, nor as offset-argument, so tell user
  # that average is taken
  expect_message(
    {
      out <- estimate_means(moff, "x", data = newdata[1:2])
    },
    regex = "Model contains"
  )
  # grand mean works
  expect_silent({
    out <- estimate_means(moff, by = NULL)
  })
  expect_identical(dim(out), c(1L, 3L))
})


test_that("offset fallbacks ignore missing model-data values", {
  dat <- data.frame(y = c(1, 2, 3, 4), x = c(0, 0, 1, 1), exposure = c(1, 2, 3, 4))
  model <- glm(y ~ x, offset = exposure, data = dat, family = poisson())
  original_get_data <- insight::get_data
  local_mocked_bindings(
    get_data = function(...) {
      model_data <- original_get_data(...)
      if ("exposure" %in% names(model_data)) {
        model_data$exposure[1] <- NA_real_
      }
      model_data
    },
    .package = "insight"
  )

  out <- .get_datagrid_means(model, "x", "typical", list(newdata = dat["x"]))
  expect_equal(out$datagrid$exposure, rep(3, nrow(out$datagrid)))
  expect_equal(out$dots$newdata$exposure, rep(3, nrow(dat)))

  out <- .get_datagrid_means(model, "x", "typical", list(newdata = dat))
  expect_identical(out$dots$newdata$exposure, dat$exposure)

  out <- .get_datagrid_means(model, "x", "typical", list(newdata = dat, offset = 5))
  expect_equal(out$datagrid$exposure, rep(5, nrow(out$datagrid)))
  expect_equal(out$dots$newdata$exposure, rep(5, nrow(dat)))
})


test_that("offset, estimate_relation", {
  skip_if_not_installed("MASS")
  set.seed(1)
  newdata <- data.frame(
    y = c(602, 38, 616, 256, 21, 723, 245, 176, 89, 1614, 31, 27, 313, 251, 345),
    x = as.factor(sample(letters[1:3], 15, replace = TRUE)),
    offset_1 = c(72, 50, 31, 30, 16, 25, 75, 16, 78, 40, 68, 25, 71, 52, 17)
  )

  moff <- MASS::glm.nb(y ~ x + offset(log(offset_1)), data = newdata)
  out <- estimate_relation(moff, by = "x")
  expect_equal(attributes(out)$datagrid$offset_1, c(44.4, 44.4, 44.4), tolerance = 1e-3)
  out <- estimate_relation(moff, by = "x", offset = 100)
  expect_equal(attributes(out)$datagrid$offset_1, c(100, 100, 100), tolerance = 1e-3)
})
