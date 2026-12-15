skip_on_cran()

# easystats/modelbased#120 ------------------------------------------------
test_that("plot() of a logistic model with a factor response uses a 0-1 scale", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("see")
  skip_if(getRversion() < "4.5.0")
  data(penguins)
  penguins <- stats::na.omit(palmerpenguins::penguins)
  m <- glm(sex ~ body_mass_g, data = penguins, family = "binomial")
  suppressWarnings(pred <- estimate_relation(m))
  expect_true(all(pred$Predicted >= 0 & pred$Predicted <= 1))
  suppressWarnings(p <- plot(pred))
  expect_s3_class(p, "ggplot")
  expect_true(is.numeric(ggplot2::layer_scales(p)$y$range$range))
  expect_true(all(
    ggplot2::layer_scales(p)$y$range$range >= 0 &
      ggplot2::layer_scales(p)$y$range$range <= 1
  ))
})
