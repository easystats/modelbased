skip_on_cran()
skip_if_not_installed("glmmTMB")
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")

test_that("estimate_dispersion() and estimate_zeroinflation() for glmmTMB", {
  data(Salamanders, package = "glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ spp + mined,
    ziformula = ~mined,
    dispformula = ~spp,
    family = glmmTMB::nbinom2,
    data = Salamanders
  )
  zi <- estimate_zeroinflation(m, by = "mined")
  ref <- estimate_means(m, by = "mined", predict = "zprob")
  expect_s3_class(zi, "estimate_means")
  expect_equal(zi$Probability, ref$Probability, tolerance = 1e-6)
  expect_true(all(zi$Probability > 0 & zi$Probability < 1))

  disp <- estimate_dispersion(m, by = "spp")
  ref <- estimate_means(m, by = "spp", predict = "disp")
  expect_identical(nrow(disp), nlevels(Salamanders$spp))
  expect_equal(disp$Mean, ref$Mean, tolerance = 1e-6)

  expect_error(estimate_dispersion(lm(mpg ~ wt, data = mtcars), by = "wt"), "predict")
  expect_error(estimate_zeroinflation(lm(mpg ~ wt, data = mtcars), by = "wt"), "predict")
})
