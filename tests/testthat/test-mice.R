skip_on_cran()
skip_if_not_installed("mice")
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")

# The imputations, and so the pooled values, change with the version of mice
# and can differ between platforms. We therefore compare the pooled values with
# Rubin's rules from `mice::pool.scalar()`, applied to the same objects.

# one row for each estimate, one column for each imputation
column_by_imputation <- function(objects, column) {
  do.call(cbind, lapply(objects, function(i) i[[column]]))
}

# reference: Rubin's rules with complete-data df 20 (25 rows, 5 coefficients)
rubin_reference <- function(objects, column, n = 25, k = 5) {
  estimates <- column_by_imputation(objects, column)
  se <- column_by_imputation(objects, "SE")
  pooled <- lapply(seq_len(nrow(estimates)), function(i) {
    out <- mice::pool.scalar(estimates[i, ], se[i, ]^2, n = n, k = k)
    pooled_se <- sqrt(out$t)
    data.frame(
      estimate = out$qbar,
      CI_low = out$qbar - stats::qt(0.975, out$df) * pooled_se,
      p = 2 * stats::pt(abs(out$qbar / pooled_se), out$df, lower.tail = FALSE)
    )
  })
  do.call(rbind, pooled)
}

test_that("pool_predictions", {
  set.seed(123)
  data("nhanes2", package = "mice")
  imp <- mice::mice(nhanes2, printFlag = FALSE)
  predictions <- lapply(1:5, function(i) {
    m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
    estimate_means(m, "age")
  })
  out <- pool_predictions(predictions)
  reference <- rubin_reference(predictions, "Mean")
  expect_equal(out$Mean, reference$estimate, tolerance = 1e-6)
  expect_equal(out$CI_low, reference$CI_low, tolerance = 1e-6)

  # transformed response, pooled on the log scale and back-transformed
  predictions <- lapply(1:5, function(i) {
    m <- lm(log1p(bmi) ~ age + hyp + chl, data = mice::complete(imp, action = i))
    estimate_means(m, "age")
  })
  out <- pool_predictions(predictions, transform = TRUE)
  reference <- rubin_reference(predictions, "Mean")
  expect_equal(out$Mean, expm1(reference$estimate), tolerance = 1e-6)
  expect_equal(out$CI_low, expm1(reference$CI_low), tolerance = 1e-6)

  # glm, logistic
  predictions <- lapply(1:5, function(i) {
    m <- glm(hyp ~ age + chl, data = mice::complete(imp, action = i), family = binomial())
    estimate_means(m, "age")
  })
  expect_warning(pool_predictions(predictions), regex = "Could not extract")

  predictions <- lapply(1:5, function(i) {
    m <- glm(hyp ~ age + chl, data = mice::complete(imp, action = i), family = binomial())
    estimate_means(m, "age", type = "response")
  })
  expect_silent(pool_predictions(predictions))
})


test_that("pool_contrasts", {
  set.seed(123)
  data("nhanes2", package = "mice")
  imp <- mice::mice(nhanes2, printFlag = FALSE)
  comparisons <- lapply(1:5, function(i) {
    m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
    estimate_contrasts(m, "age")
  })
  out <- pool_contrasts(comparisons)
  reference <- rubin_reference(comparisons, "Difference")
  expect_equal(out$Difference, reference$estimate, tolerance = 1e-6)
  expect_equal(out$CI_low, reference$CI_low, tolerance = 1e-6)
  expect_equal(out$p, reference$p, tolerance = 1e-6)
})


test_that("pool_slopes", {
  set.seed(123)
  data("nhanes2", package = "mice")
  imp <- mice::mice(nhanes2, printFlag = FALSE)
  slopes <- lapply(1:5, function(i) {
    m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
    estimate_slopes(m, "chl")
  })
  out <- pool_slopes(slopes)
  reference <- rubin_reference(slopes, "Slope")
  expect_equal(out$Slope, reference$estimate, tolerance = 1e-6)
  expect_equal(out$CI_low, reference$CI_low, tolerance = 1e-6)
  expect_named(out, c("Slope", "SE", "CI_low", "CI_high", "t", "df", "p"))

  slopes <- lapply(1:5, function(i) {
    m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
    estimate_slopes(m, "age")
  })
  out <- pool_slopes(slopes)
  reference <- rubin_reference(slopes, "Slope")
  expect_equal(out$Slope, reference$estimate, tolerance = 1e-6)
  expect_equal(out$CI_low, reference$CI_low, tolerance = 1e-6)
  expect_named(out, c("Comparison", "Slope", "SE", "CI_low", "CI_high", "t", "df", "p"))
})


test_that("pool_predictions uses the model df for objects without a df column", {
  skip_if_not_installed("emmeans")
  set.seed(123)
  data("nhanes2", package = "mice")
  imp <- mice::mice(nhanes2, printFlag = FALSE)
  models <- lapply(1:5, function(i) {
    lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
  })

  predictions <- lapply(models, estimate_relation, by = "age")
  out <- pool_predictions(predictions)
  expect_equal(
    out$CI_low,
    rubin_reference(predictions, "Predicted")$CI_low,
    tolerance = 1e-6
  )

  predictions <- lapply(models, estimate_means, by = "age", backend = "emmeans")
  out <- pool_predictions(predictions)
  expect_equal(out$CI_low, rubin_reference(predictions, "Mean")$CI_low, tolerance = 1e-6)
})
