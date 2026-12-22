skip_on_cran()
skip_if_not_installed("geepack")
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")

# `insight::get_df(type = "wald")` is 1 for chi-squared statistics. All reference
# values below are computed from the coefficients and the robust vcov matrix.
set.seed(1)
d <- data.frame(
  id = rep(1:60, each = 4),
  x = rnorm(240),
  g = factor(rep(c("a", "b"), 120))
)
d$y <- rbinom(240, 1, plogis(0.5 * d$x + 0.6 * (d$g == "b") + rep(rnorm(60), each = 4)))
m <- geepack::geeglm(y ~ x + g, id = id, data = d, family = binomial())

b <- coef(m)
V <- m$geese$vbeta
z <- qnorm(0.975)
# design matrix at both levels of `g`, with `x` at its mean
X <- cbind(1, mean(d$x), c(0, 1))
eta <- drop(X %*% b)
se_eta <- sqrt(diag(X %*% V %*% t(X)))
p <- plogis(eta)
se_p <- p * (1 - p) * se_eta


test_that("estimate_means, geeglm", {
  out <- estimate_means(m, "g")
  expect_equal(out$Probability, p, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$CI_low, p - z * se_p, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$CI_high, p + z * se_p, tolerance = 1e-4, ignore_attr = TRUE)
})


test_that("estimate_contrasts, geeglm", {
  out <- estimate_contrasts(m, "g", predict = "link")
  est <- b[["gb"]]
  se <- sqrt(V[3, 3])
  expect_equal(out$Difference, est, tolerance = 1e-4)
  expect_equal(out$CI_low, est - z * se, tolerance = 1e-4)
  expect_equal(out$CI_high, est + z * se, tolerance = 1e-4)
  expect_equal(out$p, summary(m)$coefficients["gb", "Pr(>|W|)"], tolerance = 1e-4)
})


test_that("estimate_slopes, geeglm", {
  out <- estimate_slopes(m, "x", by = "g")
  slope <- p * (1 - p) * b[["x"]]
  # delta method: gradient of the slope with respect to the coefficients
  gradient <- slope * (1 - 2 * p) * X
  gradient[, 2] <- gradient[, 2] + p * (1 - p)
  se <- sqrt(diag(gradient %*% V %*% t(gradient)))
  # slopes are averaged at the mean of `x`, as in the data grid
  expect_equal(out$Slope, slope, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$p, 2 * pnorm(-abs(slope / se)), tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(out$CI_low, slope - z * se, tolerance = 1e-3, ignore_attr = TRUE)
})


test_that("adjusted p-values, geeglm", {
  set.seed(1)
  d3 <- d
  d3$g3 <- factor(sample(c("a", "b", "c"), 240, replace = TRUE))
  d3$w <- rnorm(240)
  m3 <- geepack::geeglm(y ~ x + g3, id = id, data = d3, family = binomial())
  out <- estimate_contrasts(m3, "g3", predict = "link", p_adjust = "tukey")
  contrasts <- rbind(c(0, 0, 1, 0), c(0, 0, 0, 1), c(0, 0, -1, 1))
  se <- sqrt(diag(contrasts %*% m3$geese$vbeta %*% t(contrasts)))
  statistic <- abs(drop(contrasts %*% coef(m3))) / se
  expected <- ptukey(sqrt(2) * statistic, 3, Inf, lower.tail = FALSE)
  expect_equal(sort(out$p), sort(expected), tolerance = 1e-3)

  # false discovery rate for slopes. The critical value for one of 1000 values
  # of the moderator is at most `qnorm(1 - 0.025 / 1001)`
  m4 <- geepack::geeglm(y ~ x * w, id = id, data = d3, family = gaussian())
  out <- estimate_slopes(m4, "x", by = "w", p_adjust = "esarey")
  tcrit <- (out$CI_high - out$Slope) / out$SE
  expect_true(all(tcrit >= qnorm(0.975) - 1e-6 & tcrit <= qnorm(1 - 0.025 / 1001)))
})


test_that("pool_predictions, geeglm", {
  out <- estimate_relation(m, by = "g")
  expect_identical(attributes(out)$df, Inf)
  # without variation between imputations, pooling returns the same estimates.
  # The pooled intervals are symmetric on the scale of the predictions
  pooled <- pool_predictions(list(out, out))
  expect_equal(pooled$Predicted, p, tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(pooled$CI_low, p - z * se_p, tolerance = 1e-4, ignore_attr = TRUE)
})
