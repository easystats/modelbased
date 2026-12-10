skip_on_cran()
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")
skip_if_not_installed("emmeans")
skip_if_not_installed("lme4")

test_that("estimate_means bias_correction", {
  set.seed(123)
  dat <- data.frame(
    outcome = rbinom(n = 100, size = 1, prob = 0.35),
    var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.7)),
    var_cont = rnorm(n = 100, mean = 10, sd = 7),
    grp = as.factor(sample(letters[1:4], size = 100, replace = TRUE))
  )
  m1 <- lme4::glmer(
    outcome ~ var_binom + var_cont + (1 | grp),
    data = dat,
    family = binomial(link = "logit")
  )
  set.seed(123)
  out <- estimate_means(m1, "var_binom", predict = "inverse_link")
  expect_equal(out$Probability, c(0.38508, 0.36696), tolerance = 1e-4)
  out <- estimate_means(m1, "var_binom", bias_correction = TRUE)
  expect_equal(out$Probability, c(0.38824, 0.37056), tolerance = 1e-4)
  out <- estimate_means(m1, "var_binom", bias_correction = TRUE, sigma = 2.5)
  expect_equal(out$Probability, c(0.55516, 0.56012), tolerance = 1e-4)
  out2 <- as.data.frame(emmeans::emmeans(m1, "var_binom", bias.adj = TRUE, type = "response", sigma = 2.5))
  expect_equal(out$Probability, out2$prob, tolerance = 1e-2)
})

test_that("bias_correction has no effect without random effects", {
  d <- mtcars
  d$count <- rep(c(0, 0, 0, 0, 1, 2, 4), length.out = nrow(d))
  d$cyl <- factor(d$cyl)
  d$y <- rep(c(0, 1, 1, 0, 1), length.out = nrow(d))

  for (m in list(
    glm(count ~ cyl, family = poisson(), data = d),
    glm(y ~ cyl, family = binomial(), data = d)
  )) {
    ref <- as.data.frame(estimate_means(m, by = "cyl", predict = "inverse_link"))
    expect_message(
      bc <- as.data.frame(estimate_means(m, by = "cyl", bias_correction = TRUE)),
      "only applies to mixed models"
    )
    expect_equal(bc[[2]], ref[[2]], tolerance = 1e-8)
    expect_equal(bc$CI_low, ref$CI_low, tolerance = 1e-8)
    expect_equal(bc$CI_high, ref$CI_high, tolerance = 1e-8)

    # a user-supplied sigma is still used
    user <- as.data.frame(estimate_means(
      m,
      by = "cyl",
      bias_correction = TRUE,
      sigma = 1
    ))
    expect_false(isTRUE(all.equal(user[[2]], ref[[2]])))
  }
})

test_that("bias_correction has no effect on identity links", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- lm(mpg ~ cyl, data = d)
  ref <- as.data.frame(estimate_means(m, by = "cyl"))
  bc <- as.data.frame(estimate_means(
    m,
    by = "cyl",
    bias_correction = TRUE,
    sigma = 1
  ))
  expect_equal(bc[[2]], ref[[2]], tolerance = 1e-8)
})

test_that("bias_correction moves the means of a Poisson mixed model", {
  d <- mtcars
  d$count <- rep(c(0, 0, 0, 0, 1, 2, 4), length.out = nrow(d))
  d$cyl <- factor(d$cyl)
  m <- suppressMessages(suppressWarnings(
    lme4::glmer(count ~ cyl + (1 | gear), family = poisson(), data = d)
  ))
  ref <- as.data.frame(estimate_means(m, by = "cyl", predict = "inverse_link"))
  bc <- as.data.frame(estimate_means(m, by = "cyl", bias_correction = TRUE))
  expect_true(all(bc[[2]] > ref[[2]]))
})

test_that("bias_correction uses the random-effect variance for mixed models", {
  set.seed(42)
  var_re <- 0.5
  g <- factor(rep(1:100, each = 20))
  f <- factor(rep(c("A", "B"), 1000))
  eta <- 0.3 + 0.4 * (f == "B") + rnorm(100, 0, sqrt(var_re))[g]
  d <- data.frame(y = rpois(2000, exp(eta)), f = f, g = g)
  m <- suppressMessages(suppressWarnings(
    lme4::glmer(y ~ f + (1 | g), family = poisson(), data = d)
  ))
  truth <- exp(0.3 + c(0, 0.4) + var_re / 2)
  none <- estimate_means(m, "f", predict = "inverse_link")
  bc <- estimate_means(m, "f", bias_correction = TRUE)
  expect_equal(bc$Mean, truth, tolerance = 0.05)
  # without correction, the means are about 20% too small
  expect_true(all(none$Mean < 0.85 * truth))
  # the default equals an explicit random-effect SD
  bc2 <- estimate_means(m, "f", bias_correction = TRUE, sigma = sqrt(as.numeric(lme4::VarCorr(m)$g)))
  expect_equal(bc$Mean, bc2$Mean, tolerance = 1e-6)
})

test_that("bias_correction keeps predict = 'response' without random effects", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  m <- glm(carb ~ cyl + am, family = poisson(), data = d)
  ref <- estimate_means(m, by = "cyl", predict = "response", verbose = FALSE)
  expect_message(
    bc <- estimate_means(
      m,
      by = "cyl",
      predict = "response",
      bias_correction = TRUE
    ),
    "only applies to mixed models"
  )
  expect_equal(bc$Mean, ref$Mean, tolerance = 1e-8)
  expect_equal(bc$CI_low, ref$CI_low, tolerance = 1e-8)
})

test_that("bias_correction overrides predict = 'response' for mixed models", {
  data(cbpp, package = "lme4")
  m <- suppressMessages(lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    family = binomial(),
    data = cbpp
  ))
  f <- function(...) {
    suppressMessages(estimate_means(m, by = "period", verbose = FALSE, ...))
  }
  resp <- f(predict = "response")
  resp_bc <- f(predict = "response", bias_correction = TRUE)
  link_bc <- f(predict = "inverse_link", bias_correction = TRUE)
  expect_equal(resp_bc$Probability, link_bc$Probability, tolerance = 1e-8)
  expect_equal(resp_bc$CI_low, link_bc$CI_low, tolerance = 1e-8)
  expect_false(isTRUE(all.equal(resp_bc$Probability, resp$Probability)))
})

test_that("bias_correction counts observation-level random effects once", {
  data(cbpp, package = "lme4")
  cbpp$unit <- factor(seq_len(nrow(cbpp)))
  m <- suppressMessages(lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd) + (1 | unit),
    family = binomial(),
    data = cbpp
  ))
  total <- sum(as.data.frame(lme4::VarCorr(m))$vcov)
  expect_equal(
    suppressMessages(.get_residual_variance(m)),
    total,
    tolerance = 1e-6
  )
  # population-level predictions reproduce the bias-adjusted means of emmeans
  out <- suppressMessages(estimate_means(
    m,
    by = "period",
    bias_correction = TRUE,
    re.form = NA,
    verbose = FALSE
  ))
  em <- as.data.frame(emmeans::emmeans(
    m,
    ~period,
    type = "response",
    bias.adjust = TRUE,
    sigma = sqrt(total)
  ))
  expect_equal(out$Probability, em$prob, tolerance = 1e-4)
})

test_that("bias_correction says if the random-effect variance is missing", {
  data(cbpp, package = "lme4")
  m <- suppressMessages(lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    family = binomial(),
    data = cbpp
  ))
  local_mocked_bindings(.get_residual_variance = function(...) NULL)
  expect_message(
    estimate_means(m, by = "period", bias_correction = TRUE),
    "random-effect variance"
  )
})

test_that("bounds message recommends bias_correction only for mixed models", {
  d <- data.frame(
    y = c(0, 0, 0, 1, 0, 0, 2, 3, 4, 5),
    g = factor(rep(c("a", "b"), each = 5))
  )
  m <- glm(y ~ g, family = poisson(), data = d)
  msg <- paste(
    capture_messages(estimate_means(m, by = "g", predict = "response")),
    collapse = ""
  )
  expect_match(msg, "plausible bounds", fixed = TRUE)
  expect_false(grepl("bias_correction", msg, fixed = TRUE))
})
