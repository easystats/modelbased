skip_on_cran()
skip_if_not_installed("emmeans")
skip_if_not_installed("marginaleffects", minimum_version = "0.29.0")
skip_if_not_installed("bootES")
skip_if_not_installed("lme4")
skip_on_os("mac")
skip_if(packageVersion("insight") <= "1.1.0")

data(iris)
model <- lm(Sepal.Width ~ Species, data = iris)

test_that("estimate_contrasts - emmeans backend", {
  expect_snapshot(
    estimate_contrasts(model, backend = "emmeans"),
    variant = snapshot_variant()
  )
  expect_snapshot(
    estimate_contrasts(model, effectsize = "none", backend = "emmeans"),
    variant = snapshot_variant()
  )
  expect_snapshot(
    estimate_contrasts(model, effectsize = "emmeans", backend = "emmeans"),
    variant = snapshot_variant()
  )
  expect_snapshot(
    estimate_contrasts(model, effectsize = "marginal", backend = "emmeans"),
    variant = snapshot_variant()
  )
  set.seed(100)
  expect_snapshot(
    estimate_contrasts(model, effectsize = "boot", backend = "emmeans"),
    variant = snapshot_variant()
  )
  set.seed(100)
  expect_snapshot(
    estimate_contrasts(
      model,
      effectsize = "boot",
      es_type = "akp.robust.d",
      backend = "emmeans"
    ),
    variant = snapshot_variant()
  )
  set.seed(100)
  expect_snapshot(
    estimate_contrasts(
      model,
      effectsize = "boot",
      es_type = "hedges.g",
      backend = "emmeans"
    ),
    variant = snapshot_variant()
  )
})

test_that("estimate_contrasts - marginaleffects backend", {
  expect_snapshot(
    estimate_contrasts(model, backend = "marginaleffects"),
    variant = snapshot_variant()
  )
  expect_snapshot(
    estimate_contrasts(model, effectsize = "none", backend = "marginaleffects"),
    variant = snapshot_variant()
  )
  expect_error(
    estimate_contrasts(model, effectsize = "emmeans", backend = "marginaleffects"),
    "only possible with"
  )
  expect_snapshot(
    estimate_contrasts(model, effectsize = "marginal", backend = "marginaleffects"),
    variant = snapshot_variant()
  )
})

test_that("estimate_contrasts - random effects", {
  sleepstudy <- lme4::sleepstudy
  sleepstudy$Days_factor <- cut(
    sleepstudy$Days,
    breaks = 3,
    labels = c("Low", "Medium", "High")
  )
  model_random_effects <- lme4::lmer(
    Reaction ~ Days_factor + (1 | Subject),
    data = sleepstudy
  )

  expect_error(
    estimate_contrasts(model_random_effects, effectsize = "emmeans", backend = "emmeans"),
    "We strongly recommend not using"
  )
})

test_that("estimate_contrasts - es_type only with effectsize='boot'", {
  # Should error when es_type is used with effectsize != "boot"
  expect_error(
    estimate_contrasts(
      model,
      effectsize = "emmeans",
      es_type = "hedges.g",
      backend = "emmeans"
    ),
    "can only be used when"
  )

  expect_error(
    estimate_contrasts(
      model,
      effectsize = "marginal",
      es_type = "hedges.g",
      backend = "emmeans"
    ),
    "can only be used when"
  )

  expect_error(
    estimate_contrasts(
      model,
      effectsize = "marginal",
      es_type = "hedges.g",
      backend = "marginaleffects"
    ),
    "can only be used when"
  )

  # Should error when es_type is used with effectsize = NULL
  expect_error(
    estimate_contrasts(model, es_type = "hedges.g", backend = "emmeans"),
    "can only be used when"
  )

  # Should work when es_type is used with effectsize = "boot"
  set.seed(100)
  result <- estimate_contrasts(
    model,
    effectsize = "boot",
    es_type = "hedges.g",
    backend = "emmeans"
  )
  expect_s3_class(result, "estimate_contrasts")

  # Should work when es_type is NOT specified (using default)
  result_emmeans <- estimate_contrasts(model, effectsize = "emmeans", backend = "emmeans")
  expect_s3_class(result_emmeans, "estimate_contrasts")

  result_marginal <- estimate_contrasts(
    model,
    effectsize = "marginal",
    backend = "emmeans"
  )
  expect_s3_class(result_marginal, "estimate_contrasts")
})
