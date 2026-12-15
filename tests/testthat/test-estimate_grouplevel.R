skip_if(utils::packageVersion("insight") <= "1.1.0")
skip_if(utils::packageVersion("parameters") <= "0.24.1")

test_that("estimate_grouplevel - errors", {
  m <- lm(mpg ~ gear, data = mtcars)
  expect_error(estimate_grouplevel(m), regex = "Model must be a mixed")
})

test_that("estimate_grouplevel - lme4", {
  skip_if_not_installed("lme4")
  set.seed(333)
  data <- lme4::sleepstudy

  # Random intercept
  model <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = data)
  random <- estimate_grouplevel(model)
  expect_equal(nrow(random), length(unique(data$Subject)))
  expect_equal(nrow(reshape_grouplevel(random)), length(unique(data$Subject)))

  # 2 random intercepts
  model <- lme4::lmer(mpg ~ wt + (1 | gear) + (1 | carb), data = mtcars)
  random <- estimate_grouplevel(model)
  expect_equal(nrow(random), length(c(unique(mtcars$gear), unique(mtcars$carb))))
  expect_equal(
    nrow(reshape_grouplevel(random, group = "gear")),
    length(unique(mtcars$gear))
  )
  expect_equal(
    nrow(reshape_grouplevel(random, group = "carb")),
    length(unique(mtcars$carb))
  )

  # Random slope and intercept
  model <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = data)
  random <- estimate_grouplevel(model)
  expect_equal(nrow(random), 2 * length(unique(data$Subject)))
  expect_equal(nrow(reshape_grouplevel(random)), length(unique(data$Subject)))

  # Nested random factors
  set.seed(33)
  data$grp <- sample(letters[1:5], size = 180, replace = TRUE)
  data$subgrp <- NA
  for (i in letters[1:5]) {
    filter_group <- data$grp == i
    data$subgrp[filter_group] <- sample(LETTERS, size = sum(filter_group), replace = TRUE)
  }
  model <- lme4::lmer(Reaction ~ Days + (1 | grp / subgrp) + (1 | Subject), data = data)
  random <- estimate_grouplevel(model)
  expect_equal(nrow(random), sum(sapply(coef(model), nrow)))

  reshaped <- reshape_grouplevel(random, group = "grp")
  expect_equal(nrow(reshaped), length(unique(data$grp)))
  ref <- insight::get_data(model, verbose = FALSE)[insight::find_random(
    model,
    split_nested = TRUE,
    flatten = TRUE
  )]
  all(reshaped$Subject == ref$Subject)
  all(reshaped$grp == ref$grp)
  all(reshaped$subgrp == ref$subgrp)
})

test_that("estimate_grouplevel - lme4", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data(iris)
  d <- iris
  d$Group <- as.factor(rep(c("G1", "G2", "G3"), each = 50))

  m <- lme4::lmer(Sepal.Width ~ Petal.Width + (Petal.Width | Group), data = d)

  out <- estimate_grouplevel(m)
  expect_identical(dim(out), c(6L, 8L))
  expect_named(
    out,
    c("Group", "Level", "Parameter", "Coefficient", "SE", "CI", "CI_low", "CI_high")
  )

  out <- estimate_grouplevel(m, type = "total")
  expect_identical(dim(out), c(6L, 4L))
  expect_named(out, c("Group", "Level", "Parameter", "Coefficient"))
})

test_that("estimate_grouplevel - glmmTMB", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  data(iris)
  d <- iris
  d$Group <- as.factor(rep(c("G1", "G2", "G3"), each = 50))

  m1 <- glmmTMB::glmmTMB(Sepal.Width ~ Petal.Width + (Petal.Width | Group), data = d)

  out <- estimate_grouplevel(m1)
  expect_identical(dim(out), c(6L, 8L))
  expect_named(
    out,
    c("Group", "Level", "Parameter", "Coefficient", "SE", "CI", "CI_low", "CI_high")
  )

  out <- estimate_grouplevel(m1, type = "total")
  expect_identical(dim(out), c(6L, 4L))
  expect_named(out, c("Group", "Level", "Parameter", "Coefficient"))
})

test_that("estimate_grouplevel - Bayesian, brms", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")

  m <- insight::download_model("brms_mixed_10")
  skip_if(is.null(m))

  out <- estimate_grouplevel(m)
  expect_identical(dim(out), c(6L, 8L))
  expect_named(
    out,
    c("Group", "Level", "Parameter", "Median", "MAD", "CI", "CI_low", "CI_high")
  )

  out <- estimate_grouplevel(m, type = "total", dispersion = FALSE)
  expect_identical(dim(out), c(6L, 7L))
  expect_named(out, c("Group", "Level", "Parameter", "Median", "CI", "CI_low", "CI_high"))

  m <- insight::download_model("brms_sigma_3")
  skip_if(is.null(m))

  out <- estimate_grouplevel(m)
  expect_identical(dim(out), c(12L, 9L))
  expect_named(
    out,
    c(
      "Component",
      "Group",
      "Level",
      "Parameter",
      "Median",
      "MAD",
      "CI",
      "CI_low",
      "CI_high"
    )
  )

  out <- estimate_grouplevel(m, type = "total")
  expect_identical(dim(out), c(12L, 9L))
  expect_named(
    out,
    c(
      "Component",
      "Group",
      "Level",
      "Parameter",
      "Median",
      "MAD",
      "CI",
      "CI_low",
      "CI_high"
    )
  )
})

test_that("estimate_grouplevel total excludes fixed-only brms components", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")

  m <- insight::download_model("brms_chocomini_1")
  skip_if(is.null(m))

  random <- estimate_grouplevel(m)
  total <- estimate_grouplevel(m, type = "total")
  columns <- c("Component", "Group", "Level", "Parameter")
  expect_identical(nrow(total), 60L)
  expect_identical(as.list(total[columns]), as.list(random[columns]))

  reference <- parameters::model_parameters(m, effects = "total", dispersion = TRUE)
  expect_identical(total$Median, reference$Median[reference$Component != "phi"])
})

test_that("estimate_grouplevel total keeps only each brms group's random terms", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")

  m <- insight::download_model("brms_mixed_1")
  skip_if(is.null(m))

  total <- estimate_grouplevel(m, type = "total")
  expect_identical(unique(total$Parameter[total$Group == "cyl"]), "Intercept")
  expect_setequal(unique(total$Parameter[total$Group == "gear"]), c("Intercept", "wt"))

  m <- insight::download_model("brms_zi_4")
  skip_if(is.null(m))

  total <- estimate_grouplevel(m, type = "total")
  zi <- total[total$Component %in% c("zi", "zero_inflated"), ]
  expect_identical(unique(zi$Group), "ID")
  expect_setequal(unique(zi$Parameter), c("Intercept", "zg", "nofish1"))
})

test_that("estimate_grouplevel - Bayesian, rstanarm", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("rstanarm")

  m <- insight::download_model("stanreg_merMod_1")
  skip_if(is.null(m))

  out <- estimate_grouplevel(m)
  expect_identical(dim(out), c(3L, 8L))
  expect_named(
    out,
    c("Group", "Level", "Parameter", "Median", "MAD", "CI", "CI_low", "CI_high")
  )

  out <- estimate_grouplevel(m, dispersion = FALSE)
  expect_identical(dim(out), c(3L, 7L))

  out <- estimate_grouplevel(m, type = "total", dispersion = FALSE)
  expect_identical(dim(out), c(3L, 4L))
  expect_named(out, c("Group", "Level", "Parameter", "Coefficient"))
})


skip_if_not_installed("withr")

withr::with_environment(
  new.env(),
  test_that("estimate_grouplevel, coxme", {
    skip_on_cran()
    skip_if_not_installed("coxme")
    skip_if_not_installed("survival")

    Surv <- survival::Surv
    rats <- survival::rats
    lung <- survival::lung

    set.seed(1234)
    rats$grp <- sample(letters[1:3], nrow(rats), replace = TRUE)

    data(eortc, package = "coxme")
    d <<- coxme::eortc
    d2 <<- rats
    d3 <<- lung

    m1 <- coxme::coxme(Surv(y, uncens) ~ trt + (1 | center), data = d)
    m2 <- coxme::coxme(Surv(time, status) ~ ph.ecog + age + (1 | inst), d3)
    m3 <- coxme::coxme(Surv(time, status) ~ rx + (1 + rx | litter) + (1 | grp), d2)

    out <- estimate_grouplevel(m1)
    expect_identical(dim(out), c(37L, 5L))
    out <- estimate_grouplevel(m2)
    expect_identical(dim(out), c(18L, 5L))
    out <- estimate_grouplevel(m3)
    expect_identical(dim(out), c(203L, 5L))
  })
)

skip_if_not_installed("marginaleffects")

test_that("estimate_grouplevel type='marginal'", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data(mtcars)

  model <- lme4::lmer(mpg ~ hp + (1 | carb), data = mtcars)
  gl1 <- estimate_grouplevel(model, type = "random")
  gl3 <- estimate_grouplevel(model, type = "marginal")
  expect_s3_class(gl3, "estimate_grouplevel")
  expect_equal(dim(gl3), c(6, 6))
  expect_equal(
    colnames(gl3),
    c("Group", "Level", "Parameter", "Coefficient", "CI_low", "CI_high")
  )
  expect_equal(
    as.numeric(cor.test(gl1$Coefficient, gl3$Coefficient)$estimate),
    1,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  # include random slope
  model <- lme4::lmer(mpg ~ hp + (1 + hp | carb), data = mtcars)
  gl1 <- estimate_grouplevel(model, type = "random")
  gl3 <- estimate_grouplevel(model, type = "marginal")
  expect_s3_class(gl3, "estimate_grouplevel")
  expect_identical(dim(gl3), c(12L, 6L))
  expect_equal(
    colnames(gl3),
    c("Group", "Level", "Parameter", "Coefficient", "CI_low", "CI_high")
  )
  r <- cor.test(
    gl1[gl1$Parameter == "(Intercept)", "Coefficient"],
    gl3[gl3$Parameter == "(Intercept)", "Coefficient"]
  )
  expect_gt(r$estimate, 0.95)
  r <- cor.test(
    gl1[gl1$Parameter == "hp", "Coefficient"],
    gl3[gl3$Parameter == "hp", "Coefficient"]
  )
  expect_gt(r$estimate, 0.99)

  # check with cross classified design
  model <- lme4::lmer(mpg ~ hp + (1 + hp | carb) + (1 | gear), data = mtcars)
  gl1 <- estimate_grouplevel(model, type = "random")
  gl3 <- estimate_grouplevel(model, type = "marginal")
  expect_s3_class(gl3, "estimate_grouplevel")
  expect_identical(dim(gl3), c(15L, 6L))
  expect_equal(
    colnames(gl3),
    c("Group", "Level", "Parameter", "Coefficient", "CI_low", "CI_high")
  )
  r <- cor.test(
    gl1[gl1$Parameter == "(Intercept)" & gl1$Group == "carb", "Coefficient"],
    gl3[gl3$Parameter == "(Intercept)" & gl3$Group == "carb", "Coefficient"]
  )
  expect_equal(r$estimate, 1, tolerance = 1e-4, ignore_attr = TRUE)
  r <- cor.test(
    gl1[gl1$Parameter == "(Intercept)" & gl1$Group == "gear", "Coefficient"],
    gl3[gl3$Parameter == "(Intercept)" & gl3$Group == "gear", "Coefficient"]
  )
  r <- cor.test(
    gl1[gl1$Parameter == "hp", "Coefficient"],
    gl3[gl3$Parameter == "hp", "Coefficient"]
  )
  expect_gt(r$estimate, 0.99)

  # check with suppressed intercept
  model <- lme4::lmer(mpg ~ hp + (0 + hp | carb), data = mtcars)
  gl1 <- estimate_grouplevel(model, type = "random")
  gl3 <- estimate_grouplevel(model, type = "marginal")
  expect_identical(dim(gl3), c(12L, 6L))
  r <- cor.test(
    gl1[gl1$Parameter == "hp", "Coefficient"],
    gl3[gl3$Parameter == "hp", "Coefficient"]
  )
  expect_gt(r$estimate, 0.99)
})

test_that("estimate_grouplevel type='marginal' correlations", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data(mtcars)

  model <- lme4::lmer(mpg ~ hp + (1 + hp | carb) + (1 | gear), data = mtcars)
  m1 <- estimate_grouplevel(model, type = "random")
  m2 <- estimate_grouplevel(model, type = "total")
  m3 <- estimate_grouplevel(model, type = "marginal")

  # merge m1 and m3 to compare
  m1_intercept <- m1[m1$Parameter == "(Intercept)", ]
  m3_intercept <- m3[m3$Parameter == "(Intercept)", ]
  merged_intercepts <- merge(m1_intercept, m3_intercept, by = c("Group", "Level"))
  expect_equal(
    cor(merged_intercepts$Coefficient.x, merged_intercepts$Coefficient.y),
    0.8990,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  m1_hp <- m1[m1$Parameter == "hp", ]
  m3_hp <- m3[m3$Parameter == "hp", ]
  merged_hp <- merge(m1_hp, m3_hp, by = c("Group", "Level"))
  expect_gt(cor(merged_hp$Coefficient.x, merged_hp$Coefficient.y), 0.99)

  # merge m2 and m3 to compare
  m2_intercept <- m2[m2$Parameter == "(Intercept)", ]
  m3_intercept <- m3[m3$Parameter == "(Intercept)", ]
  m2_intercept$Level <- as.character(m2_intercept$Level)
  m3_intercept$Level <- as.character(m3_intercept$Level)
  merged_intercepts <- merge(m2_intercept, m3_intercept, by = c("Group", "Level"))
  expect_equal(
    cor(merged_intercepts$Coefficient.x, merged_intercepts$Coefficient.y),
    0.8990,
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  m2_hp <- m2[m2$Parameter == "hp", ]
  m3_hp <- m3[m3$Parameter == "hp", ]
  m2_hp$Level <- as.character(m2_hp$Level)
  m3_hp$Level <- as.character(m3_hp$Level)
  merged_hp <- merge(m2_hp, m3_hp, by = c("Group", "Level"))
  expect_gt(cor(merged_hp$Coefficient.x, merged_hp$Coefficient.y), 0.99)
})

test_that("estimate_grouplevel type='marginal' nested design", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  set.seed(12345)
  sleepstudy$grp <- sample(1:5, size = 180, replace = TRUE)
  sleepstudy$subgrp <- NA
  for (i in 1:5) {
    filter_group <- sleepstudy$grp == i
    sleepstudy$subgrp[filter_group] <- sample(
      1:30,
      size = sum(filter_group),
      replace = TRUE
    )
  }
  model <- lme4::lmer(
    Reaction ~ Days + (1 | grp / subgrp) + (1 | Subject),
    data = sleepstudy
  )
  out <- estimate_grouplevel(model, type = "marginal", estimate = "average")
  expect_identical(dim(out), c(53L, 6L))
  expect_true(all(unique(out$Group) %in% c("grp", "subgrp", "Subject")))
})

test_that("estimate_grouplevel - lme4, bootstrapped total coefficients", {
  skip_if_not_installed("lme4")
  model <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = lme4::sleepstudy)

  # no uncertainty by default
  out <- estimate_grouplevel(model, type = "total")
  expect_false(any(c("SE", "CI_low", "CI_high") %in% colnames(out)))
  expect_identical(estimate_grouplevel(model, type = "total", iterations = NULL), out)

  set.seed(123)
  boot <- estimate_grouplevel(model, type = "total", iterations = 20)
  expect_identical(nrow(boot), nrow(out))
  expect_identical(
    colnames(boot)[1:8],
    c("Group", "Level", "Parameter", "Coefficient", "SE", "CI", "CI_low", "CI_high")
  )
  expect_equal(boot$Coefficient, out$Coefficient, tolerance = 1e-8)
  expect_false(anyNA(boot[c("SE", "CI_low", "CI_high")]))
  expect_true(all(boot$CI_low < boot$CI_high))
  expect_true(all(boot$SE > 0))

  # nested and crossed grouping factors
  set.seed(33)
  data <- lme4::sleepstudy
  data$grp <- sample(letters[1:3], size = 180, replace = TRUE)
  data$subgrp <- sample(LETTERS[1:3], size = 180, replace = TRUE)
  model <- suppressMessages(lme4::lmer(
    Reaction ~ Days + (1 | grp / subgrp) + (1 | Subject),
    data = data
  ))
  boot <- estimate_grouplevel(model, type = "total", iterations = 10, ci = 0.9)
  expect_false(anyNA(boot$CI_low))
  expect_identical(unique(boot$CI), 0.9)

  random <- estimate_grouplevel(model, type = "random", iterations = 10)
  expect_identical(random$Coefficient, estimate_grouplevel(model, type = "random")$Coefficient)
  expect_identical(attr(random, "iterations"), 10)
  expect_error(
    estimate_grouplevel(model, type = "total", iterations = 1),
    regex = "must be a whole number of at least 2"
  )
  expect_error(
    estimate_grouplevel(
      glm(mpg ~ hp, data = mtcars),
      type = "total",
      iterations = 10
    ),
    regex = "merMod"
  )
})
