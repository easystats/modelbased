# back-transform from link-scale? this functions is...
# - only called for means, not contrasts, because for contrasts we rely on
#   the delta-method for SEs on the response scale
# - only called when `type` (i.e. `predict`) is "response" AND the model class
#   has a "link" prediction type
.backtransform_predictions <- function(means, model, predict_args, ci, df = Inf) {
  # In `.get_marginaleffects_type_argument()`, where we set the `predict`
  # argument, we check whether response-scale is requested - if so, we set
  # predict-type to "link" and now backtransform predictions and CIs
  if (isTRUE(predict_args$backtransform) && all(c("conf.low", "conf.high", "estimate") %in% colnames(means))) {
    # extract link-inverse
    linv <- predict_args$link_inverse
    # if we have a standard error column, we need to back-transform this as well
    if ("std.error" %in% colnames(means)) {
      # define factor for multiplying SE
      alpha <- (1 + ci) / 2
      t_crit <- stats::qt(alpha, df = df)
      # first transform CI, then SE and finally estimates. this order is
      # required - e.g., SE would be wrong if we backtransform estimate first
      conf_low <- linv(means$estimate - t_crit * means$std.error)
      conf_high <- linv(means$estimate + t_crit * means$std.error)
      mu_eta <- attr(linv, "mu.eta", exact = TRUE)
      if (is.null(mu_eta)) {
        mu_eta <- .safe(insight::get_family(model)$mu.eta)
      }
      if (is.null(mu_eta)) {
        mu_eta <- function(eta) {
          eps <- 1e-6 * pmax(1, abs(eta))
          (linv(eta + eps) - linv(eta - eps)) / (2 * eps)
        }
      }
      means$std.error <- abs(mu_eta(means$estimate)) * means$std.error
    } else {
      # for some models, we have no std.error, so just transform CIs
      conf_low <- linv(means$conf.low)
      conf_high <- linv(means$conf.high)
    }
    # swap CI bounds for decreasing inverse links (e.g. Gamma inverse)
    swap <- !is.na(conf_low) & !is.na(conf_high) & conf_low > conf_high
    means$conf.low <- ifelse(swap, conf_high, conf_low)
    means$conf.high <- ifelse(swap, conf_low, conf_high)
    means$estimate <- linv(means$estimate)
  }

  means
}


# internal to return possibly bias correct link-function
.link_inverse <- function(model = NULL,
                          bias_correction = FALSE,
                          residual_variance = NULL,
                          verbose = TRUE,
                          ...) {
  if (isTRUE(bias_correction)) {
    dots <- list(...)
    if (!is.null(dots$sigma) && !is.na(dots$sigma)) {
      residual_variance <- dots$sigma^2
    }
    bc <- .bias_correction(model, residual_variance, verbose, ...)
    l <- bc$linkinv
    mu_eta <- bc$mu.eta
    if (is.null(l)) {
      l <- insight::link_inverse(model)
      mu_eta <- .safe(insight::get_family(model)$mu.eta)
    }
  } else {
    l <- insight::link_inverse(model)
    mu_eta <- .safe(insight::get_family(model)$mu.eta)
  }
  if (!is.null(l) && !is.null(mu_eta)) {
    attr(l, "mu.eta") <- mu_eta
  }
  l
}


# bias correction applies to mixed models, or if users provide the variance.
# Only then, `predict` switches to the link-scale with back-transformation
.bias_correction_applies <- function(model, dots) {
  if (!isTRUE(dots$bias_correction)) {
    return(FALSE)
  }
  user_variance <- (!is.null(dots$sigma) && !is.na(dots$sigma)) ||
    !is.null(dots$residual_variance)
  user_variance || insight::is_mixed_model(model)
}


# apply bias-correction for back-transformation of predictions on the link-scale
# we want sigma^2 (residual_variance) here to calculate the correction
.bias_correction <- function(model = NULL, residual_variance = NULL, verbose = TRUE, ...) {
  # we need a model object
  if (is.null(model)) {
    return(NULL)
  }
  # extract residual variance, if not provided. Without random effects, the
  # link function only relates the linear predictor to the mean, so the
  # back-transformed prediction is already the mean and needs no correction.
  # A user-provided `sigma` or `residual_variance` is always used.
  if (is.null(residual_variance)) {
    if (!insight::is_mixed_model(model)) {
      if (verbose) {
        insight::format_alert(
          "Bias correction only applies to mixed models. No bias adjustment carried out.",
          "To apply it anyway, set `sigma` or `residual_variance`."
        )
      }
      return(NULL)
    }
    residual_variance <- .get_residual_variance(model, ...) # returns sigma^2
  }
  # we need the variance. `insight::get_variance()` can fail for mixed models,
  # for instance for singular fits or unsupported model classes
  if (is.null(residual_variance)) {
    if (verbose) {
      insight::format_alert(
        "Could not extract the random-effect variance to apply the bias correction. No bias adjustment carried out.", # nolint
        "Set `sigma` or `residual_variance` to apply the correction with a known variance."
      )
    }
    return(NULL)
  }

  # extract current link function
  link <- .safe(insight::get_family(model))
  # we need a link function
  if (is.null(link)) {
    if (verbose) {
      insight::format_alert("Could not extract information about the model's link-function to apply bias correction. No bias adjustment carried out.") # nolint
    }
    return(NULL)
  }

  link$inv <- link$linkinv
  link$der <- link$mu.eta
  link$residual_variance <- residual_variance / 2

  link$der2 <- function(eta) {
    with(link, 1000 * (der(eta + 5e-4) - der(eta - 5e-4)))
  }
  link$linkinv <- function(eta) {
    with(link, inv(eta) + residual_variance * der2(eta))
  }
  link$mu.eta <- function(eta) {
    with(link, der(eta) + 1000 * residual_variance * (der2(eta + 5e-4) - der2(eta - 5e-4)))
  }
  link
}


.get_residual_variance <- function(x, ...) {
  # total variance of the random effects on the link scale, as recommended in
  # the emmeans vignette "transformations" (section on bias adjustment in
  # GLMMs). `var.random` excludes observation-level random effects (OLRE), and
  # `var.dispersion` is the variance of the OLRE terms (zero without OLRE). So
  # the sum counts each variance component once. `var.dispersion` contains no
  # distributional dispersion parameters, such as theta of negative binomial
  # models, which do not shift the conditional mean.
  variances <- .safe(insight::get_variance(x, verbose = FALSE))
  if (is.null(variances) || is.null(variances$var.random)) {
    return(NULL)
  }
  out <- variances$var.random
  if (!is.null(variances$var.dispersion) && !is.na(variances$var.dispersion)) {
    out <- out + variances$var.dispersion
  }
  if (is.na(out)) {
    return(NULL)
  }
  as.numeric(out)
}
