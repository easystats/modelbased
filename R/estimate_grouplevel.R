#' Group-specific parameters of mixed models random effects
#'
#' Extract random parameters of each individual group in the context of mixed
#' models, commonly referred to as BLUPs (Best Linear Unbiased Predictors).
#' Can be reshaped to be of the same dimensions as the original data,
#' which can be useful to add the random effects to the original data.
#'
#' @param model A mixed model with random effects.
#' @param type String, describing the type of estimates that should be returned.
#'   Can be `"random"`, `"total"`, or `"marginal"` (experimental).
#'   - If `"random"` (default), the coefficients correspond to the conditional
#'   estimates of the random effects (as they are returned by `lme4::ranef()`).
#'   They typically correspond to the deviation of each individual group from
#'   their fixed effect (assuming the random effect is also included as a fixed
#'   effect). As such, a coefficient close to 0 means that the participants'
#'   effect is the same as the population-level effect (in other words, it is
#'   "in the norm"). These estimates are typically the same as the "total" ones,
#'   but are simply expressed on a different scale: *relative* to the fixed effect
#'   vs. *absolute* coefficient values.
#'   - If `"total"`, it will return the sum of the random effect and its
#'   corresponding fixed effects, which internally relies on the `coef()` method
#'   (see `?coef.merMod`). The result includes only coefficients that have a
#'   random effect in their group and model component. `type = "total"` does not
#'   return uncertainty indices (such as SE and CI) for models from *lme4* or
#'   *glmmTMB*, as the necessary information to compute them is not yet
#'   available. For *lme4* models, set `iterations` to obtain bootstrapped
#'   standard errors and intervals. For Bayesian models, it is possible to
#'   compute them.
#'   - If `"marginal"` (experimental), it returns marginal group-level
#'   estimates. The random intercepts are computed using marginal means (see
#'   [estimate_means()]), and the random slopes using marginal effects (see
#'   [estimate_slopes()]). This method does not directly extract the parameters
#'   estimated by the model, but recomputes them using model predictions.
#'   By default, the function uses "typical" marginalization (`estimate = "typical"`).
#'   This results in estimates closely comparable to that when
#'   `type = "total"` (and identical to it when continuous predictors are
#'   mean-centered). Setting `estimate = "average"` instead returns each
#'   group's *actual* average predicted outcome, based on that group's own
#'   observed predictor distribution rather than a shared reference point
#'   (see below for details on this distinction). One
#'   benefit of `"marginal"` over `"total"`/`"random"` is interpretability for
#'   non-linear models (e.g. logistic or count GLMMs), since predictions are
#'   expressed on the response scale rather than the link scale. Note that
#'   group-level estimates here are not technically "intercepts" or model
#'   parameters, but marginal average levels and effects.
#' @param iterations Number of parametric bootstrap samples for `type = "total"`
#'   with an *lme4* model. The default, `NULL`, skips the bootstrap. Set a whole
#'   number of at least 2 to obtain standard errors and percentile intervals
#'   for the group-level coefficients from `lme4::bootMer()`. This can take
#'   long for large models or many iterations. For other types, this argument
#'   is forwarded to the estimation functions.
#' @param ci Confidence level of the intervals, between 0 and 1.
#' @param use_u Logical, passed to the `use.u` argument of `lme4::bootMer()`
#'   when bootstrapping total coefficients. If `TRUE` (default), the bootstrap
#'   simulates responses conditional on the estimated random effects of the
#'   observed groups. The intervals then refer to the coefficients of these
#'   groups. If `FALSE`, new random effects are drawn for each sample, and the
#'   intervals also include the variation between groups.
#' @param dispersion,test,diagnostic Arguments passed to
#'    [parameters::model_parameters()] for Bayesian models. By default, it won't
#'    return significance or diagnostic indices (as it is not typically very
#'    useful).
#' @param ... Other arguments passed to [parameters::model_parameters()] or [estimate_means()].
#'
#' @details
#' **Benefits of model-based group-level estimates:**
#'
#' Unlike raw group means, BLUPs apply shrinkage: they are a compromise between
#' the group estimate and the population estimate. This improves generalizability
#' and prevents overfitting.
#'
#' **What group-level estimates tell you:**
#'
#' Imagine the two following scenarios:
#' - Scenario 1: A reaction time task where each trial is assigned to a
#'   difficulty condition. It is a manipulated, balanced experimental condition.
#'   We have model like `rt ~ Condition + (Condition | Participant)`, where
#'   `Condition` (1-5) is assigned by the experiment, so every participant
#'   completes the same set of levels in the same proportions.
#' - Scenario 2: A reaction time task where participants rate each trial
#'   according to their own self-reported confidence - e.g.
#'   `rt ~ Confidence + (Confidence | Participant)`, where `Confidence` (1-5)
#'   is generated by the participant, and so varies by participant both in
#'   its average level (some participants report high confidence overall,
#'   some low) and in how strongly it relates to RT (some have strong
#'   metacognition - a steep slope - others don't).
#'
#' In **Scenario 1**, interpretation is straightforward and largely
#' insensitive to which method is used (`"random"`, `"total"`, or
#' `"marginal"`, with either `estimate` option). Because every participant
#' is exposed to the same balanced set of `Condition` levels, each
#' participant's own mean `Condition` already equals the grand mean. There
#' is no meaningful difference between evaluating at a shared reference
#' point versus at each participant's own observed values, so all
#' approaches converge on essentially the same answer: the random intercept
#' values tell us how fast or slow each participant is overall, and the random
#' slopes of Condition tell us how strongly each
#' participant's RT is affected by increasing difficulty, relative to the
#' population-level effect of Condition.
#'
#' In **Scenario 2**, this is no longer true, and the choice of method
#' changes what the random intercepts and slopes mean. Two
#' families of estimates emerge:
#' - `type = "total"`/`"random"`, and `type = "marginal"` with
#'   `estimate = "typical"` (default), all evaluate every participant at
#'   one *shared* reference point (the model's intercept, or the grand mean of
#'   `Confidence`, respectively). These target each participant's
#'   *intrinsic* characteristics - their personal regression line itself -
#'   independently of how often they happened to report a given confidence
#'   level. The trade-off is that this can be a counterfactual quantity:
#'   for a participant whose confidence ratings rarely approach the grand
#'   mean, "their predicted RT at average confidence" extrapolates beyond
#'   what they actually reported. The random intercept tells us how fast or
#'   slow this participant would intrinsically be at the same (hypothetical)
#'   confidence level, and the random slope of Confidence tells us how strongly
#'   their RT is intrinsically tied to their own confidence ratings - both
#'   independent of how often they happen to report high or low confidence.
#' - `type = "marginal"` with `estimate = "average"` instead evaluates each
#'   participant using *their own* observed distribution of `Confidence`.
#'   This avoids extrapolation, but it now conflates the participant's
#'   intrinsic regression parameters with their personal response style: a
#'   chronically high-confidence participant with a steep slope will get a
#'   marginal intercept reflecting *both* their baseline speed *and* their
#'   tendency to report high confidence, entangled into a single number. It
#'   is no longer a controlled, like-for-like comparison across
#'   participants. The random intercept tells us how fast or slow this
#'   participant actually was, on average, across the confidence levels
#'   they actually reported while the random slope tells us how strongly
#'   their RT tracks their own confidence ratings.
#'
#' As a rule of thumb: use `"total"`, `"random"`, or `"marginal"` with
#' `estimate = "typical"` when you want each group's *intrinsic*
#' characteristics, comparable on equal footing across groups. Use
#' `"marginal"` with `estimate = "average"` when you want each group's
#' *actual, as-observed* outcome, accepting that it may reflect a mix of
#' intrinsic effect and exposure or response style, especially when the predictors
#' values vary across random factor levels.
#'
#' @examplesIf all(insight::check_if_installed(c("see", "lme4"), quietly = TRUE)) && packageVersion("insight") > "1.1.0" && packageVersion("parameters") > "0.24.1"
#' # lme4 model
#' data(mtcars)
#' model <- lme4::lmer(mpg ~ hp + (1 | carb), data = mtcars)
#' random <- estimate_grouplevel(model)
#'
#' # Show group-specific effects
#' random
#'
#' # Visualize random effects
#' plot(random)
#'
#' # Reshape to wide data...
#' reshaped <- reshape_grouplevel(random, group = "carb", indices = c("Coefficient", "SE"))
#'
#' # ...and can be easily combined with the original data
#' alldata <- merge(mtcars, reshaped)
#'
#' # overall coefficients
#' r_tot <- estimate_grouplevel(model, type = "total")
#' cor(r_tot$Coefficient, random$Coefficient) # r = 1 (just a scale difference)
#'
#' # marginal coefficients
#' r_mar <- estimate_grouplevel(model, type = "marginal")
#' cor(r_mar$Coefficient, r_tot$Coefficient)
#'
#' # overall coefficients with parametric bootstrap intervals (lme4 only)
#' set.seed(1)
#' estimate_grouplevel(model, type = "total", iterations = 50)
#' @export
estimate_grouplevel <- function(model, ...) {
  UseMethod("estimate_grouplevel")
}


#' @rdname estimate_grouplevel
#' @export
estimate_grouplevel.default <- function(
  model,
  type = "random",
  iterations = NULL,
  ci = 0.95,
  use_u = TRUE,
  ...
) {
  # validate argument
  type <- insight::validate_argument(type, c("random", "total", "marginal"))

  bootstrap <- type == "total" && !is.null(iterations)
  if (bootstrap) {
    .validate_grouplevel_bootstrap(model, iterations)
  }

  # sanity check
  if (is.null(insight::find_random(model))) {
    insight::format_error("Model must be a mixed model with random effects.")
  }

  # Extract params
  effect_type <- if (type == "random") "grouplevel" else "total"
  if (type != "total" && !missing(iterations)) {
    params <- parameters::model_parameters(model, effects = effect_type, ci = ci, iterations = iterations, ...)
  } else {
    params <- parameters::model_parameters(model, effects = effect_type, ci = ci, ...)
  }

  if (type %in% c("random", "total")) {
    # get cleaned parameter names with additional information
    clean_parameters <- attributes(params)$clean_parameters

    # Re-add info
    if (!"Group" %in% names(params) && !is.null(clean_parameters)) {
      params$Group <- clean_parameters$Group
    }
    if (!"Level" %in% names(params) && !is.null(clean_parameters)) {
      params$Level <- clean_parameters$Cleaned_Parameter
    }

    # TODO: improve / add new printing that groups by group/level?
    random <- as.data.frame(params)

    # Remove columns with only NaNs (as these are probably those of fixed effects)
    random[vapply(random, function(x) all(is.na(x)), TRUE)] <- NULL
  } else if (type == "marginal") {
    # EXPERIMENTAL
    random <- .grouplevel_marginal(model, ci = ci, iterations = iterations, ...)
  }

  # Clean and Reorganize columns
  random <- .clean_grouplevel(random)

  # Sort
  random <- .sort_random_effects(random)

  # bootstrapped uncertainty for total coefficients
  if (bootstrap) {
    random <- .grouplevel_bootstrap(model, random, iterations, ci, use_u)
  }

  # add data and attributes
  .add_grouplevel_attributes(model, type, params, random)
}


#' @rdname estimate_grouplevel
#' @export
estimate_grouplevel.brmsfit <- function(
  model,
  type = "random",
  dispersion = TRUE,
  test = NULL,
  diagnostic = NULL,
  ...
) {
  # validate argument
  type <- insight::validate_argument(type, c("random", "total"))

  # sanity check
  if (is.null(insight::find_random(model))) {
    insight::format_error("Model must be a mixed model with random effects.")
  }

  # Extract params
  params <- parameters::model_parameters(
    model,
    effects = ifelse(type == "random", "grouplevel", "total"),
    dispersion = dispersion,
    test = test,
    diagnostic = diagnostic,
    ...
  )

  if (type == "total") {
    # brms::coef() repeats fixed-only coefficients for each grouping factor.
    random_terms <- lapply(brms::ranef(model), function(x) dimnames(x)[[3L]])
    component <- ifelse(params$Component == "zero_inflated", "zi", params$Component)
    model_terms <- ifelse(component == "conditional", params$Parameter, paste0(component, "_", params$Parameter))
    group_rows <- split(seq_len(nrow(params)), params$Group)
    keep <- rep(FALSE, nrow(params))
    for (group in names(group_rows)) {
      rows <- group_rows[[group]]
      keep[rows] <- model_terms[rows] %in% random_terms[[group]]
    }
    params <- params[keep, , drop = FALSE]
  }

  # get cleaned parameter names with additional information
  clean_parameters <- attributes(params)$clean_parameters

  # match parameters
  if (!is.null(clean_parameters)) {
    # fmt: skip
    clean_parameters <- clean_parameters[clean_parameters$Parameter %in% params$Parameter, , drop = FALSE]
  }

  # Re-add info
  if (!"Group" %in% names(params) && !is.null(clean_parameters)) {
    params$Group <- clean_parameters$Group
  }
  if (!"Level" %in% names(params) && !is.null(clean_parameters)) {
    params$Level <- clean_parameters$Cleaned_Parameter
  }

  # TODO: improve / add new printing that groups by group/level?
  random <- as.data.frame(params)

  # Remove columns with only NaNs (as these are probably those of fixed effects)
  random[vapply(random, function(x) all(is.na(x)), TRUE)] <- NULL

  # Clean and Reorganize columns
  random <- .clean_grouplevel(random)

  # Clean-up brms output
  if (type == "random") {
    # Save brms name (just in case)
    random$Name <- random$Parameter
    # Filter out non-random effects
    random <- random[startsWith(random$Parameter, "r_"), ]
    # Remove Group from Level
    random$Level <- sapply(seq_len(nrow(random)), function(i) {
      gsub(paste0("^", random$Group[i], "\\."), "", random$Level[i])
    })
    # Find the group name (what follows "r_" and before the first "[" or "__")
    random$Group <- gsub("^r_(.*?)(\\[.*|__.*)", "\\1", random$Name)
    # Keep Parameter what's in between [ and ]
    random$Parameter <- gsub("^r_.*?\\[(.*?)\\].*", "\\1", random$Name)
    # Remove Level from it
    random$Parameter <- sapply(seq_len(nrow(random)), function(i) {
      gsub(paste0("^", random$Level[i], "\\,"), "", random$Parameter[i])
    })
    # remove temporary name column
    random$Name <- NULL
  }

  # Sort
  random <- .sort_random_effects(random)

  # add data and attributes
  .add_grouplevel_attributes(model, type, params, random)
}


#' @export
estimate_grouplevel.stanreg <- function(
  model,
  type = "random",
  dispersion = TRUE,
  test = NULL,
  diagnostic = NULL,
  ...
) {
  # validate argument
  type <- insight::validate_argument(type, c("random", "total"))

  # sanity check
  if (is.null(insight::find_random(model))) {
    insight::format_error("Model must be a mixed model with random effects.")
  }

  # Extract params
  params <- parameters::model_parameters(
    model,
    effects = ifelse(type == "random", "grouplevel", "total"),
    dispersion = dispersion,
    test = test,
    diagnostic = diagnostic,
    drop = "^Sigma\\[",
    ...
  )

  # get cleaned parameter names with additional information
  clean_parameters <- attributes(params)$clean_parameters

  ## TODO: for now, rstanarm has no random effects on the sigma parameter
  ## however, if this changes, we need another solution here (and in
  ## insight::clean_parameter())
  if (!is.null(clean_parameters)) {
    # fix for rstanarm, which contains a sigma columns
    # fmt: skip
    clean_parameters <- clean_parameters[clean_parameters$Component != "sigma" & !startsWith(clean_parameters$Parameter, "Sigma["), , drop = FALSE]
    # fmt: skip
    clean_parameters <- clean_parameters[clean_parameters$Parameter %in% params$Parameter, , drop = FALSE]

    params$Parameter <- insight::trim_ws(sub(":.*", "", clean_parameters$Group))
    params$Group <- insight::trim_ws(sub("^[^:]*:", "", clean_parameters$Group))
    params$Level <- insight::trim_ws(sub(
      "^[^:]*:",
      "",
      clean_parameters$Cleaned_Parameter
    ))
  }

  # TODO: improve / add new printing that groups by group/level?
  random <- as.data.frame(params)

  # Remove columns with only NaNs (as these are probably those of fixed effects)
  random[vapply(random, function(x) all(is.na(x)), TRUE)] <- NULL

  # Clean and Reorganize columns
  random <- .clean_grouplevel(random)

  # Sort
  random <- .sort_random_effects(random)

  # add data and attributes
  .add_grouplevel_attributes(model, type, params, random)
}


# helpers ----------------------------------------------------------

.add_grouplevel_attributes <- function(model, type, params, random) {
  model_data <- insight::get_data(model, source = "mf", verbose = FALSE)
  model_random <- insight::find_random(model, split_nested = TRUE, flatten = TRUE)

  # Assign new class
  attr(random, "type") <- type
  attr(random, "model") <- model
  attr(random, "parameters") <- params
  attr(random, "coef_name") <- intersect(
    .valid_coefficient_names(model),
    colnames(random)
  )
  attr(random, "data") <- .safe(model_data[model_random])

  class(random) <- c("estimate_grouplevel", class(random))
  random
}


.clean_grouplevel <- function(random) {
  row.names(random) <- NULL
  random$Effects <- NULL
  if (
    "Component" %in%
      names(random) &&
      insight::has_single_value(random$Component, remove_na = TRUE) &&
      unique(random$Component) == "conditional"
  ) {
    random$Component <- NULL
  }

  # Reorganize columns
  random <- datawizard::data_relocate(
    random,
    c("Component", "Group", "Level", "Parameter"),
    verbose = FALSE
  )
  random
}


.sort_random_effects <- function(random) {
  if ("Component" %in% names(random)) {
    random <- random[
      order(
        random$Component,
        random$Group,
        datawizard::coerce_to_numeric(random$Level),
        random$Parameter
      ),
    ]
  } else {
    random <- random[
      order(random$Group, datawizard::coerce_to_numeric(random$Level), random$Parameter),
    ]
  }
  random
}


# Bootstrap ---------------------------------------------------------------

.validate_grouplevel_bootstrap <- function(model, iterations) {
  if (!inherits(model, "merMod")) {
    insight::format_error("Bootstrapped total coefficients are only available for models of class `merMod`.")
  }
  if (
    !is.numeric(iterations) ||
      length(iterations) != 1L ||
      !is.finite(iterations) ||
      iterations < 2 ||
      iterations != trunc(iterations)
  ) {
    insight::format_error("`iterations` must be a whole number of at least 2.")
  }
}

# Parametric bootstrap of the group-level coefficients of lme4 models. Returns
# `random` with the columns SE, CI, CI_low and CI_high added after Coefficient.
.grouplevel_bootstrap <- function(model, random, iterations, ci, use_u = TRUE) {
  insight::check_if_installed("lme4")

  # coefficients as named vector, name = "group|level|parameter"
  flat_coef <- function(m) {
    cf <- stats::coef(m)
    out <- unlist(lapply(names(cf), function(g) {
      d <- as.matrix(cf[[g]])
      stats::setNames(
        as.vector(d),
        paste(g, rep(rownames(d), ncol(d)), rep(colnames(d), each = nrow(d)), sep = "|")
      )
    }))
    out
  }

  boot <- lme4::bootMer(
    model,
    FUN = flat_coef,
    nsim = iterations,
    use.u = use_u,
    type = "parametric"
  )

  # match bootstrapped coefficients to rows of the result
  key <- paste(random$Group, random$Level, random$Parameter, sep = "|")
  idx <- match(key, names(boot$t0), nomatch = 0L)
  if (any(idx == 0L)) {
    insight::format_warning("Could not compute bootstrapped intervals for all group-level coefficients.")
  }
  probs <- c((1 - ci) / 2, 1 - (1 - ci) / 2)
  stats_boot <- vapply(
    idx,
    function(i) {
      if (i == 0L) {
        return(rep(NA_real_, 3L))
      }
      v <- boot$t[, i]
      c(stats::sd(v, na.rm = TRUE), stats::quantile(v, probs, na.rm = TRUE, names = FALSE))
    },
    numeric(3L)
  )

  random$SE <- stats_boot[1, ]
  random$CI <- ci
  random$CI_low <- stats_boot[2, ]
  random$CI_high <- stats_boot[3, ]
  datawizard::data_relocate(
    random,
    c("SE", "CI", "CI_low", "CI_high"),
    after = "Coefficient",
    verbose = FALSE
  )
}


# Experimental ------------------------------------------------------------

.grouplevel_marginal <- function(model, estimate = "typical", ...) {
  insight::check_if_installed("lme4")

  out <- list()

  # TODO: currently only takes random effects for main component into account
  # we could also look for random effects in zero-inflated, dispersion, etc.

  # Analyze random effect structure
  randomgroups <- insight::find_random(model, split_nested = TRUE)$random
  # extract random slopes and their related grouping variable
  randomslopes <- list()
  p <- lme4::ranef(model)
  for (g in names(p)) {
    s <- names(p[[g]])[names(p[[g]]) != "(Intercept)"]

    # Only pick non-factor random slopes for now
    # TODO: correctly deal with the case when the random slope is a factor
    pred <- insight::find_predictors(model, effects = "all", flatten = TRUE)
    s <- s[s %in% pred]

    if (length(s) > 0) {
      randomslopes[[g]] <- s
    }
  }

  # Extract coefs
  for (g in randomgroups) {
    intercepts <- estimate_means(
      model,
      by = g,
      include_random = TRUE,
      estimate = estimate,
      ...
    )
    out[[g]] <- data.frame(
      Group = g,
      Level = intercepts[[g]],
      Parameter = "(Intercept)",
      Coefficient = intercepts$Mean,
      CI_low = intercepts$CI_low,
      CI_high = intercepts$CI_high,
      stringsAsFactors = FALSE
    )

    if (g %in% names(randomslopes)) {
      for (s in randomslopes[[g]]) {
        slopes <- estimate_slopes(
          model,
          by = g,
          trend = s,
          include_random = TRUE,
          estimate = estimate,
          ...
        )
        out[[paste(g, s, sep = "_")]] <- data.frame(
          Group = g,
          Level = slopes[[g]],
          Parameter = s,
          Coefficient = slopes$Slope,
          CI_low = slopes$CI_low,
          CI_high = slopes$CI_high,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  params <- do.call(rbind, out)
  row.names(params) <- NULL

  # TODO: robustify this function and integrate into the above

  params
}
