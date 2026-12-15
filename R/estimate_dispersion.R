#' Estimate the dispersion or zero-inflation component of a model
#'
#' `estimate_dispersion()` and `estimate_zeroinflation()` are wrappers around
#' [estimate_means()]. They compute model-based estimates of the dispersion
#' parameter and of the zero-inflation probability for the levels of the
#' variables in `by`.
#'
#' @inheritParams estimate_means
#' @param predict The type of prediction that is passed to [estimate_means()].
#' By default, it is chosen from the model class. For `estimate_dispersion()`,
#' `"disp"` is used for models from package **glmmTMB**. For
#' `estimate_zeroinflation()`, `"zprob"` is used for **glmmTMB** models and
#' `"zero"` for zero-inflated and hurdle models from package **pscl**. Use
#' `"zlink"` to get zero-inflation estimates on the link-scale. Other models
#' need an explicit `predict` value.
#' @param ... Other arguments passed to [estimate_means()].
#'
#' @return An object of class `estimate_means`.
#'
#' @seealso [estimate_means()]
#'
#' @examplesIf insight::check_if_installed("glmmTMB", quietly = TRUE) && insight::check_if_installed("marginaleffects", quietly = TRUE)
#' library(glmmTMB)
#' data(Salamanders)
#' m <- glmmTMB(
#'   count ~ spp + mined,
#'   ziformula = ~mined,
#'   dispformula = ~spp,
#'   family = nbinom2,
#'   data = Salamanders
#' )
#' estimate_dispersion(m, by = "spp")
#' estimate_zeroinflation(m, by = "mined")
#' @export
estimate_dispersion <- function(
  model,
  by = "auto",
  predict = NULL,
  ci = 0.95,
  ...
) {
  if (is.null(predict)) {
    if (inherits(model, "glmmTMB")) {
      predict <- "disp"
    } else {
      insight::format_error(
        "`estimate_dispersion()` needs an explicit `predict` value for models of this class."
      )
    }
  }
  estimate_means(model, by = by, predict = predict, ci = ci, ...)
}


#' @rdname estimate_dispersion
#' @export
estimate_zeroinflation <- function(
  model,
  by = "auto",
  predict = NULL,
  ci = 0.95,
  ...
) {
  if (is.null(predict)) {
    if (inherits(model, "glmmTMB")) {
      predict <- "zprob"
    } else if (inherits(model, c("zeroinfl", "hurdle"))) {
      predict <- "zero"
    } else {
      insight::format_error(
        "`estimate_zeroinflation()` needs an explicit `predict` value for models of this class."
      )
    }
  }
  estimate_means(model, by = by, predict = predict, ci = ci, ...)
}
