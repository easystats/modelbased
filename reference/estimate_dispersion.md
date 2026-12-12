# Estimate the dispersion or zero-inflation component of a model

`estimate_dispersion()` and `estimate_zeroinflation()` are wrappers
around
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md).
They compute model-based estimates of the dispersion parameter and of
the zero-inflation probability for the levels of the variables in `by`.

## Usage

``` r
estimate_dispersion(model, by = "auto", predict = NULL, ci = 0.95, ...)

estimate_zeroinflation(model, by = "auto", predict = NULL, ci = 0.95, ...)
```

## Arguments

- model:

  A statistical model.

- by:

  The (focal) predictor variable(s) at which to evaluate the desired
  effect / mean / contrasts. Other predictors of the model that are not
  included here will be collapsed and "averaged" over (the effect will
  be estimated across them). `by` can be a character (vector) naming the
  focal predictors, optionally including representative values or levels
  at which focal predictors are evaluated (e.g., `by = "x = c(1, 2)"`).
  When `estimate` is *not* `"average"`, the `by` argument is used to
  create a "reference grid" or "data grid" with representative values
  for the focal predictors. In this case, `by` can also be list of named
  elements. See details in
  [`insight::get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html)
  to learn more about how to create data grids for predictors of
  interest. For
  [`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md),
  `by` defaults to `"auto"`, which automatically selects the first focal
  predictor found in the model. If `by = NULL`, the grand mean of the
  response is predicted. For frequentist ordinal models (for example
  from [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) or
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html)), `by`
  can also name the response with values, for example
  `by = c("x", "y = c('low', 'high')")`, or as an element of a list or a
  column of a data frame, for example
  `by = list(x = c(1, 2), y = "low")`.
  [`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md),
  [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)
  and
  [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)
  then keep only the rows of these response categories. This filter
  works with `backend = "emmeans"` and `predict = "prob"` (the default).

- predict:

  The type of prediction that is passed to
  [`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md).
  By default, it is chosen from the model class. For
  `estimate_dispersion()`, `"disp"` is used for models from package
  **glmmTMB**. For `estimate_zeroinflation()`, `"zprob"` is used for
  **glmmTMB** models and `"zero"` for zero-inflated and hurdle models
  from package **pscl**. Use `"zlink"` to get zero-inflation estimates
  on the link-scale. Other models need an explicit `predict` value.

- ci:

  Confidence Interval (CI) level. Must be numeric between 0 and 1.
  Defaults to `0.95`. Use `NULL` to suppress calculation of standard
  errors and confidence intervals.

- ...:

  Other arguments passed to
  [`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md).

## Value

An object of class `estimate_means`.

## See also

[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md)

## Examples

``` r
library(glmmTMB)
data(Salamanders)
m <- glmmTMB(
  count ~ spp + mined,
  ziformula = ~mined,
  dispformula = ~spp,
  family = nbinom2,
  data = Salamanders
)
estimate_dispersion(m, by = "spp")
#> Conditional Predictions
#> 
#> spp   | Mean |   SE |        95% CI |    z
#> ------------------------------------------
#> GP    | 2.12 | 1.06 | [ 0.04, 4.20] | 1.99
#> PR    | 0.29 | 0.15 | [-0.01, 0.59] | 1.92
#> DM    | 2.22 | 1.13 | [ 0.00, 4.43] | 1.96
#> EC-A  | 0.55 | 0.26 | [ 0.04, 1.06] | 2.10
#> EC-L  | 0.94 | 0.28 | [ 0.39, 1.48] | 3.35
#> DES-L | 2.27 | 1.11 | [ 0.10, 4.44] | 2.05
#> DF    | 1.48 | 0.65 | [ 0.20, 2.77] | 2.27
#> 
#> Variable predicted: count
#> Predictors modulated: spp
#> Predictors averaged over a balanced grid: mined
#> Standard errors and confidence intervals are based on the delta method.
#> Predictions are on the disp-scale.
#> 
estimate_zeroinflation(m, by = "mined")
#> Conditional Predictions
#> 
#> mined | Probability |   SE |        95% CI |    z
#> -------------------------------------------------
#> yes   |        0.65 | 0.06 | [ 0.52, 0.77] | 9.95
#> no    |        0.10 | 0.05 | [-0.01, 0.20] | 1.81
#> 
#> Variable predicted: count
#> Predictors modulated: mined
#> Predictors averaged over a balanced grid: spp
#> Standard errors and confidence intervals are based on the delta method.
#> Predictions are on the zprob-scale.
#> 
```
