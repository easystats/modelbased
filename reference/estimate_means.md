# Estimate Marginal Means (Model-based average at each factor level)

Estimate average values of the response variable at each factor level or
at representative values, respectively at values defined in a "data
grid" or "reference grid". For plotting, check the examples in
[`visualisation_recipe.estimate_predicted()`](https://easystats.github.io/modelbased/reference/visualisation_recipe.estimate_predicted.md).
See also other related functions such as
[`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)
and
[`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md).

Proper interpretation of the output requires understanding the
assumptions behind your model predictions and which target quantity they
refer to. We therefore strongly recommend thoroughly reading:

- the documentation for the `estimate` argument,

- the vignette on [marginalization
  methods](https://easystats.github.io/modelbased/articles/technical_marginalization.html),
  and

- the specific considerations for [mixed
  models](https://easystats.github.io/modelbased/articles/mixed_models.html).

## Usage

``` r
estimate_means(
  model,
  by = "auto",
  predict = NULL,
  ci = 0.95,
  estimate = NULL,
  transform = NULL,
  iterations = NULL,
  keep_iterations = FALSE,
  backend = NULL,
  verbose = TRUE,
  ...
)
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
  interest. For `estimate_means()`, `by` defaults to `"auto"`, which
  automatically selects the first focal predictor found in the model. If
  `by = NULL`, the grand mean of the response is predicted. For
  frequentist ordinal models (for example from
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) or
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html)), `by`
  can also name the response with values, for example
  `by = c("x", "y = c('low', 'high')")`, or as an element of a list or a
  column of a data frame, for example
  `by = list(x = c(1, 2), y = "low")`. `estimate_means()`,
  [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)
  and
  [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)
  then keep only the rows of these response categories. This filter
  works with `backend = "emmeans"` and `predict = "prob"` (the default).

- predict:

  Is passed to the `type` argument in
  [`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
  (when `backend = "emmeans"`) or in
  [`marginaleffects::avg_predictions()`](https://rdrr.io/pkg/marginaleffects/man/predictions.html)
  (when `backend = "marginaleffects"`). Valid options for `predict` are:

  - `backend = "marginaleffects"`: `predict` can be `"response"`,
    `"link"`, `"inverse_link"` or any valid `type` option supported by
    model's class [`predict()`](https://rdrr.io/r/stats/predict.html)
    method (e.g., for zero-inflation models from package **glmmTMB**,
    you can choose `predict = "zprob"` or `predict = "conditional"`
    etc., see
    [glmmTMB::predict.glmmTMB](https://rdrr.io/pkg/glmmTMB/man/predict.glmmTMB.html)).
    By default, when `predict = NULL`, the most appropriate
    transformation is selected, which usually returns predictions or
    contrasts on the response-scale. The `"inverse_link"` is a special
    option, comparable to *marginaleffects*' `invlink(link)` option. It
    will calculate predictions on the link scale and then back-transform
    to the response scale.

  - `backend = "emmeans"`: `predict` can be `"response"`, `"link"`,
    `"mu"`, `"unlink"`, or `"log"`. If `predict = NULL` (default), the
    most appropriate transformation is selected (which usually is
    `"response"`). See also [this
    vignette](https://CRAN.R-project.org/package=emmeans/vignettes/transformations.html).
    For ordinal models (e.g. from
    [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) or
    [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html)),
    `estimate_means()`,
    [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)
    and
    [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)
    also accept the ordinal modes of *emmeans*: `"prob"`, `"cum.prob"`,
    `"exc.prob"`, `"linear.predictor"`, `"latent"` and `"mean.class"`
    (see
    [`vignette("models", package = "emmeans")`](https://rvlenth.github.io/emmeans/articles/models.html)).
    For these models, the default is `"prob"`, which returns one
    probability per response category (column `Response`). The modes
    `"cum.prob"`, `"exc.prob"` and `"linear.predictor"` return one value
    per threshold (column `Threshold`). For modes with response
    categories or thresholds, contrasts compare the focal levels within
    each one, unless `contrast` names the response. For
    [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md),
    the slopes for `"prob"` and `"mean.class"` are computed from the
    slopes of the cumulative probabilities.

  See also section *Predictions on different scales*.

- ci:

  Confidence Interval (CI) level. Must be numeric between 0 and 1.
  Defaults to `0.95`. Use `NULL` to suppress calculation of standard
  errors and confidence intervals.

- estimate:

  The `estimate` argument determines how predictions are averaged
  ("marginalized") over variables not specified in `by` or `contrast`
  (non-focal predictors). It controls whether predictions represent a
  "specific" or "typical" individual (*conditional*, *individual-level*
  predictions), or an "average" individual from the sample, or an
  "counterfactual" individual from a broader population (*marginal*,
  *population-level* predictions).

  **Conditional Predictions based on artificially constructed reference
  grids**

  - `"specific"`: The estimated means represent a rather "theoretical"
    view of the data. A prediction is made for a specific individual
    from the sample (i.e., a very specific combination of predictor
    values). This answers the question about the expected average value
    of the target variable for a *specific* observation.

  - `"typical"` (Default): Calculates predictions for a balanced data
    grid representing all combinations of focal predictor levels
    (specified in `by`). For non-focal numeric predictors, it uses the
    mean; for non-focal categorical predictors, it marginalizes
    (averages) over the levels. This represents a "typical" observation
    based on the data grid and is useful for comparing groups. It
    answers: "What would the average outcome be for a 'typical'
    observation?". This is the default approach when estimating marginal
    means using the *emmeans* package.

  **Marginal predictions based on actual empirical observations**

  - `"average"`: Calculates predictions for each observation in the
    sample and then averages these predictions within each group defined
    by the focal predictors. This reflects the sample's actual
    distribution of non-focal predictors, not a balanced grid. It
    answers: "What is the predicted value for an average observation in
    my data?"

  - `"population"`: "Clones" each observation, creating copies with all
    possible combinations of focal predictor levels. It then averages
    the predictions across these "counterfactual" observations
    (non-observed permutations) within each group. This extrapolates to
    a hypothetical broader population, considering "what if" scenarios.
    It answers: "What is the predicted response for the 'average'
    observation in a broader possible target population?" This approach
    mimics a "pseudo-randomization" and hence can be more apt to
    generalize, which should be used for **G-computation** (causal
    inference, see *Chatton and Rohrer 2024*). `"counterfactual"` is an
    alias for `"population"`.

  You can set a default option for the `estimate` argument via
  [`options()`](https://rdrr.io/r/base/options.html), e.g.
  `options(modelbased_estimate = "average")`.

  **Note following limitations:**

  - Especially for continuous predictors, `estimate = "average"` may
    produce erratic-looking outputs, because it calculates the average
    based only on the data points that actually exist. This is in
    particular important for two or more focal predictors, because it
    doesn't generate a *complete* grid of all theoretical combinations
    of predictor values. Consequently, the output may not include all
    the values. To resolve this, you may provide a defined data grid via
    the `data` argument containing the values of interest.

  - For the same reason, *conditional* predictions or
    `estimate = "population"` typically yield smoother curves in
    **visualizations** for continuous focal predictors, whereas
    *marginal* predictions with `estimate = "average"` may introduce
    noisy visual artifacts.

  - Filtering the output at values of continuous predictors, e.g.
    `by = "x=1:5"`, in combination with `estimate = "average"` may
    result in returning an empty data frame because the requested values
    may not overlap with existing data. In such cases, you can use
    `estimate = "typical"` or use the `newdata` argument to provide a
    data grid of predictor values at which to evaluate predictions.

  - `estimate = "population"` is not available for
    [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md).

- transform:

  A function applied to predictions and confidence intervals to (back-)
  transform results, which can be useful in case the regression model
  has a transformed response variable (e.g., `lm(log(y) ~ x)`). For
  Bayesian models, this function is applied to individual draws from the
  posterior distribution, before computing summaries. Can also be
  `TRUE`, in which case
  [`insight::get_transformation()`](https://easystats.github.io/insight/reference/get_transformation.html)
  is called to determine the appropriate transformation-function. Note
  that no standard errors are returned when transformations are applied.

- iterations:

  This argument has three distinct effects, depending on the context:

  - When `effectsize = "boot"`, it defines the number of bootstrap
    resamples used to calculate the effect size (via
    [`bootES::bootES()`](https://rdrr.io/pkg/bootES/man/bootES.html)),
    defaulting to `200`.

  - For Bayesian models in `estimate_means()`,
    [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md),
    or
    [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)
    (with `backend = "marginaleffects"`), it is passed to the `ndraws`
    argument of the underlying `marginaleffects` functions and defines
    the number of posterior draws to sample.

  - For non-Bayesian models, setting `iterations` to a non-`NULL` value
    triggers an additional call to
    [`marginaleffects::inferences()`](https://rdrr.io/pkg/marginaleffects/man/inferences.html)
    (with `R = iterations`) to compute standard errors and confidence
    intervals based on bootstrapping or simulations. In this case, you
    can also specify the `method` argument, which can be one of `"boot"`
    (default), `"fwb"`, `"rsample"`, or `"simulation"`. Optionally, you
    can also pass `ci_method` (via `...`) to specify the type of
    interval to construct, depending on `method`:

    - `method = "boot"`: `"quantile"`, `"norm"`, `"basic"`, or `"bca"`

    - `method = "fwb"`: `"quantile"`, `"norm"`, `"wald"`, `"basic"`,
      `"bc"`, or `"bca"`

    - `method = "rsample"`: `"quantile"` or `"bca"`

    - `method = "simulation"`: `"quantile"` or `"wald"`

  Defaults to `NULL` (for Bayesian models, all posterior draws are used;
  for non-Bayesian models, no bootstrapping is performed). Note that
  `ndraws` currently only has an effect for Bayesian models fit with
  **brms** or **MCMCglmm**. For non-Bayesian models, if argument
  `centrality` is specified, bootstrapped samples will be treated as
  posterior draws, which returns the same statistics as for Bayesian
  models (by default, `pd` and `ROPE`).

- keep_iterations:

  If `TRUE`, will keep all iterations (draws) of bootstrapped or
  Bayesian models. They will be added as additional columns named
  `iter_1`, `iter_2`, and so on. If `keep_iterations` is a positive
  number, only as many columns as indicated in `keep_iterations` will be
  added to the output. You can reshape them to a long format by running
  [`bayestestR::reshape_iterations()`](https://easystats.github.io/bayestestR/reference/reshape_iterations.html).

- backend:

  Whether to use `"marginaleffects"` (default) or `"emmeans"` as a
  backend. Results are usually very similar. The major difference will
  be found for mixed models, where `backend = "marginaleffects"` will
  also average across random effects levels, producing "marginal
  predictions" (instead of "conditional predictions", see Heiss 2022).

  Another difference is that `backend = "marginaleffects"` will be
  slower than `backend = "emmeans"`. For most models, this difference is
  negligible. However, in particular complex models or large data sets
  fitted with *glmmTMB* can be significantly slower.

  You can set a default backend via
  [`options()`](https://rdrr.io/r/base/options.html), e.g. use
  `options(modelbased_backend = "emmeans")` to use the **emmeans**
  package or `options(modelbased_backend = "marginaleffects")` to set
  **marginaleffects** as default backend.

- verbose:

  Use `FALSE` to silence messages and warnings.

- ...:

  Other arguments passed, for instance, to
  [`insight::get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html),
  to functions from the **emmeans** or **marginaleffects** package, or
  to process Bayesian models via
  [`bayestestR::describe_posterior()`](https://easystats.github.io/bayestestR/reference/describe_posterior.html).
  Examples:

  - [`insight::get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html):
    Arguments such as `length`, `digits` or `range` can be used to
    control the (number of) representative values. For integer
    variables, `protect_integers` modulates whether these should also be
    treated as numerics, i.e. values can have fractions or not.

  - **marginaleffects**: Internally used functions are
    `avg_predictions()` for means and contrasts, and `avg_slope()` for
    slopes. Therefore, arguments for instance like `vcov`,
    `equivalence`, `df`, `slope`, `hypothesis` or even `newdata` can be
    passed to those functions (note that `data` is supported as an alias
    for `newdata` for consistency across the *easystats* ecosystem). A
    `weights` argument is passed to the `wts` argument in
    `avg_predictions()` or `avg_slopes()`, however, weights can only be
    applied when `estimate` is `"average"` or `"population"` (i.e. for
    those marginalization options that do not use data grids). Other
    arguments, such as `re.form` or `allow.new.levels`, may be passed to
    [`predict()`](https://rdrr.io/r/stats/predict.html) (which is
    internally used by *marginaleffects*) if supported by that model
    class.

  - **emmeans**: Internally used functions are `emmeans()` and
    `emtrends()`. Additional arguments can be passed to these functions.

  - Bayesian models: For Bayesian models, parameters are cleaned using
    [`bayestestR::describe_posterior()`](https://easystats.github.io/bayestestR/reference/describe_posterior.html),
    thus, arguments like, for example, `centrality`, `rope_range`, or
    `test` are passed to that function.

  - Especially for
    [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)
    with integer focal predictors, for which contrasts should be
    calculated, use argument `integer_as_continuous` to set the maximum
    number of unique values in an integer predictor to treat that
    predictor as "discrete integer" or as numeric. For the first case,
    contrasts are calculated between values of the predictor, for the
    latter, contrasts of slopes are calculated. If the integer has more
    than `integer_as_continuous` unique values, it is treated as
    numeric. Defaults to `5`. Set to `TRUE` to always treat integer
    predictors as continuous.

  - For count regression models that use an offset term, use
    `offset = <value>` to fix the offset at a specific value. Or use
    `estimate = "average"` or `estimate = "population"` without
    specifying the `offset`, to average predictions over the
    distribution of the offset (if appropriate).

## Value

A data frame of estimated marginal means.

## Details

The
[`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md),
`estimate_means()` and
[`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)
functions are forming a group, as they are all based on *marginal*
estimations (estimations based on a model). All three are built on the
**emmeans** or **marginaleffects** package (depending on the `backend`
argument), so reading its documentation (for instance
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html),
[`emmeans::emtrends()`](https://rvlenth.github.io/emmeans/reference/emtrends.html)
or this [website](https://marginaleffects.com/)) is recommended to
understand the idea behind these types of procedures.

- Model-based **predictions** is the basis for all that follows. Indeed,
  the first thing to understand is how models can be used to make
  predictions (see
  [`estimate_relation()`](https://easystats.github.io/modelbased/reference/estimate_expectation.md)).
  This corresponds to the predicted response (or "outcome variable")
  given specific predictor values of the predictors (i.e., given a
  specific data configuration). This is why the concept of the
  [reference
  grid](https://easystats.github.io/insight/reference/get_datagrid.html)
  is so important for direct predictions.

- **Marginal "means"**, obtained via `estimate_means()`, are an
  extension of such predictions, allowing to "average" (collapse) some
  of the predictors, to obtain the average response value at a specific
  predictors configuration. This is typically used when some of the
  predictors of interest are factors. Indeed, the parameters of the
  model will usually give you the intercept value and then the "effect"
  of each factor level (how different it is from the intercept).
  Marginal means can be used to directly give you the mean value of the
  response variable at all the levels of a factor. Moreover, it can also
  be used to control, or average over predictors, which is useful in the
  case of multiple predictors with or without interactions.

- **Marginal contrasts**, obtained via
  [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md),
  are themselves at extension of marginal means, in that they allow to
  investigate the difference (i.e., the contrast) between the marginal
  means. This is, again, often used to get all pairwise differences
  between all levels of a factor. It works also for continuous
  predictors, for instance one could also be interested in whether the
  difference at two extremes of a continuous predictor is significant.

- Finally, **marginal effects**, obtained via
  [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md),
  are different in that their focus is not values on the response
  variable, but the model's parameters. The idea is to assess the effect
  of a predictor at a specific configuration of the other predictors.
  This is relevant in the case of interactions or non-linear
  relationships, when the effect of a predictor variable changes
  depending on the other predictors. Moreover, these effects can also be
  "averaged" over other predictors, to get for instance the "general
  trend" of a predictor over different factor levels.

**Example:** Let's imagine the following model `lm(y ~ condition * x)`
where `condition` is a factor with 3 levels A, B and C and `x` a
continuous variable (like age for example). One idea is to see how this
model performs, and compare the actual response y to the one predicted
by the model (using
[`estimate_expectation()`](https://easystats.github.io/modelbased/reference/estimate_expectation.md)).
Another idea is evaluate the average mean at each of the condition's
levels (using `estimate_means()`), which can be useful to visualize
them. Another possibility is to evaluate the difference between these
levels (using
[`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md)).
Finally, one could also estimate the effect of x averaged over all
conditions, or instead within each condition (using
[`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)).

## Uncertainty

For non-Bayesian models, standard errors and confidence intervals are
computed analytically using the **delta method** by default (which can
be combined with robust or clustered variance-covariance matrices via
the `vcov` argument). When `backend = "marginaleffects"` (the default),
you can alternatively obtain uncertainty intervals via
[`marginaleffects::inferences()`](https://rdrr.io/pkg/marginaleffects/man/inferences.html)
by specifying both `iterations` (number of resamples or draws) and
`method`. Supported strategies include **bootstrap** resampling
(`"boot"`, `"fwb"`, `"rsample"`) and **simulation-based inference**
(`"simulation"`), where the type of confidence interval to construct can
be specified via `ci_method`. See the `iterations` argument description,
[`marginaleffects::inferences()`](https://rdrr.io/pkg/marginaleffects/man/inferences.html),
or the [marginaleffects
book](https://marginaleffects.com/chapters/uncertainty.html)
(*Arel-Bundock 2026*) for details.

By default, bootstrap or simulation draws only affect uncertainty
estimates, while point estimates remain unchanged as returned by
[`marginaleffects::inferences()`](https://rdrr.io/pkg/marginaleffects/man/inferences.html).
However, if `centrality` is specified, the draws are treated as
posterior draws and the output is summarized using
[`bayestestR::describe_posterior()`](https://easystats.github.io/bayestestR/reference/describe_posterior.html).
In this case, additional indices such as the probability of direction
(`"pd"`) or MAP-based *p*-values (`"p_map"`) can also be requested via
the `test` argument (see
[`bayestestR::describe_posterior()`](https://easystats.github.io/bayestestR/reference/describe_posterior.html)
for details).

## Predictions and contrasts at meaningful values (data grids)

To define representative values for focal predictors (specified in `by`,
`contrast`, and `slope`), you can use several methods. These values are
internally generated by
[`insight::get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html),
so consult its documentation for more details.

- You can directly specify values as strings or lists for `by`,
  `contrast`, and `slope`.

  - For numeric focal predictors, use examples like
    `by = "gear = c(4, 8)"`, `by = list(gear = c(4, 8))`,
    `by = "gear = 5:10"` or `by = list(gear = 5:10)`

  - For factor or character predictors, use
    `by = "Species = c('setosa', 'virginica')"` or
    `by = list(Species = c('setosa', 'virginica'))`

- You can use "shortcuts" within square brackets, such as
  `by = "Sepal.Width = [sd]"` or `by = "Sepal.Width = [fivenum]"`

- For numeric focal predictors, if no representative values are
  specified (i.e., `by = "gear"` and *not* `by = "gear = c(4, 8)"`),
  `length` and `range` control the number and type of representative
  values for the focal predictors:

  - `length` determines how many equally spaced values are generated.

  - `range` specifies the type of values, like `"range"` or `"sd"`.

  - `length` and `range` apply to all numeric focal predictors.

  - If you have multiple numeric predictors, `length` and `range` can
    accept multiple elements, one for each predictor (see 'Examples').

- For integer variables, only values that appear in the data will be
  included in the data grid, independent from the `length` argument.
  This behaviour can be changed by setting `protect_integers = FALSE`,
  which will then treat integer variables as numerics (and possibly
  produce fractions).

See also [this
vignette](https://easystats.github.io/modelbased/articles/visualisation_matrix.html)
for some examples, and
[`insight::get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html)
to learn more about how to create data grids for predictors of interest.

## Predictions on different scales

The `predict` argument allows to generate predictions on different
scales of the response variable. The `"link"` option does not apply to
all models, and usually not to Gaussian models. `"link"` will leave the
values on scale of the linear predictors. `"response"` (or `NULL`) will
transform them on scale of the response variable. Thus for a logistic
model, `"link"` will give estimations expressed in log-odds
(probabilities on logit scale) and `"response"` in terms of
probabilities.

To predict distributional parameters (called "dpar" in other packages),
for instance when using complex formulae in `brms` models, the `predict`
argument can take the value of the parameter you want to estimate, for
instance `"sigma"`, `"kappa"`, etc.

### Jensen's Inequality

For non-Gaussian models with non-linear link functions,
back-transforming aggregated predictions from the link scale does not
equal aggregating predictions already transformed to the response
scale - a phenomenon known as *Jensen's inequality*. `"response"` and
`"inverse_link"` both return predictions on the response scale; however,
`"response"` first calculates predictions on the response scale for each
observation and *then* aggregates them by the groups or levels defined
in `by`. By contrast, `"inverse_link"` first calculates predictions on
the link scale for each observation, aggregates them by the groups or
levels defined in `by`, and finally back-transforms the predictions to
the response scale. Both approaches have advantages and disadvantages.
`"response"` usually produces less biased predictions, but confidence
intervals may fall outside reasonable bounds (for instance, becoming
negative for count data). The `"inverse_link"` approach is more robust
in terms of confidence intervals, though it may produce biased
predictions. However, you can set `bias_correction = TRUE` to adjust for
this bias (and optionally pass a sensible value to `residual_variance`
to specify the assumed variance).

In particular for mixed models, using `"response"` is recommended,
because averaging across random effects groups is then more accurate.

## Finite mixture models

For finite mixture models (currently, only the
[`brms::mixture()`](https://paulbuerkner.com/brms/reference/mixture.html)
family from package *brms* is supported), use `predict = "link"` to
return predicted values stratified by class membership. To predict the
class membership, use `predict = "classification"`. See also [this
vignette](https://easystats.github.io/modelbased/articles/practical_growthmixture.html).

## Equivalence tests (smallest effect size of interest)

There are two ways of performing equivalence tests with **modelbased**.

- Using the *marginaleffects* machinery

  The first is by specifying the `equivalence` argument. It takes a
  numeric vector of length two, defining the lower and upper bounds of
  the region of equivalence (ROPE). The output then includes an
  additional column `p_Equivalence`. A high p-value (non-significant
  result) means we reject the assumption of practical equivalence (and
  that a minimal important difference can be assumed, or that the
  estimate of the predicted value, slope or contrast is likely outside
  the ROPE).

- Using the `equivalence_test()` function

  The second option is to use the
  [`parameters::equivalence_test.lm()`](https://easystats.github.io/parameters/reference/equivalence_test.lm.html)
  function from the **parameters** package on the output of
  `estimate_means()`,
  [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)
  or
  [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md).
  This method is more flexible and implements different "rules" to
  calculate practical equivalence. Furthermore, the rule decisions of
  accepting, rejecting, or undecided regarding the null hypothesis of
  the equivalence test are also provided. Thus, resulting p-values may
  differ from those p-values returned when using the `equivalence`
  argument.

The output from `equivalence_test()` returns a column `SGPV`, the
"second generation p-value", which is equivalent to the
`p (Equivalence)` column when using the `equivalence` argument. It is
basically representative of the ROPE coverage from the confidence
interval of the estimate (i.e. the proportion of the confidence
intervals that lies within the region of practical equivalence).

## Global Options to Customize Estimation of Marginal Means

- `modelbased_backend`: `options(modelbased_backend = <string>)` will
  set a default value for the `backend` argument and can be used to set
  the package used by default to calculate marginal means. Can be
  `"marginaleffects"` or `"emmeans"`.

- `modelbased_estimate`: `options(modelbased_estimate = <string>)` will
  set a default value for the `estimate` argument.

- `modelbased_integer`: `options(modelbased_integer = <value>)` will set
  the minimum number of unique values in an integer predictor to treat
  that predictor as a "discrete integer" or as continuous. If the
  integer has more than `modelbased_integer` unique values, it is
  treated as continuous. Set to `TRUE` to always treat integer
  predictors as continuous.

## References

Arel-Bundock, Vincent. 2026. Model to Meaning: How to Interpret
Statistical Models with R and Python. A Chapman & Hall Book. Boca Raton
London New York: CRC Press, Taylor & Francis Group.

Chatton, A. and Rohrer, J.M. 2024. The Causal Cookbook: Recipes for
Propensity Scores, G-Computation, and Doubly Robust Standardization.
Advances in Methods and Practices in Psychological Science. 2024;7(1).
[doi:10.1177/25152459241236149](https://doi.org/10.1177/25152459241236149)

Dickerman, Barbra A., and Miguel A. Hernán. 2020. Counterfactual
Prediction Is Not Only for Causal Inference. European Journal of
Epidemiology 35 (7): 615–17.
[doi:10.1007/s10654-020-00659-8](https://doi.org/10.1007/s10654-020-00659-8)

Heiss, A. (2022). Marginal and conditional effects for GLMMs with
marginaleffects. Andrew Heiss.
[doi:10.59350/xwnfm-x1827](https://doi.org/10.59350/xwnfm-x1827)

## See also

There is a [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
method, which is documented here:
[`visualisation_recipe.estimate_predicted()`](https://easystats.github.io/modelbased/reference/visualisation_recipe.estimate_predicted.md)

## Examples

``` r
library(modelbased)

# Frequentist models
# -------------------
model <- lm(Petal.Length ~ Sepal.Width * Species, data = iris)

estimate_means(model)
#> We selected `by=c("Species")`.
#> Conditional Predictions
#> 
#> Species    | Mean |   SE |       95% CI | t(144)
#> ------------------------------------------------
#> setosa     | 1.43 | 0.08 | [1.28, 1.58] |  18.70
#> versicolor | 4.50 | 0.07 | [4.35, 4.65] |  60.64
#> virginica  | 5.61 | 0.06 | [5.50, 5.72] |  99.61
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species
#> Predictors held at: Sepal.Width (3.1)
#> Standard errors and confidence intervals are based on the delta method.
#> 

# the `length` argument is passed to `insight::get_datagrid()` and modulates
# the number of representative values to return for numeric predictors
estimate_means(model, by = c("Species", "Sepal.Width"), length = 2)
#> Conditional Predictions
#> 
#> Species    | Sepal.Width | Mean |   SE |       95% CI | t(144)
#> --------------------------------------------------------------
#> setosa     |        2.00 | 1.35 | 0.21 | [0.92, 1.77] |   6.28
#> versicolor |        2.00 | 3.61 | 0.15 | [3.33, 3.90] |  24.81
#> virginica  |        2.00 | 4.88 | 0.17 | [4.54, 5.23] |  27.92
#> setosa     |        4.40 | 1.54 | 0.15 | [1.24, 1.84] |  10.19
#> versicolor |        4.40 | 5.63 | 0.29 | [5.05, 6.20] |  19.34
#> virginica  |        4.40 | 6.53 | 0.25 | [6.04, 7.02] |  26.19
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species, Sepal.Width
#> Standard errors and confidence intervals are based on the delta method.
#> 

# an alternative way to setup your data grid is specify the values directly
estimate_means(model, by = c("Species", "Sepal.Width = c(2, 4)"))
#> Conditional Predictions
#> 
#> Species    | Sepal.Width | Mean |   SE |       95% CI | t(144)
#> --------------------------------------------------------------
#> setosa     |           2 | 1.35 | 0.21 | [0.92, 1.77] |   6.28
#> versicolor |           2 | 3.61 | 0.15 | [3.33, 3.90] |  24.81
#> virginica  |           2 | 4.88 | 0.17 | [4.54, 5.23] |  27.92
#> setosa     |           4 | 1.51 | 0.10 | [1.31, 1.70] |  15.19
#> versicolor |           4 | 5.29 | 0.22 | [4.85, 5.73] |  23.78
#> virginica  |           4 | 6.26 | 0.18 | [5.89, 6.62] |  34.11
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species, Sepal.Width = c(2, 4)
#> Standard errors and confidence intervals are based on the delta method.
#> 

# or use one of the many predefined "tokens" that help you creating a useful
# data grid - to learn more about creating data grids, see help in
# `?insight::get_datagrid`.
estimate_means(model, by = c("Species", "Sepal.Width = [fivenum]"))
#> Conditional Predictions
#> 
#> Species    | Sepal.Width | Mean |   SE |       95% CI | t(144)
#> --------------------------------------------------------------
#> setosa     |        2.00 | 1.35 | 0.21 | [0.92, 1.77] |   6.28
#> versicolor |        2.00 | 3.61 | 0.15 | [3.33, 3.90] |  24.81
#> virginica  |        2.00 | 4.88 | 0.17 | [4.54, 5.23] |  27.92
#> setosa     |        2.80 | 1.41 | 0.11 | [1.20, 1.62] |  13.28
#> versicolor |        2.80 | 4.29 | 0.05 | [4.18, 4.39] |  78.28
#> virginica  |        2.80 | 5.43 | 0.06 | [5.31, 5.56] |  87.55
#> setosa     |        3.00 | 1.43 | 0.08 | [1.26, 1.59] |  17.27
#> versicolor |        3.00 | 4.45 | 0.07 | [4.32, 4.59] |  65.68
#> virginica  |        3.00 | 5.57 | 0.05 | [5.46, 5.68] | 101.89
#> setosa     |        3.30 | 1.45 | 0.06 | [1.34, 1.57] |  25.21
#> versicolor |        3.30 | 4.70 | 0.11 | [4.49, 4.92] |  43.66
#> virginica  |        3.30 | 5.78 | 0.08 | [5.62, 5.93] |  74.17
#> setosa     |        4.40 | 1.54 | 0.15 | [1.24, 1.84] |  10.19
#> versicolor |        4.40 | 5.63 | 0.29 | [5.05, 6.20] |  19.34
#> virginica  |        4.40 | 6.53 | 0.25 | [6.04, 7.02] |  26.19
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species, Sepal.Width = [fivenum]
#> Standard errors and confidence intervals are based on the delta method.
#> 

# \dontrun{
# same for factors: filter by specific levels
estimate_means(model, by = "Species = c('versicolor', 'setosa')")
#> Conditional Predictions
#> 
#> Species    | Mean |   SE |       95% CI | t(144)
#> ------------------------------------------------
#> versicolor | 4.50 | 0.07 | [4.35, 4.65] |  60.64
#> setosa     | 1.43 | 0.08 | [1.28, 1.58] |  18.70
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species = c('versicolor', 'setosa')
#> Predictors held at: Sepal.Width (3.1)
#> Standard errors and confidence intervals are based on the delta method.
#> 
estimate_means(model, by = c("Species", "Sepal.Width = 0"))
#> Conditional Predictions
#> 
#> Species    | Sepal.Width | Mean |   SE |       95% CI | t(144)
#> --------------------------------------------------------------
#> setosa     |           0 | 1.18 | 0.50 | [0.19, 2.17] |   2.36
#> versicolor |           0 | 1.93 | 0.49 | [0.97, 2.90] |   3.96
#> virginica  |           0 | 3.51 | 0.51 | [2.50, 4.52] |   6.88
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species, Sepal.Width = 0
#> Standard errors and confidence intervals are based on the delta method.
#> 

# estimate marginal average of response at values for numeric predictor
estimate_means(model, by = "Sepal.Width", length = 5)
#> Conditional Predictions
#> 
#> Sepal.Width | Mean |   SE |       95% CI | t(144)
#> -------------------------------------------------
#> 2.00        | 3.28 | 0.10 | [3.07, 3.49] |  31.48
#> 2.60        | 3.60 | 0.06 | [3.49, 3.71] |  64.21
#> 3.20        | 3.92 | 0.04 | [3.84, 4.01] |  89.81
#> 3.80        | 4.25 | 0.08 | [4.08, 4.41] |  50.21
#> 4.40        | 4.57 | 0.14 | [4.30, 4.84] |  33.25
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Sepal.Width
#> Predictors averaged over a balanced grid: Species
#> Standard errors and confidence intervals are based on the delta method.
#> 
estimate_means(model, by = "Sepal.Width = c(2, 4)")
#> Conditional Predictions
#> 
#> Sepal.Width | Mean |   SE |       95% CI | t(144)
#> -------------------------------------------------
#> 2           | 3.28 | 0.10 | [3.07, 3.49] |  31.48
#> 4           | 4.35 | 0.10 | [4.15, 4.55] |  42.81
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Sepal.Width = c(2, 4)
#> Predictors averaged over a balanced grid: Species
#> Standard errors and confidence intervals are based on the delta method.
#> 

# or provide the definition of the data grid as list
estimate_means(
  model,
  by = list(Sepal.Width = c(2, 4), Species = c("versicolor", "setosa"))
)
#> Conditional Predictions
#> 
#> Sepal.Width | Species    | Mean |   SE |       95% CI | t(144)
#> --------------------------------------------------------------
#> 2           | versicolor | 3.61 | 0.15 | [3.33, 3.90] |  24.81
#> 4           | versicolor | 5.29 | 0.22 | [4.85, 5.73] |  23.78
#> 2           | setosa     | 1.35 | 0.21 | [0.92, 1.77] |   6.28
#> 4           | setosa     | 1.51 | 0.10 | [1.31, 1.70] |  15.19
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Sepal.Width = c(2, 4), Species = c('versicolor', 'setosa')
#> Standard errors and confidence intervals are based on the delta method.
#> 

# equivalence test: the null-hypothesis is that the estimate is outside
# the equivalence bounds [-4.5, 4.5]
estimate_means(model, by = "Species", equivalence = c(-4.5, 4.5))
#> Conditional Predictions
#> 
#> Species    | Mean |   SE |       95% CI | t(144) | p (Equivalence)
#> ------------------------------------------------------------------
#> setosa     | 1.43 | 0.08 | [1.28, 1.58] |  18.70 |          < .001
#> versicolor | 4.50 | 0.07 | [4.35, 4.65] |  60.64 |           0.506
#> virginica  | 5.61 | 0.06 | [5.50, 5.72] |  99.61 |          > .999
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species
#> Predictors held at: Sepal.Width (3.1)
#> Standard errors and confidence intervals are based on the delta method.
#> ROPE: [-4.50, 4.50]
#> 

# bootstrapping confidence intervals, requires argument `iterations`
estimate_means(
  model,
  by = "Species",
  iterations = 50
)
#> Conditional Predictions
#> 
#> Species    | Predicted |       95% CI
#> -------------------------------------
#> setosa     |      1.43 | [1.37, 1.48]
#> versicolor |      4.50 | [4.39, 4.64]
#> virginica  |      5.61 | [5.47, 5.73]
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species
#> Predictors held at: Sepal.Width (3.1)
#> Confidence intervals are based on bootstrap resampling (50 iterations).
#> 

# or use the faster simulation method
estimate_means(
  model,
  by = "Species",
  iterations = 50,
  method = "simulation"
)
#> Conditional Predictions
#> 
#> Species    | Predicted |       95% CI
#> -------------------------------------
#> setosa     |      1.43 | [1.30, 1.56]
#> versicolor |      4.50 | [4.36, 4.60]
#> virginica  |      5.61 | [5.53, 5.70]
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species
#> Predictors held at: Sepal.Width (3.1)
#> Confidence intervals are based on simulation-based inference (50 iterations).
#> 

# request "Bayesian indices" with `centrality`
estimate_means(
  model,
  by = "Species",
  iterations = 50,
  centrality = "median",
  test = c("pd", "p_map")
)
#> Conditional Predictions
#> 
#> Species    | Median |       95% CI |   pd | p (MAP)
#> ---------------------------------------------------
#> setosa     |   1.43 | [1.37, 1.49] | 100% |  < .001
#> versicolor |   4.48 | [4.38, 4.58] | 100% |  < .001
#> virginica  |   5.60 | [5.47, 5.73] | 100% |  < .001
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species
#> Predictors held at: Sepal.Width (3.1)
#> Confidence intervals are based on bootstrap resampling (50 iterations).
#> 

# Methods that can be applied to it:
means <- estimate_means(model, by = c("Species", "Sepal.Width = 0"))

plot(means) # which runs visualisation_recipe()

standardize(means)
#> Conditional Predictions (standardized)
#> 
#> Species    | Sepal.Width |  Mean |   SE |         95% CI | t(144)
#> -----------------------------------------------------------------
#> setosa     |       -7.01 | -1.46 | 0.28 | [-2.02, -0.90] |   2.36
#> versicolor |       -7.01 | -1.03 | 0.28 | [-1.58, -0.49] |   3.96
#> virginica  |       -7.01 | -0.14 | 0.29 | [-0.71,  0.43] |   6.88
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species, Sepal.Width = 0
#> Standard errors and confidence intervals are based on the delta method.
#> 

# grids for numeric predictors, combine range and length
model <- lm(Sepal.Length ~ Sepal.Width * Petal.Length, data = iris)

# create a "grid": value range for first numeric predictor, mean +/-1 SD
# for remaining numeric predictors.
estimate_means(model, c("Sepal.Width", "Petal.Length"), range = "grid")
#> Conditional Predictions
#> 
#> Sepal.Width | Petal.Length | Mean |   SE |       95% CI | t(146)
#> ----------------------------------------------------------------
#> 2.00        |         1.99 | 4.23 | 0.13 | [3.98, 4.48] |  33.47
#> 2.27        |         1.99 | 4.42 | 0.10 | [4.21, 4.62] |  42.42
#> 2.53        |         1.99 | 4.60 | 0.08 | [4.44, 4.76] |  55.62
#> 2.80        |         1.99 | 4.79 | 0.06 | [4.66, 4.91] |  76.04
#> 3.07        |         1.99 | 4.97 | 0.05 | [4.88, 5.07] | 105.72
#> 3.33        |         1.99 | 5.16 | 0.04 | [5.08, 5.24] | 129.30
#> 3.60        |         1.99 | 5.34 | 0.05 | [5.25, 5.43] | 116.74
#> 3.87        |         1.99 | 5.53 | 0.06 | [5.41, 5.65] |  90.56
#> 4.13        |         1.99 | 5.71 | 0.08 | [5.56, 5.87] |  71.00
#> 4.40        |         1.99 | 5.90 | 0.10 | [5.70, 6.10] |  57.96
#> 2.00        |         3.76 | 5.23 | 0.08 | [5.07, 5.38] |  67.09
#> 2.27        |         3.76 | 5.38 | 0.06 | [5.26, 5.50] |  88.49
#> 2.53        |         3.76 | 5.52 | 0.05 | [5.43, 5.61] | 122.12
#> 2.80        |         3.76 | 5.67 | 0.03 | [5.61, 5.74] | 169.13
#> 3.07        |         3.76 | 5.82 | 0.03 | [5.76, 5.88] | 190.53
#> 3.33        |         3.76 | 5.97 | 0.04 | [5.90, 6.05] | 155.82
#> 3.60        |         3.76 | 6.12 | 0.05 | [6.02, 6.23] | 117.07
#> 3.87        |         3.76 | 6.27 | 0.07 | [6.14, 6.41] |  91.20
#> 4.13        |         3.76 | 6.42 | 0.09 | [6.25, 6.59] |  74.43
#> 4.40        |         3.76 | 6.57 | 0.10 | [6.36, 6.78] |  62.95
#> 2.00        |         5.52 | 6.22 | 0.12 | [5.98, 6.46] |  51.44
#> 2.27        |         5.52 | 6.34 | 0.09 | [6.15, 6.52] |  69.02
#> 2.53        |         5.52 | 6.45 | 0.06 | [6.32, 6.58] |  99.42
#> 2.80        |         5.52 | 6.56 | 0.04 | [6.47, 6.65] | 148.72
#> 3.07        |         5.52 | 6.67 | 0.04 | [6.59, 6.76] | 163.67
#> 3.33        |         5.52 | 6.79 | 0.06 | [6.67, 6.90] | 117.33
#> 3.60        |         5.52 | 6.90 | 0.08 | [6.74, 7.07] |  82.43
#> 3.87        |         5.52 | 7.01 | 0.11 | [6.79, 7.24] |  62.37
#> 4.13        |         5.52 | 7.13 | 0.14 | [6.85, 7.41] |  50.11
#> 4.40        |         5.52 | 7.24 | 0.17 | [6.90, 7.58] |  41.93
#> 
#> Variable predicted: Sepal.Length
#> Predictors modulated: Sepal.Width, Petal.Length
#> Standard errors and confidence intervals are based on the delta method.
#> 

# range from minimum to maximum spread over four values,
# and mean +/- 1 SD (a total of three values)
estimate_means(
  model,
  by = c("Sepal.Width", "Petal.Length"),
  range = c("range", "sd"),
  length = c(4, 3)
)
#> Conditional Predictions
#> 
#> Sepal.Width | Petal.Length | Mean |   SE |       95% CI | t(146)
#> ----------------------------------------------------------------
#> 2.00        |         1.99 | 4.23 | 0.13 | [3.98, 4.48] |  33.47
#> 2.80        |         1.99 | 4.79 | 0.06 | [4.66, 4.91] |  76.04
#> 3.60        |         1.99 | 5.34 | 0.05 | [5.25, 5.43] | 116.74
#> 4.40        |         1.99 | 5.90 | 0.10 | [5.70, 6.10] |  57.96
#> 2.00        |         3.76 | 5.23 | 0.08 | [5.07, 5.38] |  67.09
#> 2.80        |         3.76 | 5.67 | 0.03 | [5.61, 5.74] | 169.13
#> 3.60        |         3.76 | 6.12 | 0.05 | [6.02, 6.23] | 117.07
#> 4.40        |         3.76 | 6.57 | 0.10 | [6.36, 6.78] |  62.95
#> 2.00        |         5.52 | 6.22 | 0.12 | [5.98, 6.46] |  51.44
#> 2.80        |         5.52 | 6.56 | 0.04 | [6.47, 6.65] | 148.72
#> 3.60        |         5.52 | 6.90 | 0.08 | [6.74, 7.07] |  82.43
#> 4.40        |         5.52 | 7.24 | 0.17 | [6.90, 7.58] |  41.93
#> 
#> Variable predicted: Sepal.Length
#> Predictors modulated: Sepal.Width, Petal.Length
#> Standard errors and confidence intervals are based on the delta method.
#> 

data <- iris
data$Petal.Length_factor <- ifelse(data$Petal.Length < 4.2, "A", "B")

model <- lme4::lmer(
  Petal.Length ~ Sepal.Width + Species + (1 | Petal.Length_factor),
  data = data
)
estimate_means(model)
#> We selected `by=c("Species")`.
#> Conditional Predictions
#> 
#> Species    | Mean |   SE |       95% CI | t(144)
#> ------------------------------------------------
#> setosa     | 1.67 | 0.34 | [1.00, 2.35] |   4.88
#> versicolor | 4.27 | 0.34 | [3.61, 4.94] |  12.69
#> virginica  | 5.25 | 0.34 | [4.58, 5.92] |  15.45
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Species
#> Predictors held at: Sepal.Width (3.1)
#> Random effects: Averaged over a balanced grid of cluster levels.
#> Standard errors and confidence intervals are based on the delta method.
#> 
estimate_means(model, by = "Sepal.Width", length = 3)
#> Conditional Predictions
#> 
#> Sepal.Width | Mean |   SE |       95% CI | t(144)
#> -------------------------------------------------
#> 2.00        | 3.40 | 0.35 | [2.72, 4.09] |   9.84
#> 3.20        | 3.78 | 0.33 | [3.12, 4.43] |  11.35
#> 4.40        | 4.15 | 0.35 | [3.45, 4.85] |  11.70
#> 
#> Variable predicted: Petal.Length
#> Predictors modulated: Sepal.Width
#> Predictors averaged over a balanced grid: Species
#> Random effects: Averaged over a balanced grid of cluster levels.
#> Standard errors and confidence intervals are based on the delta method.
#> 
# }
```
