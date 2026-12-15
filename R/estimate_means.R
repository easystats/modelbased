#' @title Estimate Marginal Means (Model-based average at each factor level)
#' @name estimate_means
#'
#' @description
#' Estimate average values of the response variable at each factor level or at
#' representative values, respectively at values defined in a "data grid" or
#' "reference grid". For plotting, check the examples in
#' [`visualisation_recipe.estimate_predicted()`]. See also other related
#' functions such as [estimate_contrasts()] and [estimate_slopes()].
#'
#' Proper interpretation of the output requires understanding the assumptions
#' behind your model predictions and which target quantity they refer to. We
#' therefore strongly recommend thoroughly reading:
#'
#' - the documentation for the `estimate` argument,
#' - the vignette on [marginalization methods](https://easystats.github.io/modelbased/articles/technical_marginalization.html), and
#' - the specific considerations for [mixed models](https://easystats.github.io/modelbased/articles/mixed_models.html).
#'
#' @param model A statistical model.
#' @param by The (focal) predictor variable(s) at which to evaluate the desired
#' effect / mean / contrasts. Other predictors of the model that are not
#' included here will be collapsed and "averaged" over (the effect will be
#' estimated across them). `by` can be a character (vector) naming the focal
#' predictors, optionally including representative values or levels at which
#' focal predictors are evaluated (e.g., `by = "x = c(1, 2)"`). When `estimate`
#' is *not* `"average"`, the `by` argument is used to create a "reference grid"
#' or "data grid" with representative values for the focal predictors. In this
#' case, `by` can also be list of named elements. See details in
#' [`insight::get_datagrid()`] to learn more about how to create data grids for
#' predictors of interest. For `estimate_means()`, `by` defaults to `"auto"`,
#' which automatically selects the first focal predictor found in the model. If
#' `by = NULL`, the grand mean of the response is predicted. For frequentist
#' ordinal models (for example from `MASS::polr()`, `ordinal::clm()` or
#' `ordinal::clmm()`), `by` can also name the response with values, for example
#' `by = c("x", "y = c('low', 'high')")`, or as an element of a list or a
#' column of a data frame, for example `by = list(x = c(1, 2), y = "low")`.
#' `estimate_means()`, `estimate_contrasts()` and `estimate_slopes()` then keep
#' only the rows of these response categories. This filter works with
#' `backend = "emmeans"` and `predict = "prob"` (the default).
#' @param predict Is passed to the `type` argument in `emmeans::emmeans()` (when
#' `backend = "emmeans"`) or in `marginaleffects::avg_predictions()` (when
#' `backend = "marginaleffects"`). Valid options for `predict` are:
#'
#' * `backend = "marginaleffects"`: `predict` can be `"response"`, `"link"`,
#'   `"inverse_link"` or any valid `type` option supported by model's class
#'   `predict()` method (e.g., for zero-inflation models from package
#'   **glmmTMB**, you can choose `predict = "zprob"` or `predict = "conditional"`
#'   etc., see [glmmTMB::predict.glmmTMB]). By default, when `predict = NULL`,
#'   the most appropriate transformation is selected, which usually returns
#'   predictions or contrasts on the response-scale. The `"inverse_link"` is a
#'   special option, comparable to *marginaleffects*' `invlink(link)` option. It
#'   will calculate predictions on the link scale and then back-transform to the
#'   response scale.
#' * `backend = "emmeans"`: `predict` can be `"response"`, `"link"`, `"mu"`,
#'   `"unlink"`, or `"log"`. If `predict = NULL` (default), the most appropriate
#'   transformation is selected (which usually is `"response"`). See also
#'   [this vignette](https://CRAN.R-project.org/package=emmeans/vignettes/transformations.html).
#'   For ordinal models (e.g. from `MASS::polr()` or `ordinal::clm()`),
#'   `estimate_means()`, `estimate_contrasts()` and `estimate_slopes()` also
#'   accept the ordinal modes of *emmeans*: `"prob"`, `"cum.prob"`,
#'   `"exc.prob"`, `"linear.predictor"`, `"latent"` and `"mean.class"` (see
#'   `vignette("models", package = "emmeans")`). For these models, the default
#'   is `"prob"`, which returns one probability per response category (column
#'   `Response`). The modes `"cum.prob"`, `"exc.prob"` and `"linear.predictor"`
#'   return one value per threshold (column `Threshold`). For modes with
#'   response categories or thresholds, contrasts compare the focal levels
#'   within each one, unless `contrast` names the response. For
#'   `estimate_slopes()`, the slopes for `"prob"` and `"mean.class"` are
#'   computed from the slopes of the cumulative probabilities.
#'
#' See also section _Predictions on different scales_.
#'
#' @param estimate The `estimate` argument determines how predictions are
#' averaged ("marginalized") over variables not specified in `by` or `contrast`
#' (non-focal predictors). It controls whether predictions represent a
#' "specific" or "typical" individual (*conditional*, *individual-level*
#' predictions), or an "average" individual from the sample, or an
#' "counterfactual" individual from a broader population (*marginal*,
#' *population-level* predictions).
#'
#' **Conditional Predictions based on artificially constructed reference grids**
#'
#' - `"specific"`: The estimated means represent a rather "theoretical" view of
#'   the data. A prediction is made for a specific individual from the sample
#'   (i.e., a very specific combination of predictor values). This answers the
#'   question about the expected average value of the target variable for a
#'   *specific* observation.
#' - `"typical"` (Default): Calculates predictions for a balanced data grid
#'   representing all combinations of focal predictor levels (specified in `by`).
#'   For non-focal numeric predictors, it uses the mean; for non-focal
#'   categorical predictors, it marginalizes (averages) over the levels. This
#'   represents a "typical" observation based on the data grid and is useful for
#'   comparing groups. It answers: "What would the average outcome be for a
#'   'typical' observation?". This is the default approach when estimating
#'   marginal means using the *emmeans* package.
#'
#' **Marginal predictions based on actual empirical observations**
#'
#' - `"average"`: Calculates predictions for each observation in the sample and
#'   then averages these predictions within each group defined by the focal
#'   predictors. This reflects the sample's actual distribution of non-focal
#'   predictors, not a balanced grid. It answers: "What is the predicted value
#'   for an average observation in my data?"
#' - `"population"`: "Clones" each observation, creating copies with all
#'   possible combinations of focal predictor levels. It then averages the
#'   predictions across these "counterfactual" observations (non-observed
#'   permutations) within each group. This extrapolates to a hypothetical
#'   broader population, considering "what if" scenarios. It answers: "What is
#'   the predicted response for the 'average' observation in a broader possible
#'   target population?" This approach mimics a "pseudo-randomization" and hence
#'   can be more apt to generalize, which should be used for **G-computation**
#'   (causal inference, see _Chatton and Rohrer 2024_). `"counterfactual"` is an
#'   alias for `"population"`.
#'
#' You can set a default option for the `estimate` argument via `options()`,
#' e.g. `options(modelbased_estimate = "average")`.
#'
#' **Note following limitations:**
#' - Especially for continuous predictors, `estimate = "average"` may produce
#'   erratic-looking outputs, because it calculates the average based only on
#'   the data points that actually exist. This is in particular important for
#'   two or more focal predictors, because it doesn't generate a *complete* grid
#'   of all theoretical combinations of predictor values. Consequently, the
#'   output may not include all the values. To resolve this, you may provide a
#'   defined data grid via the `data` argument containing the values of
#'   interest.
#' - For the same reason, *conditional* predictions or `estimate = "population"`
#'   typically yield smoother curves in **visualizations** for continuous focal
#'   predictors, whereas *marginal* predictions with `estimate = "average"` may
#'   introduce noisy visual artifacts.
#' - Filtering the output at values of continuous predictors, e.g.
#'   `by = "x=1:5"`, in combination with `estimate = "average"` may result in
#'   returning an empty data frame because the requested values may not overlap
#'   with existing data. In such cases, you can use `estimate = "typical"` or
#'   use the `newdata` argument to provide a data grid of predictor values at
#'   which to evaluate predictions.
#' - `estimate = "population"` is not available for `estimate_slopes()`.
#' @param backend Whether to use `"marginaleffects"` (default) or `"emmeans"` as
#' a backend. Results are usually very similar. The major difference will be
#' found for mixed models, where `backend = "marginaleffects"` will also average
#' across random effects levels, producing "marginal predictions" (instead of
#' "conditional predictions", see Heiss 2022).
#'
#' Another difference is that `backend = "marginaleffects"` will be slower than
#' `backend = "emmeans"`. For most models, this difference is negligible. However,
#' in particular complex models or large data sets fitted with *glmmTMB* can be
#' significantly slower.
#'
#' You can set a default backend via `options()`, e.g. use
#' `options(modelbased_backend = "emmeans")` to use the **emmeans** package or
#' `options(modelbased_backend = "marginaleffects")` to set **marginaleffects** as
#' default backend.
#' @param transform A function applied to predictions and confidence intervals
#' to (back-) transform results, which can be useful in case the regression
#' model has a transformed response variable (e.g., `lm(log(y) ~ x)`). For
#' Bayesian models, this function is applied to individual draws from the
#' posterior distribution, before computing summaries. Can also be `TRUE`, in
#' which case `insight::get_transformation()` is called to determine the
#' appropriate transformation-function. Note that no standard errors are returned
#' when transformations are applied.
#' @param iterations This argument has three distinct effects, depending on the
#' context:
#' - When `effectsize = "boot"`, it defines the number of bootstrap resamples
#'   used to calculate the effect size (via [`bootES::bootES()`]), defaulting
#'   to `200`.
#' - For Bayesian models in `estimate_means()`, `estimate_slopes()`, or
#'   `estimate_contrasts()` (with `backend = "marginaleffects"`), it is passed
#'   to the `ndraws` argument of the underlying `marginaleffects` functions and
#'   defines the number of posterior draws to sample.
#' - For non-Bayesian models, setting `iterations` to a non-`NULL` value
#'   triggers an additional call to `marginaleffects::inferences()` (with
#'   `R = iterations`) to compute standard errors and confidence intervals based
#'   on bootstrapping or simulations. In this case, you can also specify the
#'   `method` argument, which can be one of `"boot"` (default), `"fwb"`,
#'   `"rsample"`, or `"simulation"`. Optionally, you can also pass `ci_method`
#'   (via `...`) to specify the type of interval to construct, depending on
#'   `method`:
#'   - `method = "boot"`: `"quantile"`, `"norm"`, `"basic"`, or
#'     `"bca"`
#'   - `method = "fwb"`: `"quantile"`, `"norm"`, `"wald"`, `"basic"`,
#'     `"bc"`, or `"bca"`
#'   - `method = "rsample"`: `"quantile"` or `"bca"`
#'   - `method = "simulation"`: `"quantile"` or `"wald"`
#'
#' Defaults to `NULL` (for Bayesian models, all posterior draws are used; for
#' non-Bayesian models, no bootstrapping is performed). Note that `ndraws`
#' currently only has an effect for Bayesian models fit with **brms** or
#' **MCMCglmm**. For non-Bayesian models, if argument `centrality` is specified,
#' bootstrapped samples will be treated as posterior draws, which returns the
#' same statistics as for Bayesian models (by default, `pd` and `ROPE`).
#' @param keep_iterations If `TRUE`, will keep all iterations (draws) of
#' bootstrapped or Bayesian models. They will be added as additional columns
#' named `iter_1`, `iter_2`, and so on. If `keep_iterations` is a positive
#' number, only as many columns as indicated in `keep_iterations` will be added
#' to the output. You can reshape them to a long format by running
#' [`bayestestR::reshape_iterations()`].
#' @param ci Confidence Interval (CI) level. Must be numeric between 0 and 1.
#' Defaults to `0.95`. Use `NULL` to suppress calculation of standard errors and
#' confidence intervals.
#' @param verbose Use `FALSE` to silence messages and warnings.
#' @param ... Other arguments passed, for instance, to [insight::get_datagrid()],
#' to functions from the **emmeans** or **marginaleffects** package, or to process
#' Bayesian models via [bayestestR::describe_posterior()]. Examples:
#' - `insight::get_datagrid()`: Arguments such as `length`, `digits` or `range`
#'   can be used to control the (number of) representative values. For integer
#'   variables, `protect_integers` modulates whether these should also be
#'   treated as numerics, i.e. values can have fractions or not.
#' - **marginaleffects**: Internally used functions are `avg_predictions()` for
#'   means and contrasts, and `avg_slope()` for slopes. Therefore, arguments for
#'   instance like `vcov`, `equivalence`, `df`, `slope`, `hypothesis` or even
#'   `newdata` can be passed to those functions (note that `data` is supported
#'   as an alias for `newdata` for consistency across the *easystats*
#'   ecosystem). A `weights` argument is passed to the `wts` argument in
#'   `avg_predictions()` or `avg_slopes()`, however, weights can only be applied
#'   when `estimate` is `"average"` or `"population"` (i.e. for those
#'   marginalization options that do not use data grids). Other arguments, such
#'   as `re.form` or `allow.new.levels`, may be passed to `predict()` (which is
#'   internally used by *marginaleffects*) if supported by that model class.
#' - **emmeans**: Internally used functions are `emmeans()` and `emtrends()`.
#'   Additional arguments can be passed to these functions.
#' - Bayesian models: For Bayesian models, parameters are cleaned using
#'   `bayestestR::describe_posterior()`, thus, arguments like, for example,
#'   `centrality`, `rope_range`, or `test` are passed to that function.
#' - Especially for `estimate_contrasts()` with integer focal predictors, for
#'   which contrasts should be calculated, use argument `integer_as_continuous`
#'   to set the maximum number of unique values in an integer predictor to treat
#'   that predictor as "discrete integer" or as numeric. For the first case,
#'   contrasts are calculated between values of the predictor, for the latter,
#'   contrasts of slopes are calculated. If the integer has more than
#'   `integer_as_continuous` unique values, it is treated as numeric. Defaults
#'   to `5`. Set to `TRUE` to always treat integer predictors as continuous.
#' - For count regression models that use an offset term, use `offset = <value>`
#'   to fix the offset at a specific value. Or use `estimate = "average"` or
#'   `estimate = "population"` without specifying the `offset`, to average
#'   predictions over the distribution of the offset (if appropriate).
#'
#' @seealso There is a `plot()` method, which is documented here:
#' [`visualisation_recipe.estimate_predicted()`]
#'
#' @details
#' Together with [estimate_contrasts()] and [estimate_slopes()],
#' `estimate_means()` forms the core post-estimation toolkit of **modelbased**,
#' allowing you to query fitted models for substantive quantities rather than
#' interpreting raw regression coefficients directly. Built on top of the
#' **marginaleffects** and **emmeans** packages (selected via `backend`), these
#' functions can compute either *conditional* predictions (evaluated at fixed
#' reference-grid values) or *marginal* predictions (averaged across empirical
#' sample or population distributions), depending on the `estimate` argument.
#'
#' For a conceptual introduction to this workflow, see the vignette on the
#' [post-estimation framework](https://easystats.github.io/modelbased/articles/post_estimation_framework.html)
#' and the technical guide on
#' [marginalization methods](https://easystats.github.io/modelbased/articles/technical_marginalization.html).
#'
#' @section Uncertainty estimation (standard errors and confidence intervals):
#'
#' For non-Bayesian models, standard errors and confidence intervals are
#' computed analytically using the **delta method** by default (which can be
#' combined with robust or clustered variance-covariance matrices via the
#' `vcov` argument). When `backend = "marginaleffects"` (the default), you can
#' alternatively obtain uncertainty intervals via `marginaleffects::inferences()`
#' by specifying both `iterations` (number of resamples or draws) and `method`.
#' Supported strategies include **bootstrap** resampling (`"boot"`, `"fwb"`,
#' `"rsample"`) and **simulation-based inference** (`"simulation"`), where the
#' type of confidence interval to construct can be specified via `ci_method`.
#' See the `iterations` argument description, [`marginaleffects::inferences()`],
#' or the [marginaleffects book](https://marginaleffects.com/chapters/uncertainty.html)
#' (*Arel-Bundock 2026*) for details.
#'
#' By default, bootstrap or simulation draws only affect uncertainty estimates,
#' while point estimates remain unchanged as returned by
#' `marginaleffects::inferences()`. However, if `centrality` is specified, the
#' draws are treated as posterior draws and the output is summarized using
#' [`bayestestR::describe_posterior()`]. In this case, additional indices such
#' as the probability of direction (`"pd"`) or MAP-based *p*-values (`"p_map"`)
#' can also be requested via the `test` argument (see
#' [`bayestestR::describe_posterior()`] for details).
#'
#' @section Predictions and contrasts at meaningful values (data grids):
#'
#' To define representative values for focal predictors (specified in `by`,
#' `contrast`, and `slope`), you can use several methods. These values are
#' internally generated by `insight::get_datagrid()`, so consult its
#' documentation for more details.
#'
#' * You can directly specify values as strings or lists for `by`, `contrast`,
#'   and `slope`.
#'   * For numeric focal predictors, use examples like `by = "gear = c(4, 8)"`,
#'     `by = list(gear = c(4, 8))`, `by = "gear = 5:10"` or `by = list(gear = 5:10)`
#'   * For factor or character predictors, use `by = "Species = c('setosa', 'virginica')"`
#'     or `by = list(Species = c('setosa', 'virginica'))`
#' * You can use "shortcuts" within square brackets, such as `by = "Sepal.Width = [sd]"`
#'   or `by = "Sepal.Width = [fivenum]"`
#' * For numeric focal predictors, if no representative values are specified
#'   (i.e., `by = "gear"` and *not* `by = "gear = c(4, 8)"`), `length` and
#'   `range` control the number and type of representative values for the focal
#'   predictors:
#'   * `length` determines how many equally spaced values are generated.
#'   * `range` specifies the type of values, like `"range"` or `"sd"`.
#'   * `length` and `range` apply to all numeric focal predictors.
#'   * If you have multiple numeric predictors, `length` and `range` can accept
#'     multiple elements, one for each predictor (see 'Examples').
#' * For integer variables, only values that appear in the data will be included
#'   in the data grid, independent from the `length` argument. This behaviour
#'   can be changed by setting `protect_integers = FALSE`, which will then treat
#'   integer variables as numerics (and possibly produce fractions).
#'
#' See also [this vignette](https://easystats.github.io/modelbased/articles/visualisation_matrix.html)
#' for some examples, and [`insight::get_datagrid()`] to learn more about how to
#' create data grids for predictors of interest.
#'
#' @section Predictions on different scales:
#'
#' The `predict` argument allows to generate predictions on different scales of
#' the response variable. The `"link"` option does not apply to all models, and
#' usually not to Gaussian models. `"link"` will leave the values on scale of
#' the linear predictors. `"response"` (or `NULL`) will transform them on scale
#' of the response variable. Thus for a logistic model, `"link"` will give
#' estimations expressed in log-odds (probabilities on logit scale) and
#' `"response"` in terms of probabilities.
#'
#' In `estimate_means()`, for linear models of class `lm`, `predict = "prediction"` returns prediction
#' intervals for a new observation at the focal values. The standard error is
#' then `sqrt(SE^2 + sigma^2)`. This is only available with
#' `estimate = "typical"` or `"specific"`, and an error is thrown for all other
#' models.
#'
#' To predict distributional parameters (called "dpar" in other packages), for
#' instance when using complex formulae in `brms` models, the `predict` argument
#' can take the value of the parameter you want to estimate, for instance
#' `"sigma"`, `"kappa"`, etc.
#'
#' ## Jensen's Inequality
#'
#' For non-Gaussian models with non-linear link functions, back-transforming
#' aggregated predictions from the link scale does not equal aggregating
#' predictions already transformed to the response scale - a phenomenon known as
#' *Jensen's inequality*. `"response"` and `"inverse_link"` both return
#' predictions on the response scale; however, `"response"` first calculates
#' predictions on the response scale for each observation and *then* aggregates
#' them by the groups or levels defined in `by`. By contrast, `"inverse_link"`
#' first calculates predictions on the link scale for each observation,
#' aggregates them by the groups or levels defined in `by`, and finally
#' back-transforms the predictions to the response scale. Both approaches have
#' advantages and disadvantages. `"response"` usually produces less biased
#' predictions, but confidence intervals may fall outside reasonable bounds (for
#' instance, becoming negative for count data). The `"inverse_link"` approach is
#' more robust in terms of confidence intervals, though it may produce biased
#' predictions. However, you can set `bias_correction = TRUE` to adjust for this
#' bias (and optionally pass a sensible value to `residual_variance` to specify
#' the assumed variance).
#'
#' In particular for mixed models, using `"response"` is recommended, because
#' averaging across random effects groups is then more accurate.
#'
#' `bias_correction = TRUE` is passed via `...`. For mixed models, it switches
#' to the link-scale approach, also if `predict = "response"`. It
#' back-transforms the estimates and the confidence limits with
#' `linkinv(eta) + 0.5 * sigma^2 * linkinv''(eta)` instead of `linkinv(eta)`,
#' where `sigma^2` is a variance. For a log link, this is approximately
#' `exp(eta + sigma^2 / 2)`. It changes the results only for non-identity links.
#' The correction concerns the link function of the model. It does not apply to
#' transformations of the response in the model formula, such as `log(y)`. Use
#' the `transform` argument to back-transform such predictions.
#'
#' The correction applies to mixed models, where the back-transformed
#' link-scale estimate differs from the population-averaged mean on the
#' response scale because of random effects. For models without random effects
#' (for instance a Poisson `glm()`), the back-transformed estimate is already
#' the mean. So no correction is applied, `predict` is not changed, and a
#' message says so. Only if you set `sigma` or `residual_variance` explicitly,
#' the correction is applied to such models, which is not recommended.
#'
#' For mixed models, `sigma^2` defaults to the total variance of the random
#' effects, including observation-level random effects (via
#' [`insight::get_variance()`]; for random slopes, the variance is averaged over
#' the covariates). This follows the recommendation of the **emmeans** package,
#' which uses the combined SD of all random-effect and over-dispersion
#' components to estimate population-averaged means (see
#' `vignette("transformations", package = "emmeans")`, section "CBPP example").
#' Use `sigma` or `residual_variance` to set another value.
#' `bias_correction` is off by default, because this variance is not clearly
#' defined for all mixed models.
#'
#' With `backend = "marginaleffects"`, the link-scale estimate averages across
#' the random-effect levels, so it includes the mean of the predicted random
#' effects. For **lme4** models, set `re.form = NA` to apply the correction to
#' the population-level prediction (random effects at zero). With the same
#' variance, this reproduces the bias-adjusted estimates of **emmeans**
#' (`bias.adjust = TRUE`).
#'
#' @section Finite mixture models:
#'
#' For finite mixture models (currently, only the [`brms::mixture()`] family
#' from package *brms* is supported), use `predict = "link"` to return predicted
#' values stratified by class membership. To predict the class membership, use
#' `predict = "classification"`. See also
#' [this vignette](https://easystats.github.io/modelbased/articles/practical_growthmixture.html).
#'
#' @section Equivalence tests (smallest effect size of interest):
#'
#' There are two ways of performing equivalence tests with **modelbased**.
#'
#' - Using the *marginaleffects* machinery
#'
#'   The first is by specifying the `equivalence` argument. It takes a numeric
#'   vector of length two, defining the lower and upper bounds of the region of
#'   equivalence (ROPE). The output then includes an additional column
#'   `p_Equivalence`. A high p-value (non-significant result) means we reject the
#'   assumption of practical equivalence (and that a minimal important difference
#'   can be assumed, or that the estimate of the predicted value, slope or
#'   contrast is likely outside the ROPE).
#'
#' - Using the `equivalence_test()` function
#'
#'   The second option is to use the [`parameters::equivalence_test.lm()`]
#'   function from the **parameters** package on the output of
#'   `estimate_means()`, `estimate_slopes()` or `estimate_contrasts()`. This
#'   method is more flexible and implements different "rules" to calculate
#'   practical equivalence. Furthermore, the rule decisions of accepting,
#'   rejecting, or undecided regarding the null hypothesis of the equivalence
#'   test are also provided. Thus, resulting p-values may differ from those
#'   p-values returned when using the `equivalence` argument.
#'
#' The output from `equivalence_test()` returns a column `SGPV`, the "second
#' generation p-value", which is equivalent to the `p (Equivalence)` column when
#' using the `equivalence` argument. It is basically representative of the ROPE coverage
#' from the confidence interval of the estimate (i.e. the proportion of the
#' confidence intervals that lies within the region of practical equivalence).
#'
#' @section Global Options to Customize Estimation of Marginal Means:
#'
#' - `modelbased_backend`: `options(modelbased_backend = <string>)` will set a
#'   default value for the `backend` argument and can be used to set the package
#'   used by default to calculate marginal means. Can be `"marginaleffects"` or
#'   `"emmeans"`.
#'
#' - `modelbased_estimate`: `options(modelbased_estimate = <string>)` will
#'   set a default value for the `estimate` argument.
#'
#' - `modelbased_integer`: `options(modelbased_integer = <value>)` will set the
#'   minimum number of unique values in an integer predictor to treat that
#'   predictor as a "discrete integer" or as continuous. If the integer has more
#'   than `modelbased_integer` unique values, it is treated as continuous. Set
#'   to `TRUE` to always treat integer predictors as continuous.
#'
#' @return A data frame of estimated marginal means.
#'
#' @references
#' Arel-Bundock, Vincent. 2026. Model to Meaning: How to Interpret Statistical
#' Models with R and Python. A Chapman & Hall Book. Boca Raton London New York:
#' CRC Press, Taylor & Francis Group.
#'
#' Chatton, A. and Rohrer, J.M. 2024. The Causal Cookbook: Recipes for
#' Propensity Scores, G-Computation, and Doubly Robust Standardization. Advances
#' in Methods and Practices in Psychological Science. 2024;7(1).
#' \doi{10.1177/25152459241236149}
#'
#' Dickerman, Barbra A., and Miguel A. Hernán. 2020. Counterfactual Prediction
#' Is Not Only for Causal Inference. European Journal of Epidemiology 35 (7):
#' 615–17. \doi{10.1007/s10654-020-00659-8}
#'
#' Heiss, A. (2022). Marginal and conditional effects for GLMMs with
#' {marginaleffects}. Andrew Heiss. \doi{10.59350/xwnfm-x1827}
#'
#' @examplesIf all(insight::check_if_installed(c("marginaleffects", "see", "lme4"), quietly = TRUE))
#' library(modelbased)
#'
#' # Frequentist models
#' # -------------------
#' model <- lm(Petal.Length ~ Sepal.Width * Species, data = iris)
#'
#' estimate_means(model)
#'
#' # the `length` argument is passed to `insight::get_datagrid()` and modulates
#' # the number of representative values to return for numeric predictors
#' estimate_means(model, by = c("Species", "Sepal.Width"), length = 2)
#'
#' # an alternative way to setup your data grid is specify the values directly
#' estimate_means(model, by = c("Species", "Sepal.Width = c(2, 4)"))
#'
#' # or use one of the many predefined "tokens" that help you creating a useful
#' # data grid - to learn more about creating data grids, see help in
#' # `?insight::get_datagrid`.
#' estimate_means(model, by = c("Species", "Sepal.Width = [fivenum]"))
#'
#' \dontrun{
#' # same for factors: filter by specific levels
#' estimate_means(model, by = "Species = c('versicolor', 'setosa')")
#' estimate_means(model, by = c("Species", "Sepal.Width = 0"))
#'
#' # estimate marginal average of response at values for numeric predictor
#' estimate_means(model, by = "Sepal.Width", length = 5)
#' estimate_means(model, by = "Sepal.Width = c(2, 4)")
#'
#' # or provide the definition of the data grid as list
#' estimate_means(
#'   model,
#'   by = list(Sepal.Width = c(2, 4), Species = c("versicolor", "setosa"))
#' )
#'
#' # equivalence test: the null-hypothesis is that the estimate is outside
#' # the equivalence bounds [-4.5, 4.5]
#' estimate_means(model, by = "Species", equivalence = c(-4.5, 4.5))
#'
#' # bootstrapping confidence intervals, requires argument `iterations`
#' estimate_means(
#'   model,
#'   by = "Species",
#'   iterations = 50
#' )
#'
#' # or use the faster simulation method
#' estimate_means(
#'   model,
#'   by = "Species",
#'   iterations = 50,
#'   method = "simulation"
#' )
#'
#' # request "Bayesian indices" with `centrality`
#' estimate_means(
#'   model,
#'   by = "Species",
#'   iterations = 50,
#'   centrality = "median",
#'   test = c("pd", "p_map")
#' )
#'
#' # Methods that can be applied to it:
#' means <- estimate_means(model, by = c("Species", "Sepal.Width = 0"))
#'
#' plot(means) # which runs visualisation_recipe()
#' standardize(means)
#'
#' # grids for numeric predictors, combine range and length
#' model <- lm(Sepal.Length ~ Sepal.Width * Petal.Length, data = iris)
#'
#' # create a "grid": value range for first numeric predictor, mean +/-1 SD
#' # for remaining numeric predictors.
#' estimate_means(model, c("Sepal.Width", "Petal.Length"), range = "grid")
#'
#' # range from minimum to maximum spread over four values,
#' # and mean +/- 1 SD (a total of three values)
#' estimate_means(
#'   model,
#'   by = c("Sepal.Width", "Petal.Length"),
#'   range = c("range", "sd"),
#'   length = c(4, 3)
#' )
#'
#' data <- iris
#' data$Petal.Length_factor <- ifelse(data$Petal.Length < 4.2, "A", "B")
#'
#' model <- lme4::lmer(
#'   Petal.Length ~ Sepal.Width + Species + (1 | Petal.Length_factor),
#'   data = data
#' )
#' estimate_means(model)
#' estimate_means(model, by = "Sepal.Width", length = 3)
#' }
#' @export
estimate_means <- function(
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
) {
  # Process argument ---------------------------------------------------------
  # --------------------------------------------------------------------------

  # set defaults
  if (is.null(backend)) {
    backend <- getOption("modelbased_backend", "marginaleffects")
  }

  # validate input
  estimate <- .validate_estimate_arg(estimate)
  backend <- insight::validate_argument(backend, c("marginaleffects", "emmeans"))

  # prediction intervals are computed from the estimated means, see below
  prediction_interval <- identical(predict, "prediction")
  if (prediction_interval) {
    .check_prediction_interval(model, estimate)
    predict <- NULL
  }

  if (backend == "emmeans") {
    # Emmeans ----------------------------------------------------------------
    estimated <- get_emmeans(
      model,
      by = by,
      predict = predict,
      keep_iterations = keep_iterations,
      verbose = verbose,
      ...
    )
    # for backend emmeans, we default "estimate" to "typical" - the argument
    # is not used, but this makes sure the right table header is used.
    estimate <- "typical"
    means <- .format_emmeans_means(estimated, model, ci = ci, verbose = verbose, ...)
  } else {
    # Marginalmeans ----------------------------------------------------------
    estimated <- get_marginalmeans(
      model,
      by = by,
      predict = predict,
      ci = ci,
      estimate = estimate,
      transform = transform,
      iterations = iterations,
      keep_iterations = keep_iterations,
      verbose = verbose,
      ...
    )
    means <- format(estimated, model, ci = ci, ...)
  }

  # sanity check - did method return standard errors?
  .check_standard_errors(
    out = means,
    by = attributes(means)$by,
    model = model,
    verbose = verbose
  )

  # restore attributes later
  info <- attributes(estimated)

  if (prediction_interval) {
    means <- .add_prediction_interval(means, model, ci = ci)
    info$predict <- "prediction"
  }

  # Table formatting
  attr(means, "table_title") <- c(
    switch(
      estimate,
      specific = ,
      typical = "Conditional Predictions",
      average = ,
      population = "Marginal Predictions"
    ),
    "blue"
  )

  attr(means, "table_footer") <- .table_footer(
    means,
    type = ifelse(estimate == "specific", "predictions", "means"),
    by = info$by,
    model = model,
    info = info,
    verbose = verbose
  )

  if (prediction_interval) {
    attr(means, "table_footer") <- .prediction_interval_footer(attr(
      means,
      "table_footer"
    ))
  }

  # Add attributes
  attr(means, "model") <- model
  attr(means, "response") <- insight::find_response(model)
  attr(means, "ci") <- ci
  attr(means, "backend") <- backend
  attr(means, "coef_name") <- intersect(.valid_coefficient_names(model), colnames(means))
  attr(means, "call") <- match.call()

  # add attributes from workhorse function
  attributes(means) <- utils::modifyList(attributes(means), info[.info_elements()])
  means <- .rename_focal_attributes(means)

  # output from the emmeans backend has no `model_info` attribute, which we
  # need for plotting, e.g. to color the response categories of ordinal models
  if (backend == "emmeans") {
    attr(means, "model_info") <- insight::model_info(model, response = 1, verbose = FALSE)
  }

  # Output
  class(means) <- unique(c("estimate_means", class(means)))
  means
}
