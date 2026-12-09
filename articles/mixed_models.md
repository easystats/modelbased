# Mixed effects models

### Estimated Marginal Means in Mixed Effects Models: Navigating Conditional and Marginal Effects

Mixed models, with their ability to account for hierarchical or
clustered data, offer powerful tools for understanding complex
relationships. A key aspect of interpreting these models is
understanding **estimated marginal means (EMMs)**, which represent the
predicted outcome for specific groups or conditions, while holding other
variables constant, or averaging over them. However, calculating EMMs in
mixed models is not always straightforward, and the results can vary
depending on the approach taken.

One crucial distinction is between **conditional** and **marginal**
predictions (or effects). Conditional predictions are specific to a
typical or particular cluster level (where random effects are set to
zero or fixed at a specific group). Marginal predictions, on the other
hand, average over the random effects, providing an overall estimate
across clusters in the population (Heiss 2022).

In mixed models, two distinct choices determine an estimated mean:

1.  **Which random effects enter each prediction** (controlled via
    `re.form` for frequentist models or `re_formula` for Bayesian
    models).
2.  **Which predictions to average over** across covariates and
    observations (controlled via `estimate`).

With `backend = "marginaleffects"`,
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md)
includes the fitted random effects for each group represented in the
prediction data by default (`re.form = NULL`), producing *marginal*
(cluster-averaged) predictions. Use `re.form = NA` to set the random
effects to zero for each prediction, yielding *conditional*
(typical-cluster) predictions. Note that terminology differs across
packages: the [glmmTMB
documentation](https://glmmtmb.github.io/glmmTMB/reference/predict.glmmTMB.html),
for example, calls predictions with zero random effects
*population-level* predictions.

The `estimate` argument determines the prediction data and how non-focal
covariates are handled:

- `"typical"` (default): uses a balanced reference grid representing all
  combinations of focal predictor levels.
- `"average"`: averages predictions over the observed rows within each
  level of the focal predictor.
- `"population"`: assigns each focal predictor level to every observed
  row and averages the resulting predictions for that level.

With a nonlinear link function (e.g., in GLMMs), averaging
response-scale predictions that include fitted random effects
(`re.form = NULL`) can yield substantially different means from
predicting with the random effects set to zero (`re.form = NA`). See the
[vignette on marginalization
methods](https://easystats.github.io/modelbased/articles/technical_marginalization.html)
for details on these grids.

### Linear mixed models

#### Balanced Data

This section demonstrates the calculation of estimated marginal means
(EMMs) in a linear mixed model using balanced data. We’ll use the
`sleepstudy` dataset from the **lme4** package.

In this example, we fit a linear mixed model predicting `Reaction` based
on `Days`, with random intercepts and slopes for `Subject`. Because the
data is balanced and we have a linear model, point estimates are
identical across all marginalization methods.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`modelbased`](https://easystats.github.io/modelbased/)`)`\
[`data`](https://rdrr.io/r/utils/data.html)`(``sleepstudy``, package ``=`` ``"lme4"``)`\
`model`` ``<-`` ``lme4``::`[`lmer`](https://rdrr.io/pkg/lme4/man/lmer.html)`(``Reaction`` ``~`` ``Days`` ``+`` ``(``1`` ``+`` ``Days`` ``|`` ``Subject``)``, data ``=`` ``sleepstudy``)`\
\
`` # `estimate = "typical"`, `re.form = NULL`: a "typical" observation ``\
`# across (balanced) clusters on average`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"Days"``)`\
`#> Conditional Predictions`\
`#> `\
`#> Days |           Mean (95% CI)`\
`#> ------------------------------`\
`#> 0    | 251.41 (237.94, 264.87)`\
`#> 1    | 261.87 (248.48, 275.27)`\
`#> 2    | 272.34 (258.34, 286.34)`\
`#> 3    | 282.81 (267.60, 298.02)`\
`#> 4    | 293.27 (276.39, 310.16)`\
`#> 5    | 303.74 (284.83, 322.65)`\
`#> 6    | 314.21 (293.03, 335.39)`\
`#> 7    | 324.68 (301.05, 348.31)`\
`#> 8    | 335.14 (308.94, 361.35)`\
`#> 9    | 345.61 (316.74, 374.48)`\
`#> `\
`#> Variable predicted: Reaction`\
`#> Predictors modulated: Days`\
`#> Random effects: Averaged over a balanced grid of cluster levels.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
\
`` # `estimate = "typical"`, `re.form = NA`: a "typical" observation ``\
`` # for a "typical" (average) cluster - `re.form = NA` gives the same means here ``\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"Days"``, re.form ``=`` ``NA``)`\
`#> Conditional Predictions`\
`#> `\
`#> Days |           Mean (95% CI)`\
`#> ------------------------------`\
`#> 0    | 251.41 (237.94, 264.87)`\
`#> 1    | 261.87 (248.48, 275.27)`\
`#> 2    | 272.34 (258.34, 286.34)`\
`#> 3    | 282.81 (267.60, 298.02)`\
`#> 4    | 293.27 (276.39, 310.16)`\
`#> 5    | 303.74 (284.83, 322.65)`\
`#> 6    | 314.21 (293.03, 335.39)`\
`#> 7    | 324.68 (301.05, 348.31)`\
`#> 8    | 335.14 (308.94, 361.35)`\
`#> 9    | 345.61 (316.74, 374.48)`\
`#> `\
`#> Variable predicted: Reaction`\
`#> Predictors modulated: Days`\
`#> Random effects: Conditional on a typical cluster.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
\
`# fully marginalized predictions, still same result as above`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"Days"``, estimate ``=`` ``"average"``)`\
`#> Marginal Predictions`\
`#> `\
`#> Days |           Mean (95% CI)`\
`#> ------------------------------`\
`#> 0    | 251.41 (237.94, 264.87)`\
`#> 1    | 261.87 (248.48, 275.27)`\
`#> 2    | 272.34 (258.34, 286.34)`\
`#> 3    | 282.81 (267.60, 298.02)`\
`#> 4    | 293.27 (276.39, 310.16)`\
`#> 5    | 303.74 (284.83, 322.65)`\
`#> 6    | 314.21 (293.03, 335.39)`\
`#> 7    | 324.68 (301.05, 348.31)`\
`#> 8    | 335.14 (308.94, 361.35)`\
`#> 9    | 345.61 (316.74, 374.48)`\
`#> `\
`#> Variable predicted: Reaction`\
`#> Predictors modulated: Days`\
`#> Random effects: Marginalized across clusters.`\
`#> Standard errors and confidence intervals are based on the delta method.`

#### Imbalanced Data

This section explores the impact of imbalanced data on EMM calculations
in linear mixed models. We’ll use the `penguins` dataset, which has
imbalanced groups that we use as higher-level unit, as well as
imbalanced predictors.

Here, `estimate = "typical"` averages predictions over a balanced grid
that includes each species. The estimated random effects average to zero
on this grid, which gives the same means as setting `re.form = NA` for
this model.

\
[`data`](https://rdrr.io/r/utils/data.html)`(``penguins``)`\
`# Add a non-focal categorical covariate to illustrate differences`\
`# in marginalization`\
`penguins``$``body_mass`` ``<-`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``datawizard``::`[`categorize`](https://easystats.github.io/datawizard/reference/categorize.html)`(``penguins``$``body_mass``)``)`\
`model`` ``<-`` ``lme4``::`[`lmer`](https://rdrr.io/pkg/lme4/man/lmer.html)`(``bill_len`` ``~`` ``sex`` ``+`` ``body_mass`` ``+`` ``(``1`` ``|`` ``species``)``, data ``=`` ``penguins``)`\
\
`# conditional predictions marginalized over`\
`# a "balanced" grid of random effects`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"sex"``)`\
`#> Conditional Predictions`\
`#> `\
`#> sex    |        Mean (95% CI)`\
`#> -----------------------------`\
`#> female | 43.34 (37.28, 49.39)`\
`#> male   | 46.81 (40.75, 52.86)`\
`#> `\
`#> Variable predicted: bill_len`\
`#> Predictors modulated: sex`\
`#> Predictors averaged over a balanced grid: body_mass`\
`#> Random effects: Averaged over a balanced grid of cluster levels.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
\
`# (fully) marginal predictions`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"sex"``, estimate ``=`` ``"average"``)`\
`#> Marginal Predictions`\
`#> `\
`#> sex    |        Mean (95% CI)`\
`#> -----------------------------`\
`#> female | 42.10 (36.04, 48.15)`\
`#> male   | 45.85 (39.80, 51.91)`\
`#> `\
`#> Variable predicted: bill_len`\
`#> Predictors modulated: sex`\
`#> Predictors averaged within levels of sex: body_mass`\
`#> Random effects: Marginalized across clusters.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
\
`# marginal predictions conditioning on a "typical" cluster`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"sex"``, estimate ``=`` ``"average"``, re.form ``=`` ``NA``)`\
`#> Marginal Predictions`\
`#> `\
`#> sex    |        Mean (95% CI)`\
`#> -----------------------------`\
`#> female | 43.22 (37.17, 49.28)`\
`#> male   | 46.92 (40.87, 52.98)`\
`#> `\
`#> Variable predicted: bill_len`\
`#> Predictors modulated: sex`\
`#> Predictors averaged within levels of sex: body_mass`\
`#> Random effects: Conditional on a typical cluster.`\
`#> Standard errors and confidence intervals are based on the delta method.`

#### Excursus: Technical Details

To better understand how these predictions are computed under the hood,
let’s break down the underlying workflow. The code below illustrates the
manual step-by-step procedures for grid-based versus sample-averaged
predictions.

Technically, `estimate_means(model, "sex")` is equivalent to

1.  creating a balanced data grid of all combinations of predictor
    levels including random effect levels
2.  predicting the outcome for the artificial observations represented
    by that data grid
3.  followed by averaging the predictions by the levels of the focal
    predictors.

\
`dg`` ``<-`` ``insight``::`[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``model``, ``"sex"``, factors ``=`` ``"all"``, include_random ``=`` ``TRUE``)`\
`out`` ``<-`` `[`cbind`](https://rdrr.io/r/base/cbind.html)`(``predicted ``=`` `[`predict`](https://rdrr.io/r/stats/predict.html)`(``model``, newdata ``=`` ``dg``)``, ``dg``)`\
[`aggregate`](https://rdrr.io/r/stats/aggregate.html)`(``out``$``predicted``, `[`list`](https://rdrr.io/r/base/list.html)`(``sex ``=`` ``out``$``sex``)``, ``mean``)`\
`#>      sex  x`\
`#> 1 female 43`\
`#> 2   male 47`

`estimate_means(model, "sex", estimate = "average")` is equivalent to

1.  predicting the outcome for each observation in the data
2.  followed by averaging the predictions by the levels of the focal
    predictors.

\
`out`` ``<-`` `[`cbind`](https://rdrr.io/r/base/cbind.html)`(``predicted ``=`` `[`predict`](https://rdrr.io/r/stats/predict.html)`(``model``)``, ``insight``::`[`get_data`](https://easystats.github.io/insight/reference/get_data.html)`(``model``)``)`\
[`aggregate`](https://rdrr.io/r/stats/aggregate.html)`(``out``$``predicted``, `[`list`](https://rdrr.io/r/base/list.html)`(``sex ``=`` ``out``$``sex``)``, ``mean``)`\
`#>      sex  x`\
`#> 1 female 42`\
`#> 2   male 46`

### Generalized linear mixed models

The generalized linear mixed model (GLMM) example, using a Poisson
distribution to model fish counts, demonstrates the substantial
differences between marginal and conditional predictions in non-linear
models. When examining the effect of the `camper` variable, marginal
predictions yield higher estimated means (1.26 for `camper = 0` and 3.21
for `camper = 1`) compared to conditional predictions (using
`re.form = NA`), which are lower (0.66 for `camper = 0` and 1.68 for
`camper = 1`).

\
[`data`](https://rdrr.io/r/utils/data.html)`(``"fish"``, package ``=`` ``"insight"``)`\
`model`` ``<-`` ``lme4``::`[`glmer`](https://rdrr.io/pkg/lme4/man/glmer.html)`(`\
`  ``count`` ``~`` ``child`` ``+`` ``camper`` ``+`` ``(``1`` ``|`` ``persons``)``,`\
`  data ``=`` ``fish``,`\
`  family ``=`` `[`poisson`](https://rdrr.io/r/stats/family.html)`(``)`\
`)`\
\
`# conditional predictions marginalized over`\
`# a "balanced" grid of random effects`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"camper"``, verbose ``=`` ``FALSE``)`\
`#> Conditional Predictions`\
`#> `\
`#> camper |      Mean (95% CI)`\
`#> ---------------------------`\
`#> 0      | 1.26 (-0.28, 2.79)`\
`#> 1      | 3.21 (-0.68, 7.10)`\
`#> `\
`#> Variable predicted: count`\
`#> Predictors modulated: camper`\
`#> Predictors held at: child (0.68)`\
`#> Random effects: Averaged over a balanced grid of cluster levels.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
`#> Predictions are on the response-scale.`\
\
`# conditional predictions for a "typical" cluster`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"camper"``, re.form ``=`` ``NA``, verbose ``=`` ``FALSE``)`\
`#> Conditional Predictions`\
`#> `\
`#> camper |      Mean (95% CI)`\
`#> ---------------------------`\
`#> 0      | 0.66 (-0.14, 1.46)`\
`#> 1      | 1.68 (-0.36, 3.71)`\
`#> `\
`#> Variable predicted: count`\
`#> Predictors modulated: camper`\
`#> Predictors held at: child (0.68)`\
`#> Random effects: Conditional on a typical cluster.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
`#> Predictions are on the response-scale.`

When using `estimate = "average"` to average across all observations and
clusters, the differences between marginal and conditional predictions
(regarding random effects) persist, with marginal predictions showing
higher means (1.52 and 4.54) than conditional predictions (1.20 and
3.19), but both results differ from the predictions for “typical”
observations based on the default `estimate` option, as shown in the
previous output.

\
`# (fully) marginal predictions`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"camper"``, estimate ``=`` ``"average"``, verbose ``=`` ``FALSE``)`\
`#> Marginal Predictions`\
`#> `\
`#> camper |       Mean (95% CI)`\
`#> ----------------------------`\
`#> 0      | 1.52 (-0.33,  3.38)`\
`#> 1      | 4.54 (-0.95, 10.03)`\
`#> `\
`#> Variable predicted: count`\
`#> Predictors modulated: camper`\
`#> Predictors averaged within levels of camper: child`\
`#> Random effects: Marginalized across clusters.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
`#> Predictions are on the response-scale.`\
\
`# marginal predictions, conditioning on a "typical" cluster`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, ``"camper"``, estimate ``=`` ``"average"``, re.form ``=`` ``NA``, verbose ``=`` ``FALSE``)`\
`#> Marginal Predictions`\
`#> `\
`#> camper |      Mean (95% CI)`\
`#> ---------------------------`\
`#> 0      | 1.20 (-0.26, 2.66)`\
`#> 1      | 3.19 (-0.67, 7.04)`\
`#> `\
`#> Variable predicted: count`\
`#> Predictors modulated: camper`\
`#> Predictors averaged within levels of camper: child`\
`#> Random effects: Conditional on a typical cluster.`\
`#> Standard errors and confidence intervals are based on the delta method.`\
`#> Predictions are on the response-scale.`

This highlights that in GLMMs, the choice between marginal and
conditional predictions significantly impacts the estimated means and,
consequently, the interpretation of the model’s results.

### Bayesian mixed models (`brms`)

For **brms** models, the same choices regarding random effects are
available through `re_formula` (instead of `re.form`). When comparing
**modelbased** output to
[`brms::conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html),
note that `conditional_effects()` evaluates predictions at covariate
values given by `conditions` (and sets `re_formula = NA` by default).
With `re_formula = NULL`, you can specify group levels in `conditions`
to obtain predictions for those specific groups. To compare those
predictions with an estimated mean from
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md),
check which covariate values and group levels each function uses and how
it averages predictions.

For a Bayesian estimated mean, the credible interval summarizes
uncertainty about the average prediction. Averaging group-specific
predictions within each posterior draw (`re_formula = NULL`) captures
uncertainty about the observed sample clusters and can therefore produce
a narrower interval than predicting with the random effects set to zero
(`re_formula = NA`). To include variation across unobserved groups in a
prediction for a new cluster, use
[`brms::posterior_epred()`](https://mc-stan.org/rstantools/reference/posterior_epred.html)
(or pass the corresponding arguments through
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md))
with a new group level in `newdata`, `allow_new_levels = TRUE`, and
`sample_new_levels = "uncertainty"`. See the [brms prediction
documentation](https://paulbuerkner.com/brms/reference/prepare_predictions.html)
for other ways to sample new group effects.

### Conclusion

This vignette has demonstrated the nuances of calculating estimated
marginal means (EMMs) in mixed models, highlighting the critical
distinction between conditional and marginal predictions. While
conditional predictions focus on typical or specific levels of random
effects, marginal predictions average over them, providing a
population-level perspective. We’ve seen that in linear mixed models
with balanced data, these approaches yield identical point estimates.
However, in generalized linear mixed models (GLMMs), the differences
between conditional and marginal predictions can be substantial.

Furthermore, the default approach of calculating predictions for a
balanced data grid (`estimate = "typical"`), while useful for comparing
groups, does not necessarily reflect the actual distribution of
observations in the sample. For imbalanced data, this can yield
noticeably different results even in linear mixed models compared to
sample-averaged predictions.

Use the default `backend = "marginaleffects"` with
`estimate = "average"` or `estimate = "population"` when your target
estimand is an average over observed covariates and grouping levels:

- Choose `estimate = "average"` for predictions averaged within the
  observed groups of the focal predictor.
- Choose `estimate = "population"` to average predictions after
  assigning each focal predictor level to all rows (G-computation).

For plots over a continuous focal predictor, `estimate = "average"` can
produce an irregular curve because it averages a different set of
observed rows at each predictor value. By contrast,
`estimate = "typical"` uses a balanced grid, and
`estimate = "population"` reuses the same observed rows at each
predictor value—both options typically yield smoother curves. See the
[vignette on marginalization
methods](https://easystats.github.io/modelbased/articles/technical_marginalization.html)
for details.

## References

Heiss, Andrew. 2022. “Marginal and Conditional Effects for GLMMs with
{Marginaleffects}.” In *Andrew Heiss’s Blog*.
<https://doi.org/10.59350/xwnfm-x1827>.
