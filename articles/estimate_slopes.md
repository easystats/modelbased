# Estimate marginal effects

This vignette demonstrates how to estimate marginal effects (slopes and
derivatives) using
[`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md).

**Marginal means *vs.* Marginal effects.** Marginal slopes are to
numeric predictors what marginal means are to categorical predictors, in
the sense that both can be conditioned on or averaged over other
predictors in the model. The key difference is the target quantity:
whereas
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md)
returns expected values of the outcome variable (e.g., *“the average
reaction time in condition C1 is 1366 ms”*),
[`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)
returns **derivatives (slopes) of the outcome with respect to a numeric
predictor** (e.g., *“the average effect of `x` in condition C1 is
0.33”*). When visualizing marginal effects, the y-axis therefore
represents the slope (rate of change) of the focal numeric predictor
rather than the predicted outcome itself.

Let’s walk through several examples.

## Marginal effects over a factor’s levels

Let’s fit a linear model with an interaction between a continuous
predictor (`Petal.Length`) and a factor (`Species`), and visualize the
predicted relationships:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`parameters`](https://easystats.github.io/parameters/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`performance`](https://easystats.github.io/performance/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`modelbased`](https://easystats.github.io/modelbased/)`)`\
\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Length`` ``~`` ``Petal.Length`` ``*`` ``Species``, data ``=`` ``iris``)`\
\
[`estimate_relation`](https://easystats.github.io/modelbased/reference/estimate_expectation.md)`(``model``)`` ``|>`\
`  `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`

![Line plot of predicted Sepal.Length against Petal.Length, with one
line and confidence band per species. The lines rise for all three
species, more steeply for versicolor and
virginica.](estimate_slopes_files/figure-html/unnamed-chunk-2-1.png)

Visually, the slope of `Petal.Length` appears positive across all three
species, though somewhat steeper for *versicolor* and *virginica* than
for *setosa*:

\
[`parameters`](https://easystats.github.io/parameters/reference/model_parameters.html)`(``model``)`

    > Parameter                           | Coefficient |   SE |         95% CI
    > -------------------------------------------------------------------------
    > (Intercept)                         |        4.21 | 0.41 | [ 3.41,  5.02]
    > Petal Length                        |        0.54 | 0.28 | [ 0.00,  1.09]
    > Species [versicolor]                |       -1.81 | 0.60 | [-2.99, -0.62]
    > Species [virginica]                 |       -3.15 | 0.63 | [-4.41, -1.90]
    > Petal Length × Species [versicolor] |        0.29 | 0.30 | [-0.30,  0.87]
    > Petal Length × Species [virginica]  |        0.45 | 0.29 | [-0.12,  1.03]
    > 
    > Parameter                           | t(144) |      p
    > -----------------------------------------------------
    > (Intercept)                         |  10.34 | < .001
    > Petal Length                        |   1.96 | 0.052 
    > Species [versicolor]                |  -3.02 | 0.003 
    > Species [virginica]                 |  -4.97 | < .001
    > Petal Length × Species [versicolor] |   0.97 | 0.334 
    > Petal Length × Species [virginica]  |   1.56 | 0.120

In the model summary, the interaction terms are not statistically
significant, and removing the interaction does not substantially worsen
model fit. For the sake of demonstration, however, we keep the full
interaction model:

\
`model2`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Length`` ``~`` ``Petal.Length`` ``+`` ``Species``, data ``=`` ``iris``)`\
\
[`test_performance`](https://easystats.github.io/performance/reference/test_performance.html)`(``model``, ``model2``)`

    > Name   | Model |    BF | df | df_diff | Criterion | Chi2 |     p
    > ----------------------------------------------------------------
    > model  |    lm |       |  7 |         |     92.77 |      |      
    > model2 |    lm | 26.52 |  5 |      -2 |     96.23 | 3.47 | 0.177
    > Models were detected as nested (in terms of fixed parameters) and are compared in sequential order.

Suppose we are not interested in species-specific slopes, but rather in
the **overall trend** of `Petal.Length` across all species. We can
compute its **marginal effect**, which averages the slope across the
levels of `Species` (by default using equal weights over a balanced
grid, `estimate = "typical"`):

\
`slopes`` ``<-`` `[`estimate_slopes`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)`(``model``, trend ``=`` ``"Petal.Length"``)`\
\
`slopes`

    > Estimated Marginal Effects
    > 
    > Slope |   SE |       95% CI | t(144) |      p
    > ---------------------------------------------
    > 0.79  | 0.10 | [0.59, 0.99] |   7.69 | < .001
    > 
    > Marginal effects estimated for Petal.Length
    > Type of slope was dY/dX

The overall effect of `Petal.Length`, **marginalized over `Species`**,
is positive and statistically significant.

## Effects for each factor’s levels

If we instead want the conditional slope of `Petal.Length` separately
within each species, we specify `by = "Species"`:

\
`slopes`` ``<-`` `[`estimate_slopes`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)`(``model``, trend ``=`` ``"Petal.Length"``, by ``=`` ``"Species"``)`\
\
`slopes`

    > Estimated Marginal Effects
    > 
    > Species    | Slope |   SE |        95% CI | t(144) |      p
    > -----------------------------------------------------------
    > setosa     |  0.54 | 0.28 | [ 0.00, 1.09] |   1.96 |  0.052
    > versicolor |  0.83 | 0.10 | [ 0.63, 1.03] |   8.10 | < .001
    > virginica  |  1.00 | 0.09 | [ 0.82, 1.17] |  11.43 | < .001
    > 
    > Marginal effects estimated for Petal.Length
    > Type of slope was dY/dX

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``slopes``)`

![Point plot of the slope of Petal.Length for each of the three species
with confidence intervals. All slopes are
positive.](estimate_slopes_files/figure-html/unnamed-chunk-6-1.png)

## Interactions between two continuous variables

Interactions between two continuous variables can be challenging to
interpret from regression tables alone. Using
[`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md),
we can evaluate how the slope of one continuous predictor changes across
values of a second continuous predictor (a moderator).

The resulting plot - closely related to **Johnson-Neyman intervals**
(Johnson and Fay 1950) - displays the estimated slope of the focal
predictor along with regions where that slope is statistically
distinguishable from zero. See also [this
vignette](https://easystats.github.io/modelbased/articles/introduction_comparisons_3.html)
for further details.

For example, in the `mtcars` dataset, the negative effect of horsepower
(`hp`) on fuel efficiency (`mpg`) weakens as vehicle weight (`wt`)
increases, and is statistically significant only for lighter cars
(`wt < 3.68`):

\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``mpg`` ``~`` ``hp`` ``*`` ``wt``, data ``=`` ``mtcars``)`\
\
`slopes`` ``<-`` `[`estimate_slopes`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)`(``model``, trend ``=`` ``"hp"``, by ``=`` ``"wt"``)`\
\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``slopes``)`` ``+`\
`  `[`geom_hline`](https://ggplot2.tidyverse.org/reference/geom_abline.html)`(``yintercept ``=`` ``0``, linetype ``=`` ``"dashed"``, color ``=`` ``"red"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Line plot of the slope of hp on mpg across values of wt, with a
confidence band, a dashed red line at 0, and significance shown by
color. The negative slope weakens as wt
increases.](estimate_slopes_files/figure-html/unnamed-chunk-7-1.png)

## Describing and reporting non-linear relationships (e.g., in GAMs)

**Generalized Additive Models (GAMs)** are a flexible class of models
that extend GLMs by allowing smooth, non-linear relationships between
predictors and the outcome.

Consider the following GAM modeling `Sepal.Width` as a smooth function
of `Petal.Length`:

\
`# Fit a non-linear Generalized Additive Model (GAM)`\
`model`` ``<-`` ``mgcv``::`[`gam`](https://rdrr.io/pkg/mgcv/man/gam.html)`(``Sepal.Width`` ``~`` `[`s`](https://rdrr.io/pkg/mgcv/man/s.html)`(``Petal.Length``)``, data ``=`` ``iris``)`\
\
[`estimate_relation`](https://easystats.github.io/modelbased/reference/estimate_expectation.md)`(``model``, length ``=`` ``50``)`` ``|>`\
`  `[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``)`

![Line plot of predicted Sepal.Width across Petal.Length from the GAM,
shown as a smooth non-linear curve with a confidence
band.](estimate_slopes_files/figure-html/unnamed-chunk-8-1.png)

The GAM captures the non-linear relationship between the two variables
(when ignoring `Species`).

However, summarizing and reporting smooth terms in a manuscript can be
challenging:

\
`parameters``::`[`parameters`](https://easystats.github.io/parameters/reference/model_parameters.html)`(``model``)`

    > # Fixed Effects
    > 
    > Parameter   | Coefficient |   SE |       95% CI | t(142.33) |      p
    > --------------------------------------------------------------------
    > (Intercept) |        3.06 | 0.03 | [3.01, 3.11] |    118.31 | < .001
    > 
    > # Smooth Terms
    > 
    > Parameter                  |     F |   df |      p
    > --------------------------------------------------
    > Smooth term (Petal Length) | 17.52 | 6.67 | < .001

Unlike linear regression slopes, the basis coefficients of a smooth term
are not directly interpretable on their own—the model summary tells us
that the smooth term is statistically significant (F = 17.52, p \<
.001), but not *where* the curve increases or decreases.

To quantify the local rate of change along the curve, we can compute the
**marginal derivative** (instantaneous slope) of the smooth term across
a grid of `Petal.Length` values using
[`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.md):

\
`# Compute derivative along the smooth curve`\
`deriv`` ``<-`` `[`estimate_slopes`](https://easystats.github.io/modelbased/reference/estimate_slopes.md)`(`\
`  ``model``,`\
`  trend ``=`` ``"Petal.Length"``,`\
`  by ``=`` ``"Petal.Length"``,`\
`  length ``=`` ``100`\
`)`\
\
`# Visualize`\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``deriv``)`` ``+`\
`  `[`geom_hline`](https://ggplot2.tidyverse.org/reference/geom_abline.html)`(``yintercept ``=`` ``0``, linetype ``=`` ``"dashed"``, color ``=`` ``"red"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Line plot of the GAM derivative, the slope of Petal.Length at each
Petal.Length, with a confidence band and a dashed red line at 0. It is
negative between about 2.0 and 3.15 and positive between 3.74 and
4.28.](estimate_slopes_files/figure-html/unnamed-chunk-10-1.png)

This plot shows the instantaneous slope of the fitted curve at each
point along `Petal.Length`. There is a statistically significant
negative slope between roughly `Petal.Length = 2.0` and `3.15`, followed
by a statistically significant positive slope between `3.74` and `4.28`.

Finally, calling [`summary()`](https://rdrr.io/r/base/summary.html) on
the derivative object groups the curve into contiguous intervals
(analogous to Johnson-Neyman intervals), reporting the direction and
statistical significance of the trend within each region for concise
reporting:

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``deriv``)`

    > Johnson-Neymann Intervals
    > 
    > Start |  End | Direction | Confidence     
    > ------------------------------------------
    > 1.00  | 1.72 | positive  | Not Significant
    > 1.77  | 1.95 | negative  | Not Significant
    > 2.01  | 3.15 | negative  | Significant    
    > 3.21  | 3.44 | negative  | Not Significant
    > 3.50  | 3.68 | positive  | Not Significant
    > 3.74  | 4.28 | positive  | Significant    
    > 4.34  | 6.24 | positive  | Not Significant
    > 6.30  | 6.90 | negative  | Not Significant
    > 
    > Marginal effects estimated for Petal.Length
    > Type of slope was dY/dX

## References

Johnson, Palmer O., and Leo C. Fay. 1950. “The Johnson-Neyman Technique,
Its Theory and Application.” *Psychometrika* 15 (4): 349–67.
<https://doi.org/10.1007/BF02288864>.
