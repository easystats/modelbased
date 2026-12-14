# What are marginal means, why use them, and how to get them?

This vignette introduces the concept of **estimated marginal means**
(also known as *model-based means* or *adjusted predictions*).

## Raw Means

The [`iris`](https://en.wikipedia.org/wiki/Iris_flower_data_set)
dataset, available in base `R`, contains observations of three species
of *iris* flowers (`Species`: *setosa*, *versicolor*, and *virginica*),
for which different features were measured, such as the length and width
of the sepals and petals.

A traditional starting point when reporting such data is descriptive
statistics. For instance, **what is the mean `Sepal.Width` for each of
the three species?**

We can compute these means easily by grouping the observations by
`Species` and calculating the mean and standard deviation (SD):

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`easystats`](https://easystats.github.io/easystats/)`)`\
\
`iris`` ``|>`\
`  ``data_group``(``"Species"``)`` ``|>`\
`  ``describe_distribution``(``select ``=`` ``"Sepal.Width"``)`

    > Species    |    Variable | Mean |   SD |  IQR |        Range | Skewness
    > -----------------------------------------------------------------------
    > setosa     | Sepal.Width | 3.43 | 0.38 | 0.52 | [2.30, 4.40] |     0.04
    > versicolor | Sepal.Width | 2.77 | 0.31 | 0.50 | [2.00, 3.40] |    -0.36
    > virginica  | Sepal.Width | 2.97 | 0.32 | 0.40 | [2.20, 3.80] |     0.37
    > 
    > Species    | Kurtosis |  n | n_Missing
    > --------------------------------------
    > setosa     |     0.95 | 50 |         0
    > versicolor |    -0.37 | 50 |         0
    > virginica  |     0.71 | 50 |         0

We can also visualize the distribution with a plot:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Species``, y ``=`` ``Sepal.Width``, fill ``=`` ``Species``)``)`` ``+`\
`  `[`geom_violin`](https://ggplot2.tidyverse.org/reference/geom_violin.html)`(``alpha ``=`` ``0.4``)`` ``+`\
`  `[`geom_jitter`](https://ggplot2.tidyverse.org/reference/geom_jitter.html)`(``width ``=`` ``0.05``, alpha ``=`` ``0.5``)`` ``+`\
`  `[`theme_modern`](https://easystats.github.io/see/reference/theme_modern.html)`(``)`

![Violin plots of Sepal.Width for setosa, versicolor and virginica with
jittered raw points, filled by species. Setosa has the highest
values.](estimate_means_files/figure-html/unnamed-chunk-3-1.png)

However, **raw (unadjusted) means** ignore all other variables in the
dataset. They are unbiased estimates of the group means. They can
mislead when the groups differ in other variables that also relate to
the outcome, for example a second factor with unequal group sizes per
level, or a covariate. These variables then confound the group averages.

**How can we account for other variables while estimating group means?**

## Marginal Means

Another way of analyzing group means is to **statistically model them**,
rather than simply describing them as they appear in the raw data. For
instance, we can fit a linear regression model relating `Species` to
`Sepal.Width` and extract the expected values from the fitted model.

Estimated marginal means represent the predicted average of the response
variable (here, `Sepal.Width`) for each level of a focal predictor
(here, `Species`):

\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Width`` ``~`` ``Species``, data ``=`` ``iris``)`\
`means`` ``<-`` `[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, by ``=`` ``"Species"``)`\
`means`

    > Conditional Predictions
    > 
    > Species    | Mean |   SE |       95% CI | t(147)
    > ------------------------------------------------
    > setosa     | 3.43 | 0.05 | [3.33, 3.52] |  71.36
    > versicolor | 2.77 | 0.05 | [2.68, 2.86] |  57.66
    > virginica  | 2.97 | 0.05 | [2.88, 3.07] |  61.91
    > 
    > Variable predicted: Sepal.Width
    > Predictors modulated: Species
    > Standard errors and confidence intervals are based on the delta method.

Note that the means computed here are identical to the raw means above,
because `Species` is the only predictor in the model. Once we include
additional covariates,
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md)
adjusts the predictions for those variables, yielding *adjusted means*.

We can overlay these model-based means and their **95% confidence
intervals (CI)** onto the previous plot:

\
`p`` ``<-`` `[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Species``, y ``=`` ``Sepal.Width``, fill ``=`` ``Species``)``)`` ``+`\
`  `[`geom_violin`](https://ggplot2.tidyverse.org/reference/geom_violin.html)`(``alpha ``=`` ``0.4``)`` ``+`\
`  `[`geom_jitter`](https://ggplot2.tidyverse.org/reference/geom_jitter.html)`(``width ``=`` ``0.05``, alpha ``=`` ``0.5``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``means``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Mean``, group ``=`` ``1``)``, linewidth ``=`` ``0.8``)`` ``+`\
`  `[`geom_pointrange`](https://ggplot2.tidyverse.org/reference/geom_linerange.html)`(`\
`    data ``=`` ``means``,`\
`    `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Mean``, ymin ``=`` ``CI_low``, ymax ``=`` ``CI_high``)``,`\
`    size ``=`` ``0.8``,`\
`    color ``=`` ``"black"`\
`  ``)`` ``+`\
`  `[`theme_modern`](https://easystats.github.io/see/reference/theme_modern.html)`(``)`\
`p`

![Violin plots of Sepal.Width per species with jittered points, overlaid
with a black line and points showing the model-based means and their 95%
confidence
intervals.](estimate_means_files/figure-html/unnamed-chunk-5-1.png)

Note that **modelbased** also provides built-in plotting methods (via
the **see** package) for quick visual checks:

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``means``)`

![Point plot of the model-based mean Sepal.Width for each species with
95% confidence intervals, drawn with the built-in plot method. Setosa
has the highest
mean.](estimate_means_files/figure-html/unnamed-chunk-6-1.png)

## Complex Models

The real strength of
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md)
lies in estimating adjusted means from more complex models. For
instance, we can fit a model that takes into account the interaction
with the other variable, `Petal.Width`. By default
(`estimate = "typical"`),
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md)
holds continuous covariates at their mean value, thereby adjusting the
group means for differences in `Petal.Width` across species:

\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Width`` ``~`` ``Species`` ``*`` ``Petal.Width``, data ``=`` ``iris``)`\
`means_complex`` ``<-`` `[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``model``, by ``=`` ``"Species"``)`\
`means_complex`

    > Conditional Predictions
    > 
    > Species    | Mean |   SE |       95% CI | t(144)
    > ------------------------------------------------
    > setosa     | 4.23 | 0.39 | [3.45, 5.00] |  10.83
    > versicolor | 2.64 | 0.05 | [2.54, 2.74] |  52.14
    > virginica  | 2.45 | 0.14 | [2.18, 2.72] |  18.04
    > 
    > Variable predicted: Sepal.Width
    > Predictors modulated: Species
    > Predictors held at: Petal.Width (1.2)
    > Standard errors and confidence intervals are based on the delta method.

Let’s add the adjusted means from this multivariable model (in purple)
to our previous plot to see how accounting for `Petal.Width` changes the
estimated group averages:

\
`p`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``means_complex``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Mean``, group ``=`` ``1``)``, color ``=`` ``"purple"``, linewidth ``=`` ``0.8``)`` ``+`\
`  `[`geom_pointrange`](https://ggplot2.tidyverse.org/reference/geom_linerange.html)`(`\
`    data ``=`` ``means_complex``,`\
`    `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Mean``, ymin ``=`` ``CI_low``, ymax ``=`` ``CI_high``)``,`\
`    size ``=`` ``0.8``,`\
`    color ``=`` ``"purple"`\
`  ``)`

![The previous violin plot with the adjusted means from the model with
Petal.Width in purple, plus 95% confidence intervals. The species
differences are larger than in the unadjusted
means.](estimate_means_files/figure-html/unnamed-chunk-8-1.png)

After controlling for `Petal.Width`, the differences in `Sepal.Width`
between the three species become even more pronounced!

**But are these differences statistically meaningful?**

That is where contrast analysis comes into play. See the vignette on
[contrast
analysis](https://easystats.github.io/modelbased/articles/estimate_contrasts.html)
for details, or consult the [marginalization methods
vignette](https://easystats.github.io/modelbased/articles/technical_marginalization.html)
to learn about different ways of averaging over covariates via the
`estimate` argument.
