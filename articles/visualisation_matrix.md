# Data grids

Sometimes - for instance, for **visualization** purposes - we want to
extract a **reference grid** (or *data grid*) from our dataset, which is
also referred to as a **visualization matrix**. This reference grid
usually contains the same variables as the original dataset, but
reorganized in a **balanced** way: for example, containing all
combinations of factor levels or equally spaced points of a continuous
variable. These reference grids are commonly used to generate model
predictions that help us visualize and understand statistical models.

## Simple linear regression

Let’s fit a simple linear model describing the relationship between
`Sepal.Width` and `Sepal.Length`:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`easystats`](https://easystats.github.io/easystats/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`\
\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Width`` ``~`` ``Sepal.Length``, data ``=`` ``iris``)`\
[`parameters`](https://easystats.github.io/parameters/reference/model_parameters.html)`(``model``)`

    > Parameter    | Coefficient |   SE |        95% CI | t(148) |      p
    > -------------------------------------------------------------------
    > (Intercept)  |        3.42 | 0.25 | [ 2.92, 3.92] |  13.48 | < .001
    > Sepal Length |       -0.06 | 0.04 | [-0.15, 0.02] |  -1.44 | 0.152

The most straightforward way of representing this model is to plot the
raw data points and add a regression line using
[`geom_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html)
from **ggplot2**:

\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Sepal.Length``, y ``=`` ``Sepal.Width``)``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`geom_smooth`](https://ggplot2.tidyverse.org/reference/geom_smooth.html)`(``method ``=`` ``"lm"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Width against Sepal.Length for the iris data
with a linear regression line and confidence band. The line slopes
downward.](visualisation_matrix_files/figure-html/unnamed-chunk-3-1.png)

But how can we access the underlying values of this regression line
directly? One option is to select representative values of the predictor
(`Sepal.Length`) and **predict** the response (`Sepal.Width`) from the
model. Using these *x* and *y* coordinates, we can draw the regression
line ourselves.

Let’s try
[`get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html)
from the **insight** package:

\
[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``iris``[``"Sepal.Length"``]``)`

    > Visualisation Grid
    > 
    > Sepal.Length
    > ------------
    > 4.30        
    > 4.70        
    > 5.10        
    > 5.50        
    > 5.90        
    > 6.30        
    > 6.70        
    > 7.10        
    > 7.50        
    > 7.90

When we pass a numeric column to
[`get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html),
it returns a data frame of **equally spaced points** spanning the same
range (minimum and maximum) as the original data. The default `length`
is `10`, which we can adjust via the `length` argument. For a straight
line, two points are sufficient:

\
`vizdata`` ``<-`` `[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``iris``[``"Sepal.Length"``]``, length ``=`` ``2``)`\
`vizdata``$``Predicted`` ``<-`` `[`predict`](https://rdrr.io/r/stats/predict.html)`(``model``, ``vizdata``)`\
`vizdata`

    > Visualisation Grid
    > 
    > Sepal.Length | Predicted
    > ------------------------
    > 4.30         |      3.15
    > 7.90         |      2.93

Now that we have our *x* and *y* coordinates, we can overlay the
regression line onto the raw data points:

\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Sepal.Length``, y ``=`` ``Sepal.Width``)``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``vizdata``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Predicted``)``, linewidth ``=`` ``1``, color ``=`` ``"red"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Width against Sepal.Length for the iris data
with a red regression line drawn from predicted values at two
Sepal.Length points, matching the geom_smooth
line.](visualisation_matrix_files/figure-html/unnamed-chunk-6-1.png)

This reproduces the regression line from
[`geom_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html).
So when is creating a data grid manually particularly useful?

## Mixed models

Data grids are especially helpful for visualizing more complex models.
In the model above, the apparent **negative** relationship between sepal
length and width is actually confounded by the presence of three
different iris species (Simpson’s paradox). One way to account for this
grouping structure is to include `Species` as a **random effect** in a
**mixed-effects model**:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`lme4`](https://github.com/lme4/lme4/)`)`\
\
`model`` ``<-`` `[`lmer`](https://rdrr.io/pkg/lme4/man/lmer.html)`(``Sepal.Width`` ``~`` ``Sepal.Length`` ``+`` ``(``1`` ``|`` ``Species``)``, data ``=`` ``iris``)`\
[`parameters`](https://easystats.github.io/parameters/reference/model_parameters.html)`(``model``)`

    > # Fixed Effects
    > 
    > Parameter    | Coefficient |   SE |       95% CI | t(146) |      p
    > ------------------------------------------------------------------
    > (Intercept)  |        1.04 | 0.43 | [0.20, 1.89] |   2.45 | 0.015 
    > Sepal Length |        0.34 | 0.05 | [0.25, 0.44] |   7.47 | < .001
    > 
    > # Random Effects
    > 
    > Parameter               | Coefficient
    > -------------------------------------
    > SD (Intercept: Species) |        0.57
    > SD (Residual)           |        0.29

Once we account for species differences, the relationship between
`Sepal.Length` and `Sepal.Width` becomes **positive**!

We can visualize this population-level fixed effect using the same
workflow as above. Instead of base R’s
[`predict()`](https://rdrr.io/r/stats/predict.html), we use
[`get_predicted()`](https://easystats.github.io/insight/reference/get_predicted.html)
from **insight**, which automatically handles missing random-effects
columns in `vizdata` (setting `re.form = NA`) and returns a clean
prediction vector:

\
`vizdata`` ``<-`` `[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``iris``[``"Sepal.Length"``]``)`\
`vizdata``$``Predicted`` ``<-`` `[`get_predicted`](https://easystats.github.io/insight/reference/get_predicted.html)`(``model``, ``vizdata``)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Sepal.Length``, y ``=`` ``Sepal.Width``)``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``color ``=`` ``Species``)``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``vizdata``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Predicted``)``, linewidth ``=`` ``1``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Width against Sepal.Length, points colored by
Species, with one black line for the mixed model fixed effect. The line
slopes
upward.](visualisation_matrix_files/figure-html/unnamed-chunk-8-1.png)

## Fixed variables

Passing a single column to
[`get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html)
is similar to passing the entire data frame while specifying the focal
predictor in `by`:

\
`vizdata`` ``<-`` `[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``iris``, by ``=`` ``"Sepal.Length"``)`\
`vizdata`

    > Visualisation Grid
    > 
    > Sepal.Length | Sepal.Width | Petal.Length | Petal.Width | Species
    > -----------------------------------------------------------------
    > 4.30         |        3.06 |         3.76 |        1.20 | setosa 
    > 4.70         |        3.06 |         3.76 |        1.20 | setosa 
    > 5.10         |        3.06 |         3.76 |        1.20 | setosa 
    > 5.50         |        3.06 |         3.76 |        1.20 | setosa 
    > 5.90         |        3.06 |         3.76 |        1.20 | setosa 
    > 6.30         |        3.06 |         3.76 |        1.20 | setosa 
    > 6.70         |        3.06 |         3.76 |        1.20 | setosa 
    > 7.10         |        3.06 |         3.76 |        1.20 | setosa 
    > 7.50         |        3.06 |         3.76 |        1.20 | setosa 
    > 7.90         |        3.06 |         3.76 |        1.20 | setosa 
    > 
    > Maintained constant: Sepal.Width, Petal.Length, Petal.Width, Species

Here, all remaining variables present in the data frame (i.e., those not
listed in `by`) are held constant at representative values. This is
useful when your model includes control variables whose effects you want
to hold fixed while visualizing the focal predictor.

By default, **factors** are fixed at their **reference level** and
**numeric variables** are fixed at their **mean**. Both defaults can be
customized:

\
`vizdata`` ``<-`` `[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``iris``, by ``=`` ``"Sepal.Length"``, numerics ``=`` ``"min"``)`\
`vizdata`

    > Visualisation Grid
    > 
    > Sepal.Length | Sepal.Width | Petal.Length | Petal.Width | Species
    > -----------------------------------------------------------------
    > 4.30         |           2 |            1 |        0.10 | setosa 
    > 4.70         |           2 |            1 |        0.10 | setosa 
    > 5.10         |           2 |            1 |        0.10 | setosa 
    > 5.50         |           2 |            1 |        0.10 | setosa 
    > 5.90         |           2 |            1 |        0.10 | setosa 
    > 6.30         |           2 |            1 |        0.10 | setosa 
    > 6.70         |           2 |            1 |        0.10 | setosa 
    > 7.10         |           2 |            1 |        0.10 | setosa 
    > 7.50         |           2 |            1 |        0.10 | setosa 
    > 7.90         |           2 |            1 |        0.10 | setosa 
    > 
    > Maintained constant: Sepal.Width, Petal.Length, Petal.Width, Species

## Target variables

When more than one variable is specified in `by`,
[`get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html)
generates all **combinations** of their representative values (a full
factorial grid). This is ideal for visualizing an **interaction**
between a numeric predictor and a factor.

Let’s visualize the separate regression lines for each level of
`Species`:

\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Width`` ``~`` ``Sepal.Length`` ``*`` ``Species``, data ``=`` ``iris``)`\
\
`vizdata`` ``<-`` `[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``iris``, by ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Sepal.Length"``, ``"Species"``)``, length ``=`` ``5``)`\
`vizdata``$``Predicted`` ``<-`` `[`get_predicted`](https://easystats.github.io/insight/reference/get_predicted.html)`(``model``, ``vizdata``)`\
`vizdata`

    > Visualisation Grid
    > 
    > Sepal.Length | Species    | Sepal.Width | Petal.Length | Petal.Width | Predicted
    > --------------------------------------------------------------------------------
    > 4.30         | setosa     |        3.06 |         3.76 |        1.20 |      2.86
    > 5.20         | setosa     |        3.06 |         3.76 |        1.20 |      3.58
    > 6.10         | setosa     |        3.06 |         3.76 |        1.20 |      4.30
    > 7.00         | setosa     |        3.06 |         3.76 |        1.20 |      5.02
    > 7.90         | setosa     |        3.06 |         3.76 |        1.20 |      5.74
    > 4.30         | versicolor |        3.06 |         3.76 |        1.20 |      2.25
    > 5.20         | versicolor |        3.06 |         3.76 |        1.20 |      2.53
    > 6.10         | versicolor |        3.06 |         3.76 |        1.20 |      2.82
    > 7.00         | versicolor |        3.06 |         3.76 |        1.20 |      3.11
    > 7.90         | versicolor |        3.06 |         3.76 |        1.20 |      3.40
    > 4.30         | virginica  |        3.06 |         3.76 |        1.20 |      2.44
    > 5.20         | virginica  |        3.06 |         3.76 |        1.20 |      2.65
    > 6.10         | virginica  |        3.06 |         3.76 |        1.20 |      2.86
    > 7.00         | virginica  |        3.06 |         3.76 |        1.20 |      3.07
    > 7.90         | virginica  |        3.06 |         3.76 |        1.20 |      3.28
    > 
    > Maintained constant: Sepal.Width, Petal.Length, Petal.Width

\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Sepal.Length``, y ``=`` ``Sepal.Width``, color ``=`` ``Species``)``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``vizdata``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Predicted``)``, linewidth ``=`` ``1``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Width against Sepal.Length colored by Species,
with one model-predicted line per species. The setosa line extends
beyond its observed Sepal.Length
range.](visualisation_matrix_files/figure-html/unnamed-chunk-11-1.png)

## Preserve range

In the plot above, the regression lines are extrapolated beyond the
observed range of `Sepal.Length` within each species (most noticeably
for the red *setosa* line). Setting `preserve_range = TRUE` restricts
each group’s grid to its observed range in the original data (increasing
`length` ensures smooth lines right up to the group boundaries):

\
`vizdata`` ``<-`` `[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(`\
`  ``iris``,`\
`  by ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Sepal.Length"``, ``"Species"``)``,`\
`  length ``=`` ``100``,`\
`  preserve_range ``=`` ``TRUE`\
`)`\
\
`vizdata``$``Predicted`` ``<-`` `[`get_predicted`](https://easystats.github.io/insight/reference/get_predicted.html)`(``model``, ``vizdata``)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Sepal.Length``, y ``=`` ``Sepal.Width``, color ``=`` ``Species``)``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``vizdata``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Predicted``)``, linewidth ``=`` ``1``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Width against Sepal.Length colored by Species,
with one predicted line per species. Each line is limited to the
observed Sepal.Length range of its
species.](visualisation_matrix_files/figure-html/unnamed-chunk-12-1.png)

## Visualising an interaction between two numeric variables

\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Length`` ``~`` ``Petal.Length`` ``*`` ``Petal.Width``, data ``=`` ``iris``)`\
[`parameters`](https://easystats.github.io/parameters/reference/model_parameters.html)`(``model``)`

    > Parameter                  | Coefficient |   SE |         95% CI | t(146) |      p
    > ----------------------------------------------------------------------------------
    > (Intercept)                |        4.58 | 0.11 | [ 4.36,  4.80] |  40.89 | < .001
    > Petal Length               |        0.44 | 0.07 | [ 0.31,  0.57] |   6.74 | < .001
    > Petal Width                |       -1.24 | 0.22 | [-1.67, -0.81] |  -5.65 | < .001
    > Petal Length × Petal Width |        0.19 | 0.03 | [ 0.12,  0.25] |   5.62 | < .001

Data grids can also be used to visualize interactions between two
continuous variables. A common strategy is to plot the relationship
between the response and the first predictor across **a few
representative values of the second predictor** (a moderator).

Here, we evaluate the relationship between `Sepal.Length` and
`Petal.Length` (using 10 equally spaced values) at 5 equally spaced
values of `Petal.Width`. `length` accepts a vector with one value per
focal variable:

\
`vizdata`` ``<-`` `[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``iris``, by ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Petal.Length"``, ``"Petal.Width"``)``, length ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``10``, ``5``)``)`\
`vizdata``$``Predicted`` ``<-`` `[`get_predicted`](https://easystats.github.io/insight/reference/get_predicted.html)`(``model``, ``vizdata``)`

We can then plot the resulting lines, coloring them by `Petal.Width`:

\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Petal.Length``, y ``=`` ``Sepal.Length``, color ``=`` ``Petal.Width``)``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``vizdata``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Predicted``, group ``=`` ``Petal.Width``)``, linewidth ``=`` ``1``)`` ``+`\
`  `[`scale_color_viridis_c`](https://ggplot2.tidyverse.org/reference/scale_viridis.html)`(``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Length against Petal.Length, points colored by
Petal.Width on a viridis scale, with five predicted lines, one per
Petal.Width
value.](visualisation_matrix_files/figure-html/unnamed-chunk-15-1.png)

Such plots often become easier to interpret when the moderator values
are expressed in standard deviations from the mean:

\
`vizdata``$``Petal.Width`` ``<-`` ``effectsize``::`[`format_standardize`](https://easystats.github.io/effectsize/reference/format_standardize.html)`(`\
`  ``vizdata``$``Petal.Width``,`\
`  reference ``=`` ``iris``$``Petal.Width`\
`)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Petal.Length``, y ``=`` ``Sepal.Length``)``)`` ``+`\
`  ``# Only shapes 21 to 25 support a fill aesthetic`\
`  `[`geom_point2`](https://easystats.github.io/see/reference/geom_point2.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``fill ``=`` ``Petal.Width``)``, color ``=`` ``"white"``, shape ``=`` ``21``, size ``=`` ``5``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``vizdata``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Predicted``, color ``=`` ``Petal.Width``)``, linewidth ``=`` ``1``)`` ``+`\
`  `[`scale_color_viridis_d`](https://ggplot2.tidyverse.org/reference/scale_viridis.html)`(``direction ``=`` ``-``1``)`` ``+`\
`  `[`scale_fill_viridis_c`](https://ggplot2.tidyverse.org/reference/scale_viridis.html)`(``guide ``=`` ``"none"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Length against Petal.Length with points filled
by Petal.Width and predicted lines colored by Petal.Width in standard
deviations from the mean, on a viridis
scale.](visualisation_matrix_files/figure-html/unnamed-chunk-16-1.png)

As `Petal.Width` increases (toward yellow), the slope between
`Petal.Length` and `Sepal.Length` becomes steeper. (In this dataset,
this pattern largely reflects differences across the three iris
species—but we leave substantive model interpretation to you!)

## `get_datagrid()` also runs directly on model objects

You can also pass a fitted model object directly to
[`get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html).
To illustrate this, let’s fit a **generalized additive mixed model
(GAMM)** with a non-linear smooth term
([`s()`](https://rdrr.io/pkg/mgcv/man/s.html)) and a random intercept:

\
[`library`](https://rdrr.io/r/base/library.html)`(``gamm4``)`\
\
`model`` ``<-`` ``gamm4``::`[`gamm4`](https://rdrr.io/pkg/gamm4/man/gamm4.html)`(`\
`  formula ``=`` ``Petal.Length`` ``~`` ``Petal.Width`` ``+`` `[`s`](https://rdrr.io/pkg/mgcv/man/s.html)`(``Sepal.Length``)``,`\
`  random ``=`` ``~`` ``(``1`` ``|`` ``Species``)``,`\
`  data ``=`` ``iris`\
`)`

Extracting the visualization grid directly from the model object works
out of the box:

\
[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``model``, length ``=`` ``3``, include_random ``=`` ``FALSE``)`

    > Visualisation Grid
    > 
    > Petal.Width | Sepal.Length
    > --------------------------
    > 0.10        |         4.30
    > 1.30        |         4.30
    > 2.50        |         4.30
    > 0.10        |         6.10
    > 1.30        |         6.10
    > 2.50        |         6.10
    > 0.10        |         7.90
    > 1.30        |         7.90
    > 2.50        |         7.90

We can also omit the smooth term if we are only interested in the
parametric fixed effects:

\
[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``model``, length ``=`` ``3``, include_random ``=`` ``FALSE``, include_smooth ``=`` ``FALSE``)`

    > Visualisation Grid
    > 
    > Petal.Width
    > -----------
    > 0.10       
    > 1.30       
    > 2.50       
    > 
    > Maintained constant: Sepal.Length

Or include the random-effects grouping variable in the grid:

\
[`get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)`(``model``, length ``=`` ``5``, include_random ``=`` ``TRUE``)`

    > Visualisation Grid
    > 
    > Petal.Width | Sepal.Length | Species   
    > ---------------------------------------
    > 0.10        |         4.30 | setosa    
    > 0.10        |         5.20 | setosa    
    > 1.30        |         5.20 | versicolor
    > 1.30        |         6.10 | versicolor
    > 1.30        |         7.00 | versicolor
    > 1.90        |         5.20 | virginica 
    > 2.50        |         5.20 | virginica 
    > 1.90        |         6.10 | virginica 
    > 2.50        |         6.10 | virginica 
    > 1.90        |         7.00 | virginica 
    > 2.50        |         7.00 | virginica 
    > 1.90        |         7.90 | virginica 
    > 2.50        |         7.90 | virginica

## Controlled standardized change

In the numeric interaction plot above, the 5 equally spaced values of
`Petal.Width` correspond to arbitrary fractions of standard deviations.
If we instead want clean, standardized increments (such as -1\text{ SD},
the mean, and +1\text{ SD}, or steps from -2\text{ SD} to +2\text{ SD}),
we can use the `[sd]` shortcut (or `range = "sd"`) directly in
[`get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html)
or
[`estimate_relation()`](https://easystats.github.io/modelbased/reference/estimate_expectation.md):

\
`model`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``Sepal.Length`` ``~`` ``Petal.Length`` ``*`` ``Petal.Width``, data ``=`` ``iris``)`\
\
`vizdata`` ``<-`` `[`estimate_relation`](https://easystats.github.io/modelbased/reference/estimate_expectation.md)`(`\
`  ``model``,`\
`  by ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Petal.Length"``, ``"Petal.Width"``)``,`\
`  range ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"range"``, ``"sd"``)``,`\
`  length ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``10``, ``5``)`\
`)`\
\
`vizdata``$``Petal.Width`` ``<-`` ``effectsize``::`[`format_standardize`](https://easystats.github.io/effectsize/reference/format_standardize.html)`(`\
`  ``vizdata``$``Petal.Width``,`\
`  reference ``=`` ``iris``$``Petal.Width`\
`)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(``iris``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``x ``=`` ``Petal.Length``, y ``=`` ``Sepal.Length``)``)`` ``+`\
`  `[`geom_point2`](https://easystats.github.io/see/reference/geom_point2.html)`(`[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``fill ``=`` ``Petal.Width``)``, color ``=`` ``"white"``, shape ``=`` ``21``, size ``=`` ``5``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``data ``=`` ``vizdata``, `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(``y ``=`` ``Predicted``, color ``=`` ``Petal.Width``)``, linewidth ``=`` ``1``)`` ``+`\
`  `[`scale_color_viridis_d`](https://ggplot2.tidyverse.org/reference/scale_viridis.html)`(``direction ``=`` ``-``1``)`` ``+`\
`  `[`scale_fill_viridis_c`](https://ggplot2.tidyverse.org/reference/scale_viridis.html)`(``guide ``=`` ``"none"``)`` ``+`\
`  `[`theme_minimal`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Scatter plot of Sepal.Length against Petal.Length with points filled
by Petal.Width and predicted lines for Petal.Width at -2 to +2 standard
deviations from the mean, on a viridis
scale.](visualisation_matrix_files/figure-html/unnamed-chunk-21-1.png)
