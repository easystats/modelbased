# Plotting estimated marginal means with tinyplot

This vignette provides a quick overview with different examples that
show how to plot estimated marginal means, like [in this
vignette](https://easystats.github.io/modelbased/articles/plotting.html),
however, here we use the
[`{tinyplot}`](https://grantmcdermott.com/tinyplot/) package instead of
[ggplot2](https://ggplot2.tidyverse.org) to create the plots.

**Notes:**

The x-axis automatically adjusts its limits when categorical predictors
are used (by setting `xlim` to `c(0.5, n + 0.5)`, the geoms are moved
closer together, resulting in a more compact appearance). If appearance
is too compact, specify different values for `xlim`, for instance,
`xlim = c(1, n)` (where `n` is the number of unique categories).

When `facet`s are used, it might be useful to remove dodging, to
harmonize the position of geoms across facets. To do so, set
`dodge = 0`.

## One predictor - categorical

The simplest case is possibly plotting one categorical predictor.
Predicted values for each level and its confidence intervals are shown.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`modelbased`](https://easystats.github.io/modelbased/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`tinyplot`](https://grantmcdermott.com/tinyplot/)`)`\
[`tinytheme`](https://grantmcdermott.com/tinyplot/man/tinytheme.html)`(``"classic"``, palette.qualitative ``=`` ``"Tableau 10"``)`\
\
[`data`](https://rdrr.io/r/utils/data.html)`(``efc``, package ``=`` ``"modelbased"``)`\
`efc`` ``<-`` ``datawizard``::`[`to_factor`](https://easystats.github.io/datawizard/reference/to_factor.html)`(``efc``, `[`c`](https://rdrr.io/r/base/c.html)`(``"e16sex"``, ``"c172code"``, ``"e42dep"``)``)`\
\
`m`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``neg_c_7`` ``~`` ``e16sex`` ``+`` ``c172code`` ``+`` ``barthtot``, data ``=`` ``efc``)`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, ``"c172code"``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Point and error bar plot of predicted neg_c_7 for each level of
c172code (education), with confidence intervals, drawn with
tinyplot.](plotting_tinyplot_files/figure-html/unnamed-chunk-2-1.png)

In general, plots can be further modified using functions or arguments
from the **tinyplot** package.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, ``"c172code"``)`` ``|>`\
`  `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``type ``=`` ``"errorbar"``, flip ``=`` ``TRUE``)`\
[`plt_add`](https://grantmcdermott.com/tinyplot/man/tinyplot_add.html)`(``type ``=`` ``"l"``, lty ``=`` ``2``)`

![Horizontal error bar plot of predicted neg_c_7 by c172code level, with
a dashed line connecting the point
estimates.](plotting_tinyplot_files/figure-html/unnamed-chunk-3-1.png)

**Pro-tip:** You can pass a labeling function to wrap long axis labels.
Here we use one from the `scales` package.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, ``"c172code"``)`` ``|>`\
`  `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``xaxl ``=`` ``scales``::`[`label_wrap`](https://scales.r-lib.org/reference/label_wrap.html)`(``20``)``, flip ``=`` ``TRUE``)`

![Horizontal point and error bar plot of predicted neg_c_7 by c172code
level with wrapped axis
labels.](plotting_tinyplot_files/figure-html/unnamed-chunk-4-1.png)

## One predictor - numeric

For numeric predictors, the range of predictions at different values of
the focal predictor are plotted, the uncertainty is displayed as
confidence band.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, ``"barthtot"``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Line plot of predicted neg_c_7 across barthtot with a confidence
band.](plotting_tinyplot_files/figure-html/unnamed-chunk-5-1.png)

## Two predictors - categorical

For two categorical predictors, the first focal predictors is plotted
along the x-axis, while the levels of the second predictor are mapped to
different colors.

\
`m`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``neg_c_7`` ``~`` ``e16sex`` ``*`` ``c172code`` ``+`` ``e42dep``, data ``=`` ``efc``)`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"e16sex"``, ``"c172code"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 by e16sex on the x-axis with c172code levels in
different colors, shown as points with confidence
intervals.](plotting_tinyplot_files/figure-html/unnamed-chunk-6-1.png)

Again, you can layer on top of this plot using standard **tinyplot**
functions and arguments.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"e16sex"``, ``"c172code"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`\
[`plt_add`](https://grantmcdermott.com/tinyplot/man/tinyplot_add.html)`(``type ``=`` ``"l"``, lty ``=`` ``2``)`

![Same plot with a dashed line connecting the predictions within each
c172code
level.](plotting_tinyplot_files/figure-html/unnamed-chunk-7-1.png)

## Two predictors - numeric \* categorical

For two predictors, where the first is numeric and the second
categorical, range of predictions including confidence bands are shown,
with the different levels of the second (categorical) predictor mapped
to colors again.

\
`m`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``neg_c_7`` ``~`` ``barthtot`` ``*`` ``c172code`` ``+`` ``e42dep``, data ``=`` ``efc``)`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"barthtot"``, ``"c172code"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 across barthtot as one line with confidence band per
c172code level, in different
colors.](plotting_tinyplot_files/figure-html/unnamed-chunk-8-1.png)

One potentially useful customization for these numeric \* categorical
cases is mapping predictive groups by facets (in addition to, or instead
of colors). Below we make an additional tweak by wrapping the facet
names, since these are rather long.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"barthtot"``, ``"c172code"``)``)`` ``|>`\
`  `[`within`](https://rdrr.io/r/base/with.html)`(``{`\
`    ``c172code`` ``=`` `[`gsub`](https://rdrr.io/r/base/grep.html)`(``" of education$"``, ``"\nof education"``, ``c172code``)`\
`  ``}``)`` ``|>`\
`  `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``facet ``=`` ``"by"``, legend ``=`` ``FALSE``)`

![Predicted neg_c_7 across barthtot in one facet panel per c172code
level, with wrapped panel titles, a line and a confidence band each, and
no legend.](plotting_tinyplot_files/figure-html/unnamed-chunk-9-1.png)

## Two predictors - categorical \* numeric

If the numeric predictor is the *second* focal term, its values are
still mapped to colors, however, by default to a continuous (gradient)
scale, because a range of representative values for that numeric
predictor is used by default.

Focal predictors specified in
[`estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.md)
are passed to
[`insight::get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html).
If not specified otherwise, representative values for numeric predictors
are evenly distributed from the minimum to the maximum, with a total
number of `length` values covering that range.

I.e., by default, arguments `range = "range"` and `length = 10` in
[`insight::get_datagrid()`](https://easystats.github.io/insight/reference/get_datagrid.html),
and thus for numeric predictors, a *range* of *length* values is used to
estimate predictions.

\
`` # by default, `range = "range"` and `length = 10` ``\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c172code"``, ``"barthtot"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 for each c172code level on the x-axis, with colored
points for ten values of barthtot as a gradient
scale.](plotting_tinyplot_files/figure-html/unnamed-chunk-10-1.png)

That means that the `length` argument can be used to control how many
values (lines) for the numeric predictors are chosen.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c172code"``, ``"barthtot"``)``, length ``=`` ``20``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Same plot with 20 values of barthtot, so there are more colored points
per c172code
level.](plotting_tinyplot_files/figure-html/unnamed-chunk-11-1.png)

Another option would be to use `range = "grid"`, in which case the mean
and +/- one standard deviation around the mean are chosen as
representative values for numeric predictors.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c172code"``, ``"barthtot"``)``, range ``=`` ``"grid"``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Same plot with barthtot at its mean and one SD above and below, giving
three colored points per c172code
level.](plotting_tinyplot_files/figure-html/unnamed-chunk-12-1.png)

It is also possible to specify representative values, at which the
estimated marginal means of the outcome should be plotted. Again,
consult the documentation at
[`?insight::get_datagrid`](https://easystats.github.io/insight/reference/get_datagrid.html)
for further details.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(`\
`  ``m``,`\
`  `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    ``"c172code = c('low level of education', 'high level of education')"``,`\
`    ``"barthtot = c(30, 50, 80)"`\
`  ``)`\
`)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 for two c172code levels at barthtot 30, 50 and 80,
shown as colored points with confidence
intervals.](plotting_tinyplot_files/figure-html/unnamed-chunk-13-1.png)

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c172code"``, ``"barthtot = [fivenum]"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 for all c172code levels at the five-number summary
values of barthtot, with colored points and confidence
intervals.](plotting_tinyplot_files/figure-html/unnamed-chunk-13-2.png)

One aesthetic issue in the preceding plots is the fact that the middle
x-axis category is missing (hidden) due to space limitations. Again,
this is a common problem when we have several discrete categories and
long label strings. One option is to increase the horizontal spacing by
moving the legend (e.g., `legend = bottom!`). But a more sure-fire way
to ensure that all tick labels are printed is by using a labelling
function that wraps the text and/or flipping the plot.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c172code"``, ``"barthtot = [fivenum]"``)``)`` ``|>`\
`  `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``xaxl ``=`` ``scales``::`[`label_wrap`](https://scales.r-lib.org/reference/label_wrap.html)`(``20``)``, flip ``=`` ``TRUE``)`

![Horizontal plot of predicted neg_c_7 by c172code level at the
five-number summary values of barthtot, with wrapped axis labels so all
categories
show.](plotting_tinyplot_files/figure-html/unnamed-chunk-14-1.png)

## Three numeric predictors

The default plot-setting for three numeric predictors can be rather
confusing.

\
`m`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``neg_c_7`` ``~`` ``c12hour`` ``*`` ``barthtot`` ``*`` ``c160age``, data ``=`` ``efc``)`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c12hour"``, ``"barthtot"``, ``"c160age"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 across c12hour, with lines and bands for ten values
each of barthtot and c160age. Colors and lines overlap, which makes the
plot
confusing.](plotting_tinyplot_files/figure-html/unnamed-chunk-15-1.png)

Instead, it is recommended to use `length`, create a “reference grid”,
or again specify meaningful values directly in the `by` argument. Note
that this will have the ancillary effect of generating facets by the
third variable (here: “cs160age”, i.e. carer age).

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c12hour"``, ``"barthtot"``, ``"c160age"``)``, length ``=`` ``2``)`` ``|>`\
`  `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(`\
`    main ``=`` ``"Effect of care on elder outcomes"``,`\
`    sub ``=`` ``"Facets denote representative carer ages"`\
`  ``)`

![Predicted neg_c_7 across c12hour, with colored lines by barthtot and
facets by c160age (two values each). Title: Effect of care on elder
outcomes.](plotting_tinyplot_files/figure-html/unnamed-chunk-16-1.png)

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c12hour"``, ``"barthtot"``, ``"c160age"``)``, range ``=`` ``"grid"``)`` ``|>`\
`  `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(`\
`    main ``=`` ``"Effect of care on elder outcomes"``,`\
`    sub ``=`` ``"Facets denote representative carer ages (mean +/- 1 SD)"`\
`  ``)`

![Same layout with barthtot and c160age at the mean and one SD below and
above. Title: Effect of care on elder
outcomes.](plotting_tinyplot_files/figure-html/unnamed-chunk-16-2.png)

## Three categorical predictors

Multiple categorical predictors are usually less problematic, since
discrete color scales and faceting are used to distinguish between
factor levels.

\
`m`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``neg_c_7`` ``~`` ``e16sex`` ``*`` ``c172code`` ``*`` ``e42dep``, data ``=`` ``efc``)`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"e16sex"``, ``"c172code"``, ``"e42dep"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 by e16sex on the x-axis, with c172code in colors and
panels for each e42dep level, with confidence
intervals.](plotting_tinyplot_files/figure-html/unnamed-chunk-17-1.png)

Again, though we can improve the final aesthetic with a few tweaks.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"e16sex"``, ``"c172code"``, ``"e42dep"``)``)`` ``|>`\
`  `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``dodge ``=`` ``0.02``, theme ``=`` ``"clean2"``)`

![Same three-way plot with reduced dodging and the clean2 theme, so
points and intervals are easier to
separate.](plotting_tinyplot_files/figure-html/unnamed-chunk-18-1.png)

## Smooth plots

Remember that by default a range of ten values is chosen for numeric
focal predictors. While this mostly works well for plotting linear
relationships, plots may look less smooth for certain models that
involve quadratic or cubic terms, or splines, or for instance if you
have GAMs.

\
[`tinytheme`](https://grantmcdermott.com/tinyplot/man/tinytheme.html)`(``"classic"``, palette.qualitative ``=`` ``"Tableau 10"``)`\
`m`` ``<-`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``neg_c_7`` ``~`` ``e16sex`` ``*`` ``c12hour`` ``+`` ``e16sex`` ``*`` `[`I`](https://rdrr.io/r/base/AsIs.html)`(``c12hour``^``2``)``, data ``=`` ``efc``)`\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c12hour"``, ``"e16sex"``)``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Predicted neg_c_7 across c12hour by e16sex, as two colored lines with
bands. The lines look angular because only ten values are
used.](plotting_tinyplot_files/figure-html/unnamed-chunk-19-1.png)

In this case, simply increase the number of representative values by
setting `length` to a higher number.

\
[`estimate_means`](https://easystats.github.io/modelbased/reference/estimate_means.md)`(``m``, `[`c`](https://rdrr.io/r/base/c.html)`(``"c12hour"``, ``"e16sex"``)``, length ``=`` ``200``)`` ``|>`` `[`plt`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)`(``)`

![Same plot with 200 values of c12hour, so both lines are smooth curves
with confidence
bands.](plotting_tinyplot_files/figure-html/unnamed-chunk-20-1.png)

\
`# reset theme`\
[`tinytheme`](https://grantmcdermott.com/tinyplot/man/tinytheme.html)`(``)`
