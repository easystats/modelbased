# Pool contrasts and comparisons from `estimate_contrasts()`

This function "pools" (i.e. combines) multiple `estimate_contrasts`
objects, returned by
[`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md),
in a similar fashion as
[`mice::pool()`](https://amices.org/mice/reference/pool.html).

## Usage

``` r
pool_contrasts(x, ...)
```

## Arguments

- x:

  A list of `estimate_contrasts` objects, as returned by
  [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.md).

- ...:

  Currently not used.

## Value

A data frame with pooled comparisons or contrasts of predictions.

## Details

Averaging of parameters follows Rubin's rules (*Rubin, 1987, p. 76*).

## References

Rubin, D.B. (1987). Multiple Imputation for Nonresponse in Surveys. New
York: John Wiley and Sons.

## Examples

``` r
data("nhanes2", package = "mice")
imp <- mice::mice(nhanes2, printFlag = FALSE)
comparisons <- lapply(1:5, function(i) {
  m <- lm(bmi ~ age + hyp + chl, data = mice::complete(imp, action = i))
  estimate_contrasts(m, "age")
})
pool_contrasts(comparisons)
#> Conditional Contrasts
#> 
#> Level1 | Level2 | Difference |   SE |         95% CI |     t |   df |     p
#> ---------------------------------------------------------------------------
#> 40-59  | 20-39  |      -5.43 | 2.67 | [-12.82, 1.96] | -2.04 | 4.02 | 0.111
#> 60-99  | 20-39  |      -7.95 | 3.00 | [-16.23, 0.33] | -2.65 | 4.06 | 0.056
#> 60-99  | 40-59  |      -2.52 | 2.21 | [ -7.70, 2.66] | -1.14 | 7.39 | 0.290
#> 
#> Variable predicted: bmi
#> Predictors contrasted: age
#> Predictors held at: chl (2e+02)
#> Predictors averaged over a balanced grid: hyp
#> Standard errors and confidence intervals are based on the delta method.
#> p-values are uncorrected.
#> 
```
