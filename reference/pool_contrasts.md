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
#> 40-59  | 20-39  |      -4.52 | 2.39 | [-10.31, 1.26] | -1.89 | 6.28 | 0.105
#> 60-99  | 20-39  |      -5.93 | 2.84 | [-13.05, 1.18] | -2.09 | 5.48 | 0.086
#> 60-99  | 40-59  |      -1.41 | 2.35 | [ -6.70, 3.89] | -0.60 | 9.37 | 0.564
#> 
#> Variable predicted: bmi
#> Predictors contrasted: age
#> Predictors held at: chl (1.9e+02)
#> Predictors averaged over a balanced grid: hyp
#> Standard errors and confidence intervals are based on the delta method.
#> p-values are uncorrected.
#> 
```
