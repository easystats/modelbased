# estimate_contrasts - examples from docs work as intendec

    Code
      print(estimate_contrasts(model, contrast = "Petal.Width", by = "Species"),
      zap_small = TRUE, table_width = Inf)
    Output
      Conditional Contrasts
      
      Level1     | Level2     | Difference |   SE |        95% CI | t(144) |     p
      ----------------------------------------------------------------------------
      versicolor | setosa     |       0.22 | 0.46 | [-0.70, 1.13] |   0.47 | 0.640
      virginica  | setosa     |      -0.21 | 0.44 | [-1.07, 0.66] |  -0.47 | 0.638
      virginica  | versicolor |      -0.42 | 0.27 | [-0.95, 0.11] |  -1.58 | 0.116
      
      Variable predicted: Sepal.Width
      Predictors contrasted: Petal.Width
      Predictors held at: Petal.Width (1.2)
      Standard errors and confidence intervals are based on the delta method.
      p-values are uncorrected.

# estimate_contrast, slopes with emmeans-2

    Code
      print(out, table_width = Inf)
    Output
      Conditional Contrasts
      
      Level1    | Level2    | Difference |        95% CI |     p
      ----------------------------------------------------------
      0, 0.725  | 0, -2.012 |       1.12 | [0.37,  3.43] | 0.839
      0, 3.463  | 0, -2.012 |       1.26 | [0.14, 11.76] | 0.839
      1, -2.012 | 0, -2.012 |       1.00 | [0.35,  2.82] | 0.999
      1, 0.725  | 0, -2.012 |       1.12 | [0.23,  5.43] | 0.887
      1, 3.463  | 0, -2.012 |       1.26 | [0.10, 15.76] | 0.858
      0, 3.463  | 0, 0.725  |       1.12 | [0.37,  3.43] | 0.839
      1, -2.012 | 0, 0.725  |       0.89 | [0.20,  3.87] | 0.877
      1, 0.725  | 0, 0.725  |       1.00 | [0.35,  2.82] | 0.999
      1, 3.463  | 0, 0.725  |       1.12 | [0.23,  5.43] | 0.887
      1, -2.012 | 0, 3.463  |       0.79 | [0.07,  8.71] | 0.849
      1, 0.725  | 0, 3.463  |       0.89 | [0.20,  3.87] | 0.877
      1, 3.463  | 0, 3.463  |       1.00 | [0.35,  2.82] | 0.999
      1, 0.725  | 1, -2.012 |       1.12 | [0.37,  3.43] | 0.839
      1, 3.463  | 1, -2.012 |       1.26 | [0.14, 11.76] | 0.839
      1, 3.463  | 1, 0.725  |       1.12 | [0.37,  3.43] | 0.839
      
      Variable predicted: outcome
      Predictors contrasted: var_binom, var_cont
      Standard errors and confidence intervals are based on the delta method.
      p-values are uncorrected.
      Contrasts are on the exp-transformed link-scale.

