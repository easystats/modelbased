# estimate_means, transform

    Code
      out
    Output
      Conditional Predictions
      
      speed | Mean |   SE |       95% CI | t(48)
      ------------------------------------------
      4.00  | 2.16 | 0.15 | [1.86, 2.46] | 14.27
      6.33  | 2.44 | 0.13 | [2.19, 2.69] | 19.33
      8.67  | 2.72 | 0.10 | [2.52, 2.93] | 26.48
      11.00 | 3.00 | 0.08 | [2.84, 3.17] | 36.44
      13.33 | 3.29 | 0.07 | [3.15, 3.42] | 48.42
      15.67 | 3.57 | 0.06 | [3.44, 3.70] | 56.46
      18.00 | 3.85 | 0.07 | [3.71, 3.99] | 54.63
      20.33 | 4.13 | 0.09 | [3.96, 4.31] | 47.64
      22.67 | 4.41 | 0.11 | [4.20, 4.63] | 40.87
      25.00 | 4.70 | 0.13 | [4.43, 4.96] | 35.61
      
      Variable predicted: dist
      Predictors modulated: speed
      Standard errors and confidence intervals are based on the delta method.
      Predictions are on the log-scale (consider `transform=TRUE`).

---

    Code
      out1
    Output
      Conditional Predictions
      
      speed |   Mean |          95% CI | df
      -------------------------------------
      4.00  |   8.66 | [ 6.39,  11.74] | 48
      6.33  |  11.48 | [ 8.91,  14.80] | 48
      8.67  |  15.22 | [12.38,  18.72] | 48
      11.00 |  20.18 | [17.09,  23.82] | 48
      13.33 |  26.74 | [23.33,  30.65] | 48
      15.67 |  35.45 | [31.22,  40.25] | 48
      18.00 |  46.99 | [40.78,  54.14] | 48
      20.33 |  62.28 | [52.31,  74.15] | 48
      22.67 |  82.56 | [66.44, 102.58] | 48
      25.00 | 109.43 | [83.94, 142.65] | 48
      
      Variable predicted: dist
      Predictors modulated: speed
      Standard errors and confidence intervals are based on the delta method.

