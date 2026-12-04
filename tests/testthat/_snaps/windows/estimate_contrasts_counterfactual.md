# estimate_contrast, counterfactual, snapshots, Level-columns

    Code
      print(out, table_width = Inf)
    Output
      Marginal Contrasts
      
      Level1 | Level2  | Difference |   SE |        95% CI |    z |      p
      --------------------------------------------------------------------
      tx     | control |       9.23 | 1.90 | [5.50, 12.96] | 4.85 | < .001
      
      Variable predicted: QoL
      Predictors contrasted: treatment
      Predictors averaged over the full sample: time, education, hospital, age, phq4
      Random effects: Marginalized across clusters.
      Standard errors and confidence intervals are based on the delta method.
      p-values are uncorrected.

---

    Code
      print(out, table_width = Inf)
    Output
      Marginal Contrasts
      
      Level1 | Level2  | time | Difference |   SE |         95% CI |    z |      p
      ----------------------------------------------------------------------------
      tx     | control | pre  |       3.77 | 2.18 | [-0.50,  8.05] | 1.73 |  0.084
      tx     | control | post |       8.82 | 2.18 | [ 4.56, 13.09] | 4.05 | < .001
      tx     | control | end  |      15.12 | 2.18 | [10.85, 19.39] | 6.94 | < .001
      
      Variable predicted: QoL
      Predictors contrasted: treatment
      Predictors averaged over the full sample: education, hospital, age, phq4
      Random effects: Marginalized across clusters.
      Standard errors and confidence intervals are based on the delta method.
      p-values are uncorrected.

---

    Code
      print(out, table_width = Inf)
    Output
      Marginal Contrasts
      
      Level1 | Level2 | treatment | Difference |   SE |         95% CI |    z |      p
      --------------------------------------------------------------------------------
      post   | pre    | control   |       1.35 | 1.16 | [-0.93,  3.63] | 1.16 |  0.245
      end    | pre    | control   |       2.37 | 1.16 | [ 0.09,  4.65] | 2.04 |  0.042
      end    | post   | control   |       1.02 | 1.16 | [-1.26,  3.29] | 0.88 |  0.381
      post   | pre    | tx        |       6.40 | 1.42 | [ 3.61,  9.19] | 4.49 | < .001
      end    | pre    | tx        |      13.71 | 1.43 | [10.92, 16.51] | 9.61 | < .001
      end    | post   | tx        |       7.31 | 1.43 | [ 4.52, 10.11] | 5.13 | < .001
      
      Variable predicted: QoL
      Predictors contrasted: time
      Predictors averaged over the full sample: education, hospital, age, phq4
      Random effects: Marginalized across clusters.
      Standard errors and confidence intervals are based on the delta method.
      p-values are uncorrected.

