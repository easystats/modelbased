# Table footer ===============================================================

.table_footer <- function(
  x,
  by = NULL,
  type = "means",
  model = NULL,
  info = NULL,
  verbose = TRUE
) {
  # extract necessary information from attributes
  predict <- info$predict
  comparison <- info$comparison
  datagrid <- info$datagrid
  p_adjust <- info$p_adjust
  adjusted_for <- info$adjusted_for
  re_intercept <- info$re_intercept
  re_form_na <- info$re_form_na
  re_form_formula <- info$re_form_formula
  transform <- info$transform
  model_info <- info$model_info
  marginalization <- info$estimate
  rope <- info$equivalence
  inference_method <- info$inference_method
  iterations <- info$iterations

  # make sure we definitely have model information
  if (is.null(model_info) && !is.null(model)) {
    model_info <- insight::model_info(model, response = 1)
  }

  # name of predicted response -----------------------------------------------
  # --------------------------------------------------------------------------

  if (isTRUE(info$joint_test)) {
    table_footer <- NULL
  } else {
    table_footer <- paste0(
      "\nVariable predicted: ",
      toString(insight::find_response(model))
    )
  }

  # modulated predictors (focal terms) ---------------------------------------
  # --------------------------------------------------------------------------

  if (!is.null(by) && !isTRUE(info$joint_test) && !inherits(by, "formula")) {
    modulate_string <- switch(type, inequality = , contrasts = "contrasted", "modulated")
    table_footer <- paste0(
      table_footer,
      "\nPredictors ",
      modulate_string,
      ": ",
      toString(by)
    )
  }

  # predictors controlled (non-focal terms) ----------------------------------
  # --------------------------------------------------------------------------

  # flag whether the estimate-option indicates that we average over the
  # sample for non-focal terms
  sample_average <- !is.null(marginalization) &&
    length(marginalization) == 1 &&
    marginalization %in% c("average", "population", "counterfactual")

  # for later use
  cleaned_by <- .grep_cleaned_by_vars(by)

  ## TODO: we have no "adjusted_for" when backend = "emmeans". We could also
  ##       check adjustments here for a more comprehensive/informative footer

  if (!is.null(adjusted_for) && length(adjusted_for) >= 1 && !all(is.na(adjusted_for))) {
    # if we have values of adjusted terms, add these here
    if (all(adjusted_for %in% colnames(x))) {
      ref_cat_data <- x
    } else if (all(adjusted_for %in% colnames(datagrid))) {
      ref_cat_data <- datagrid
    } else {
      ref_cat_data <- NULL
    }

    # if we have values at which non-focal terms are held constant, we want
    # them in a separate string; same for predictors we average over
    averaged_over <- held_constant <- list()

    if (!is.null(ref_cat_data)) {
      # get values at which non-focal terms are hold constant
      adjusted_values <- lapply(adjusted_for, function(i) ref_cat_data[[i]][1])
      # at values to names of non-focal terms (table_footer). we have to iterate
      # over the list, because we may have different types of data
      for (av in seq_along(adjusted_values)) {
        if (is.numeric(adjusted_values[[av]]) && !sample_average) {
          adjusted_for[av] <- sprintf(
            "%s (%.2g)",
            adjusted_for[av],
            adjusted_values[[av]]
          )
          # add to final list
          held_constant <- c(held_constant, adjusted_for[av])
        } else if (!is.numeric(adjusted_values[[av]]) && identical(type, "predictions")) {
          adjusted_for[av] <- sprintf("%s (%s)", adjusted_for[av], adjusted_values[[av]])
          # add to final list
          held_constant <- c(held_constant, adjusted_for[av])
        } else {
          # add to final list - we have factors that are averaged over levels,
          # not hold constant at a certain level
          averaged_over <- c(averaged_over, adjusted_for[av])
        }
      }

      # Warn if numeric focal terms are used with marginalization = "average", as
      # predictions will only reflect observed data points rather than a balanced
      # grid
      if (
        verbose &&
          identical(marginalization, "average") &&
          !is.null(ref_cat_data) &&
          all(cleaned_by %in% colnames(ref_cat_data))
      ) {
        # Check if any of the focal terms (`by`) are numeric, not likert-alike
        numeric_by <- vapply(
          ref_cat_data[cleaned_by],
          function(n) {
            is.numeric(n) && !.is_likert(n)
          },
          logical(1)
        )
        if (any(numeric_by)) {
          insight::format_warning(paste0(
            datawizard::text_concatenate(names(numeric_by)[numeric_by], enclose = "`"),
            ifelse(
              sum(numeric_by) > 1,
              " are numeric focal terms. ",
              " is a numeric focal term. "
            ),
            "With `estimate = \"average\"`, values are based only on the data points ",
            "that actually exist. Consequently, the  output may not represent a ",
            "balanced range or grid of values from your focal  term(s). Use ",
            "`verbose = FALSE` to silence this warning."
          ))
        }
      }
    }

    # convert to strings
    held_constant <- unlist(held_constant, use.names = FALSE)
    averaged_over <- unlist(averaged_over, use.names = FALSE)

    # first, information about non-focal terms that were hold constant at
    # specific values or levels
    if (!is.null(held_constant)) {
      table_footer <- paste0(
        table_footer,
        paste0("\nPredictors held at: ", toString(held_constant))
      )
    }

    # then, information about non-focal terms that were averaged over levels
    # or within groups
    if (
      !is.null(averaged_over) && !is.null(marginalization) && length(marginalization) == 1
    ) {
      average_string <- switch(
        marginalization,
        typical = "Predictors averaged over a balanced grid",
        average = paste0(
          "Predictors averaged within levels of ",
          datawizard::text_concatenate(cleaned_by)
        ),
        population = ,
        counterfactual = "Predictors averaged over the full sample",
        ""
      )
      table_footer <- paste0(
        table_footer,
        paste0("\n", average_string, ": ", toString(averaged_over))
      )
    }
  }

  # Random effects handling ------------------------------------------------
  # --------------------------------------------------------------------------

  if (
    !isTRUE(re_form_formula) &&
      !is.null(re_intercept) &&
      !all(re_intercept %in% cleaned_by)
  ) {
    # check if we have random effects that are not yet in "by", i.e. if we
    # marginalize across *all* cluster or not
    not_all_clusters <- !identical(setdiff(re_intercept, cleaned_by), re_intercept)

    if (!isTRUE(re_form_na) && !is.null(marginalization)) {
      if (sample_average) {
        table_footer <- paste0(
          table_footer,
          "\nRandom effects: Marginalized across ",
          ifelse(not_all_clusters, "remaining ", ""),
          "clusters."
        )
      } else {
        table_footer <- paste0(
          table_footer,
          "\nRandom effects: Averaged over a balanced grid of ",
          ifelse(not_all_clusters, "remaining ", ""),
          "cluster levels."
        )
      }
    }
    if (isTRUE(re_form_na)) {
      table_footer <- paste0(
        table_footer,
        "\nRandom effects: Conditional on a typical ",
        ifelse(not_all_clusters, "remaining ", ""),
        "cluster."
      )
    }
  }

  # Uncertainty estimation  ------------------------------------------------
  # ------------------------------------------------------------------------

  if (!model_info$is_bayesian) {
    if (is.null(inference_method)) {
      inference_method <- "delta"
    }
    table_footer <- paste0(
      table_footer,
      switch(
        inference_method,
        boot = ,
        fwb = ,
        rsample = paste0(
          "\nConfidence intervals are based on bootstrap resampling (",
          iterations,
          " iterations)."
        ),
        simulation = paste0(
          "\nConfidence intervals are based on simulation-based inference (",
          iterations,
          " iterations)."
        ),
        "\nStandard errors and confidence intervals are based on the delta method."
      )
    )
  }

  # P-value adjustment footer ------------------------------------------------
  # --------------------------------------------------------------------------

  if (!is.null(p_adjust) && "p" %in% names(x)) {
    if (p_adjust == "none") {
      table_footer <- paste0(table_footer, "\np-values are uncorrected.")
    } else {
      table_footer <- paste0(
        table_footer,
        "\np-value adjustment method: ",
        parameters::format_p_adjust(p_adjust)
      )
    }
  }

  # leave early for joint tests ----------------------------------------------
  # --------------------------------------------------------------------------

  if (isTRUE(info$joint_test)) {
    if (!is.null(info$null) && info$omnibus_test) {
      table_footer <- paste0(
        table_footer,
        "\nNull-hypothesis: Group means equal ",
        insight::format_value(info$null)
      )
    }
    return(c(paste0(table_footer, "\n"), "yellow"))
  }

  # tell user about scale of predictions / contrasts -------------------------
  # --------------------------------------------------------------------------

  result_type <- switch(
    type,
    inequality = "Differences",
    contrasts = "Contrasts",
    "Predictions"
  )

  if (!is.null(predict) && isFALSE(model_info$is_linear)) {
    # exceptions
    predict <- switch(
      predict,
      none = "link",
      prediction = ,
      expectation = "response",
      `invlink(link)` = "inverse-link",
      predict
    )
    # we may have link-scale and transformation. to avoid confusion, tell this
    # here. `info$transform` is often only a logical (and always `TRUE` for
    # emmeans), so we use the `transform` argument as passed by the user
    if (predict == "link") {
      predict <- .link_transform_label(info$transform_arg, model)
    }
    # if we have contrasts of slope for GLMs, the default is to calculate
    # ORs or IRRs - in this case, we don't add information about the scale
    if (!any(c("Odds_Ratio", "IRR") %in% colnames(x))) {
      table_footer <- paste0(
        table_footer,
        "\n",
        result_type,
        " are on the ",
        predict,
        "-scale."
      )
    }
  } else if (isTRUE(model_info$is_linear) && !isTRUE(transform)) {
    # add information about response transformation
    trans_fun <- .safe(insight::find_transformation(model))
    if (!is.null(trans_fun) && all(trans_fun != "identity")) {
      table_footer <- paste0(
        table_footer,
        "\n",
        result_type,
        " are on the ",
        trans_fun,
        "-scale (consider `transform=TRUE`)."
      )
    }
  }

  # tell user about prediction intervals -------------------------------------
  # --------------------------------------------------------------------------

  if (
    identical(type, "predictions") &&
      identical(info$predict_used, "prediction") &&
      "CI_low" %in% colnames(x)
  ) {
    table_footer <- paste0(table_footer, "\nIntervals are prediction intervals.")
  }

  # Parameter labels for special hypothesis testing --------------------------
  # --------------------------------------------------------------------------

  # for special hypothesis testing, like "(b1 - b2) = (b4 - b3)", we want to
  # add information about the parameter names
  if (.is_custom_comparison(comparison)) {
    # extract all "b" strings, so we have a vector of all "b" used in the comparison
    parameter_names <- .extract_custom_comparison(comparison)

    # datagrid contains all parameters, so we just need to find out the rows
    # and combine column names with row values
    if (!is.null(datagrid)) {
      # extract unique values
      custom_grid <- data.frame(expand.grid(lapply(datagrid[info$focal_terms], unique)))
      # transpose, so we can easier extract information
      transposed_dg <- t(custom_grid[info$focal_terms])
      # interate over all parameters and create labels with proper names
      hypothesis_labels <- unlist(
        lapply(parameter_names, function(i) {
          rows <- as.numeric(sub(".", "", i))
          paste0(
            i,
            " = ",
            toString(paste0(info$focal_terms, " [", transposed_dg[, rows], "]"))
          )
        }),
        use.names = FALSE
      )
      # add all names to the footer
      table_footer <- paste0(
        table_footer,
        "\n",
        paste0("Parameters:\n", paste(unlist(hypothesis_labels), collapse = "\n"))
      )
    }
  }

  # ROPE? --------------------------------------------------------------------
  # --------------------------------------------------------------------------

  if (!is.null(rope)) {
    table_footer <- paste0(
      table_footer,
      "\n",
      paste0("ROPE: ", insight::format_ci(rope[1], rope[2], ci = NULL))
    )
  }

  if (all(table_footer == "")) {
    return(NULL)
  }

  c(paste0(table_footer, "\n"), "yellow")
}


# name of the link-scale, including a transformation -------------------------
# ----------------------------------------------------------------------------

.link_transform_label <- function(transform, model = NULL) {
  if (is.character(transform) && length(transform) == 1) {
    # transformation given by name, like "exp"
    paste0(transform, "-transformed link")
  } else if (is.function(transform)) {
    "transformed link"
  } else if (isTRUE(transform)) {
    # `transform = TRUE` applies the inverse of the response transformation,
    # which changes nothing if the response is not transformed
    trans_fun <- .safe(insight::find_transformation(model))
    if (is.null(trans_fun) || all(trans_fun == "identity")) {
      "link"
    } else {
      "transformed link"
    }
  } else {
    "link"
  }
}


# Table footer slopes =========================================================

.table_footer_slopes <- function(x, model = NULL, info = NULL) {
  # grab meta-information
  model_info <- info$model_info
  rope <- info$equivalence
  inference_method <- info$inference_method
  iterations <- info$iterations
  transform <- info$transform

  # make sure we definitely have model information
  if (is.null(model_info) && !is.null(model)) {
    model_info <- insight::model_info(model, response = 1)
  }

  table_footer <- paste("\nMarginal effects estimated for", info$trend)
  if (!is.null(attributes(x)$slope)) {
    table_footer <- paste0(table_footer, "\nType of slope was ", attributes(x)$slope)
  }

  # ordinal models, emmeans backend: tell user about the prediction mode
  # --------------------------------------------------------------------
  if (!is.null(info$ordinal_mode)) {
    table_footer <- paste0(
      table_footer,
      "\nSlopes are on the ",
      info$ordinal_mode,
      "-scale."
    )
  }

  # Scale
  # --------------------------------------------------------------------
  if (isTRUE(model_info$is_linear) && !isTRUE(transform)) {
    # add information about response transformation
    trans_fun <- .safe(insight::find_transformation(model))
    if (!is.null(trans_fun) && all(trans_fun != "identity")) {
      table_footer <- paste0(
        table_footer,
        "\nSlopes are on the ",
        trans_fun,
        "-scale (consider `transform=TRUE`)."
      )
    }
  }

  # Uncertainty estimation  ------------------------------------------------
  # ------------------------------------------------------------------------

  if (!model_info$is_bayesian) {
    if (is.null(inference_method)) {
      inference_method <- "delta"
    }
    # skip footer-info for delta-method for now...
    if (!identical(inference_method, "delta")) {
      table_footer <- paste0(
        table_footer,
        switch(
          inference_method,
          boot = ,
          fwb = ,
          rsample = paste0(
            "\nConfidence intervals are based on bootstrap resampling (",
            iterations,
            " iterations)."
          ),
          simulation = paste0(
            "\nConfidence intervals are based on simulation-based inference (",
            iterations,
            " iterations)."
          ),
          "\nStandard errors and confidence intervals are based on the delta method."
        )
      )
    }
  }

  # ROPE? -----------------------------------------------------------------
  # -----------------------------------------------------------------------
  if (!is.null(rope)) {
    table_footer <- paste0(
      table_footer,
      "\n",
      paste0("ROPE: ", insight::format_ci(rope[1], rope[2], ci = NULL))
    )
  }

  table_footer
}
