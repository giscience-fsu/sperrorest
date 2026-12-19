# Performance estimation. Apply measurement-error and change-of-support
# corrections to pooled assessment moments on the same eligible population.

# Apply variance corrections on the same eligible task population as the
# raw metric. Reference error is keyed by observation, while change of support
# is keyed by prediction task. Both terms use squared response units.

# Select regression metrics whose pooled sufficient statistics admit the
# documented support adjustments.
assessment_support_specs <- function(specs) {
  eligible <- vapply(specs, function(spec) {
    identical(spec$family, "regression") &&
      spec$builtin %in% c("mse", "rmse", "pearson", "r2_cor", "r_squared")
  }, logical(1))
  if (!any(eligible)) {
    stop("Support adjustment requires mse, rmse, pearson, r2_cor or r_squared.")
  }
  eligible
}

# Resolve a named or explicit scenario and align its terms to the intended
# observation and task population.
prepare_assessment_support <- function(support, prepared, context) {
  name <- NULL
  if (prediction_label(support)) {
    name <- support
    support <- prepared$support$scenarios[[name]]
    if (is.null(support)) {
      stop("Unknown support scenario. Supply a named scenario on the run or a scenario list.")
    }
  }
  prediction_declaration(support, "Assessment support scenario")
  if (!identical(support[["assumptions"]], "conditional_moments")) {
    stop("Declare assumptions = 'conditional_moments' for the assessed populations.")
  }
  target <- support[["target"]]
  if (!prediction_label(target) || !target %in% c("latent_reference", "assessment_support")) {
    stop("Declare a support target of 'latent_reference' or 'assessment_support'.")
  }
  unit <- support[["unit"]]
  if (!prediction_label(unit)) {
    stop("Declare the response unit for the support scenario.")
  }
  assessment <- support[["assessment_support"]]
  block <- target == "assessment_support"
  if (block) {
    prediction_declaration(assessment, "Assessment support geometry or description")
    if (!length(assessment)) {
      stop("Declare assessment_support for a block scenario.")
    }
  }

  tasks <- prepared$tasks
  observations <- if (is.null(context)) unique(tasks$obs_id) else context$design$registry$obs_id
  error <- aligned_support_term(support, "measurement_error_variance", "measurement",
    "obs_id", tasks$obs_id, observations)
  if (block) {
    difference <- aligned_support_term(support, "support_difference", "prediction",
      "task_id", tasks$task_id, tasks$task_id)
  } else {
    if (!is.null(assessment) || !is.null(support[["support_difference"]]) ||
        "support_difference" %in% names(support[["prediction"]])) {
      stop("A latent_reference scenario cannot declare a block support correction.")
    }
    difference <- rep(0, nrow(tasks))
  }
  status <- ifelse(is.na(error) | is.na(difference), "missing", "eligible")
  expected_support <- prediction_payload(assessment)
  incompatible <- vapply(prepared$metadata, function(metadata) {
    semantics <- if (identical(metadata$probabilistic$location$column, ".primary")) {
      prediction_semantics(tasks$prediction, prepared$auxiliary, metadata)
    }
    declaration <- prediction_response_context(metadata, semantics)
    (!is.null(declaration$unit) && !identical(declaration$unit, unit)) ||
      (block && !is.null(declaration$support) && !identical(declaration$support, expected_support))
  }, logical(1))
  status[tasks$split_id %in% names(incompatible)[incompatible]] <- "incompatible"
  ledger <- data.frame(task_id = tasks$task_id, obs_id = tasks$obs_id,
    measurement_error_variance = error, support_difference = difference,
    status = status, stringsAsFactors = FALSE)
  id <- design_fingerprint("assessment-support-scenario", prediction_payload(list(version = 1L, support)))
  list(name = name, id = id, scenario = support, ledger = ledger, eligible = status == "eligible")
}

# Retrieve a common variance term or match a declared table against the
# relevant observation or task keys.
aligned_support_term <- function(support, field, view, key, expected, known) {
  common <- support[[field]]
  table <- support[[view]]
  keyed <- field %in% names(table)
  if (!is.null(common)) {
    if (keyed) {
      stop("Supply either common or keyed ", field, ".")
    }
    support_scalar(common, field)
    return(rep(as.double(common), length(expected)))
  }
  if (!keyed || !is.data.frame(table) || anyDuplicated(names(table))) {
    stop("Declare a common or keyed ", field, ".")
  }
  keys <- shift_keys(table[[key]], paste("Support", key))
  if (!all(keys %in% known)) {
    stop("Support ", key, " contains unknown keys.")
  }
  columns <- table[[field]]
  if (!performance_numeric(columns) || any(is.nan(columns) |
      (!is.na(columns) & (!is.finite(columns) | columns < 0)))) {
    stop(field, " must contain finite nonnegative variances or NA.")
  }
  as.double(columns[match(expected, keys)])
}

# Compute eligible-population weighted corrections and pass the associated raw
# moments to the standalone adjustment formulas.
assess_support_component <- function(metric, raw, tasks, mass, ledger) {
  # Use the same retained task probabilities for every variance term.
  # A support contrast from a different population cannot correct this loss.
  p <- mass / sum(mass)
  error <- sum(p * ledger$measurement_error_variance)
  difference <- sum(p * ledger$support_difference)
  variance <- target <- mse <- NA_real_
  moments <- metric %in% c("pearson", "r2_cor", "r_squared")
  if (moments) {
    centered <- performance_center(tasks$observed, p, sqrt(mass) / sqrt(sum(mass)))
    variance <- (performance_norm(centered$value) * centered$unit)^2
    target <- (variance - error) - difference
  }
  if (metric %in% c("r_squared", "mse", "rmse")) {
    mse <- if (metric == "mse") raw else {
      performance_regression("mse", tasks$observed, tasks$prediction, mass)$estimate
    }
  }
  # The raw comparator and all correction terms use this same retained
  # population. The pooled observed variance includes between-context means.
  answer <- if (moments && any(ledger$support_difference != ledger$support_difference[1L])) {
    target <- NA_real_
    list(adjusted = NA_real_, status = "heterogeneous_support",
         reason = "This metric requires a common support difference within the retained group.")
  } else if (error == 0 && difference == 0) {
    list(adjusted = raw, candidate = raw, status = "ok", reason = NA_character_)
  } else if (!is.finite(error) || !is.finite(difference) ||
             (moments && !is.finite(variance))) {
    list(adjusted = NA_real_, status = "numerical_failure",
         reason = "A pooled variance is outside the representable range.")
  } else {
    adjusted_metric <- switch(metric, pearson = "correlation", r_squared = "r2_pred", metric)
    support_metric_endpoint(adjusted_metric, raw,
      if (moments) variance, if (moments) target, if (moments) target / variance,
      error, difference, mse = mse)
  }
  c(answer, list(measurement_error_variance = error, support_difference = difference,
    observation_variance = variance, assessment_variance = target,
    corrected_mse = (mse - error) - difference))
}
