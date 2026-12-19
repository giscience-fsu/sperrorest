# Performance estimation. Normalize eligible mass and compute pooled, split or
# repetition estimands with explicit treatment of missing mass.

# Run a custom metric or eligibility callback with output checks and retain
# diagnostics if computation fails.
performance_callback <- function(fun, check) {
  warnings <- character()
  answer <- tryCatch(withCallingHandlers({
    value <- fun()
    check(value)
    value
  }, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) e)
  if (inherits(answer, "error")) {
    list(error = conditionMessage(answer), warnings = warnings)
  } else list(value = answer, warnings = warnings)
}

# Provide selected keyed outcome and prediction rows and matching auxiliary
# columns to a metric evaluator.
performance_metric_data <- function(prepared, rows, event, threshold) {
  list(tasks = prepared$tasks[rows, , drop = FALSE],
       auxiliary = if (!is.null(prepared$auxiliary)) prepared$auxiliary[rows, , drop = FALSE],
       prediction_metadata = prepared$metadata, event = event, threshold = threshold)
}

# Determine eligibility from the metric's availability and response
# requirements and retain its evaluation inputs.
performance_metric_mask <- function(spec, prepared, binary, event, threshold) {
  data <- prepared$tasks
  availability <- if (identical(spec$availability, "returned")) data$returned else NULL
  eligible <- if (is.null(availability)) data$available else availability
  if (spec$family == "regression") {
    if ((any(data$recorded) && !performance_numeric(data$observed)) ||
        (!is.null(prepared$schema) && prepared$schema$kind != "numeric")) {
      stop("Regression metrics require numeric observed and predicted values.")
    }
    eligible <- eligible & is.finite(data$observed) & is.finite(data$prediction)
  } else if (spec$family == "binary") {
    eligible <- eligible & !is.na(binary$outcome) & !is.na(binary$classified)
  } else if (!is.null(spec$eligible) && any(eligible)) {
    n <- sum(eligible)
    result <- performance_callback(function() {
      spec$eligible(performance_metric_data(prepared, eligible, event, threshold), spec$args)
    }, function(x) {
      if (!is.logical(x) || !is.null(dim(x)) || length(x) != n || anyNA(x)) {
        stop("Custom eligibility must return one nonmissing logical per task.")
      }
    })
    if (!is.null(result$error)) {
      return(list(mask = rep(FALSE, length(eligible)), status = "metric_error",
                  message = result$error, warnings = result$warnings, available = availability))
    }
    eligible[eligible] <- result$value
    return(list(mask = eligible, status = "ok", message = NA_character_, warnings = result$warnings, available = availability))
  }
  list(mask = eligible, status = "ok", message = NA_character_, warnings = character(), available = availability)
}

# Dispatch a single metric calculation to regression, binary, probabilistic or
# custom scoring on preselected rows.
performance_compute <- function(spec, prepared, rows, mass, binary, event, threshold) {
  data <- prepared$tasks
  if (spec$family == "regression") {
    return(performance_regression(spec$builtin, data$observed[rows], data$prediction[rows], mass))
  }
  if (spec$family == "binary") {
    values <- lapply(binary[c("outcome", "probability", "classified")], `[`, rows)
    return(performance_binary_metric(spec$builtin, values, mass))
  }
  result <- performance_callback(function() {
    spec$evaluate(performance_metric_data(prepared, rows, event, threshold), mass, spec$args)
  }, function(x) {
    if (!is.list(x) || !all(c("estimate", "status") %in% names(x)) ||
        !performance_numeric(x$estimate) || length(x$estimate) != 1L ||
        !is.character(x$status) || length(x$status) != 1L ||
        !x$status %in% c("ok", "undefined", "infinite_loss") ||
        (x$status == "ok" && !is.finite(x$estimate)) ||
        (x$status == "undefined" && !is.na(x$estimate)) ||
        (x$status == "infinite_loss" && !identical(x$estimate, Inf)) ||
        (!is.null(x$message) && (!is.character(x$message) || length(x$message) != 1L))) {
      stop("Custom metrics must return a scalar estimate and a consistent metric status.")
    }
  })
  answer <- if (!is.null(result$error)) {
    performance_status(status = "metric_error", message = result$error)
  } else {
    x <- result$value
    performance_status(x$estimate, x$status, if (is.null(x$message)) NA_character_ else x$message)
  }
  answer$warnings <- result$warnings
  answer
}

# Account for selected, retained and missing assessment mass within one group
# before computing its requested estimand.
performance_group <- function(spec, prepared, selection, rows, solution, eligibility,
                              missing, binary, event, threshold, support = NULL) {
  mass <- solution$mass[rows]
  base <- solution$base_mass[rows]
  chosen <- selection[rows]
  tasks <- prepared$tasks[rows, , drop = FALSE]
  # Sequential losses are mutually exclusive. Metric eligibility is
  # recorded independently of the solution; evaluation uses positive mass.
  keep <- chosen & mass > 0
  recorded <- keep & tasks$recorded
  supplied <- recorded & tasks$supplied
  returned <- supplied & tasks$returned
  output_available <- if (is.null(eligibility$available)) prepared$tasks$available else eligibility$available
  available <- returned & output_available[rows]
  metric_retained <- available & eligibility$mask[rows]
  retained <- if (is.null(support)) metric_retained else metric_retained & support$eligible[rows]
  expected <- sum(mass[keep])
  retained_mass <- sum(mass[retained])
  excluded_mass <- sum(mass[keep & !retained])
  answer <- if (expected == 0) {
    performance_status(status = "no_assessment_mass")
  } else if (eligibility$status != "ok") {
    performance_status(status = eligibility$status, message = eligibility$message)
  } else if (missing == "strict" && excluded_mass > 0) {
    performance_status(status = "missing_mass", message = "Expected positive assessment mass was unavailable.")
  } else if (retained_mass == 0) {
    performance_status(status = "no_eligible_mass")
  } else {
    if (spec$family == "probabilistic") {
      probabilistic_score(spec, eligibility, tasks$observed[retained], rows[retained], mass[retained])
    } else {
      performance_compute(spec, prepared, rows[retained], mass[retained], binary, event, threshold)
    }
  }
  if (!is.null(support)) {
    raw <- answer
    corrected <- if (raw$status == "ok") {
      assess_support_component(spec$builtin, raw$estimate, tasks[retained, , drop = FALSE],
        mass[retained], support$ledger[rows[retained], , drop = FALSE])
    }
    if (!is.null(corrected)) {
      answer <- performance_status(corrected$adjusted, corrected$status, corrected$reason)
    }
  }
  pos <- neg <- NA_real_
  if (spec$family == "binary") {
    y <- binary$outcome[rows][retained]
    pos <- sum(mass[retained][y])
    neg <- sum(mass[retained][!y])
  }
  denominator <- NA_real_
  if (answer$status %in% c("ok", "infinite_loss", "overflow")) {
    denominator <- retained_mass
    if (spec$family == "binary") {
      denominator <- switch(spec$builtin, sensitivity = pos, specificity = neg,
                            auroc = NA_real_, balanced_accuracy = NA_real_, retained_mass)
    }
  }
  summary <- data.frame(estimate = answer$estimate, status = answer$status, message = answer$message,
    expected_tasks = length(rows), selected_tasks = sum(chosen),
    positive_tasks = sum(keep), recorded_tasks = sum(chosen & tasks$recorded),
    supplied_tasks = sum(chosen & tasks$supplied), returned_tasks = sum(chosen & tasks$returned),
    available_tasks = sum(chosen & tasks$available), eligible_tasks = sum(retained),
    base_mass = sum(base), weight_excluded_base_mass = sum(base[!solution$eligible[rows]]),
    comparison_excluded_mass = sum(mass[!chosen]), expected_mass = expected,
    unrecorded_mass = sum(mass[keep & !recorded]),
    not_supplied_mass = sum(mass[recorded & !supplied]),
    unreturned_mass = sum(mass[supplied & !returned]),
    unavailable_value_mass = sum(mass[returned & !available]),
    metric_excluded_mass = sum(mass[available & !metric_retained]),
    excluded_mass = excluded_mass, retained_mass = retained_mass,
    retained_fraction = if (expected > 0) retained_mass / expected else NA_real_,
    denominator = denominator,
    event_mass = pos, nonevent_mass = neg,
    kish_ess = if (retained_mass > 0) regularized_kish(mass[retained] / retained_mass) else NA_real_)
  if (spec$family == "probabilistic") {
    reason <- eligibility$output_status[rows]
    summary$metric_available_tasks <- sum(chosen & tasks$returned & output_available[rows])
    summary$auxiliary_available_mass <- sum(mass[available])
    summary$auxiliary_absent_mass <- sum(mass[returned & reason %in% c("not_declared", "missing_auxiliary")])
    summary$auxiliary_invalid_mass <- sum(mass[returned & reason %in%
      c("nonfinite_auxiliary", "negative_scale", "crossed_quantile", "reversed_interval")])
    summary$degenerate_scale_mass <- sum(mass[returned & reason == "degenerate_scale"])
    summary$noncentral_interval_mass <- sum(mass[returned & reason == "not_central"])
    summary$observation_excluded_mass <- sum(mass[returned & reason == "unavailable_observation"])
    summary$empirical_coverage <- if (!is.na(denominator)) {
      probabilistic_empirical_coverage(spec, eligibility, tasks$observed[retained],
                                       rows[retained], mass[retained])
    } else NA_real_
  }
  if (!is.null(support)) {
    summary$raw_estimate <- raw$estimate
    summary$raw_status <- raw$status
    loss <- support$ledger$status[rows]
    summary$support_missing_mass <- sum(mass[metric_retained & loss == "missing"])
    summary$support_incompatible_mass <- sum(mass[metric_retained & loss == "incompatible"])
    for (field in c("candidate", "measurement_error_variance", "support_difference",
                    "observation_variance", "assessment_variance", "corrected_mse")) {
      value <- corrected[[field]]
      summary[[field]] <- if (is.null(value)) NA_real_ else value
    }
  }
  list(summary = summary, warnings = c(eligibility$warnings, answer$warnings))
}

# Combine group estimates according to equal-group or retained-mass averaging,
# respecting undefined estimates.
performance_group_average <- function(groups, weighted) {
  included <- groups$expected_mass > 0
  masses <- if (weighted) groups$retained_mass[included] else rep(1, sum(included))
  denominator <- sum(masses)
  statuses <- groups$status[included]
  estimates <- groups$estimate[included]
  answer <- if (!any(included)) {
    performance_status(status = "no_assessment_mass")
  } else if (any(!statuses %in% c("ok", "infinite_loss")) || denominator == 0) {
    performance_status(status = "undefined_group", message = "A positive expected-mass group has no defined estimate.")
  } else if (any(statuses == "infinite_loss")) {
    performance_status(Inf, "infinite_loss", "A contributing group has infinite loss.")
  } else {
    # Scaling the group masses before multiplication avoids overflow.
    performance_status(sum((masses / denominator) * estimates))
  }
  summary <- data.frame(estimate = answer$estimate, status = answer$status, message = answer$message,
                        groups = sum(included), group_denominator = denominator)
  if ("empirical_coverage" %in% names(groups)) {
    coverage <- groups$empirical_coverage[included]
    summary$empirical_coverage <- if (length(coverage) && all(is.finite(coverage)) && denominator > 0) {
      sum((masses / denominator) * coverage)
    } else NA_real_
  }
  summary
}
