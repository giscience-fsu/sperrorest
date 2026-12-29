# Research metadata and archives. Extract interpretable methodology, coverage
# and assessment summaries from verified run and assessment records.

# Describe finite values by range, median and count and omit a range where no
# valid values were recorded.
report_range <- function(x) {
  x <- x[is.finite(x)]
  if (length(x)) {
    list(min = min(x), median = stats::median(x), max = max(x), count = length(x))
  }
}

# Describe the recorded resampling method, settings and guard radii with any
# declared explanatory information.
report_validation_design <- function(design, declaration) {
  recorded <- design$provenance$recorded
  sampler <- recorded$sampler
  buffer <- intersect(c("buffered_loo", "buffered_lmo"), names(recorded))
  settings <- recorded$sampler_settings
  guards <- NULL
  if (length(buffer) == 1L) {
    diagnostics <- design$diagnostics[[buffer]]
    if (!is.null(diagnostics)) {
      shift_generator_mass(design)
    }
    gen <- recorded[[buffer]]
    settings <- gen$settings
    # Carry the recorded controls into reports without filling missing fields
    # from a later optimizer when reading an archived design.
    settings <- c(settings, settings$optimization_limits)
    loo <- buffer == "buffered_loo"
    group <- if (loo) "leave-one-out" else "leave-many-out"
    label <- if (identical(settings$method, "fixed")) {
      if (all(settings$buffer_m == 0)) group else paste("Fixed-buffer", group)
    } else paste("Target-buffered", group)
    if (!loo) {
      settings$group_size <- gen$grouping$group_size
      settings$group_seed <- gen$grouping$seed
    }
    guards <- report_range(if (loo) diagnostics$tasks$nominal_buffer_m else diagnostics$splits$nominal_buffer_m)
  } else if (!is.null(recorded$cast$effective)) {
    cast <- recorded$cast
    signature <- cast[c("package", "version", "method", "effective", "seed", "rng",
                         "target_sampling", "backend_distance", "status")]
    same <- identical(cast$generation_id, design_fingerprint("cast-generation",
      descriptor_payload(list(design$identity$design_id, cast$target$distribution_id, signature))))
    # The method records the requested algorithm. A recorded fallback instead
    # describes random folds. Effective settings are a list, never a label.
    label <- if (!same) {
      "CAST provenance unverified"
    } else if (identical(cast$status, "random_cv_fallback")) {
      "Random k-fold cross-validation"
    } else {
      method <- switch(cast$method, knndm = "kNNDM", nndm = "NNDM", paste("CAST", cast$method))
      switch(cast$status,
        optimized = method,
        backend_returned = paste(method, "(backend-returned partitions)"),
        paste(method, "(optimization unverified)"))
    }
    settings <- if (same) signature[c("method", "effective", "seed", "status")]
  } else if (!is.null(sampler)) {
    label <- switch(sampler, random_cv = "Random k-fold cross-validation",
      stratified_cv = "Stratified random k-fold cross-validation",
      leave_one_out = "Leave-one-out cross-validation",
      leave_block_out = "Spatial leave-block-out cross-validation", "Sampler-generated partitions")
  } else {
    label <- if (identical(recorded$partition_source, "sampler")) "Sampler-generated partitions" else
      if (identical(recorded$partition_source, "realized")) "User-supplied validation partitions" else
        "Validation partitions with unspecified origin"
  }
  list(label = label, declaration = declaration, partition_policy = design$policy$assessment,
    repetitions = nrow(design$repetitions), test_folds = if (!identical(design$policy$assessment, "bootstrap")) nrow(design$splits),
    bootstrap_replicates = if (identical(design$policy$assessment, "bootstrap")) nrow(design$splits),
    planned_tasks = nrow(design$tasks), distinct_validation_cases = length(unique(design$tasks$obs_id)),
    planned_training_size = report_range(design$splits$n_train), guard_radius_m = guards,
    settings = c(report_numeric_settings(settings),
      report_fields(settings, c("target_buffered_repetitions", "include_unbuffered", "unbuffered_repetition", "distance_scale_m",
        "candidate_entries", "candidate_budget", "assignment_rows", "sweeps", "coordinate_work")),
      report_fields(settings, c("method", "assignment", "matching", "optimizer_version", "candidate_mode", "strategy",
      "target_assignment", "distance_transform", "coincident", "effective", "status"))),
    state = if (label %in% c("Sampler-generated partitions", "CAST provenance unverified")) "unknown" else "recorded")
}

# Summarize supplied and effective training sizes and distinct ordered draws
# from the retained split records.
report_model_training <- function(collection, design, inputs) {
  records <- collection$records
  sizes <- effective_size <- integer()
  ordered <- sets <- character()
  supplied_cases <- rep(FALSE, length(design$registry$obs_id))
  for (record in records) {
    fit <- record$membership$train$fit
    if (is.null(fit)) {
      next
    }
    split <- match(record$split$split_id, design$splits$split_id)
    if (is.na(split)) {
      next
    }
    fold <- planned_fold(design, split)
    n <- design$splits$n_train[split]
    rows <- training_registry_positions(fold$train, length(supplied_cases),
      prediction_membership_positions(fit, n))
    supplied_cases[rows] <- TRUE
    sizes <- c(sizes, length(rows))
    ordered <- c(ordered, digest::digest(as.integer(rows), algo = "sha256"))
    sets <- c(sets, digest::digest(sort(unique(as.integer(rows))), algo = "sha256"))
    used <- record$membership$train$effective
    if (!is.null(used)) {
      effective_size <- c(effective_size, length(prediction_membership_positions(used, n)))
    }
  }
  # Record evidence is detached from data values. Publish summaries only.
  fits <- lapply(records, function(x) x$realized$fit$settings)
  features <- if (length(inputs)) inputs else lapply(fits, function(x) report_names(x$backend$features))
  selected <- lapply(fits, function(x) {
    e <- x$realized
    list(features = report_names(e$selected_features),
         parameters = report_numeric_settings(e$selected_parameters),
         controls = report_numeric_settings(e),
         inner_resampling = isTRUE(x$internal_subsampling$inner_resampling))
  })
  keys <- names(records)
  list(supplied_state = if (length(sizes)) "verified" else "unknown",
       folds_with_supplied_membership = length(sizes),
       distinct_supplied_cases = if (length(sizes)) sum(supplied_cases),
       supplied_training_size = report_range(sizes), distinct_training_sets = if (length(sizes)) length(unique(sets)),
       distinct_ordered_inputs = if (length(sizes)) length(unique(ordered)),
       effective_state = if (length(effective_size)) "recorded" else "unknown",
       effective_training_size = report_range(effective_size),
       weighting = if (any(vapply(fits, function(x) !is.null(x$weights), logical(1)))) "recorded",
       supplied_predictors = sort(unique(as.character(unlist(features))), method = "radix"),
       folds_with_column_evidence = sum(!vapply(features, is.null, logical(1))),
       realized = unname(lapply(seq_along(keys), function(i) {
         item <- selected[[i]]
         if (length(item$features) || length(item$parameters) || length(item$controls) || item$inner_resampling) {
           c(list(fold = match(keys[i], design$splits$split_id)), item)
         }
       }))[!vapply(selected, function(x) {
         !length(x$features) && !length(x$parameters) && !length(x$controls) && !x$inner_resampling
       }, logical(1))])
}

# Describe the task masses and site-level concentration when observation IDs
# are available for the eligible population.
report_concentration <- function(mass, eligible, ids) {
  known <- !is.null(ids) && !anyNA(ids[eligible]) && all(nzchar(ids[eligible]))
  stats <- shift_weight_summary(mass, eligible, "final_mass", if (known) ids)
  positive <- eligible & mass > 0
  list(state = "derived", eligible_tasks = sum(eligible), positive_tasks = sum(positive),
       eligible_cases = if (known) length(unique(ids[eligible])),
       positive_cases = if (known) length(unique(ids[positive])),
       task_kish_ess = stats$kish_ess, case_kish_ess = stats$observation_kish_ess,
       maximum_task_mass_share = stats$max_share, maximum_case_mass_share = stats$observation_max_share)
}

# Describe one applied weighting method and the concentration of the
# assessment masses it supplied.
report_weight_solution <- function(w, solution, ids) {
  concentration <- report_concentration(solution$mass, solution$eligible, ids)
  result <- list(method = if (is.null(w)) "unweighted" else w$method, status = if (is.null(w)) "applicable" else w$status,
    base_total = sum(solution$base_mass), base_mass = report_range(solution$base_mass),
    concentration = concentration)
  if (is.null(w)) {
    return(result)
  }
  classifiers <- w$settings$classifier
  estimator <- utils::modifyList(report_numeric_settings(w$settings),
    report_fields(w$settings, c("estimation", "folds", "seed")))
  support <- w$fit$unsupported_target
  columns <- if (is.data.frame(w$features)) w$features$column else report_names(w$provenance$columns)
  selection <- w$settings$descriptor_selection
  if (is.null(selection)) {
    selection <- w$details$parent$settings$descriptor_selection
  }
  if (!is.null(selection)) {
    columns <- selection$selected
  }
  result$details <- list(columns = unique(columns),
    column_definitions = if (is.data.frame(w$features)) report_fields(w$features,
      c("column", "type", "units", "unit", "definition", "transformation", "order")),
    classifier = if (is.character(classifiers)) classifiers else report_fields(classifiers, c("backend", "name", "version", "method")),
    classifier_settings = c(report_numeric_settings(w$settings$classifier_args),
      report_fields(w$settings$classifier_args, c("penalty_rule", "lambda_rule"))),
    estimator = estimator,
    regularization = c(report_fields(w$settings, "method"),
      report_numeric_settings(w$settings), report_numeric_settings(w$details$regularization)),
    parent_method = w$details$parent$method,
    target_tasks = nrow(w$deployment), target_eligible_tasks = sum(w$deployment$eligible),
    target_mass = sum(w$deployment$mass[w$deployment$eligible]),
    unsupported_marginal_mass = if (is.numeric(support)) unname(support),
    balance_max_residual = w$fit$max_residual,
    selected_penalties = report_range(unlist(lapply(w$fit$backend, "[[", "realized_lambda"),
      use.names = FALSE)),
    solution_id = w$provenance$result_id)
  if (!is.null(selection)) {
    result$details$descriptor_selection <- selection
  }
  result
}

# Collect descriptor definitions and record which were selected by verified
# weight solutions.
report_descriptors <- function(design, weights) {
  definitions <- lapply(design$descriptors, function(x) {
    d <- x$provenance$recorded$definition
    fields <- c("column", "type", "units", "unit", "definition", "transformation", "order")
    list(columns = report_fields(x$columns, fields), name = x$provenance$recorded$function_label,
      implementation = report_fields(d$implementation, c("kind", "function_id", "declared_version")),
      settings = report_numeric_settings(d$settings, c("radii", "k", "rank", "n_neighbours")),
      dependencies = if (!is.null(d)) task_descriptor_dependencies(d))

  })
  # Traverse named model-specific solutions to extract only the descriptor
  # definitions relevant to their weights.
  from_weights <- function(x) {
    if (!inherits(x, "sperrorestweights")) {
      return(lapply(x, from_weights))
    }
    defs <- x$provenance$source$validation
    lapply(defs, function(d) report_fields(d, c("descriptor", "type", "units", "unit", "definition",
      "implementation", "dependencies", "transformation")))
  }
  list(attached = definitions, weighting_sources = lapply(weights, from_weights))
}

# Prepare a portable estimate table and derive supported variance ratios from
# its recorded variance columns.
report_estimate_table <- function(x, design) {
  if (is.null(x)) {
    return(NULL)
  }
  if (all(c("observation_variance", "assessment_variance", "measurement_error_variance") %in% names(x))) {
    # Calculate a variance ratio only when its denominator is finite and
    # positive.
    ratio <- function(numerator, denominator) ifelse(is.finite(denominator) & denominator > 0,
                                                       numerator / denominator, NA_real_)
    x$target_to_observed_variance_ratio <- ratio(x$assessment_variance, x$observation_variance)
    x$target_to_latent_reference_variance_ratio <- ratio(x$assessment_variance,
      x$observation_variance - x$measurement_error_variance)
  }
  if ("group_key" %in% names(x)) {
    splits <- design$splits
    reps <- design$repetitions
    label <- c(all = "Pooled",
      stats::setNames(paste("Repetition", reps$label), reps$repetition_id),
      stats::setNames(paste("Repetition", reps$label[splits$repetition_pos], "fold", splits$label),
                      splits$split_id))
    x$group_label <- unname(label[x$group_key])
  }
  fields <- c("model", "solution", "metric", "aggregation", "group_key", "group_label", "estimate", "status",
    "raw_estimate", "expected_mass", "retained_mass", "dropped_mass", "n_expected", "n_retained",
    "n_available", "kish_ess", "denominator", "n_tasks", "unit", "response_scale",
    "measurement_error_variance", "support_difference", "observed_variance",
    "latent_reference_variance", "target_variance", "observation_variance", "assessment_variance",
    "representativeness", "target_to_observed_variance_ratio",
    "target_to_latent_reference_variance_ratio", "support_missing_mass",
    "support_incompatible_mass")
  report_fields(x, fields)
}

# Give recorded estimands, units, metric definitions and population
# information a scientific presentation.
report_assessment <- function(a, design, unit, metric_declarations) {
  metric_catalogue <- list(
    bias = c("Mean signed prediction error", "Mass-weighted prediction minus observation."),
    mae = c("Mean absolute error", "Mass-weighted absolute prediction error."),
    mse = c("Mean squared error", "Mass-weighted squared prediction error."),
    rmse = c("Root mean squared error", "Square root of the mass-weighted mean squared error."),
    pearson = c("Pearson correlation", "Mass-weighted linear correlation between observations and predictions."),
    r2_cor = c("Squared Pearson correlation", "Square of the mass-weighted Pearson correlation."),
    r_squared = c("Predictive R squared", "One minus the ratio of squared prediction error to observed response variance."),
    brier = c("Brier score", "Mass-weighted squared error of the event probability."),
    log_loss = c("Log loss", "Mass-weighted negative log probability of the observed class."),
    auroc = c("AUROC", "Mass-weighted concordance of event and nonevent scores, counting ties by half."),
    misclassification = c("Misclassification rate", "Assessment mass assigned to erroneous labels."),
    sensitivity = c("Sensitivity", "Correctly classified share of observed events."),
    specificity = c("Specificity", "Correctly classified share of observed nonevents."),
    balanced_accuracy = c("Balanced accuracy", "Arithmetic mean of sensitivity and specificity."),
    interval_coverage = c("Prediction interval coverage", "Assessment mass inside the prediction interval."),
    interval_width = c("Mean interval width", "Mass-weighted width of the prediction interval."))
  # Resolve a built-in or declared metric's description and units on the
  # recorded response scale.
  label_metric <- function(metric, statement) {
    kind <- metric$builtin
    definition <- if (!is.null(kind)) metric_catalogue[[kind]]
    dimension <- if (is.null(kind)) statement$unit else if (kind %in% c("rmse", "mae", "bias", "interval_width")) {
      unit
    } else if (identical(kind, "mse") && length(unit)) {
      paste0("(", unit, ")\u00b2")
    } else if (kind %in% c("pearson", "r2_cor", "r_squared", "brier", "log_loss", "auroc",
                             "misclassification", "sensitivity", "specificity", "balanced_accuracy", "interval_coverage")) {
      "dimensionless"
    }
    c(report_fields(metric, c("builtin", "type", "family", "version", "probability")),
      list(label = if (is.null(definition)) statement$label else definition[1L],
           definition = if (is.null(definition)) statement$definition else definition[2L],
           unit = dimension, implementation = statement$implementation))
  }
  models <- lapply(a$models, function(value) {
    p <- value$provenance
    if (is.null(p)) {
      return(list(state = "unknown"))
    }
    descriptors <- lapply(names(p$metrics), function(name) {
      label_metric(p$metrics[[name]], metric_declarations[[name]])
    })
    names(descriptors) <- names(p$metrics)
    support <- value$support_adjusted$provenance
    scenario <- support$scenario
    list(state = "verified", estimator_id = p$estimator_id, metrics = descriptors,
      evaluation = report_fields(p, c("aggregation", "missing", "compatibility", "event", "threshold")),
      support = if (!is.null(support)) {
        list(state = "declared", scenario = support$scenario_name, scenario_id = support$scenario_id,
             tier = if (identical(scenario$target, "latent_reference")) 1L else 2L,
             settings = report_fields(scenario, c("target", "unit", "assumptions", "reference_support",
               "assessment_support", "measurement_error_variance", "support_difference")),
             variance_ledger = list(measurement_error = report_range(value$support_adjusted$eligibility$measurement_error_variance),
               latent_difference = report_range(value$support_adjusted$eligibility$support_difference)),
             status = support$weight_status)
      } else list(state = "not_applicable"))
  })
  # Attach the unit of each recorded model-specific metric to its estimate
  # table.
  annotated <- function(table) {
    if (!is.null(table) && nrow(table) && !("unit" %in% names(table))) {
      table$unit <- vapply(seq_len(nrow(table)), function(i) {
        value <- models[[table$model[i]]]$metrics[[table$metric[i]]]$unit
        if (is.null(value)) NA_character_ else value
      }, character(1))
    }
    report_estimate_table(table, design)
  }
  list(state = "verified", estimates = annotated(a$estimates),
    components = annotated(a$components),
    adjusted_estimates = annotated(a$support_adjusted$estimates),
    adjusted_components = annotated(a$support_adjusted$components),
    models = models, execution_environment = report_environment(a$environment))
}

# Present the relevant recorded software and platform details and preserve
# unknown original environments.
report_environment <- function(x) {
  if (is.null(x)) {
    return(list(state = "unknown"))
  }
  list(state = "recorded", runtime = report_fields(x$runtime, c("R", "platform", "architecture", "OS")),
       packages = lapply(x$packages, report_fields, fields = c("version", "built", "installation", "revision")),
       numerical = report_fields(x$numerical, c("blas", "lapack", "lapack_version")),
       spatial = report_fields(x$spatial, c("status", "sf", "s2_enabled", "terra")))
}

# Associate a final fit and deployed prediction with the report only when the
# recorded procedure and identifiers agree.
report_final_link <- function(report, final_fit, deployment) {
  if (is.null(final_fit)) {
    if (!is.null(deployment)) {
      stop("Supply the corresponding final_fit to link deployment evidence.")
    }
    return(list(fit = NULL, deployment = NULL))
  }
  if (!inherits(final_fit, "sperrorest_fitted_model")) {
    stop("Supply a fitted model from fit_model().")
  }
  verify_model_spec(final_fit$spec)
  info <- final_fit$provenance
  link <- vapply(report$models, function(m) identical(m$configuration$spec_id, info$procedure$spec_id), logical(1))
  if (!any(link) || !identical(final_fit$spec$provenance, info$procedure)) {
    stop("The final fit uses a different learning procedure from this validation run.")
  }
  training <- final_fit$training
  fit <- list(state = "verified", model_entries = names(link)[link], procedure_id = info$procedure$spec_id,
    fit_id = info$fit_id, training_data_id = info$training_data_id, input_cases = nrow(training),
    supplied_cases = sum(training$supplied), effective_state = if (any(!is.na(training$effective))) "recorded" else "unknown",
    effective_cases = if (any(!is.na(training$effective))) sum(training$effective),
    fit_settings = report_numeric_settings(info$fit$settings$realized),
    model = report_model_spec(final_fit$spec), started_at = report_utc(info$started),
    finished_at = report_utc(info$completed), environment = report_environment(info$environment$content),
    rng = report_fields(info$rng, c("master_seed", "source", "kinds")))
  pred <- NULL
  if (!is.null(deployment)) {
    p <- deployment$provenance
    if (!inherits(deployment, "sperrorest_deployment_prediction") ||
        !identical(p$fit_id, fit$fit_id) || !identical(p$procedure_id, fit$procedure_id)) {
      stop("The deployment predictions do not match the final fit.")
    }
    rows <- deployment$rows
    id <- design_fingerprint("deployment-prediction", prediction_payload(list(
      p$fit_id, p$input_id, p$rng$state, p$prepared_input$id, p$prepared_input$output_id, rows)))
    if (!identical(id, p$prediction_id) || length(deployment$prediction) != nrow(rows)) {
      stop("Deployment identity does not match the recorded input and coverage.")
    }
    pred <- list(state = "recorded", fit_id = p$fit_id, input_id = p$input_id, prediction_id = p$prediction_id,
      input_rows = nrow(rows), supplied_rows = sum(rows$supplied), available_rows = sum(rows$available),
      schema = report_fields(p$output_schema, c("kind", "class", "auxiliary")),
      semantics = report_fields(deployment$metadata,
        c("response_scale", "primary_unit", "event_level", "class_levels", "probabilistic")),
      started_at = report_utc(p$started), finished_at = report_utc(p$completed),
      environment = report_environment(p$environment$content),
      rng = report_fields(p$rng, c("master_seed", "source", "kinds")))
  }
  list(fit = fit, deployment = pred)
}
