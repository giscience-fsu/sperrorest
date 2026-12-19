# Validation execution. Link validated run records to performance estimation
# and its expected assessment population.

# Assess each model independently and expose precisely which keyed rows
# entered each denominator; use the same estimator as a single collection.
estimate_validation_run <- function(run, metrics, weights, aggregation, missing,
                                    compatibility, event, threshold, tasks, support = NULL) {
  context <- validation_run_context(run)
  status <- run$scheduling$attempt$status
  if (missing == "available" && (identical(run$storage$status, "partial") ||
      identical(status, "budget_stopped"))) {
    warning("Available-case estimates from an incomplete validation run may be biased by dispatch order, computational cost, prediction difficulty or execution failures.", call. = FALSE)
  }
  models <- names(run$predictions)
  specs <- performance_metric_specs(metrics)
  if (!is.null(support)) {
    assessment_support_specs(specs)
    if (prediction_label(support) && !support %in% names(context$design$support)) {
      stop("Unknown support scenario on the validation design.")
    }
  }
  if (!is.null(tasks) && (!is.character(tasks) || anyNA(tasks) || anyDuplicated(tasks) ||
      !all(tasks %in% run$design$tasks$task_id))) {
    stop("Comparison tasks must be unique expected held-out task IDs.")
  }
  if (!is.list(weights) || is.object(weights)) {
    stop("Supply a named list of shared or model-specific weight solutions.")
  }
  if (length(weights)) {
    shift_keys(names(weights), "Weight solution names")
  }
  for (weight in weights) {
    if (!inherits(weight, "sperrorestweights") && is.list(weight) && !is.object(weight)) {
      if (!length(weight) || !all(shift_keys(names(weight), "Weight model entries") %in% models)) {
        stop("Model-specific weights must select known model entries.")
      }
    }
  }
  assessed <- lapply(models, function(model) {
    predictions <- run$predictions[[model]]
    alternatives <- lapply(weights, function(weight) {
      if (!inherits(weight, "sperrorestweights") && is.list(weight) && !is.object(weight)) {
        return(weight[[model]])
      }
      weight
    })
    alternatives <- Filter(Negate(is.null), alternatives)
    model_call(function() estimate_prediction_collection(predictions, metrics, alternatives,
      aggregation, missing, compatibility, event, threshold, tasks, capture = TRUE,
      context = context, support = support))
  })
  names(assessed) <- models
  values <- lapply(assessed, function(x) x$value)
  phases <- lapply(assessed, function(x) x$phase)
  # Combine one result field across models, selecting the adjusted estimates
  # only for the support-adjusted comparison.
  combined <- function(field, adjusted = FALSE) {
    rows <- lapply(models, function(model) {
      value <- values[[model]]
      table <- if (adjusted) value$support_adjusted[[field]] else value[[field]]
      if (!is.null(table) && nrow(table)) {
        data.frame(model = model, table, row.names = NULL)
      }
    })
    do.call(rbind, rows)
  }
  successful <- Filter(Negate(is.null), values)
  result <- structure(list(estimates = combined("estimates"), components = combined("components"),
    models = values, status = phases, weight_conditions = lapply(values, function(x) x$weight_conditions),
    comparison = validation_assessment_comparison(successful), run_id = run$id,
    environment = validation_environment(character(), role = "assessment")$content),
    class = "sperrorest_run_performance")
  if (!is.null(support)) {
    ids <- lapply(successful, function(value) value$support_adjusted$provenance$estimator_id)
    result$support_adjusted <- list(estimates = combined("estimates", adjusted = TRUE),
      components = combined("components", adjusted = TRUE),
      comparison = validation_assessment_comparison(successful, adjusted = TRUE),
      provenance = list(version = 1L, run_id = run$id, model_estimators = ids,
        estimator_id = design_fingerprint("run-support-adjusted-performance",
          prediction_payload(list(version = 1L, run$id, ids)))))
  }
  result
}

# Compare metric eligibility masks and mass for the successful models
# represented in the assessment.
validation_assessment_comparison <- function(successful, adjusted = FALSE) {
  comparison <- NULL
  if (length(successful)) {
    ref <- successful[[1L]]
    mask_names <- if (adjusted) names(ref$support_adjusted$provenance$metric_eligibility) else {
      names(ref$metric_eligibility)
    }
    solutions <- unique(unlist(lapply(successful, function(value) names(value$masses))))
    for (solution in solutions) {
      comparable <- Filter(function(value) solution %in% names(value$masses), successful)
      for (metric in mask_names) {
        sets <- lapply(comparable, function(value) {
          mass <- value$masses[[solution]]$expected_mass
          mask <- if (adjusted) {
            provenance <- value$support_adjusted$provenance
            provenance$metric_eligibility[[metric]] & provenance$weight_status[[solution]] == "compatible"
          } else value$metric_eligibility[[metric]]
          eligible <- value$selection$selected & mask & mass > 0
          keys <- value$selection$task_id[eligible]
          list(keys = keys, probability = shift_probability(mass[eligible]))
        })
        keys <- lapply(sets, function(x) x$keys)
        identical_keys <- if (length(sets) > 1L) all(vapply(keys, identical, logical(1), keys[[1L]])) else NA
        identical_mass <- if (isTRUE(identical_keys) && length(keys[[1L]])) {
          all(vapply(sets, function(x) isTRUE(all.equal(x$probability, sets[[1L]]$probability)), logical(1)))
        } else if (isFALSE(identical_keys)) FALSE else NA
        comparison <- rbind(comparison, data.frame(solution = solution, metric = metric,
          compared_models = length(sets), common_tasks = length(Reduce(intersect, keys)),
          identical_eligible_tasks = identical_keys, identical_assessment_distribution = identical_mass))
      }
    }
  }
  comparison
}
