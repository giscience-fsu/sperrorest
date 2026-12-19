# Design, task populations and membership. Build a design from model-specific
# realized membership and transformed inputs recorded during execution. Allow
# characterization against the actual prediction conditions.

#' Reconstruct a model's realized validation task design
#'
#' @param run A [run_validation()] or [import_predictions()] result containing its verified original design
#'   and raw prediction collections.
#' @param model The model entry name. It may be omitted for a single model.
#' @param predictors Original declared predictors to retain for descriptors.
#'   The default uses the original design's predictors. Use character(0)
#'   for spatial and size descriptors if transformed predictors are unavailable.
#' @param compatibility Require confirmed effective membership by default.
#'   With "assumed", supplied occurrences can stand in for unknown effective
#'   membership when the recorded evidence supports that assumption.
#'
#' @details Use [characterize_tasks()] and [attach_task_descriptors()] on the
#'   result, then estimate weights as usual. Assessment maps the resulting
#'   weights to the original prediction occurrences by verified keys. The
#'   reconstructed design keeps the intended held-out population, including
#'   unavailable predictions. Use an explicit base mass vector with the
#'   reconstructed keys if the intended population uses custom masses.
#'
#'   Reconstruction is limited to ordered occurrences in the original
#'   registry and original predictor values supported by the evidence. It
#'   fails when reference or attribute evidence is insufficient. Descriptor
#'   compatibility is infrastructure for deployment-oriented assessment
#'   (Brenning and Suesse, 2026). Compact record storage preserves the
#'   reconstructed occurrence order and multiplicity. Recorded correspondence
#'   from earlier versions remains usable.
#' @return A validation design with realized reference memberships and
#'   verified correspondence to the original prediction occurrences.
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [check_task_compatibility()], [estimate_performance()], [characterize_tasks()]
#' @export
realized_task_design <- function(run, model = NULL, predictors = NULL,
                                 compatibility = c("confirmed", "assumed")) {
  compatibility <- match.arg(compatibility)
  context <- validation_run_context(run)
  prediction <- compatibility_model_collection(run, model)
  design <- context$design
  prepared <- performance_predictions(prediction, context)
  if (is.null(predictors)) {
    predictors <- design$predictors
  }
  if (!is.character(predictors) || anyNA(predictors) || anyDuplicated(predictors) ||
      !all(predictors %in% setdiff(design$predictors, prediction$source$response))) {
    stop("Select unique original declared predictors other than the response.")
  }

  split_ids <- design$splits$split_id
  parts <- design$partitions
  contexts <- lapply(seq_along(split_ids), function(i) {
    id <- split_ids[i]
    record <- prediction$records[[id]]
    reference <- realized_reference_evidence(record)
    decisions <- list(reference)
    if (identical(record$realized$external$input_context, "unknown")) {
      decisions$external <- task_context_decision("assumed", "Original registry inputs are unconfirmed.")
    }
    if (length(predictors) && !is.null(record)) {
      decisions$query <- task_column_compatibility(record, predictors, "prediction_preprocess")
      decisions$attributes <- task_column_compatibility(record, predictors,
                                                        c("training_prepare", "training_preprocess"))
    }
    for (decision in decisions) {
      if (decision$status %in% c("incompatible", "unresolved") ||
          (decision$status == "assumed" && compatibility == "confirmed")) {
        stop("Cannot reconstruct realized tasks for split ", i, ": ", decision$reason, call. = FALSE)
      }
    }
    status <- if (any(vapply(decisions, function(x) x$status == "assumed", logical(1)))) "assumed" else "confirmed"
    list(slots = compact_prediction_slots(reference$slots, record$split$n_train), status = status)
  })
  n <- length(design$registry$obs_id)
  for (i in seq_along(contexts)) {
    slots <- contexts[[i]]$slots
    if (!identical(slots, "planned")) {
      j <- design$splits$repetition_pos[i]
      k <- design$splits$split_pos[i]
      fold <- parts[[j]][[k]]
      parts[[j]][[k]]$train <- realized_training_membership(fold$train, slots, n)
    }
  }
  policy <- design$policy
  actual <- new_validation_design(design$registry, partitions = compact_partition_plan(parts),
    assessment = policy$assessment, allow_overlap = policy$allow_overlap,
    replacement = policy$replacement, membership_schema = 2L)
  actual$provenance$declared$data_sources <- design$provenance$declared$data_sources
  actual$predictors <- predictors
  fields <- c("role", "obs_id", "occurrence")
  if (!identical(design$tasks[fields], actual$tasks[fields]) ||
      !identical(design$splits[c("repetition_pos", "split_pos", "n_test")],
                 actual$splits[c("repetition_pos", "split_pos", "n_test")])) {
    stop("Realized partitions changed held-out occurrence correspondence.")
  }
  keys <- data.frame(original = design$tasks$task_id, realized = actual$tasks$task_id,
                     obs_id = actual$tasks$obs_id)
  actual$support <- remap_realized_support(design$support, keys)
  check_design_support(actual$support, actual$registry$obs_id, actual$tasks$task_id)
  version <- if (any(vapply(contexts, function(x) is_exclusion_membership(x$slots), logical(1)))) 2L else 1L
  signatures <- vapply(seq_along(split_ids), function(i) {
    realized_signature(prediction$records[[split_ids[i]]], contexts[[i]], version)
  }, character(1))
  bridge <- list(version = version, original = prediction$source, realized = actual$identity,
    expected_coverage_id = prepared$expected_coverage_id, keys = keys, predictors = predictors,
    contexts = data.frame(split_id = split_ids, reference_id = actual$splits$fingerprint,
      reference = signatures,
      status = vapply(contexts, function(x) x$status, character(1))),
    base_mass = shift_generator_mass(design))
  bridge$id <- realized_bridge_id(bridge)
  actual$provenance$recorded$realized_context <- bridge
  actual
}

# Compose planned registry membership with retained training slots, preserving
# compact complements when both representations permit it.
realized_training_membership <- function(planned, slots, n) {
  if (is_exclusion_membership(planned) && is_exclusion_membership(slots)) {
    removed <- training_registry_positions(planned, n, unclass(slots))
    return(exclusion_membership(sort(c(unclass(planned), removed))))
  }
  rows <- training_registry_positions(planned, n,
    prediction_membership_positions(slots, training_size(planned, n)))
  if (length(rows) > n / 2 && !is.unsorted(rows, strictly = TRUE)) {
    return(exclusion_membership(setdiff(seq_len(n), rows)))
  }
  rows
}

# Translate keyed prediction-support declarations to the new task keys without
# changing observation-keyed declarations.
remap_realized_support <- function(support, keys) {
  lapply(support, function(scenario) {
    if (!is.null(scenario[["prediction"]])) {
      scenario$prediction$task_id <- keys$realized[match(scenario$prediction$task_id, keys$original)]
    }
    scenario
  })
}

# Fingerprint the mapping and recorded membership information between original
# and realized task populations.
realized_bridge_id <- function(bridge) {
  design_fingerprint("realized-task-correspondence", descriptor_payload(bridge[names(bridge) != "id"]))
}

# Check the versioned task mapping, identity and expected columns before
# accepting reuse of model-specific realized descriptors.
verify_realized_bridge <- function(bridge) {
  if (!(identical(bridge$version, 1L) || identical(bridge$version, 2L)) ||
      !identical(bridge$id, realized_bridge_id(bridge)) ||
      !identical(names(bridge$keys), c("original", "realized", "obs_id")) ||
      !identical(names(bridge$contexts), c("split_id", "reference_id", "reference", "status")) ||
      anyNA(bridge$keys) || anyNA(bridge$contexts) ||
      !identical(bridge$original$dataset_id, bridge$realized$dataset_id) ||
      !all(bridge$contexts$status %in% c("confirmed", "assumed"))) {
    stop("Invalid realized task correspondence.")
  }
  shift_keys(bridge$keys$original, "Original occurrence correspondence")
  shift_keys(bridge$keys$realized, "Realized occurrence correspondence")
  shift_keys(bridge$contexts$split_id, "Realized split correspondence")
  invisible(bridge)
}

# Validate a realized-design link, when present, against the identity of the
# design being inspected.
verified_realized_input <- function(object) {
  bridge <- object$provenance$recorded$realized_context
  if (is.null(bridge)) {
    return(NULL)
  }
  verify_realized_bridge(bridge)
  if (!identical(bridge$realized, object$identity) ||
      !identical(bridge$keys$realized, object$tasks$task_id) ||
      !identical(bridge$keys$obs_id, object$tasks$obs_id) ||
      !identical(bridge$contexts$reference_id, object$splits$fingerprint) ||
      !identical(bridge$predictors, object$predictors)) {
    stop("Realized task correspondence disagrees with the descriptor input.")
  }
  bridge
}

# Select the retained prediction collection for one explicitly identified
# model, defaulting only for a single-model run.
compatibility_model_collection <- function(run, model) {
  if (is.null(model) && length(run$predictions) == 1L) {
    model <- names(run$predictions)
  }
  if (!prediction_label(model) || !model %in% names(run$predictions)) {
    stop("Select one model entry from the validation run.")
  }
  run$predictions[[model]]
}

#' Inspect descriptor compatibility for a post-hoc weight solution
#'
#' @param run A [run_validation()] or [import_predictions()] result.
#' @param weights One successful planned or realized weight solution.
#' @param model Optional model entry name. With NULL, report every model.
#' @param compatibility Either "confirmed" or "assumed", as in
#'   [estimate_performance()].
#' @return A table with model, planned split, descriptor input index, status,
#'   reason and admissibility under the requested policy. Known relevant changes
#'   are checked across the positive base-mass weighting population.
#'   Assessment also tests admissibility for selected usable predictions.
#'   For a support-dependent descriptor, the weighted input must match a
#'   support scenario declared on the run design. Standalone prediction
#'   collections lack that metadata and require explicitly assumed support
#'   compatibility when the other context checks permit it.
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [realized_task_design()], [weight_calibration()]
#' @export
check_task_compatibility <- function(run, weights, model = NULL,
                                    compatibility = c("confirmed", "assumed")) {
  compatibility <- match.arg(compatibility)
  context <- validation_run_context(run)
  models <- if (is.null(model)) names(run$predictions) else model
  if (!length(models)) {
    stop("Supply a validation run with at least one model.")
  }
  do.call(rbind, lapply(models, function(entry) {
    prediction <- compatibility_model_collection(run, entry)
    prepared <- performance_predictions(prediction, context)
    solution <- performance_assessment_masses(list(target = weights), prediction,
                                               prepared, prepared$tasks$task_id)$target
    result <- weight_descriptor_compatibility(solution, prediction, prepared)
    result$admissible <- result$status == "confirmed" |
      (result$status == "assumed" & compatibility == "assumed")
    data.frame(model = entry, result)
  }))
}
