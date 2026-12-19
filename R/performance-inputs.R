# Performance estimation. Prepare the expected and eligible prediction
# populations, including metric applicability and weight provenance.

# Verify raw records without a live model, registry or design. Coverage flags
# are derived state. Recheck them against the content-bound split records.
performance_predictions <- function(predictions, context = NULL) {
  result <- verified_test_predictions(predictions, context)
  if (!is.null(result$schema) && !identical(result$schema$response_scale, "original")) {
    stop("Performance assessment requires predictions on the recorded response scale ('original').")
  }
  result
}

# Verify the retained prediction collection and assemble all expected test
# tasks, including placeholders for absent returns.
verified_test_predictions <- function(predictions, context = NULL) {
  if (!inherits(predictions, "sperrorest_prediction_collection") ||
      !identical(predictions$version, 1L)) {
    stop("Supply a raw prediction-record collection.")
  }
  expected <- predictions$expected_tasks
  if (is.null(expected)) {
    stop("Reconstruct this older prediction collection from its verified design and split records.")
  }
  keys <- shift_keys(expected$task_id, "Expected prediction tasks")
  source <- predictions$source
  splits <- unique(expected$split_id)
  records <- predictions$records
  ids <- names(records)
  coverage_id <- design_fingerprint("prediction-expected-coverage", prediction_payload(expected))
  if (!identical(coverage_id, predictions$expected_coverage_id) ||
      (length(records) && (!all(shift_keys(ids, "Recorded splits") %in% splits) ||
                              !identical(ids, splits[splits %in% ids])))) {
    stop("Prediction collection has incompatible expected coverage or split keys.")
  }
  repetition <- sub("/s[0-9]+$", "", expected$split_id)
  if (any(expected$role != "test") ||
      !identical(keys, paste0(expected$split_id, "/test/", expected$occurrence)) ||
      !all(startsWith(repetition, paste0(source$design_id, "/r")))) {
    stop("Invalid held-out task identity in prediction collection.")
  }

  split_rows <- split(seq_along(keys), match(expected$split_id, splits))
  record_rows <- match(ids, splits)
  design_rows <- if (!is.null(context)) match(ids, context$design$splits$split_id)
  record_ids <- vapply(seq_along(records), function(i) {
    record <- records[[i]]
    rows <- split_rows[[record_rows[i]]]
    if (!inherits(record, "sperrorest_prediction_record") || !prediction_record_version(record$version) ||
        !identical(record$identity, source) ||
        !identical(record$record_id, prediction_record_id(record))) {
      stop("Incompatible or modified prediction split record.")
    }
    if (!is.null(context) &&
        !identical(record$split, context$design$splits[design_rows[i], , drop = FALSE])) {
      stop("Prediction record split metadata disagrees with the verified design.")
    }
    verify_prediction_record(record, expected[rows, , drop = FALSE], ids[i], context, design_rows[i])
    record$record_id
  }, character(1))
  identity <- design_fingerprint("prediction-collection", prediction_payload(list(
    version = 1L, source, coverage_id, record_ids)))
  if (!identical(identity, predictions$identity)) {
    stop("Prediction collection fingerprint is stale.")
  }

  extracted <- bind_prediction_batches(predictions)
  supplied <- extracted$tasks
  at <- match(keys, supplied$task_id)
  recorded <- !is.na(at)
  coverage <- data.frame(expected[c("task_id", "split_id")], recorded = recorded,
                         returned = FALSE, available = FALSE)
  coverage$returned[recorded] <- supplied$returned[at[recorded]]
  coverage$available[recorded] <- supplied$available[at[recorded]]
  if (!identical(coverage, predictions$coverage)) {
    stop("Prediction collection coverage is inconsistent with its split records.")
  }
  observed <- if (length(records)) supplied$observed[at] else rep(NA, length(keys))
  prediction <- if (length(records)) supplied$prediction[at] else rep(NA, length(keys))
  eligible_input <- if (length(records)) !is.na(at) & supplied$supplied[at] else
    rep(FALSE, length(keys))
  status <- rep("unrecorded", length(keys))
  status[coverage$recorded] <- supplied$status[at[coverage$recorded]]
  data <- data.frame(expected, repetition_id = repetition, recorded = coverage$recorded,
    supplied = eligible_input, returned = coverage$returned, available = coverage$available,
    status = status, stringsAsFactors = FALSE)
  data$observed <- observed
  data$prediction <- prediction
  auxiliary <- NULL
  if (!is.null(extracted$auxiliary)) {
    auxiliary <- extracted$auxiliary[at, , drop = FALSE]
    rownames(auxiliary) <- NULL
  }
  metadata <- lapply(records, function(record) record$batches$test$output$metadata)
  list(tasks = data, schema = extracted$schema, auxiliary = auxiliary, metadata = metadata,
       splits = splits, collection_id = identity, expected_coverage_id = coverage_id,
       support = if (!is.null(context)) list(scenarios = context$design$support))
}

# Recognize membership that leaves all planned occurrences unchanged in their
# original order.
performance_is_planned <- function(membership, size) {
  identical(membership, "planned") || (length(membership) == size && identical(membership, seq_len(size)))
}

# A verified input order or subset maps predictions to planned tasks, but
# only the executor can attest that relevant prediction inputs are unchanged.
performance_contexts <- function(records, splits) {
  fits <- inputs <- rep("unrecorded", length(splits))
  positions <- match(names(records), splits)
  for (i in seq_along(records)) {
    record <- records[[i]]
    at <- positions[i]
    train <- record$membership$train
    n <- record$split$n_train
    fit_planned <- performance_is_planned(train$fit, n)
    effective_planned <- performance_is_planned(prediction_effective_membership(train), n)
    fits[at] <- if ((!is.null(train$fit) && !fit_planned) ||
                    (!is.null(train$effective) && !effective_planned)) {
      "deviation"
    } else if (is.null(train$fit)) {
      "unknown_supplied"
    } else if (is.null(train$effective)) {
      "unknown_effective"
    } else "confirmed"
    declaration <- record$membership$test$input
    inputs[at] <- if (is.null(declaration)) "unknown" else declaration
  }
  data.frame(split_id = splits, fit_context = fits, prediction_input = inputs)
}

# Prepare unweighted and supplied task masses, checking each solution against
# the intended prediction population.
performance_assessment_masses <- function(weights, predictions, prepared, keys, capture = FALSE) {
  if (!is.list(weights) || is.object(weights)) {
    stop("Supply weights as a named list of successful task-weight results.")
  }
  if (length(weights)) {
    shift_keys(names(weights), "Weight solution names")
  }
  if ("unweighted" %in% names(weights)) {
    stop("The weight solution name 'unweighted' is reserved.")
  }
  source <- predictions$source[c("schema", "dataset_id", "design_id")]
  base <- list(unweighted = list(id = NA_character_, input_id = NA_character_,
    base_mass = rep(1, length(keys)), eligible = rep(TRUE, length(keys)),
    mass = rep(1, length(keys)), descriptors = NULL))
  # Verify one weighting solution, then match it to planned or realized
  # prediction tasks and preserve any compatibility flags.
  prepare <- function(w) {
    verify_weight_solution(w)
    provenance <- w$provenance$source
    bridge <- provenance$source$realized
    weight_source <- source
    weight_keys <- keys
    if (!is.null(bridge)) {
      verify_realized_bridge(bridge)
      if (!identical(bridge$original, predictions$source) ||
          !identical(bridge$expected_coverage_id, prepared$expected_coverage_id) ||
          !identical(bridge$keys$original, keys) ||
          !identical(bridge$keys$obs_id, prepared$tasks$obs_id) ||
          !identical(bridge$contexts$split_id, prepared$splits)) {
        stop("Realized weights do not match the original prediction occurrences.")
      }
      weight_source <- bridge$realized
      weight_keys <- bridge$keys$realized
    }
    if (!identical(provenance$source$validation, weight_source) ||
        is.null(w$provenance$input_id) || !length(provenance$validation)) {
      stop("Weights require verified descriptor inputs from the same validation design and identity schema.")
    }
    splits <- prepared$splits
    recorded <- match(names(predictions$records), splits)
    fingerprints <- vapply(predictions$records, function(record) record$split$fingerprint, character(1))
    if (!is.null(bridge)) {
      fingerprints <- bridge$contexts$reference_id[recorded]
    }
    for (descriptor in provenance$validation) {
      ref <- descriptor$source
      if (!identical(ref$task_set_id, weight_source$design_id) ||
          !identical(ref$dataset_id, source$dataset_id) ||
          !identical(ref$locations_id, source$dataset_id) ||
          !identical(ref$membership_kind, "planned") ||
          length(ref$reference_ids) != length(splits) ||
          !identical(unname(ref$reference_ids[recorded]), unname(fingerprints)) ||
          is.null(descriptor$descriptor_id) || is.null(descriptor$result_id)) {
        stop("Weight descriptor provenance is incompatible with planned prediction tasks.")
      }
    }
    rows <- match(weight_keys, w$weights$task_id)
    if (length(keys) != nrow(w$weights) || anyNA(rows)) {
      stop("Task-weight solution must cover exactly the expected held-out task keys.")
    }
    list(id = w$provenance$result_id, input_id = w$provenance$input_id,
         base_mass = w$weights$base_mass[rows], eligible = w$weights$eligible[rows],
         mass = w$weights$mass[rows], descriptors = provenance$validation, bridge = bridge)
  }
  solutions <- if (capture) lapply(weights, function(w) tryCatch(prepare(w), error = identity)) else
    lapply(weights, prepare)
  c(base, solutions)
}
