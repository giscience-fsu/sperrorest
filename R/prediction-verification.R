# Retained predictions. Validate retained record structure, response and
# prediction alignment, and expected membership before downstream assessment.

# Scientific and structural checks are separate from content fingerprints.
# Expected tasks come from the verified plan at ingestion, or from the
# collection manifest on standalone replay. Only ingestion has the registry.
verify_prediction_record <- function(record, expected, split, context = NULL, position = NULL) {
  info <- record$split
  if (!identical(info$split_id, split) || !is.data.frame(info) || nrow(info) != 1L ||
      !identical(info$repetition_id, sub("/s[0-9]+$", "", split)) ||
      !identical(info$n_test, nrow(expected)) ||
      !is.numeric(info$n_train) || length(info$n_train) != 1L ||
      !is.finite(info$n_train) || info$n_train < 0 || info$n_train != floor(info$n_train)) {
    stop("Prediction record split metadata disagrees with expected task coverage.")
  }
  compact <- identical(record$version, 2L)
  if (compact && "effective" %in% names(record$realized$fit$settings)) {
    stop("Compact prediction records store effective membership in the verified stages.")
  }
  roles <- c("train", "test")
  if (!identical(names(record$batches), roles) || !identical(names(record$membership), roles)) {
    stop("Prediction record requires training and test role declarations.")
  }
  outputs <- list(train_prediction = record$batches$train$output,
                  test_prediction = record$batches$test$output)
  imported <- identical(record$execution$origin, "imported")
  if (!identical(!is.null(record$membership$test$returned), imported)) {
    stop("Explicit return membership requires an imported prediction record.")
  }
  phases <- prediction_phases(record$phases, outputs, imported = imported)
  if (imported &&
      ((phases$fit$status == "not_run" && !is.null(record$membership$train$fit)) ||
       (phases$test_prediction$status == "not_run" && length(record$membership$test$supplied)))) {
    stop("Unexecuted imported phases cannot declare supplied occurrences.")
  }
  if (!identical(phases, record$phases)) {
    stop("Prediction record requires complete execution phase declarations.")
  }
  for (role in roles) {
    size <- if (role == "train") info$n_train else info$n_test
    stages <- record$membership[[role]]
    canonical <- prediction_role_stages(stages, size, role, compact)
    if (!identical(stages, canonical)) {
      stop("Invalid stored prediction membership stages.")
    }
    batch <- record$batches[[role]]
    if (role == "train" && is.null(stages$supplied)) {
      if (!is.null(batch)) {
        stop("Training prediction records require supplied membership.")
      }
      next
    }
    planned <- seq_len(size)
    slots <- prediction_membership_positions(stages$supplied, size)
    returned <- prediction_membership_positions(stages$returned, size)
    occurrences <- if (role == "test") planned else slots
    verify_prediction_batch(batch, occurrences, slots, split, info$repetition_id, role,
                            phases[[paste0(role, "_prediction")]], expected, returned)
    if (!is.null(context)) {
      selected <- prediction_occurrences(context, position, role, occurrences)
      observed <- context$design$registry$attributes[[context$response]][selected$rows]
      if (!identical(batch$tasks$obs_id, selected$tasks$obs_id) ||
          !identical(prediction_payload(batch$tasks$observed), prediction_payload(observed))) {
        stop("Prediction observation keys or observed responses disagree with the verified registry.")
      }
    }
  }
  invisible(TRUE)
}

# Check role-specific occurrence keys, positions, outputs and missing-row
# padding against the plan.
verify_prediction_batch <- function(batch, occurrences, slots, split, repetition, role,
                                     phase, expected, returned_slots = NULL) {
  tasks <- batch$tasks
  n <- length(occurrences)
  keys <- if (n) paste0(split, "/", role, "/", occurrences) else character()
  fields <- c("task_id", "obs_id", "occurrence", "split_id", "repetition_id", "role",
              "observed", "supplied", "returned", "available", "status")
  if (!is.data.frame(tasks) || !setequal(names(tasks), fields) || anyDuplicated(names(tasks)) ||
      !identical(tasks$task_id, keys) || !identical(tasks$occurrence, occurrences) ||
      !identical(tasks$split_id, rep(split, n)) || !identical(tasks$repetition_id, rep(repetition, n)) ||
      !identical(tasks$role, rep(role, n)) || !is.character(tasks$obs_id) ||
      anyNA(tasks$obs_id) || any(!nzchar(tasks$obs_id)) ||
      (role == "test" && !identical(prediction_payload(tasks[names(expected)]), prediction_payload(expected)))) {
    stop("Prediction record does not match expected task coverage or occurrence keys.")
  }
  canonical_attribute(tasks$observed, integer(), "observed response")
  supplied <- occurrences %in% slots
  result <- batch$output
  returned <- available <- rep(FALSE, n)
  status <- rep(phase$status, n)
  if (!is.null(slots) && (is.null(returned_slots) || phase$status != "not_run")) {
    status[!supplied] <- "not_supplied"
  }
  auxiliary_status <- "no_output"
  if (!is.null(returned_slots)) {
    returned <- if (identical(returned_slots, "planned")) supplied else occurrences %in% returned_slots
    if (any(returned) != !is.null(result)) {
      stop("Imported return membership disagrees with stored predictions.")
    }
    if (phase$status %in% c("unknown", "success")) {
      status[supplied & !returned] <- "not_returned"
    }
  }
  if (!is.null(result)) {
    if (is.null(returned_slots)) {
      returned <- supplied
    }
    if (!inherits(result, "sperrorestprediction") || length(result$prediction) != n ||
        !is.null(result$metadata$task_id)) {
      stop("Stored prediction length or row keys do not match the recorded occurrences.")
    }
    prediction_result(result$prediction, result$auxiliary, result$metadata)
    prediction_check_response(result, tasks$observed)
    # Require unavailable positions to carry typed missing values in the
    # retained output vector.
    valid_padding <- function(x) {
      absent <- rep(NA_integer_, sum(!returned))
      identical(unname(x[!returned]), unname(x[absent]))
    }
    if (!valid_padding(result$prediction) ||
        !all(vapply(result$auxiliary, valid_padding, logical(1)))) {
      scope <- if (is.null(returned_slots)) "supplied" else "returned"
      stop("Stored prediction values exist outside ", scope, " occurrences.")
    }
    available <- returned & !is.na(unname(result$prediction))
    status[returned] <- ifelse(available[returned], "available", "missing_value")
    auxiliary_status <- if (is.null(result$auxiliary)) "not_returned" else "returned"
  }
  if (!identical(tasks$supplied, supplied) || !identical(tasks$returned, returned) ||
      !identical(tasks$available, available) || !identical(tasks$status, status) ||
      !identical(batch$auxiliary_status, auxiliary_status)) {
    stop("Prediction status flags disagree with membership, phases or stored values.")
  }
}
