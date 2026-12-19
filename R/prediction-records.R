# Retained predictions. Construct prediction records that bind raw values,
# availability, model and split identity, and supplied and effective
# memberships.

# Verify once at the record boundary. A collection shares this design data
# with the executor, and individual records only carry split references.
prediction_context <- function(design, response) {
  validate_validation_design(design)
  if (!is.character(response) || length(response) != 1L ||
      is.na(response) || !response %in% names(design$registry$attributes)) {
    stop("Supply the name of a response column in the observation registry.")
  }
  canonical_attribute(design$registry$attributes[[response]], integer(), response)
  list(design = design, response = response,
       identity = c(design$identity, list(response = response)))
}

# Resolve a split key to its table row using a precomputed lookup when the
# runner provides one.
prediction_split_position <- function(context, split_id) {
  if (!prediction_label(split_id)) {
    stop("Supply one split ID.")
  }
  position <- if (is.null(context$split_lookup)) {
    match(split_id, context$design$splits$split_id)
  } else {
    get0(split_id, context$split_lookup, inherits = FALSE, ifnotfound = NA_integer_)
  }
  if (is.na(position)) {
    stop("Unknown prediction split ID.")
  }
  position
}

# Expand the selected role into ordered task, observation and outcome rows for
# the requested split slots.
prediction_occurrences <- function(context, split, role, membership) {
  design <- context$design
  fold <- planned_fold(design, split)
  info <- design$splits[split, , drop = FALSE]
  if (role == "test") {
    planned <- fold$test
    size <- info$n_test
  } else {
    planned <- fold$train
    size <- info$n_train
  }
  slots <- prediction_membership_positions(prediction_membership(membership, size, compact = TRUE), size)
  if (is.null(slots)) {
    stop("Prediction rows require known membership.")
  }
  rows <- if (role == "test") planned[slots] else
    training_registry_positions(planned, length(design$registry$obs_id), slots)
  keys <- if (role == "test") design$tasks$task_id[info$first_task + slots - 1] else if (length(slots)) {
    paste0(info$split_id, "/train/", slots)
  } else character()
  list(rows = rows, tasks = data.frame(task_id = keys,
    obs_id = canonical_text(design$registry$obs_id[rows]), occurrence = slots,
    split_id = rep(info$split_id, length(slots)),
    repetition_id = rep(info$repetition_id, length(slots)), role = rep(role, length(slots)),
    stringsAsFactors = FALSE))
}

# Represent a fit or prediction operation's status and conditions as
# serializable fields.
prediction_phase <- function(status = c("not_run", "unknown", "success", "failed"),
                             error = NULL, warnings = list()) {
  status <- match.arg(status)
  # Extract message and classes from a live R condition so call environments
  # need not be serialized.
  encode <- function(condition) {
    if (inherits(condition, "condition")) {
      return(list(message = conditionMessage(condition), classes = class(condition)))
    }
    if (!is.character(condition) || length(condition) != 1L || is.na(condition)) {
      stop("Supply a condition or its message.")
    }
    list(message = condition, classes = character())
  }
  if (!is.null(error) && status != "failed") {
    stop("An execution error requires failed phase status.")
  }
  list(status = status, error = if (!is.null(error)) encode(error),
       warnings = lapply(warnings, encode))
}

# Validate the expected fit, prediction and optional assessment phase
# declarations of one record.
prediction_phases <- function(phases, outputs, imported = FALSE) {
  fields <- c("fit", "train_prediction", "test_prediction", "train_metric", "test_metric")
  if (!is.list(phases) || (length(phases) &&
      !all(shift_keys(names(phases), "Execution phases") %in% fields))) {
    stop("Unknown execution phase.")
  }
  result <- stats::setNames(lapply(fields, function(field) {
    supplied <- phases[[field]]
    if (is.null(supplied)) {
      status <- if (!is.null(outputs[[field]])) "success" else if (field == "fit") "unknown" else "not_run"
      return(prediction_phase(status))
    }
    if (!is.list(supplied) || !identical(names(supplied), c("status", "error", "warnings")) ||
        length(supplied$status) != 1L ||
        !supplied$status %in% c("not_run", "unknown", "success", "failed")) {
      stop("Supply phase status using prediction_phase().")
    }
    condition_fields <- c("message", "classes")
    # Check that a stored condition has precisely the serializable fields and
    # supported types expected by readers.
    valid_condition <- function(x) {
      is.list(x) && identical(names(x), condition_fields) &&
        is.character(x$message) && length(x$message) == 1L && !anyNA(x$message) &&
        is.character(x$classes) && !anyNA(x$classes)
    }
    if ((!is.null(supplied$error) && (supplied$status != "failed" || !valid_condition(supplied$error))) ||
        !is.list(supplied$warnings) ||
        !all(vapply(supplied$warnings, valid_condition, logical(1)))) {
      stop("Invalid execution phase condition or status.")
    }
    prediction_payload(supplied)
    supplied
  }), fields)
  for (field in names(outputs)) {
    status <- result[[field]]$status
    has_output <- !is.null(outputs[[field]])
    valid <- if (imported && field == "test_prediction") {
      !has_output || status %in% c("success", "unknown")
    } else {
      (status == "success") == has_output
    }
    if (!valid) {
      stop("Prediction phase status disagrees with returned output.")
    }
  }
  if (result$fit$status %in% c("failed", "not_run") &&
      (any(vapply(outputs, Negate(is.null), logical(1))) ||
        any(vapply(result[names(outputs)], function(phase) phase$status == "success", logical(1))))) {
    stop("A failed or unexecuted fit cannot supply predictions.")
  }
  result
}

# Validate role-specific membership declarations and the relationship between
# successive subsets of planned occurrences.
prediction_role_stages <- function(spec, n, role, compact = FALSE) {
  allowed <- if (role == "train") c("callback", "fit", "effective", "supplied", "output") else
    c("callback", "supplied", "output", "input", "returned")
  if (!is.list(spec) || (length(spec) &&
      !all(shift_keys(names(spec), "Membership stages") %in% allowed))) {
    stop("Unknown role membership stage.")
  }
  callback <- prediction_membership(spec$callback, n, compact = compact)
  supplied <- prediction_membership(spec$supplied, n, callback, compact)
  stages <- list(callback = callback)
  if (role == "train") {
    fit <- prediction_membership(spec$fit, n, callback, compact)
    if (is.null(fit) && !is.null(spec$effective)) {
      stop("Confirmed membership requires known supplied-to-fit membership.")
    }
    effective <- if (compact && identical(spec$effective, "supplied")) {
      "supplied"
    } else {
      prediction_membership(spec$effective, n, fit, compact)
    }
    stages <- c(stages, list(fit = fit, effective = effective))
  }
  if (!is.null(spec$output) && is.null(supplied)) {
    stop("Returned predictions require supplied prediction membership.")
  }
  if (role == "test" && !is.null(spec$input)) {
    if (!is.character(spec$input) || length(spec$input) != 1L ||
        !spec$input %in% c("unchanged", "transformed")) {
      stop("Declare test prediction inputs as unchanged or transformed.")
    }
    stages$input <- spec$input
  }
  stages["supplied"] <- list(supplied)
  if (!is.null(spec$returned)) {
    if (is.null(supplied)) {
      stop("Returned occurrence slots require a prediction request membership.")
    }
    stages$returned <- prediction_membership(spec$returned, n, supplied, compact)
  }
  stages
}

# Keep all planned held-out tasks in the record and include training
# predictions only if they were requested.
prediction_role_records <- function(context, split, role, membership, output, phase,
                                    returned = NULL) {
  # Always record all planned held-out occurrences. Training is retained
  # only when its prediction rows were specified, avoiding LOO expansion.
  if (role == "train" && is.null(membership)) {
    return(NULL)
  }
  selection <- prediction_occurrences(context, split, role,
                                      if (role == "test") "planned" else membership)
  tasks <- selection$tasks
  supplied <- if (is.null(membership)) integer() else if (role == "train" || identical(membership, "planned")) {
    seq_len(nrow(tasks))
  } else {
    match(prediction_membership_positions(membership, nrow(tasks)), tasks$occurrence)
  }
  tasks$observed <- context$design$registry$attributes[[context$response]][selection$rows]
  tasks$supplied <- seq_len(nrow(tasks)) %in% supplied
  tasks$returned <- tasks$available <- rep(FALSE, nrow(tasks))
  tasks$status <- rep(phase$status, nrow(tasks))
  if (!is.null(membership) && (is.null(returned) || phase$status != "not_run")) {
    tasks$status[!tasks$supplied] <- "not_supplied"
  }
  returned_rows <- if (is.null(returned)) supplied else {
    match(prediction_membership_positions(returned, nrow(tasks)), tasks$occurrence)
  }
  if (!is.null(returned) && phase$status %in% c("unknown", "success")) {
    tasks$status[setdiff(supplied, returned_rows)] <- "not_returned"
  }
  if (is.null(output)) {
    return(list(tasks = tasks, output = NULL, auxiliary_status = "no_output"))
  }
  result <- normalize_prediction(output, tasks$task_id[returned_rows])
  prediction_check_response(result, tasks$observed)
  positions <- match(seq_len(nrow(tasks)), returned_rows)
  tasks$returned <- !is.na(positions)
  result$prediction <- result$prediction[positions]
  tasks$available <- tasks$returned & !is.na(result$prediction)
  tasks$status[tasks$returned] <- ifelse(tasks$available[tasks$returned], "available", "missing_value")
  if (!is.null(result$auxiliary)) {
    result$auxiliary <- result$auxiliary[positions, , drop = FALSE]
    rownames(result$auxiliary) <- NULL
  }
  list(tasks = tasks, output = result,
       auxiliary_status = if (is.null(result$auxiliary)) "not_returned" else "returned")
}

# Verify that declared probability or class labels describe the registered
# assessment outcomes.
prediction_check_response <- function(result, observed) {
  if (identical(result$metadata$kind, "probability")) {
    levels <- result$metadata$class_levels
    if ((is.factor(observed) && !identical(levels(observed), levels)) ||
        !all(as.character(observed[!is.na(observed)]) %in% levels)) {
      stop("Probability class levels disagree with the observed response.")
    }
  }
  invisible(TRUE)
}

# Hash scientific prediction, membership and phase fields with the
# version-specific encoding used by the retained record.
prediction_record_id <- function(record) {
  phases <- record$phases[c("fit", "train_prediction", "test_prediction")]
  batches <- lapply(record$batches, function(batch) {
    if (!is.null(batch$output)) {
      batch$output <- unclass(batch$output)
    }
    batch
  })
  membership <- if (identical(record$version, 2L)) {
    stages <- compact_prediction_membership(record$membership, record$split, canonical = TRUE)
    lapply(stages, function(x) lapply(x, prediction_membership_payload))
  } else record$membership
  fields <- list(record$version, record$identity, record$split, membership,
                 record$execution, phases, batches)
  if (!is.null(record$realized)) {
    fields$realized <- record$realized
  }
  design_fingerprint("prediction-split", prediction_payload(fields))
}

# Create and identify an ordered raw split record aligned with the verified
# design and prediction phases.
new_prediction_record <- function(context, split_id, train = list(), test = list(),
                                  phases = list(), execution = list(), realized = NULL) {
  split <- prediction_split_position(context, split_id)
  info <- context$design$splits[split, , drop = FALSE]
  prediction_declaration(execution, "Execution declaration")
  membership <- list(train = prediction_role_stages(train, info$n_train, "train"),
                     test = prediction_role_stages(test, info$n_test, "test"))
  compact <- compact_prediction_membership(membership, info)
  version <- if (identical(compact, membership)) 1L else 2L
  if (version == 2L && "effective" %in% names(realized$fit$settings)) {
    if (!identical(realized$fit$settings$effective, membership$train$effective)) {
      stop("Adapter effective membership disagrees with the verified training stage.")
    }
    # The fit digest already binds the original evidence. Its retained
    # membership can be recovered exactly from the verified stages.
    realized$fit$settings["effective"] <- NULL
  }
  membership <- compact
  phases <- prediction_phases(phases, list(train_prediction = train$output,
                                           test_prediction = test$output),
                              imported = identical(execution$origin, "imported"))
  batches <- list(train = prediction_role_records(context, split, "train",
                        membership$train$supplied, train$output, phases$train_prediction),
                  test = prediction_role_records(context, split, "test",
                        membership$test$supplied, test$output, phases$test_prediction,
                        membership$test$returned))
  record <- list(version = version, identity = context$identity, split = info,
                 membership = membership, phases = phases, batches = batches,
                 execution = execution)
  if (!is.null(realized)) {
    prediction_declaration(realized, "Realized split execution provenance")
    record$realized <- realized
  }
  record$record_id <- prediction_record_id(record)
  structure(record, class = "sperrorest_prediction_record")
}
