# Retained predictions. Group records into reusable prediction collections and
# retain the intended task population even when results are missing.

# Assemble verified split records by stable split ID against the full design,
# retaining expected tasks when jobs are absent.
new_prediction_collection <- function(context, records = list()) {
  if (!is.list(records)) {
    stop("Supply prediction split records as a list.")
  }
  design <- context$design
  ids <- vapply(records, function(record) {
    if (!inherits(record, "sperrorest_prediction_record") || !prediction_record_version(record$version) ||
        !prediction_label(record$split$split_id)) {
      stop("Incompatible or modified prediction split record.")
    }
    record$split$split_id
  }, character(1))
  positions <- match(ids, design$splits$split_id)
  if (anyNA(positions)) {
    stop("Unknown prediction split ID.")
  }
  for (i in seq_along(records)) {
    verify_ingested_prediction(context, records[[i]], positions[i])
  }
  if (anyDuplicated(positions)) {
    stop("Duplicate prediction split records.")
  }
  sorted <- order(positions)
  ids <- design$splits$split_id[positions[sorted]]
  build_prediction_collection(context, stats::setNames(records[sorted], ids))
}

# Check record structure, split identity and membership against the expected
# design before reuse.
verify_ingested_prediction <- function(context, record, position) {
  design <- context$design
  info <- design$splits[position, , drop = FALSE]
  if (!inherits(record, "sperrorest_prediction_record") || !prediction_record_version(record$version) ||
      !identical(record$identity, context$identity) ||
      !identical(record$record_id, prediction_record_id(record))) {
    stop("Incompatible or modified prediction split record.")
  }
  if (!identical(record$split, info)) {
    stop("Prediction record does not match the planned split.")
  }
  rows <- info$first_task + seq_len(info$n_test) - 1L
  verify_prediction_record(record, design$tasks[rows, , drop = FALSE], info$split_id, context, position)
}

# Ingestion verifies each raw record. Assembly checks collection-wide schemas
# and builds the coverage ledger once in deterministic scientific order.
build_prediction_collection <- function(context, records) {
  design <- context$design
  ids <- names(records)
  execution <- lapply(records, function(record) prediction_payload(record$execution))
  if (length(unique(execution)) > 1L) {
    stop("Incompatible model or prediction execution declarations.")
  }
  for (role in c("train", "test")) {
    prediction_collection_schema(lapply(records, function(record) record$batches[[role]]))
  }
  coverage <- design$tasks[c("task_id", "split_id")]
  observed <- lapply(records, function(record) record$batches$test$tasks)
  returned <- unlist(lapply(observed, function(x) x$task_id[x$returned]), use.names = FALSE)
  available <- unlist(lapply(observed, function(x) x$task_id[x$available]), use.names = FALSE)
  coverage$recorded <- coverage$split_id %in% ids
  coverage$returned <- coverage$task_id %in% returned
  coverage$available <- coverage$task_id %in% available
  coverage_id <- design_fingerprint("prediction-expected-coverage", prediction_payload(design$tasks))
  record_ids <- unname(vapply(records, `[[`, character(1), "record_id"))
  identity <- design_fingerprint("prediction-collection", prediction_payload(list(
    version = 1L, context$identity, coverage_id, record_ids)))
  structure(list(version = 1L, source = context$identity, identity = identity,
    expected_coverage_id = coverage_id, expected_tasks = design$tasks, coverage = coverage, records = records),
    class = "sperrorest_prediction_collection")
}

# Reconcile output schema across available prediction batches while retaining
# typed columns for missing records.
prediction_collection_schema <- function(batches) {
  outputs <- lapply(batches, `[[`, "output")
  outputs <- Filter(Negate(is.null), outputs)
  if (!length(outputs)) {
    return(NULL)
  }
  reference <- outputs[[1L]]
  response <- lapply(outputs, function(x) {
    if (identical(x$metadata$probabilistic$location$column, ".primary")) {
      semantics <- prediction_semantics(x$prediction, x$auxiliary, x$metadata)
      prediction_response_context(x$metadata, semantics)
    } else {
      prediction_response_context(x$metadata)
    }
  })
  if (length(unique(response)) != 1L) {
    stop("Incompatible primary response scale, units or declared support across prediction splits.")
  }
  primary <- lapply(outputs, function(x) {
    list(type = canonical_attribute(x$prediction, integer(), "prediction"),
         kind = prediction_kind(x$prediction, x$metadata),
         probability = list(event_level = x$metadata$event_level,
                            class_levels = x$metadata$class_levels))
  })
  if (length(unique(primary)) != 1L) {
    stop("Incompatible primary prediction schemas.")
  }
  columns <- unique(unlist(lapply(outputs, function(x) names(x$auxiliary)), use.names = FALSE))
  auxiliary <- lapply(columns, function(field) {
    present <- Filter(function(x) field %in% names(x$auxiliary), outputs)
    schemas <- lapply(present, function(x) {
      list(type = canonical_attribute(x$auxiliary[[field]], integer(), field),
           declaration = prediction_payload(x$metadata$auxiliary[[field]]))
    })
    if (length(unique(schemas)) != 1L) {
      stop("Incompatible auxiliary prediction schema for ", field, ".")
    }
    present[[1L]]$auxiliary[[field]][integer()]
  })
  list(primary = reference$prediction[integer()], kind = primary[[1L]]$kind,
       event_level = reference$metadata$event_level, class_levels = reference$metadata$class_levels,
       auxiliary = stats::setNames(auxiliary, columns), response_scale = response[[1L]]$scale)
}

# Fill a typed result vector in batch order and preserve names when
# predictions carry them.
bind_prediction_column <- function(template, values, sizes) {
  result <- template[rep(NA_integer_, sum(sizes))]
  names(result) <- NULL
  preserve_names <- any(vapply(values, function(x) !is.null(names(x)), logical(1)))
  if (preserve_names) {
    names(result) <- rep(NA_character_, length(result))
  }
  offsets <- c(0, cumsum(sizes))
  for (i in seq_along(values)) {
    if (!is.null(values[[i]])) {
      index <- offsets[i] + seq_len(sizes[i])
      result[index] <- values[[i]]
      if (preserve_names && !is.null(names(values[[i]]))) {
        names(result)[index] <- names(values[[i]])
      }
    }
  }
  result
}

# One role per table. Auxiliary columns are separate to prevent collisions
# with task keys or the primary prediction, but share the same row order.
bind_prediction_batches <- function(collection, role = "test", splits = names(collection$records)) {
  batches <- Filter(Negate(is.null), lapply(collection$records[splits], function(record) record$batches[[role]]))
  if (!length(batches)) {
    return(list(tasks = NULL, auxiliary = NULL, schema = NULL))
  }
  tasks <- do.call(rbind, unname(lapply(batches, `[[`, "tasks")))
  rownames(tasks) <- NULL
  schema <- prediction_collection_schema(batches)
  if (is.null(schema)) {
    tasks$prediction <- rep(NA, nrow(tasks))
    return(list(tasks = tasks, auxiliary = NULL, schema = NULL))
  }
  sizes <- vapply(batches, function(x) nrow(x$tasks), integer(1))
  tasks$prediction <- bind_prediction_column(schema$primary,
    lapply(batches, function(x) x$output$prediction), sizes)
  auxiliary <- lapply(names(schema$auxiliary), function(field) {
    bind_prediction_column(schema$auxiliary[[field]],
      lapply(batches, function(x) x$output$auxiliary[[field]]), sizes)
  })
  # Assign one column at a time to retain column names and vector attributes.
  data <- data.frame(row.names = seq_len(nrow(tasks)))
  data[names(schema$auxiliary)] <- auxiliary
  list(tasks = tasks, auxiliary = if (length(auxiliary)) data, schema = schema)
}
