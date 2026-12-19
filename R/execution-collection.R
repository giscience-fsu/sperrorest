# Validation execution. Collect verified jobs in the parent and assemble a run
# with expected coverage, conditions and records independent of arrival order.

# Create a read-only mapping from split IDs to their stored positions for
# repeated lookup during acceptance.
validation_split_lookup <- function(ids) {
  lookup <- list2env(stats::setNames(as.list(seq_along(ids)), ids), parent = emptyenv())
  lockEnvironment(lookup, bindings = TRUE)
  lookup
}

# Enumerate the complete model-by-split job population and assign keys before
# any results arrive.
validation_job_table <- function(plan) {
  splits <- plan$context$design$splits$split_id
  models <- names(plan$models)
  jobs <- expand.grid(split = splits, model = models, KEEP.OUT.ATTRS = FALSE,
                      stringsAsFactors = FALSE)
  jobs$key <- as.character(seq_len(nrow(jobs)))
  jobs
}

# Allocate parent-side mutable state for accepted records, failures and job
# lookup for a single verified plan.
new_validation_collector <- function(plan) {
  collector <- new.env(parent = emptyenv())
  collector$plan <- plan
  collector$table <- validation_job_table(plan)
  collector$context <- plan$context
  collector$context$split_lookup <- validation_split_lookup(plan$context$design$splits$split_id)
  collector$completed <- new.env(parent = emptyenv())
  collector$failures <- new.env(parent = emptyenv())
  collector$artifact_errors <- new.env(parent = emptyenv())
  collector$duplicates <- 0L
  collector
}

# Record a failure against an expected scientific job while preserving earlier
# contradictory-return status.
note_validation_failure <- function(collector, key, stage, condition, observe = TRUE) {
  prior <- collector$failures[[key]]
  if (!identical(prior$stage, "contradictory_return")) {
    job <- collector$table[as.integer(key), ]
    if (inherits(condition, "condition") || prediction_label(condition)) {
      condition <- prediction_phase("failed", error = condition)$error
    } else if (is.list(condition) && prediction_label(condition$message) &&
               is.character(condition$classes)) {
      condition <- condition[c("message", "classes")]
    } else {
      condition <- prediction_phase("failed", error = "Malformed validation condition.")$error
    }
    collector$failures[[key]] <- list(model = job$model, split = job$split, stage = stage,
                                     condition = condition)
    if (observe && stage != "contradictory_return") {
      validation_event(collector$operations, "record_rejected", model = job$model, split = job$split,
        status = stage, condition_key = key, detail = TRUE)
    }
  }
  invisible(NULL)
}

# This is the parent acceptance boundary. Nothing uses a worker's record
# until its scientific job declarations and raw prediction evidence agree.
accept_validation_job <- function(collector, job, expected = NULL) {
  if (!is.list(job) || !identical(job$manifest_id, collector$plan$manifest$id)) {
    stop("Completed jobs do not match the validation manifest.")
  }
  context <- collector$context
  model_position <- if (prediction_label(job$model)) match(job$model, names(collector$plan$models)) else NA_integer_
  position <- if (prediction_label(job$split)) {
    get0(job$split, context$split_lookup, inherits = FALSE, ifnotfound = NA_integer_)
  } else NA_integer_
  if (is.na(model_position) || is.na(position)) {
    stop("Completed jobs do not match the validation manifest.")
  }
  key <- as.character((model_position - 1) * nrow(context$design$splits) + position)
  if (!is.null(expected) && !identical(key, expected)) {
    stop("Completed jobs do not match the dispatched model or split.")
  }
  if (!is.null(job$training_columns)) {
    model_labels(job$training_columns, "Recorded learner input columns")
  }
  verify_record_manifest(job$record, collector$plan$manifest, job$model, job$split)
  verify_ingested_prediction(context, job$record, position)

  store <- collector$store
  if (key %in% collector$retry) {
    # The published attempt authorized this replacement. Keep the prior
    # bytes until the new independently verified result is checkpointed.
    collector$completed[[key]] <- NULL
    collector$failures[[key]] <- NULL
    collector$artifact_errors[[key]] <- NULL
    collector$retry <- setdiff(collector$retry, key)
    if (!is.null(store)) {
      store$published[[key]] <- NULL
    }
  }
  previous <- collector$completed[[key]]
  if (identical(collector$failures[[key]]$stage, "contradictory_return")) {
    return(invisible("contradictory"))
  }
  if (!is.null(previous)) {
    published <- !is.null(store) && isTRUE(store$published[[key]])
    review <- list(key = key, record_id = previous$record$record_id)
    if (published) {
      # Publish the unresolved review before deciding the fate of a stored
      # result. If the resolution write fails, readers exclude that record.
      write_validation_chunk(store, "review", review)
    }
    if (identical(job$record$record_id, previous$record$record_id) &&
        identical(job$phases, previous$phases)) {
      discard <- !identical(job$artifacts, previous$artifacts)
      if (published) {
        write_validation_chunk(store, "resolution", c(review,
          list(action = if (discard) "discard_artifacts" else "keep")))
      }
      if (discard) {
        previous$artifacts <- list()
        collector$completed[[key]] <- previous
        collector$artifact_errors[[key]] <- prediction_phase("failed",
          error = "Optional artifacts disagreed on repeated returns.")$error
      }
      collector$duplicates <- collector$duplicates + 1L
      return(invisible("duplicate"))
    }
    if (published) {
      write_validation_chunk(store, "resolution", c(review, list(action = "quarantine")))
    } else if (!is.null(store) && exists(key, store$pending, inherits = FALSE)) {
      write_validation_chunk(store, "quarantine", list(key = key))
      rm(list = key, envir = store$pending)
    }
    collector$completed[[key]] <- NULL
    note_validation_failure(collector, key, "contradictory_return",
                            "Contradictory returns for the same scientific validation job.")
    return(invisible("contradictory"))
  }
  envelope <- c("record", "phases", "artifacts", "instance",
    if (!is.null(job$training_columns)) "training_columns")
  collector$completed[[key]] <- job[envelope]
  collector$failures[[key]] <- NULL
  if (!is.null(store)) {
    store$pending[[key]] <- TRUE
  }
  invisible("accepted")
}

# Assemble accepted records into model-specific collections in plan order and
# preserve the intended population of absent jobs.
finish_validation_run <- function(collector, scheduling = NULL) {
  plan <- collector$plan
  table <- collector$table
  groups <- split(table$key, factor(table$model, levels = names(plan$models)))
  jobs <- lapply(groups, function(keys) {
    stats::setNames(lapply(keys, function(key) collector$completed[[key]]), keys)
  })
  jobs <- lapply(jobs, Filter, f = Negate(is.null))
  unassembled <- list()
  predictions <- lapply(names(jobs), function(model) {
    group <- jobs[[model]]
    records <- lapply(group, function(job) job$record)
    records <- stats::setNames(records, table$split[as.integer(names(group))])
    if (is.null(scheduling)) {
      return(build_prediction_collection(collector$context, records))
    }
    tryCatch(build_prediction_collection(collector$context, records), error = function(e) {
      # A conflicting cross-split output schema has no authoritative split.
      # Keep other models' valid collections and expose this model's condition.
      unassembled[[model]] <<- records
      for (key in names(group)) {
        note_validation_failure(collector, key, "collection_incompatible", e)
      }
      build_prediction_collection(collector$context, stats::setNames(list(), character()))
    })
  })
  names(predictions) <- names(jobs)
  # Collect one returned field by split ID after selecting the completed jobs
  # for this model.
  fields <- function(field) lapply(jobs, function(group) {
    values <- lapply(group, function(job) job[[field]])
    stats::setNames(values, table$split[as.integer(names(group))])
  })
  run <- structure(list(version = 1L, id = validation_run_id(plan$manifest, predictions),
    design = plan$context$design, manifest = plan$manifest, predictions = predictions,
    phases = fields("phases"), artifacts = lapply(fields("artifacts"), Filter, f = length),
    attempts = fields("instance"), attempt_id = tempfile("sperrorest-run-")),
    class = "sperrorestrun")
  learner_inputs <- lapply(fields("training_columns"), Filter, f = Negate(is.null))
  if (any(lengths(learner_inputs))) {
    run$learner_inputs <- learner_inputs
  }
  if (!is.null(scheduling)) {
    failures <- lapply(table$key, function(key) collector$failures[[key]])
    scheduling$failures <- Filter(Negate(is.null), stats::setNames(failures, table$key))
    artifact_errors <- lapply(table$key, function(key) collector$artifact_errors[[key]])
    scheduling$artifact_errors <- Filter(Negate(is.null), stats::setNames(artifact_errors, table$key))
    scheduling$unassembled_records <- unassembled
    scheduling$duplicate_returns <- collector$duplicates
    run$scheduling <- scheduling
  }
  run
}
