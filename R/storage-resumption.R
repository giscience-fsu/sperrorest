# Persistent execution. Recover a published run and determine which jobs may
# resume or retry after checking design, model and implementation
# compatibility.

# Record visible callable syntax. Captured variables, custom learner
# internals and external resources still depend on the analyst declaration.
validation_callable_ids <- function(models) {
  ids <- list()
  # Inspect callback expressions and distinguish a function's inspectable
  # syntax from dependencies needing a declaration for recovery.
  visit <- function(x, path) {
    if (is.function(x)) {
      owner <- environment(x)
      syntax <- if (is.primitive(x)) {
        list(deparse(x))
      } else {
        list(deparse(formals(x), width.cutoff = 500L, control = "keepInteger"),
          deparse(body(x), width.cutoff = 500L, control = "keepInteger"),
          if (isNamespace(owner)) getNamespaceName(owner))
      }
      ids[[path]] <<- design_fingerprint("validation-callable", prediction_payload(syntax))
    } else if (is.list(x) && !is.object(x)) {
      for (i in seq_along(x)) {
        visit(x[[i]], paste0(path, "/", i))
      }
    }
  }
  for (name in names(models)) {
    visit(unclass(models[[name]]), name)
  }
  ids
}

# Select the stable package and platform information used to compare execution
# environments for resumption.
validation_resume_environment <- function(content) {
  # Thread limits can be set by the worker backend. Library names and
  # recorded package builds are independent of installation paths.
  list(runtime = content$runtime[c("R", "platform", "architecture")],
    packages = content$packages,
    numerical = content$numerical[c("blas", "lapack", "lapack_version")])
}

# Assemble the explicit implementation and external resource declarations and
# relevant configuration for a resumable attempt.
validation_resume_evidence <- function(plan, options, environment) {
  if (is.null(options$implementation)) {
    return(NULL)
  }
  list(version = 1L, implementation = options$implementation, resources = options$resources,
    callable_ids = validation_callable_ids(plan$models),
    environment = validation_resume_environment(environment))
}

# Identify a previously accepted immutable failure record eligible for an
# explicitly authorized new attempt.
validation_retryable <- function(collector, key) {
  record <- collector$completed[[key]]$record
  identical(record$phases$fit$status, "failed") ||
    identical(record$phases$test_prediction$status, "failed") ||
    identical(collector$failures[[key]]$stage, "contradictory_return")
}

# Reject unknown, duplicated or nonretryable job keys before allowing a failed
# job to be rerun.
validate_retry_keys <- function(collector, keys) {
  if (!is.character(keys) || anyNA(keys) || anyDuplicated(keys) ||
      !all(keys %in% collector$table$key) ||
      !all(vapply(keys, function(key) validation_retryable(collector, key), logical(1)))) {
    stop("Explicit retry requires a recorded failed fit, failed test prediction, or quarantined job.")
  }
}

# Claim the writer lock, verify saved and supplied settings, and prepare
# recovered collection state for dispatch.
resume_validation <- function(design, models, response, seed, training_predictions,
                              common_random_numbers, execution) {
  lock <- validation_writer_lock(execution$storage$path)
  on.exit(release_validation_writer(lock), add = TRUE)
  execution$storage$path <- dirname(lock)
  recovered <- read_validation_store(execution$storage$path, recover = TRUE)
  if (is.null(recovered$compatibility) || is.null(execution$storage$implementation)) {
    stop("Resumption requires an implementation declaration recorded at creation and supplied again. A store without this evidence remains readable.")
  }
  original <- recovered$collector$plan$manifest
  if (!is.null(original$origin)) {
    stop("Imported validation records cannot be resumed as model executions.")
  }
  context <- recovered$collector$plan$context
  if (!identical(design, context$design, num.eq = FALSE)) {
    stop("Supplied design disagrees with the verified stored design.")
  }
  plan <- validation_execution_plan(design, models, response, seed, training_predictions,
    common_random_numbers, original = original, verified_context = context)
  if (!identical(names(plan$models), names(recovered$collector$plan$models))) {
    stop("Supply the original model entries in their stored order.")
  }
  dispatch_validation(plan, execution, recovered = recovered)
}

# Publish the resumed attempt's declarations and identify the remaining
# eligible jobs without changing the original job population.
begin_resumed_validation <- function(collector, options, recovered) {
  table <- collector$table
  log <- collector$operations
  current <- validation_resume_evidence(collector$plan, options,
    log$environments[[log$processes[[log$parent]]$environment_id]])
  original <- recovered$compatibility
  if (!identical(original$version, 1L) || !identical(current$implementation, original$implementation) ||
      !identical(current$resources, original$resources)) {
    stop("Implementation or external resource declaration disagrees with the store.")
  }
  if (!identical(current$callable_ids, original$callable_ids)) {
    stop("Callable implementation evidence disagrees with the store.")
  }
  if (!identical(current$environment, original$environment) ||
      !all(vapply(recovered$operations$environments, function(content) {
        identical(validation_resume_environment(content), original$environment)
      }, logical(1)))) {
    stop("Platform, package versions or builds, or numerical libraries disagree with stored execution evidence.")
  }

  keys <- unlist(lapply(names(options$retry), function(model) {
    splits <- options$retry[[model]]
    within <- table[table$model == model, , drop = FALSE]
    at <- match(splits, within$split)
    if (anyNA(at)) {
      stop("Retry selections require model names and split IDs from the original manifest.")
    }
    within$key[at]
  }), use.names = FALSE)
  keys <- as.character(keys)
  pending <- recovered$pending
  required <- ls(collector$failures, all.names = TRUE)
  required <- Filter(function(key) collector$failures[[key]]$stage %in%
    c("contradictory_return", "publication_review_pending"), required)
  if (length(setdiff(required, keys))) {
    target <- table[match(setdiff(required, keys), table$key), ]
    stop("Explicit retry required for quarantined or unresolved records: ",
         paste(paste(target$model, target$split), collapse = ", "), ".")
  }

  store <- validation_store_writer(options)
  store$sequence <- recovered$sequence
  store$checksum <- recovered$checksum
  store$processes <- names(recovered$operations$processes)
  store$environments <- names(recovered$operations$environments)
  published <- ls(collector$completed, all.names = TRUE)
  list2env(stats::setNames(as.list(rep(TRUE, length(published))), published), envir = store$published)
  collector$store <- store
  if (!is.null(pending)) {
    # Persist the decision to quarantine before starting a new attempt.
    note_validation_failure(collector, pending$key, "contradictory_return",
                            "Contradictory or unresolved prior validation return.")
  }
  validate_retry_keys(collector, keys)
  if (!is.null(pending)) {
    write_validation_chunk(store, "resolution", c(pending, list(action = "quarantine")))
  }
  operations <- validation_operations_snapshot(log)
  evidence <- validation_store_evidence(collector)
  operations[names(evidence)] <- evidence
  retry <- stats::setNames(lapply(keys, function(key) collector$completed[[key]]$record$record_id), keys)
  write_validation_chunk(store, "attempt", list(operations = operations, retry = retry,
    compatibility = list(callables = "syntax_verified", software = "metadata_verified",
                         external_state = "declared")))
  store$attempt_id <- operations$attempt_id
  store$processes <- c(store$processes, names(evidence$processes))
  store$environments <- c(store$environments, names(evidence$environments))
  collector$retry <- keys
  lost <- setdiff(table$key, ls(collector$completed, all.names = TRUE))
  table$key[table$key %in% c(lost, keys)]
}
