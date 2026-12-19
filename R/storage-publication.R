# Persistent execution. Publish verified prediction chunks and attempt
# information immutably under a single writer, with checksums and a
# publication chain.

# Validate publication chunk and resumption settings and normalize the
# persistent store declaration.
validation_storage_options <- function(storage) {
  if (is.null(storage)) {
    return(NULL)
  }
  check_model_arguments(storage, character(), "Validation storage options")
  if (!all(names(storage) %in% c("path", "jobs", "seconds", "resume", "retry", "implementation", "resources")) || !prediction_label(storage$path)) {
    stop("Supply validation storage with a path and optional jobs and seconds thresholds.")
  }
  jobs <- if (is.null(storage$jobs)) 100L else storage$jobs
  seconds <- if (is.null(storage$seconds)) 60 else storage$seconds
  if (!performance_numeric(jobs) || length(jobs) != 1L || !is.finite(jobs) ||
      jobs < 1 || jobs != floor(jobs) || jobs > .Machine$integer.max ||
      !performance_numeric(seconds) || length(seconds) != 1L || !is.finite(seconds) || seconds < 0) {
    stop("Validation storage requires a positive integer jobs threshold and nonnegative finite seconds.")
  }
  resume <- if (is.null(storage$resume)) FALSE else storage$resume
  retry <- if (is.null(storage$retry)) list() else storage$retry
  resources <- if (is.null(storage$resources)) list() else storage$resources
  if (!identical(resume, TRUE) && !identical(resume, FALSE)) {
    stop("Validation storage resume must be TRUE or FALSE.")
  }
  check_model_arguments(retry, character(), "Validation retry selections")
  if (length(retry) && !resume) {
    stop("Retry selections require explicit resumption.")
  }
  for (splits in retry) {
    shift_keys(splits, "Retry split IDs")
    if (!length(splits)) {
      stop("Select at least one split for each retry model.")
    }
  }
  if (!is.null(storage$implementation) && !prediction_label(storage$implementation)) {
    stop("Declare the implementation with one nonempty identity string.")
  }
  prediction_declaration(resources, "Validation external resources")
  list(path = path.expand(storage$path), jobs = as.integer(jobs), seconds = seconds,
       resume = resume, retry = retry, implementation = storage$implementation, resources = resources)
}

# Signal a distinguishable publication failure so it cannot be confused with a
# scientific model-fit error.
validation_publication_error <- function(message) {
  error <- simpleError(message)
  class(error) <- c("sperrorest_publication_error", class(error))
  stop(error)
}

# Obtain exclusive writer ownership by creating the lock directory, and reject
# concurrent or unresolved ownership.
validation_writer_lock <- function(path) {
  lock <- file.path(normalizePath(path, winslash = "/", mustWork = TRUE), ".writer")
  if (!dir.create(lock, showWarnings = FALSE)) {
    validation_publication_error(paste("Cannot acquire validation writer ownership.",
      "For an abandoned writer, verify exclusive access and move the .writer directory aside manually."))
  }
  lock
}

# Remove the writer lock on exit and warn if the attempt cannot release its
# ownership marker.
release_validation_writer <- function(lock) {
  if (!is.null(lock) && unlink(lock, recursive = TRUE) != 0L) {
    warning("Could not release validation writer ownership.")
  }
}

# Prepare mutable writer state for the normalized directory and publication
# settings.
validation_store_writer <- function(options) {
  store <- new.env(parent = emptyenv())
  store$path <- normalizePath(options$path, winslash = "/", mustWork = TRUE)
  store$options <- options
  store$sequence <- 0L
  store$pending <- new.env(parent = emptyenv())
  store$published <- new.env(parent = emptyenv())
  store$clock <- proc.time()[["elapsed"]]
  store
}

# Create a new store with exclusive writer ownership and publish the
# declarations needed to verify later chunks.
open_validation_store <- function(collector, options) {
  if (!dir.create(options$path, showWarnings = FALSE)) {
    validation_publication_error("Cannot create validation store. Use a new path in an existing writable directory.")
  }
  store <- validation_store_writer(options)
  # Expose ownership immediately so the invocation can release it on an
  # ordinary error or interrupt, including a failed manifest publication.
  collector$store <- store
  store$lock <- validation_writer_lock(store$path)
  operations <- validation_operations_snapshot(collector$operations)
  store$processes <- names(operations$processes)
  store$environments <- names(operations$environments)
  plan <- collector$plan
  write_validation_chunk(store, "manifest", list(design = plan$context$design,
    manifest = plan$manifest, models = names(plan$models), operations = operations,
    compatibility = validation_resume_evidence(plan, options,
      if (!is.null(operations$parent)) operations$environments[[operations$processes[[operations$parent]]$environment_id]])))
  store$attempt_id <- operations$attempt_id
  store
}

# Expose one completed temporary chunk through a same-directory rename without
# replacing existing scientific records.
publish_validation_file <- function(temporary, destination) {
  if (file.exists(destination) || !file.rename(temporary, destination)) {
    stop("Could not publish the completed chunk.")
  }
}

# Write a checksummed continuation of the publication chain and leave recovery
# able to rediscover an interrupted final rename.
write_validation_chunk <- function(store, kind, value) {
  # If publication was interrupted, recovery must rediscover the last rename.
  store$writing <- TRUE
  # Use the destination directory so publication does not move bytes across
  # filesystems and a reader can ignore the file until its final name exists.
  temporary <- tempfile(".writing-", tmpdir = store$path)
  on.exit(unlink(temporary))
  chunk <- list(version = 1L, sequence = store$sequence, previous = store$checksum,
                kind = kind, value = value, written_at = report_utc(Sys.time()))
  checksum <- tryCatch(withCallingHandlers({
    connection <- gzfile(temporary, "wb")
    tryCatch(validation_transport(chunk, connection), finally = close(connection))
    checksum <- digest::digest(temporary, algo = "sha256", file = TRUE, serialize = FALSE)
    destination <- file.path(store$path, sprintf("%08d-%s.rds", chunk$sequence, checksum))
    publish_validation_file(temporary, destination)
    checksum
  }, warning = function(w) stop(conditionMessage(w))), error = function(e) {
    validation_publication_error(paste("Validation checkpoint publication failed:", conditionMessage(e)))
  })
  store$checksum <- checksum
  store$sequence <- store$sequence + 1L
  store$last_kind <- kind
  store$writing <- FALSE
  invisible(checksum)
}

# Only new registrations accompany each checkpoint. Scientific records keep
# their existing process reference and carry no shared registry or manifest.
validation_store_evidence <- function(collector) {
  store <- collector$store
  log <- collector$operations
  list(environments = mget(setdiff(ls(log$environments, all.names = TRUE), store$environments),
                           envir = log$environments),
       processes = mget(setdiff(ls(log$processes, all.names = TRUE), store$processes),
                        envir = log$processes))
}

# Publish accepted pending records when a count or time interval is reached,
# or when the attempt explicitly flushes.
flush_validation_store <- function(collector, force = FALSE) {
  store <- collector$store
  if (is.null(store) || !length(store$pending) ||
      (!force && length(store$pending) < store$options$jobs &&
       proc.time()[["elapsed"]] - store$clock < store$options$seconds)) {
    return(invisible(NULL))
  }
  keys <- ls(store$pending, all.names = TRUE)
  keys <- keys[order(as.integer(keys))]
  jobs <- mget(keys, envir = collector$completed)
  evidence <- validation_store_evidence(collector)
  artifact_errors <- Filter(Negate(is.null),
    mget(keys, envir = collector$artifact_errors, ifnotfound = list(NULL)))
  write_validation_chunk(store, "records", c(list(jobs = jobs, artifact_errors = artifact_errors), evidence))
  list2env(stats::setNames(as.list(rep(TRUE, length(keys))), keys), envir = store$published)
  rm(list = keys, envir = store$pending)
  store$processes <- c(store$processes, names(evidence$processes))
  store$environments <- c(store$environments, names(evidence$environments))
  store$clock <- proc.time()[["elapsed"]]
  invisible(NULL)
}

# Flush the final pending predictions and publish the attempt's completion
# information for later snapshot verification.
finish_validation_store <- function(collector, run) {
  store <- collector$store
  if (is.null(store)) {
    return(invisible(NULL))
  }
  scheduling <- run$scheduling
  # Reader assembly derives this from the individual records if necessary.
  scheduling$unassembled_records <- NULL
  operations <- run$operations[c("events", "hook_conditions")]
  checksum <- write_validation_chunk(store, "complete", c(list(run_id = run$id,
    scheduling = scheduling, operations = operations), validation_store_evidence(collector)))
  validation_snapshot(run, collector, store$path, checksum, store$sequence - 1L, run$scheduling$attempt)
}

# Publish interruption or termination metadata only when the current writer
# still owns the corresponding attempt.
publish_validation_terminal <- function(collector, attempt, condition) {
  store <- collector$store
  if (is.null(store) || !identical(store$attempt_id, collector$operations$attempt_id) ||
      isTRUE(store$writing) || store$last_kind %in% c("review", "complete", "terminal") ||
      inherits(condition, "sperrorest_publication_error")) {
    return(invisible(NULL))
  }
  # Only acknowledged records are visible to readers after an abnormal exit.
  operations <- validation_operations_snapshot(collector$operations)
  write_validation_chunk(store, "terminal", c(list(attempt_id = store$attempt_id,
    attempt = attempt, condition = prediction_phase("failed", error = condition)$error,
    operations = operations[c("events", "hook_conditions")]), validation_store_evidence(collector)))
}
