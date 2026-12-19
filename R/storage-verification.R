# Persistent execution. Verify published chunks and reconstruct the accepted
# state of a selected publication prefix.

# Read immutable checkpoints in sequence and verify the checksum and
# predecessor before applying each chunk to the in-memory collector.

# List durable RDS checkpoints in lexical order, which matches their
# zero-padded publication sequence.
validation_checkpoint_files <- function(path) {
  sort(list.files(path, pattern = "\\.rds$", full.names = TRUE), method = "radix")
}

# Check ordinal, name, contents and previous checksum before a stored chunk
# can update recovered collection state.
read_validation_chunk <- function(path, sequence, previous) {
  file <- basename(path)
  if (!grepl("^[0-9]{8}-[0-9a-f]{64}\\.rds$", file) ||
      !identical(substr(file, 1L, 8L), sprintf("%08d", sequence))) {
    stop("Invalid or missing validation checkpoint sequence.")
  }
  checksum <- substr(file, 10L, 73L)
  bytes <- readBin(path, "raw", n = file.size(path))
  if (!identical(checksum, digest::digest(bytes, algo = "sha256", serialize = FALSE))) {
    stop("Validation checkpoint checksum mismatch.")
  }
  connection <- gzcon(rawConnection(bytes))
  on.exit(close(connection))
  chunk <- validation_untransport(connection)
  if (!identical(chunk$version, 1L) || !identical(chunk$sequence, sequence) ||
      !identical(chunk$previous, previous)) {
    stop("Validation checkpoint version or predecessor does not match the store.")
  }
  chunk$checksum <- checksum
  chunk
}

# These tables are registered once per chunk, independently of job acceptance.
read_validation_evidence <- function(operations, evidence) {
  for (field in c("environments", "processes")) {
    entries <- evidence[[field]]
    keys <- names(entries)
    if (!is.list(entries) || length(entries) != length(keys) ||
        anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys) ||
        any(keys %in% names(operations[[field]]))) {
      stop("Invalid or repeated checkpoint process/environment registration.")
    }
    for (key in keys) {
      entry <- entries[[key]]
      valid <- if (field == "environments") {
        identical(entry$version, 1L) && identical(key, validation_environment_id(entry))
      } else {
        identical(entry$id, key) && prediction_label(entry$environment_id) &&
          entry$environment_id %in% names(operations$environments)
      }
      if (!valid) {
        stop("Checkpoint registration does not match its environment or process identity.")
      }
    }
    operations[[field]] <- c(operations[[field]], entries)
  }
  operations
}

# Use one fixed listing. Later appends can extend this verified prefix
# without changing its manifest, records or resolution events.
read_validation_store <- function(path, recover = FALSE, snapshot = NULL, include_evidence = FALSE) {
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  files <- validation_checkpoint_files(path)
  if (!length(files)) {
    stop("No published validation manifest.")
  }
  if (!is.null(snapshot)) {
    if (!prediction_label(snapshot) || !grepl("^[0-9a-f]{64}$", snapshot)) {
      stop("Supply a published SHA-256 snapshot ID.")
    }
    at <- which(endsWith(basename(files), paste0("-", snapshot, ".rds")))
    if (length(at) != 1L) {
      stop("Snapshot ID does not select exactly one published checkpoint.")
    }
    files <- files[seq_len(at)]
  }
  first <- read_validation_chunk(files[1L], 0L, NULL)
  if (!identical(first$kind, "manifest")) {
    stop("The first validation checkpoint must contain the manifest.")
  }
  header <- first$value
  context <- validation_manifest_context(header$manifest, header$design, header$models)
  plan <- list(context = context, manifest = header$manifest,
               models = stats::setNames(vector("list", length(header$models)), header$models))
  collector <- new_validation_collector(plan)
  operations <- header$operations
  if (!identical(operations$version, 1L) ||
      !identical(operations$manifest_id, plan$manifest$id) ||
      !prediction_label(operations$attempt_id)) {
    stop("Invalid checkpoint operating manifest.")
  }
  evidence <- operations[c("environments", "processes")]
  operations[names(evidence)] <- list(list(), list())
  operations <- read_validation_evidence(operations, evidence)
  previous <- first$checksum
  checkpoint_at <- first$written_at
  attempts <- operations$attempt_id
  history <- list()
  pending <- footer <- terminal <- run <- NULL
  for (i in seq_along(files)[-1L]) {
    chunk <- read_validation_chunk(files[i], i - 1L, previous)
    previous <- chunk$checksum
    checkpoint_at <- chunk$written_at
    value <- chunk$value
    if (((!is.null(footer) || !is.null(terminal)) && !identical(chunk$kind, "attempt")) ||
        (!is.null(pending) && !identical(chunk$kind, "resolution"))) {
      stop("Unexpected checkpoint after completion or during a return review.")
    }
    if (chunk$kind == "attempt") {
      attempt <- value$operations
      if (is.null(header$compatibility) || !identical(attempt$version, 1L) ||
          !identical(attempt$manifest_id, plan$manifest$id) ||
          !prediction_label(attempt$attempt_id) || attempt$attempt_id %in% attempts ||
          !is.list(value$retry) || length(value$retry) != length(names(value$retry))) {
        stop("Invalid checkpoint resumption attempt.")
      }
      keys <- as.character(names(value$retry))
      validate_retry_keys(collector, keys)
      for (key in keys) {
        if (!identical(value$retry[[key]], collector$completed[[key]]$record$record_id)) {
          stop("Checkpoint retry does not refer to the current failed or quarantined result.")
        }
      }
      collector$retry <- keys
      operations <- read_validation_evidence(operations, attempt)
      parent <- if (prediction_label(attempt$parent)) operations$processes[[attempt$parent]]
      if (is.null(parent) || !identical(parent$role, "parent") ||
          !identical(validation_resume_environment(operations$environments[[parent$environment_id]]),
                     header$compatibility$environment)) {
        stop("Resumed parent environment disagrees with the stored execution evidence.")
      }
      if (include_evidence) {
        history[[length(history) + 1L]] <- report_attempt(operations, footer$scheduling$attempt, terminal)
      }
      fields <- setdiff(names(attempt), c("environments", "processes"))
      operations[fields] <- attempt[fields]
      attempts <- c(attempts, attempt$attempt_id)
      footer <- terminal <- run <- NULL
    } else if (chunk$kind == "records") {
      operations <- read_validation_evidence(operations, value)
      keys <- shift_keys(names(value$jobs), "Checkpoint job keys")
      if (!length(keys) || !is.list(value$jobs) || length(keys) != length(value$jobs) ||
          !all(keys %in% collector$table$key)) {
        stop("Invalid checkpoint job keys.")
      }
      for (key in keys) {
        job <- value$jobs[[key]]
        required <- c("record", "phases", "artifacts", "instance")
        if (!is.list(job) || (!identical(names(job), required) &&
            !identical(names(job), c(required, "training_columns")))) {
          stop("Invalid checkpoint job envelope.")
        }
        process <- job$instance$process
        if (!is.null(process) && (!prediction_label(process) || !process %in% names(operations$processes))) {
          stop("Checkpoint job references an unknown process.")
        }
        row <- collector$table[as.integer(key), ]
        if ((!is.null(collector$completed[[key]]) && !key %in% collector$retry) ||
            !identical(accept_validation_job(collector,
              c(list(manifest_id = plan$manifest$id, model = row$model, split = row$split), job),
              expected = key), "accepted")) {
          stop("Repeated job in a validation record checkpoint.")
        }
      }
      if (length(value$artifact_errors)) {
        if (!all(shift_keys(names(value$artifact_errors), "Checkpoint artifact keys") %in% keys)) {
          stop("Checkpoint artifact errors do not match its published jobs.")
        }
        list2env(value$artifact_errors, envir = collector$artifact_errors)
      }
    } else if (chunk$kind == "quarantine") {
      if (!prediction_label(value$key) || !value$key %in% collector$table$key ||
          !is.null(collector$completed[[value$key]])) {
        stop("Checkpoint quarantine does not match an unpublished job.")
      }
      note_validation_failure(collector, value$key, "contradictory_return",
                            "Contradictory returns for the same scientific validation job.")
    } else if (chunk$kind == "review") {
      if (!prediction_label(value$key) || !value$key %in% collector$table$key ||
          !prediction_label(value$record_id) ||
          !identical(collector$completed[[value$key]]$record$record_id, value$record_id)) {
        stop("Checkpoint review does not match a published record.")
      }
      pending <- value
    } else if (chunk$kind == "resolution") {
      if (is.null(pending) || !identical(value[names(pending)], pending) ||
          !prediction_label(value$action) || !value$action %in% c("keep", "discard_artifacts", "quarantine")) {
        stop("Checkpoint resolution does not match its return review.")
      }
      key <- pending$key
      if (value$action == "quarantine") {
        collector$completed[[key]] <- NULL
        note_validation_failure(collector, key, "contradictory_return",
          "Contradictory returns for the same scientific validation job.")
      } else {
        collector$duplicates <- collector$duplicates + 1L
        if (value$action == "discard_artifacts") {
          job <- collector$completed[[key]]
          job$artifacts <- list()
          collector$completed[[key]] <- job
          collector$artifact_errors[[key]] <- prediction_phase("failed",
            error = "Optional artifacts disagreed on repeated returns.")$error
        }
      }
      pending <- NULL
    } else if (chunk$kind == "complete") {
      operations <- read_validation_evidence(operations, value)
      if (!identical(names(value$operations), c("events", "hook_conditions")) ||
          !is.list(value$scheduling) || !prediction_label(value$run_id)) {
        stop("Invalid validation checkpoint completion evidence.")
      }
      operations[names(value$operations)] <- value$operations
      validate_snapshot_attempt(value$scheduling$attempt, collector$table, abnormal = FALSE)
      footer <- value
      run <- finish_checkpoint_attempt(collector, footer)
    } else if (chunk$kind == "terminal") {
      operations <- read_validation_evidence(operations, value)
      if (!identical(value$attempt_id, operations$attempt_id) ||
          !identical(names(value$operations), c("events", "hook_conditions")) ||
          !is.character(value$condition$message) || length(value$condition$message) != 1L ||
          is.na(value$condition$message) || !is.character(value$condition$classes)) {
        stop("Invalid validation checkpoint termination evidence.")
      }
      validate_snapshot_attempt(value$attempt, collector$table, abnormal = TRUE)
      operations[names(value$operations)] <- value$operations
      terminal <- value
    } else {
      stop("Unknown validation checkpoint kind.")
    }
  }
  if (!is.null(pending)) {
    collector$completed[[pending$key]] <- NULL
    note_validation_failure(collector, pending$key, "publication_review_pending",
                            "The published return review has no verified resolution.")
  }
  if (recover) {
    return(list(collector = collector, operations = operations, path = path, checksum = previous,
      sequence = length(files), pending = pending, compatibility = header$compatibility))
  }
  attempt <- if (!is.null(terminal)) terminal$attempt else footer$scheduling$attempt
  if (is.null(attempt)) {
    attempt <- list(status = if (is.null(footer)) "open" else "complete",
      outstanding_jobs = if (is.null(footer)) NA_integer_ else 0L)
  }
  if (is.null(run)) {
    run <- finish_validation_run(collector, list(attempt = attempt))
  }
  if (!is.null(terminal)) {
    run$scheduling$condition <- terminal$condition
  }
  run$attempt_id <- operations$attempt_id
  operations$environments <- operations$environments[sort(names(operations$environments))]
  operations$processes <- operations$processes[sort(names(operations$processes))]
  run$operations <- operations
  run$storage <- validation_snapshot(run, collector, path, previous, length(files) - 1L, attempt)
  if (include_evidence) {
    history[[length(history) + 1L]] <- report_attempt(operations, attempt)
    return(list(run = run, compatibility = header$compatibility, attempts = history, checkpoint_at = checkpoint_at))
  }
  run
}

# Apply verified terminal metadata and reconcile reported scientific and
# artifact failures with the known jobs.
finish_checkpoint_attempt <- function(collector, footer) {
  scheduling <- footer$scheduling
  for (field in c("failures", "artifact_errors")) {
    keys <- names(scheduling[[field]])
    if (length(keys)) {
      if (!all(keys %in% collector$table$key) || anyDuplicated(keys)) {
        stop("Unknown or duplicate job key in checkpoint completion evidence.")
      }
      for (key in keys) {
        entry <- scheduling[[field]][[key]]
        if (field == "failures" &&
            identical(collector$failures[[key]]$stage, "contradictory_return") &&
            !identical(entry$stage, "contradictory_return")) {
          stop("Checkpoint completion contradicts a published quarantine.")
        }
        collector[[field]][[key]] <- entry
      }
    }
  }
  collector$duplicates <- scheduling$duplicate_returns
  run <- finish_validation_run(collector, scheduling)
  if (!identical(run$id, footer$run_id)) {
    stop("Validation checkpoint completion does not match the reconstructed run.")
  }
  run
}
