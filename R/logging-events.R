# Execution logging and environment records. Record optional execution events
# and hook failures without using them to define prediction identities.

# Create the attempt-local event collector using the scientific plan and RNG
# identifiers for association.
new_validation_operations <- function(manifest, logging = "none", hook = NULL) {
  log <- new.env(parent = emptyenv())
  log$manifest <- manifest$id
  log$rng_manifest <- if (!is.null(manifest$rng)) manifest$id
  log$attempt_id <- tempfile("sperrorest-run-")
  log$logging <- logging
  log$hook <- hook
  log$events <- new.env(parent = emptyenv())
  log$hook_conditions <- new.env(parent = emptyenv())
  log$environments <- new.env(parent = emptyenv())
  log$processes <- new.env(parent = emptyenv())
  log$count <- 0L
  log
}

# Deduplicate compatible environment contents while retaining the identities
# of processes participating in the attempt.
register_validation_environment <- function(log, snapshot) {
  if (is.null(log) || !is.list(snapshot) || !is.list(snapshot$process) || !is.list(snapshot$content)) {
    return(invisible(NULL))
  }
  process <- snapshot$process
  if (!prediction_label(process$id) || !prediction_label(snapshot$id) ||
      !identical(snapshot$content$version, 1L) ||
      !identical(snapshot$id, validation_environment_id(snapshot$content))) {
    return(invisible(NULL))
  }
  if (!exists(snapshot$id, log$environments, inherits = FALSE)) {
    log$environments[[snapshot$id]] <- snapshot$content
  }
  log$processes[[process$id]] <- c(process, list(environment_id = snapshot$id))
  invisible(process$id)
}

# Materialize the recorded execution events and process information for
# inclusion in the returned run.
validation_operations_snapshot <- function(log) {
  events <- if (log$logging != "none") {
    unname(mget(as.character(seq_len(log$count)), envir = log$events))
  } else list()
  result <- list(version = 1L, logging = log$logging, manifest_id = log$manifest,
    rng_manifest_id = log$rng_manifest, attempt_id = log$attempt_id, parent = log$parent,
    environments = as.list(log$environments, all.names = TRUE, sorted = TRUE),
    processes = as.list(log$processes, all.names = TRUE, sorted = TRUE),
    events = events, hook_conditions = as.list(log$hook_conditions, all.names = TRUE, sorted = TRUE))
  for (field in c("started_at", "research", "model_evidence")) {
    if (length(log[[field]])) {
      result[[field]] <- log[[field]]
    }
  }
  result
}

# Event indices describe parent observation order. Worker clocks are separate.
# The hook receives a value-only event and no handle to the scientific collector.
validation_event <- function(log, type, ..., detail = FALSE, occurred_at = Sys.time(),
                             received_at = NULL, process = log$parent, notify = TRUE) {
  if (is.null(log) || (log$logging == "none" && is.null(log$hook)) ||
      (detail && log$logging != "detailed")) {
    return(invisible(NULL))
  }
  log$count <- log$count + 1L
  key <- as.character(log$count)
  environment_id <- if (!is.null(process)) log$processes[[process]]$environment_id
  event <- Filter(Negate(is.null), c(list(version = 1L, sequence = log$count, type = type,
    manifest_id = log$manifest, attempt_id = log$attempt_id, occurred_at = occurred_at,
    received_at = received_at, process = process, environment_id = environment_id), list(...)))
  if (log$logging != "none") {
    log$events[[key]] <- event
  }
  if (notify && !is.null(log$hook)) {
    called <- model_call(function() with_validation_rng({
      log$hook(event)
      NULL
    }))
    phase <- called$phase
    if (!is.null(phase$error) || length(phase$warnings)) {
      log$hook_conditions[[key]] <- list(event = type, phase = phase)
    }
  }
  invisible(NULL)
}

# Record detailed job and condition information only when detailed logging was
# requested.
observe_validation_job <- function(collector, key, job, status, timing, batch, process) {
  log <- collector$operations
  if (is.null(log) || log$logging != "detailed" || is.null(status)) {
    return(invisible(NULL))
  }
  target <- collector$table[as.integer(key), ]
  received <- Sys.time()
  validation_event(log, "job_completed", model = target$model, split = target$split,
    batch = batch, job_attempt = job$instance$id, duration_s = timing$duration_s,
    occurred_at = timing$finished_at, received_at = received, process = process, detail = TRUE)
  if (status == "accepted") {
    for (phase in names(job$record$phases)) {
      evidence <- job$record$phases[[phase]]
      if (evidence$status != "not_run") {
        validation_event(log, "phase_finished", model = target$model, split = target$split,
          batch = batch, phase = phase, status = evidence$status, record_id = job$record$record_id,
          occurred_at = NULL, received_at = received, process = process, detail = TRUE)
      }
    }
  }
  type <- switch(status, accepted = "record_accepted", duplicate = "duplicate_return",
                 contradictory = "contradictory_return")
  validation_event(log, type, model = target$model, split = target$split, batch = batch,
    record_id = job$record$record_id, job_attempt = job$instance$id, status = status, detail = TRUE)
}
