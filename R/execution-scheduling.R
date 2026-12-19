# Validation execution. Group scientific jobs into backend batches and enforce
# dispatch budgets independently of model identity and publication chunk size.

# Resolve backend, logging, storage and budget settings before trying to start
# validation execution.
validation_execution_options <- function(execution) {
  if (is.null(execution)) {
    execution <- list()
  }
  check_model_arguments(execution, character(), "Validation execution options")
  if (!all(names(execution) %in% c("backend", "batch_size", "logging", "hook", "declarations", "research", "storage", "budget"))) {
    stop("Unknown validation execution option.")
  }
  backend <- if (is.null(execution$backend)) "sequential" else execution$backend
  size <- execution$batch_size
  logging <- if (is.null(execution$logging)) "none" else execution$logging
  if (!prediction_label(logging) || !logging %in% c("none", "summary", "detailed")) {
    stop("Choose validation logging 'none', 'summary' or 'detailed'.")
  }
  if (!is.null(execution$hook) && !is.function(execution$hook)) {
    stop("The validation hook must be a function.")
  }
  declarations <- if (is.null(execution$declarations)) list() else execution$declarations
  prediction_declaration(declarations, "Computational environment declarations")
  if (!prediction_label(backend) || !backend %in% c("sequential", "future")) {
    stop("Choose validation execution backend 'sequential' or 'future'.")
  }
  if (!is.null(size) && (!performance_numeric(size) || length(size) != 1L ||
      !is.finite(size) || size < 1 || size != floor(size) || size > .Machine$integer.max)) {
    stop("Validation batch_size must be a positive integer.")
  }
  list(backend = backend, batch_size = if (!is.null(size)) as.integer(size),
       logging = logging, hook = execution$hook, declarations = declarations,
       research = research_declarations(execution$research),
    storage = validation_storage_options(execution$storage),
       budget = validation_budget_options(execution$budget))
}

# Validate optional elapsed-time and job-count dispatch limits independently
# of the scientific plan.
validation_budget_options <- function(budget) {
  if (is.null(budget)) {
    return(list())
  }
  check_model_arguments(budget, character(), "Validation dispatch budget")
  if (!all(names(budget) %in% c("jobs", "seconds"))) {
    stop("Validation budget supports jobs and seconds.")
  }
  for (limit in budget) {
    if (!performance_numeric(limit) || length(limit) != 1L || !is.finite(limit) || limit < 0) {
      stop("Validation budget limits must be finite nonnegative numbers.")
    }
  }
  if (!is.null(budget$jobs) &&
      (budget$jobs != floor(budget$jobs) || budget$jobs > .Machine$integer.max)) {
    stop("Validation job budget must be a nonnegative integer.")
  }
  budget
}

# Read elapsed process time for measuring attempt dispatch budgets.
validation_dispatch_clock <- function() proc.time()[["elapsed"]]

# Check the attempt-relative elapsed-time limit before submitting more work.
validation_deadline_reached <- function(attempt) {
  !is.null(attempt$budget$seconds) &&
    validation_dispatch_clock() - attempt$started >= attempt$budget$seconds
}

# Summarize one attempt's dispatch limit, termination reason and observed job
# counts for durable reading.
validation_attempt_summary <- function(attempt, status, reason = NULL, unstarted = character()) {
  list(status = status, reason = reason, budget = attempt$budget,
       policy = "dispatch_in_order_then_collect_outstanding",
       elapsed_seconds = validation_dispatch_clock() - attempt$started,
       started_at = attempt$started_at, finished_at = report_utc(Sys.time()),
       eligible_jobs = attempt$eligible, dispatched_jobs = attempt$dispatched,
       outstanding_jobs = if (isTRUE(attempt$drained)) 0L else NA_integer_,
       unstarted = unstarted)
}

# Wrap execution so failures and optional timing are returned with the
# individual job instead of failing its whole batch.
validation_job_result <- function(plan, context, model, split, detailed = FALSE) {
  if (detailed) {
    started <- proc.time()[["elapsed"]]
  }
  outcome <- tryCatch(list(job = validation_job(plan, context, model, split)),
    error = function(e) list(error = prediction_phase("failed", error = e)$error))
  if (detailed) {
    outcome$timing <- list(finished_at = Sys.time(), duration_s = proc.time()[["elapsed"]] - started)
  }
  outcome
}

# Validate the shape of one worker outcome and route it to acceptance or keyed
# failure accounting.
receive_validation_job <- function(collector, key, outcome, batch = NULL,
                                   process = collector$operations$parent) {
  if (!is.list(outcome) || (is.null(outcome$job) == is.null(outcome$error))) {
    note_validation_failure(collector, key, "invalid_return", "Missing or malformed validation job return.")
  } else if (!is.null(outcome$error)) {
    note_validation_failure(collector, key, "job_failure", outcome$error)
  } else {
    job <- outcome$job
    if (is.list(job) && is.list(job$instance) && !is.null(process)) {
      job$instance$process <- process
    }
    artifact_error <- outcome$artifact_error
    if (is.raw(outcome$artifacts) && is.list(job)) {
      artifacts <- tryCatch(validation_untransport(outcome$artifacts), error = identity)
      if (is.list(artifacts)) {
        job$artifacts <- artifacts
      } else {
        if (!inherits(artifacts, "error")) {
          artifacts <- "Malformed optional artifact return."
        }
        artifact_error <- prediction_phase("failed", error = artifacts)$error
      }
    }
    retry <- key %in% collector$retry
    status <- tryCatch(accept_validation_job(collector, job, expected = key), error = function(e) {
      if (inherits(e, "sperrorest_publication_error")) {
        stop(e)
      }
      note_validation_failure(collector, key, "invalid_return", e)
    })
    if (!is.null(artifact_error) && identical(status, "accepted")) {
      collector$artifact_errors[[key]] <- artifact_error
    }
    flush_validation_store(collector, force = retry && identical(status, "accepted"))
    observe_validation_job(collector, key, job, status, outcome$timing, batch, process)
    return(invisible(NULL))
  }
  flush_validation_store(collector)
  invisible(NULL)
}

# Associate a backend error with each outstanding scientific job in the failed
# transport batch.
fail_validation_batch <- function(collector, batch, stage, condition, ordinal = NULL) {
  # All jobs in this batch share the same source condition.
  for (key in batch$key) {
    note_validation_failure(collector, key, stage, condition, observe = FALSE)
  }
  flush_validation_store(collector)
  validation_event(collector$operations, "infrastructure_failure", batch = ordinal,
    jobs = nrow(batch), status = stage, condition_key = batch$key[1L])
}

# Submit a future using explicit worker and serialized plan inputs, avoiding
# accidental capture of the whole parent frame.
validation_submit_batch <- function(batch, payload, ordinal) {
  worker <- validation_worker_entry
  environment(worker) <- baseenv()
  future::future(worker(batch, payload), globals = list(worker = worker, batch = batch, payload = payload),
                 packages = payload$packages, seed = TRUE,
                 label = paste("sperrorest validation batch", ordinal))
}

# Schedule batches of model/split jobs using at most the specified number of
# workers. The parent receives completed futures, checks each returned job
# against its plan, and records accepted results or failures. Dispatch stops
# when the attempt budget is reached; workers do not publish checkpoints.
schedule_validation_futures <- function(collector, jobs, payload, workers, size,
                                        attempt = collector$dispatch) {
  batches <- split(seq_len(nrow(jobs)), (seq_len(nrow(jobs)) - 1L) %/% size)
  pending <- vector("list", workers)
  active <- integer(workers)
  next_batch <- 1L
  completed <- 0L
  report <- vector("list", length(batches))
  delay <- 0.01
  while (any(active > 0L) || next_batch <= length(batches)) {
    for (slot in which(active == 0L)) {
      if (next_batch > length(batches) || validation_deadline_reached(attempt)) {
        break
      }
      ordinal <- next_batch
      batch <- jobs[batches[[ordinal]], , drop = FALSE]
      started <- proc.time()[["elapsed"]]
      payload$known_processes <- ls(collector$operations$processes, all.names = TRUE)
      attempt$dispatched <- attempt$dispatched + nrow(batch)
      item <- tryCatch(validation_submit_batch(batch, payload, ordinal), error = identity)
      validation_event(collector$operations, "batch_dispatched", batch = ordinal,
        jobs = nrow(batch), status = if (inherits(item, "error")) "failed" else "submitted")
      report[[ordinal]] <- list(batch = ordinal, jobs = nrow(batch),
        submission_s = proc.time()[["elapsed"]] - started)
      next_batch <- next_batch + 1L
      if (inherits(item, "error")) {
        fail_validation_batch(collector, batch, "submission_failure", item, ordinal)
        completed <- completed + 1L
      } else {
        pending[[slot]] <- item
        active[slot] <- ordinal
      }
    }
    slots <- which(active > 0L)
    if (!length(slots)) {
      if (validation_deadline_reached(attempt)) {
        break
      }
      next
    }
    states <- lapply(pending[slots], function(item) tryCatch(future::resolved(item), error = identity))
    ready <- which(!vapply(states, identical, logical(1), FALSE))
    if (!length(ready)) {
      Sys.sleep(delay)
      delay <- min(0.2, delay * 1.5)
      next
    }
    delay <- 0.01
    for (i in ready) {
      slot <- slots[i]
      ordinal <- active[slot]
      batch <- jobs[batches[[ordinal]], , drop = FALSE]
      response <- states[[i]]
      if (!inherits(response, "error")) {
        response <- tryCatch(future::value(pending[[slot]]), error = identity)
      }
      started <- proc.time()[["elapsed"]]
      valid_batch <- is.list(response) && is.null(response$error) && is.list(response$results)
      log <- collector$operations
      validation_event(log, "batch_received", batch = ordinal,
        jobs = nrow(batch), status = if (valid_batch) "received" else "failed")
      if (inherits(response, "error")) {
        fail_validation_batch(collector, batch, "result_failure", response, ordinal)
      } else if (!is.list(response) || (is.null(response$error) && !valid_batch)) {
        fail_validation_batch(collector, batch, "invalid_return", "Malformed validation batch return.", ordinal)
      } else if (!is.null(response$error)) {
        if (is.list(response$error) && "sperrorest_resume_incompatible" %in% response$error$classes) {
          stop(response$error$message)
        }
        fail_validation_batch(collector, batch, "context_failure", response$error, ordinal)
      } else {
        if (!is.null(response$registration)) {
          register_validation_environment(log, response$registration)
        }
        worker <- response$worker
        process <- if (is.list(worker)) worker$process_id
        if (!prediction_label(process) || !exists(process, log$processes, inherits = FALSE)) {
          process <- NULL
        }
        if (is.list(worker)) {
          validation_event(log, "worker_context", batch = ordinal, process = process,
            status = if (isTRUE(worker$cache_reused)) "reused" else "initialized",
            received_at = Sys.time(), occurred_at = worker$context_at, duration_s = worker$initialization_s)
          report[[ordinal]]$worker <- worker
        }
        result_keys <- names(response$results)
        report[[ordinal]]$unexpected_returns <- setdiff(result_keys, batch$key)
        positions <- match(result_keys, batch$key)
        returns <- split(seq_along(positions), factor(positions, levels = seq_len(nrow(batch))))
        for (j in seq_len(nrow(batch))) {
          key <- batch$key[j]
          if (!length(returns[[j]])) {
            receive_validation_job(collector, key, NULL, ordinal, process)
          }
          for (row in returns[[j]]) {
            receive_validation_job(collector, key, response$results[[row]], ordinal, process)
          }
        }
      }
      report[[ordinal]]$collection_s <- proc.time()[["elapsed"]] - started
      report[[ordinal]]$completion_order <- completed + 1L
      pending[slot] <- list(NULL)
      active[slot] <- 0L
      completed <- completed + 1L
    }
  }
  report[seq_len(next_batch - 1L)]
}

# Prepare fresh or recovered parent state, coordinate scheduling and close the
# attempt with the appropriate publication and summary.
dispatch_validation <- function(plan, execution, keys = NULL, recovered = NULL) {
  collector <- if (is.null(recovered)) new_validation_collector(plan) else recovered$collector
  collector$plan <- plan
  research <- merge_research(recovered$operations$research, execution$research, FALSE)
  log <- new_validation_operations(plan$manifest, execution$logging, execution$hook)
  log$started_at <- report_utc(Sys.time())
  log$research <- research
  log$model_evidence <- lapply(plan$models, report_model_spec)
  collector$operations <- log
  attempt <- new.env(parent = emptyenv())
  attempt$budget <- execution$budget
  attempt$dispatched <- 0L
  attempt$started_at <- log$started_at
  collector$dispatch <- attempt
  if (is.null(recovered)) {
    on.exit(release_validation_writer(collector$store$lock), add = TRUE)
  } else {
    list2env(recovered$operations$environments, envir = log$environments)
    list2env(recovered$operations$processes, envir = log$processes)
  }
  monitor <- list(packages = unique(c("future", "parallel", plan$dependencies)),
    spatial = validation_spatial_packages(plan$context$design$registry),
    declarations = execution$declarations, detailed = execution$logging == "detailed")
  log$parent <- register_validation_environment(log,
    validation_environment(monitor$packages, monitor$spatial, monitor$declarations, "parent"))
  # Build terminal attempt coverage from the original job population and the
  # verified state already collected.
  terminal <- function(e, type) {
    coverage <- list(expected = nrow(collector$table), accepted = length(collector$completed),
      failures = length(collector$failures))
    validation_event(log, type, coverage = coverage, condition_class = class(e), notify = FALSE)
    e$validation_operations <- validation_operations_snapshot(log)
    e$validation_coverage <- coverage
    if (!is.null(attempt$started)) {
      status <- if (type == "run_interrupted") "interrupted" else "computationally_failed"
      attempt$drained <- NULL
      summary <- validation_attempt_summary(attempt, status)
      e$validation_attempt <- summary
      publish_validation_terminal(collector, summary, e)
    }
    stop(e)
  }
  tryCatch({
    if (!is.null(recovered)) {
      keys <- begin_resumed_validation(collector, execution$storage, recovered)
      monitor$resume_environment <- recovered$compatibility$environment
    } else if (!is.null(execution$storage)) {
      collector$store <- open_validation_store(collector, execution$storage)
    }
    validation_event(log, "run_initialized", expected_jobs = nrow(collector$table))
    dispatch_validation_jobs(collector, execution, monitor, keys)
  }, interrupt = function(e) terminal(e, "run_interrupted"),
     error = function(e) terminal(e, "run_failed"))
}

# Select pending jobs in stable order, enforce dispatch limits, and collect
# outstanding results after dispatch stops.
dispatch_validation_jobs <- function(collector, execution, monitor, keys) {
  plan <- collector$plan
  log <- collector$operations
  jobs <- collector$table
  if (length(keys)) {
    keys <- shift_keys(keys, "Dispatched validation jobs")
    index <- match(keys, jobs$key)
    if (anyNA(index)) {
      stop("Cannot dispatch a job outside the complete validation manifest.")
    }
    jobs <- jobs[index, , drop = FALSE]
  } else if (!is.null(keys)) {
    jobs <- jobs[integer(), , drop = FALSE]
  }
  attempt <- collector$dispatch
  attempt$eligible <- nrow(jobs)
  attempt$started <- validation_dispatch_clock()
  eligible <- jobs$key
  limit <- execution$budget$jobs
  if (!is.null(limit) && limit < nrow(jobs)) {
    jobs <- jobs[seq_len(limit), , drop = FALSE]
  }
  available <- if (execution$backend == "future") future::nbrOfWorkers() else 1L
  workers <- max(1L, min(nrow(jobs), available))
  backend <- if (workers > 1L) "future" else "sequential"
  started <- proc.time()[["elapsed"]]
  reports <- list()
  bytes <- 0
  preparation <- collection <- model_execution <- 0
  size <- 1L
  transport_failed <- FALSE
  if (nrow(jobs) == 0L) {
    # A fully published store needs no local or worker model context.
    preparation <- proc.time()[["elapsed"]] - started
  } else if (!validation_deadline_reached(attempt) && backend == "sequential") {
    context <- validation_local_context(plan, transported = FALSE)
    preparation <- proc.time()[["elapsed"]] - started
    validation_event(log, "context_initialized", duration_s = preparation, backend = backend)
    for (i in seq_len(nrow(jobs))) {
      if (validation_deadline_reached(attempt)) {
        break
      }
      attempt$dispatched <- attempt$dispatched + 1L
      dispatched <- proc.time()[["elapsed"]]
      outcome <- validation_job_result(plan, context, jobs$model[i], jobs$split[i], monitor$detailed)
      received <- proc.time()[["elapsed"]]
      model_execution <- model_execution + received - dispatched
      receive_validation_job(collector, jobs$key[i], outcome)
      collection <- collection + proc.time()[["elapsed"]] - received
    }
  } else if (!validation_deadline_reached(attempt)) {
    size <- execution$batch_size
    if (is.null(size)) {
      size <- max(1L, min(16L, ceiling(nrow(jobs) / (4 * workers))))
    }
    payload <- tryCatch(validation_worker_payload(plan, monitor), error = identity)
    preparation <- proc.time()[["elapsed"]] - started
    if (inherits(payload, "error")) {
      transport_failed <- TRUE
      fail_validation_batch(collector, jobs, "transport_preparation_failure", payload)
    } else {
      bytes <- length(payload$bytes)
      validation_event(log, "context_initialized", duration_s = preparation, backend = backend)
      reports <- schedule_validation_futures(collector, jobs, payload, workers, size)
      model_execution <- sum(vapply(reports, function(x) {
        if (is.null(x$worker$execution_s)) 0 else x$worker$execution_s
      }, numeric(1)))
      collection <- sum(vapply(reports, function(x) {
        if (is.null(x$collection_s)) 0 else x$collection_s
      }, numeric(1)))
    }
  }
  stopped <- attempt$dispatched < length(eligible)
  elapsed_stop <- !transport_failed && attempt$dispatched < nrow(jobs) &&
    validation_deadline_reached(attempt)
  budget_stop <- stopped && (elapsed_stop || attempt$dispatched == nrow(jobs))
  unstarted <- if (budget_stop) eligible[seq_along(eligible) > attempt$dispatched] else character()
  attempt$drained <- TRUE
  dispatched <- eligible[seq_len(attempt$dispatched)]
  infrastructure_failed <- any(vapply(dispatched, function(key) {
    !is.null(collector$failures[[key]])
  }, logical(1)))
  status <- if (budget_stop) "budget_stopped" else if (stopped || infrastructure_failed) {
    "computationally_failed"
  } else "complete"
  reason <- if (budget_stop) {
    if (elapsed_stop) "seconds" else "jobs"
  } else if (stopped || infrastructure_failed) "infrastructure"
  summary <- validation_attempt_summary(attempt, status, reason, unstarted)
  scheduling <- list(requested_backend = execution$backend, backend = backend,
    future_strategy = if (execution$backend == "future") class(future::plan())[1L],
    workers = workers, available_workers = available, batch_size = size,
    dispatched_jobs = attempt$dispatched, attempt = summary,
    plan_bytes = bytes, preparation_s = preparation, collection_s = collection,
    execution_s = model_execution, batches = reports)
  flush_validation_store(collector, force = TRUE)
  assembled <- proc.time()[["elapsed"]]
  run <- finish_validation_run(collector, scheduling)
  run$scheduling$assembly_s <- proc.time()[["elapsed"]] - assembled
  run$scheduling$elapsed_s <- proc.time()[["elapsed"]] - started
  run$scheduling$attempt$finished_at <- report_utc(Sys.time())
  run$attempt_id <- log$attempt_id
  terminal_type <- switch(status, budget_stopped = "run_budget_stopped",
    computationally_failed = "run_failed", "run_completed")
  validation_event(log, terminal_type, run_id = run$id, duration_s = run$scheduling$elapsed_s,
    coverage = list(expected = nrow(collector$table), accepted = length(collector$completed),
                    failures = length(collector$failures)))
  run$operations <- validation_operations_snapshot(log)
  run$storage <- finish_validation_store(collector, run)
  run
}
