# Persistent execution. Read a verified partial or complete validation run
# from disk, including historical snapshot and coverage information.

#' Read a persistent validation run
#'
#' Open a verified publication prefix from a persistent validation store.
#' The store is read-only for this operation. An independent session can
#' use it while the writer continues. The returned run retains the full
#' intended assessment population and works with [estimate_performance()].
#'
#' @param path Directory created by [run_validation()] with persistent storage.
#' @param snapshot Optional complete SHA-256 snapshot ID from
#'   \code{run$storage$snapshot_id}. By default, select the latest published
#'   checkpoint visible in one directory listing.
#'
#' @details Use a store from a trusted source on a filesystem that supports
#'   the publication protocol documented in [run_validation()]. Each read
#'   verifies the stored bytes and scientific correspondence through the
#'   selected checkpoint. Incomplete temporary files are ignored. Checksums
#'   do not authenticate the producer. Keep the requested prefix intact to
#'   reproduce an earlier snapshot, including any historical reviews,
#'   quarantines, or retries. Later publications do not enter that read.
#'
#'   Inspect \code{run$storage$jobs} for one row per intended model and split,
#'   with its published state, record ID (if present), and inclusion in the
#'   assessment collection. \code{unstarted} refers to the current attempt
#'   where a closed budget records skipped dispatch. An open prefix cannot
#'   establish whether an unpublished job is outstanding or unstarted, or
#'   whether the writer is alive. \code{run$storage$attempt} records the
#'   durable attempt status. Auditable interruptions and errors can publish
#'   a terminal event. Abrupt termination can leave an open prefix.
#'
#'   \code{run$storage$coverage} gives expected, returned, and available
#'   primary prediction mass, counting each intended held-out occurrence
#'   once. Use [estimate_performance()] for retained mass under a particular
#'   metric, task selection and weighting solution, including auxiliary-only
#'   predictions. Strict assessment still requires all selected positive
#'   assessment mass to be usable. Available-case estimates from interim or budget-stopped runs may
#'   be biased because availability can depend on dispatch order, cost,
#'   difficulty or failure. Common-task comparisons do not remove this bias.
#'
#' @return A \code{sperrorestrun}. The scientific run ID (\code{run$id}),
#'   operational attempt ID (\code{run$attempt_id}), and publication prefix
#'   ID (\code{run$storage$snapshot_id}) have separate meanings.
#' @seealso [run_validation()], [estimate_performance()], [monitor_validation()]
#' @examples
#' d <- data.frame(x = 1:6, y = 0, z = (1:6)^2)
#' design <- validation_design(d, c("x", "y"), partitions = list(
#'   list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2)))
#' spec <- model_spec(stats::lm, formula = z ~ 1)
#' # Writer session. Choose a shared local path for two-session use.
#' path <- tempfile("validation-")
#' run_validation(design, spec, seed = 41, execution = list(
#'   budget = list(jobs = 1L), storage = list(path = path, jobs = 1L)))
#' # Reader session. Use the same path, even if the writer is still running.
#' snapshot <- read_validation_run(path)
#' print(snapshot)
#' estimate_performance(snapshot, "mae")
#' @export
read_validation_run <- function(path, snapshot = NULL) {
  if (!prediction_label(path)) {
    stop("Supply one validation store directory.")
  }
  read_validation_store(path.expand(path), snapshot = snapshot)
}

# Check durable terminal-attempt metadata against the statuses and counters
# supported by the reader.
validate_snapshot_attempt <- function(attempt, table, abnormal) {
  if (is.null(attempt) && !abnormal) {
    return(invisible(NULL)) # Older store footers precede attempt summaries.
  }
  statuses <- if (abnormal) c("interrupted", "computationally_failed") else {
    c("complete", "budget_stopped", "computationally_failed")
  }
  # Check that a terminal counter or elapsed interval is a finite nonnegative
  # numerical scalar.
  nonnegative <- function(x) performance_numeric(x) && length(x) == 1L && is.finite(x) && x >= 0
  if (!is.list(attempt) || !prediction_label(attempt$status) || !attempt$status %in% statuses ||
      !identical(attempt$policy, "dispatch_in_order_then_collect_outstanding") ||
      !nonnegative(attempt$elapsed_seconds) ||
      !nonnegative(attempt$eligible_jobs) || attempt$eligible_jobs > nrow(table) ||
      attempt$eligible_jobs != floor(attempt$eligible_jobs) ||
      !nonnegative(attempt$dispatched_jobs) || attempt$dispatched_jobs > attempt$eligible_jobs ||
      attempt$dispatched_jobs != floor(attempt$dispatched_jobs) ||
      !is.character(attempt$unstarted) || anyDuplicated(attempt$unstarted) ||
      !all(attempt$unstarted %in% table$key)) {
    stop("Invalid validation checkpoint attempt status.")
  }
  budget <- validation_budget_options(attempt$budget)
  if ((!is.null(budget$jobs) && attempt$dispatched_jobs > budget$jobs) ||
      (attempt$status == "budget_stopped" &&
        (abnormal || !prediction_label(attempt$reason) || !attempt$reason %in% names(budget) ||
          length(attempt$unstarted) == 0L ||
          length(attempt$unstarted) != attempt$eligible_jobs - attempt$dispatched_jobs)) ||
      (attempt$status != "budget_stopped" && length(attempt$unstarted)) ||
      (attempt$status == "complete" && attempt$eligible_jobs != attempt$dispatched_jobs) ||
      !identical(attempt$outstanding_jobs, if (abnormal) NA_integer_ else 0L)) {
    stop("Validation checkpoint status contradicts its dispatch budget or coverage.")
  }
  invisible(NULL)
}

# Add read-only job coverage, checkpoint identity and terminal-attempt
# information to the published run.
validation_snapshot <- function(run, collector, path, checksum, sequence, attempt) {
  jobs <- collector$table
  jobs$state <- "unreturned"
  jobs$unstarted <- if (is.null(attempt$unstarted) || is.na(attempt$outstanding_jobs)) NA else {
    jobs$key %in% attempt$unstarted
  }
  jobs$record_id <- NA_character_
  jobs$failure_stage <- NA_character_
  jobs$included <- FALSE
  for (key in ls(collector$failures, all.names = TRUE)) {
    stage <- collector$failures[[key]]$stage
    if (is.null(stage)) {
      next
    }
    jobs$failure_stage[as.integer(key)] <- stage
    if (stage == "contradictory_return") {
      jobs$state[as.integer(key)] <- "quarantined"
    } else if (stage == "publication_review_pending") {
      jobs$state[as.integer(key)] <- "unresolved_review"
    }
  }
  for (key in ls(collector$completed, all.names = TRUE)) {
    row <- as.integer(key)
    record <- collector$completed[[key]]$record
    if (is.null(record)) {
      next
    }
    jobs$state[row] <- if (identical(record$phases$fit$status, "failed")) "fit_failed" else {
      switch(record$phases$test_prediction$status, success = "success", failed = "prediction_failed",
             "recorded")
    }
    jobs$record_id[row] <- record$record_id
    jobs$included[row] <- !is.null(run$predictions[[jobs$model[row]]]$records[[jobs$split[row]]])
  }
  coverage <- lapply(names(run$predictions), function(model) {
    coverage <- run$predictions[[model]]$coverage
    data.frame(model = model, expected_mass = nrow(coverage),
      returned_mass = sum(coverage$returned), primary_available_mass = sum(coverage$available))
  })
  list(path = path, snapshot_id = checksum, checkpoint = sequence,
       status = if (identical(attempt$status, "complete")) "complete" else "partial",
       attempt = attempt, jobs = jobs, coverage = do.call(rbind, coverage))
}
