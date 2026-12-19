# Research metadata and archives. Normalize researcher-supplied declarations
# without treating an unverified declaration as recorded execution history.

# Publication declarations are operational evidence and never enter a run key.
research_declarations <- function(metadata) {
  if (is.null(metadata)) {
    return(list())
  }
  text_fields <- c("title", "description", "objectives", "license")
  records <- list(creators = c("name", "affiliation", "orcid", "role"),
    analysts = c("name", "affiliation", "orcid", "role"),
    related = c("title", "identifier", "scheme", "relationship", "url"),
    sources = c("title", "identifier", "scheme", "type", "url", "version", "license"),
    funding = c("funder", "award", "identifier", "url"))
  sections <- list(prediction_problem = c("response_unit", "response_transform", "target",
      "domain", "reference_support", "target_support", "eligibility", "missing_data"),
    design = c("label", "rationale"))
  check_model_arguments(metadata, character(), "Research metadata")
  if (!all(names(metadata) %in% c(text_fields, names(records), names(sections), "keywords", "models", "metrics"))) {
    stop("Unknown research metadata field.")
  }
  # Require the documented named text fields for one research metadata
  # declaration.
  check_fields <- function(fields, allowed, label) {
    check_model_arguments(fields, character(), label)
    if (!all(names(fields) %in% allowed) || !all(vapply(fields, prediction_label, logical(1)))) {
      stop(label, " must use the documented text fields.")
    }
    fields
  }
  if (!all(vapply(metadata[intersect(names(metadata), text_fields)], prediction_label, logical(1)))) {
    stop("Study title, description, objectives and licence must be nonempty text.")
  }
  if (!is.null(metadata$keywords)) {
    model_labels(metadata$keywords, "Research keywords")
  }
  for (field in intersect(names(metadata), names(records))) {
    collection <- metadata[[field]]
    if (!is.list(collection) || is.object(collection)) {
      stop("Research ", field, " must be a list of records.")
    }
    metadata[[field]] <- lapply(unname(collection), function(record) {
      record <- check_fields(record, records[[field]], paste("Research", field, "entry"))
      if (field %in% c("creators", "analysts") && is.null(record$name)) {
        stop("Creator and analyst entries require a name.")
      }
      if (!is.null(record$orcid) &&
          !grepl("^(https://orcid[.]org/)?[0-9]{4}(-[0-9]{4}){2}-[0-9]{3}[0-9X]$", record$orcid)) {
        stop("Supply ORCID identifiers in their standard form.")
      }
      record
    })
  }
  for (field in intersect(names(metadata), names(sections))) {
    metadata[[field]] <- check_fields(metadata[[field]], sections[[field]], paste("Research", field))
  }
  if (!is.null(metadata$models)) {
    check_model_arguments(metadata$models, character(), "Research model declarations")
    metadata$models <- lapply(metadata$models, check_fields,
      allowed = c("label", "method", "preprocessing", "feature_selection", "tuning", "inner_resampling"),
      label = "Research model declaration")
  }
  if (!is.null(metadata$metrics)) {
    check_model_arguments(metadata$metrics, character(), "Research metric declarations")
    metadata$metrics <- lapply(metadata$metrics, check_fields,
      allowed = c("label", "definition", "unit", "implementation"), label = "Research metric declaration")
  }
  metadata
}

# Combine execution-time and report-time declarations, rejecting unauthorized
# replacement of earlier fields.
merge_research <- function(earlier, later, replace) {
  if (!identical(replace, TRUE) && !identical(replace, FALSE)) {
    stop("replace_metadata must be TRUE or FALSE.")
  }
  result <- research_declarations(earlier)
  later <- research_declarations(later)
  for (field in names(later)) {
    if (!is.null(result[[field]]) && !identical(result[[field]], later[[field]]) && !replace) {
      stop("Conflicting research metadata for '", field,
           "'. Use replace_metadata = TRUE to correct the report declaration.")
    }
    result[field] <- later[field]
  }
  result
}

# Convert available timestamps to a portable UTC representation for the
# scientific report.
report_utc <- function(time) {
  if (inherits(time, "POSIXt") && length(time) == 1L && !is.na(time)) {
    return(format(time, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"))
  }
  if (prediction_label(time) &&
      grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}([.][0-9]+)?Z$", time)) {
    return(time)
  }
  NULL
}

# Select the available fields in the documented order without populating
# undeclared values.
report_fields <- function(x, fields) {
  x[intersect(fields, names(x))]
}

# Fixed controls with public scientific interpretations. Opaque configurations,
# runtime arguments and large per-occurrence vectors do not enter the projection.
report_numeric_settings <- function(x, fields = c("nfold", "repetition", "seed1", "seed", "min_train",
  "group_size", "n_groups", "group_seed", "resolution", "bins", "maxit", "tol", "tolerance",
  "folds", "lambda", "alpha", "cap", "target_ess", "min_ess", "num.trees", "num.threads",
  "nthread", "nthreads", "mtry", "min.node.size", "ntree", "maxdepth", "cp")) {
  x <- report_fields(x, fields)
  Filter(function(value) {
    length(value) == 1L && !is.object(value) &&
      (is.logical(value) || is.numeric(value))
  }, x)
}

# Return a plain character vector for report display when the supplied names
# are textual.
report_names <- function(x) {
  if (is.character(x)) unname(x)
}

# Describe the model formula and declared procedure in portable terms without
# printing arbitrary captured expressions.
report_model_spec <- function(spec) {
  # Only simple, data-facing formula syntax is portable. Calls containing
  # embedded strings or constants are available through independent study code.
  f <- spec$formula
  f <- if (!is.null(f)) paste(deparse(f, width.cutoff = 500L), collapse = " ")
  if (!is.null(f) && grepl("[\"'\\\\/]", f)) {
    f <- NULL
  }
  response <- spec$response
  list(formula = f, response = response, predictors = spec$predictors,
    preprocessing = if (!is.null(spec$prepare) || !is.null(spec$preprocess)) "declared callbacks",
    fit_weights = if (!is.null(spec$fit_weights) || !is.null(spec$model_args[["weights"]])) "declared",
    settings = report_numeric_settings(spec$model_args),
    declared = Filter(prediction_label, report_fields(spec$declared,
      c("method", "preprocessing", "feature_selection", "tuning", "inner_resampling", "implementation"))))
}

# Summarize completion and elapsed information from a durable terminal record
# or the available attempt events.
report_attempt <- function(operations, attempt, terminal = NULL) {
  if (!is.null(terminal)) {
    attempt <- terminal$attempt
  }
  events <- operations$events
  first_type <- match("run_initialized", vapply(events, function(x) x$type, character(1)))
  last_type <- which(vapply(events, function(x) {
    x$type %in% c("run_failed", "run_interrupted", "run_budget_stopped", "run_completed")
  }, logical(1)))
  first <- if (!is.na(first_type)) events[[first_type]]$occurred_at
  last <- if (length(last_type)) events[[utils::tail(last_type, 1L)]]$occurred_at
  started <- if (is.null(attempt$started_at)) operations$started_at else attempt$started_at
  list(started_at = report_utc(if (is.null(started)) first else started),
       finished_at = report_utc(if (is.null(attempt$finished_at)) last else attempt$finished_at),
       status = if (is.null(attempt$status)) "open" else attempt$status,
       reason = attempt$reason, elapsed_seconds = attempt$elapsed_seconds,
       dispatched_jobs = attempt$dispatched_jobs,
       budget = report_numeric_settings(attempt$budget, c("seconds", "jobs")))
}
