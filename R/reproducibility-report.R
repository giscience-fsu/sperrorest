# Research metadata and archives. Assemble a scientific report from a run,
# compatible assessments and available implementation and environment
# information.

#' Report reproducibility evidence for a validation run
#'
#' Summarize evidence for independent reassessment of retained predictions.
#' See [export_validation()] to archive the evidence and portable tables.
#'
#' @param run A validation run from [run_validation()], an importer, or
#'   [read_validation_run()]. Persistent snapshots are checked against the
#'   original publication prefix.
#' @param weights Optional named weight solutions in [estimate_performance()]
#'   format, including model-specific solutions.
#' @param assessment Optional result or named list of results from
#'   [estimate_performance()] on this run. Supply the original named weight
#'   solutions for all weighted estimates.
#' @param metadata Optional research declarations. Use `title`, `description`,
#'   `objectives`, `license` and `keywords`. Creator and analyst records can
#'   contain `name`, `affiliation`, `orcid` and `role`. Related-item records
#'   can contain `title`, `identifier`, `scheme`, `relationship` and `url`.
#'   Source records can contain `title`, `identifier`, `scheme`, `type`,
#'   `url`, `version` and `license`. Funding records can contain `funder`,
#'   `award`, `identifier` and `url`. Use a list of named lists for each
#'   record collection. The optional `prediction_problem` list can declare
#'   `response_unit`, `response_transform`, `target`, `domain`,
#'   `reference_support`, `target_support`, `eligibility` and `missing_data`.
#'   Use `design = list(label, rationale)` and `models` keyed by model entry
#'   for `label`, `method`, `preprocessing`, `feature_selection`, `tuning`
#'   or `inner_resampling`. A `metrics` list keyed by custom metric name can
#'   record the `label`, `definition`, `unit` and `implementation`.
#'   Declarations may also be supplied via
#'   `execution$research` to [run_validation()].
#' @param replace_metadata Authorize report-level replacement of conflicting
#'   top-level research declaration fields. The stored run is unchanged.
#' @param final_fit Optional model from [fit_model()] using a recorded
#'   validation procedure.
#' @param deployment Optional corresponding deployment prediction result.
#' @return An inspectable list with evidence, identities, coverage, and a
#'   concise print method with the declared sources, design summary, recorded
#'   execution and randomization, assessment estimates and coverage.
#'   The versioned `scientific` component drives portable output via
#'   [write_reproducibility_report()]. Existing R evidence fields remain accessible.
#'   Evidence identifies what the package checked,
#'   what was recorded or declared, and gaps in reproduction.
#' @details Reassessment uses retained predictions and assessment settings.
#'   Repeating model fitting also requires the original implementation,
#'   dependencies and resources. Reproducing the research workflow also
#'   requires external data acquisition, preparation and analysis. The
#'   report describes evidence for these different tasks.
#' @references
#' Schlögl, M., Waltersdorfer, L., Regner, P., Siposova, A., and Brenning, A.
#' (2026). Overcoming barriers to reproducibility in geoscientific data
#' analysis: Challenges and practical implementation strategies.
#' Environmental Modelling & Software, 200, 106962.
#' \doi{10.1016/j.envsoft.2026.106962}.
#' [Supplementary checklist](https://rexthor.gitlab.io/reproducibility-in-geosciences/checklist.html).
#' @export
reproducibility_report <- function(run, weights = list(), assessment = NULL,
                                   metadata = list(), replace_metadata = FALSE,
                                   final_fit = NULL, deployment = NULL) {
  collect_reproducibility_evidence(run, weights, assessment, metadata, replace_metadata,
                                   final_fit, deployment)$report
}

# Print a compact scientific summary from the structured reproducibility
# report.
#' @export
print.sperrorest_reproducibility <- function(x, ...) {
  if (!is.null(x$scientific)) {
    cat(scientific_console(x$scientific), sep = "\n")
    return(invisible(x))
  }
  cat("Reproducibility evidence |", x$origin, "\n")
  cat("Run:", x$run_id, "\n")
  if (!is.null(x$snapshot)) {
    cat("Snapshot:", x$snapshot$snapshot_id, "|", x$snapshot$status, "\n")
  }
  sources <- x$design$declared$data_sources
  if (length(sources)) {
    cat("Data sources (declared):\n")
    for (name in utils::head(names(sources), 4L)) {
      source <- sources[[name]]
      label <- if (is.null(source$title)) name else source$title
      cat("  ", label, paste(c(source$provider, source$version), collapse = " "), "\n")
    }
    if (length(sources) > 4L) {
      cat("  Additional sources are listed in the report.\n")
    }
  }
  if (!is.null(x$design_summary)) {
    cat("Validation design:", paste(x$design_summary, gsub("_", " ", names(x$design_summary)), collapse = ", "), "\n")
  }
  if (!is.null(x$rng$master_seed)) {
    cat("Randomization:", x$rng$kinds[1L], "with seed", x$rng$master_seed, "\n")
  }
  runtimes <- unique(vapply(x$environments, function(environment) {
    paste("R", environment$runtime$R, environment$runtime$platform)
  }, character(1)))
  if (length(runtimes)) {
    cat("Execution environment (recorded):", paste(runtimes, collapse = "; "), "\n")
  }
  for (model in names(x$models)) {
    info <- x$models[[model]]
    adapter <- info$configuration$adapter$name
    packages <- info$configuration$declared_package_versions
    if (!is.null(adapter)) {
      backend <- if (length(packages)) paste0(" + ", paste(names(packages), packages, collapse = ", "))
      cat("Model", paste0(model, ":"), paste0(adapter, backend), "\n")
    }
  }
  print(x$coverage, row.names = FALSE)
  if (!is.null(x$estimates)) {
    fields <- intersect(c("model", "solution", "metric", "estimate", "status"), names(x$estimates))
    print(utils::head(x$estimates[fields]), row.names = FALSE)
  }
  mass <- if (is.null(x$components)) x$estimates else x$components
  if (!is.null(mass) && all(c("expected_mass", "retained_mass") %in% names(mass))) {
    fields <- intersect(c("model", "solution", "metric", "group_key", "expected_mass",
      "retained_mass"), names(mass))
    print(utils::head(mass[fields]), row.names = FALSE)
  }
  evidence <- paste(names(x$status), x$status, sep = "=", collapse = ", ")
  cat(strwrap(paste("Evidence:", evidence), width = 78L), sep = "\n")
  if (x$incomplete) {
    cat("Incomplete coverage. Available-case results may be subject to selection bias.\n")
  }
  cat("Reassessment uses retained predictions. Refitting and workflow reproduction require external evidence.\n")
  invisible(x)
}

# Verify the run, associated weights, assessments and optional deployment
# objects before constructing a reusable report.
collect_reproducibility_evidence <- function(run, weights, assessment,
                                             metadata = list(), replace_metadata = FALSE,
                                             final_fit = NULL, deployment = NULL) {
  context <- validation_run_context(run)
  resume <- history <- NULL
  snapshot_verified <- !is.null(run$storage$path)
  if (snapshot_verified) {
    saved <- read_validation_store(run$storage$path, snapshot = run$storage$snapshot_id,
      include_evidence = TRUE)
    if (!identical(saved$run$predictions, run$predictions) || !identical(saved$run$id, run$id) ||
        !identical(saved$run$storage, run$storage)) {
      stop("Run does not match the verified publication snapshot.")
    }
    run <- saved$run
    context$design <- run$design
    resume <- saved$compatibility
    history <- saved$attempts
  }
  models <- names(run$predictions)
  if (!is.list(weights) || is.object(weights)) {
    stop("Supply named weight solutions.")
  }
  if (length(weights)) {
    shift_keys(names(weights), "Weight solution names")
  }
  for (weight in weights) {
    if (!inherits(weight, "sperrorestweights") &&
        (!is.list(weight) || is.object(weight) ||
          !all(shift_keys(names(weight), "Weight model entries") %in% models))) {
      stop("Weight solutions must refer to known model entries.")
    }
  }
  assessments <- if (is.null(assessment)) list() else if (inherits(assessment, "sperrorest_run_performance")) {
    list(primary = assessment)
  } else assessment
  check_model_arguments(assessments, character(), "Named assessments")
  for (value in assessments) {
    if (!inherits(value, "sperrorest_run_performance") || !identical(value$run_id, run$id) ||
        !identical(names(value$models), models)) {
      stop("Assessment does not match the validation run.")
    }
  }
  primary <- if (length(assessments)) assessments[[1L]]

  checks <- lapply(models, function(model) {
    predictions <- run$predictions[[model]]
    prepared <- performance_predictions(predictions, context)
    local_weights <- lapply(weights, function(w) if (inherits(w, "sperrorestweights")) w else w[[model]])
    solutions <- performance_assessment_masses(Filter(Negate(is.null), local_weights),
      predictions, prepared, prepared$tasks$task_id)
    details <- lapply(solutions[names(solutions) != "unweighted"], function(solution) {
      outcome <- weight_descriptor_compatibility(solution, predictions, prepared)
      if (any(outcome$status == "incompatible")) {
        stop("Weight solution is incompatible with the model's validation evidence.")
      }
      list(id = solution$id, input_id = solution$input_id,
        compatibility = outcome[c("split_id", "status", "reason")])
    })
    for (assessed in assessments) {
      value <- assessed$models[[model]]
      if (!is.null(value)) {
        verify_archived_assessment(value, predictions, prepared, solutions, context)
      }
    }
    summaries <- lapply(names(solutions), function(name) {
      report_weight_solution(local_weights[[name]], solutions[[name]], prepared$tasks$obs_id)
    })
    names(summaries) <- names(solutions)
    list(weights = details, assessment = primary$models[[model]]$provenance,
      support = primary$models[[model]]$support_adjusted$provenance,
      summaries = summaries)
  })
  names(checks) <- models
  for (value in assessments) {
    verify_archived_run_tables(value)
  }
  coverage <- do.call(rbind, lapply(models, function(model) {
    x <- run$predictions[[model]]$coverage
    data.frame(model = model, expected = nrow(x), recorded = sum(x$recorded),
      returned = sum(x$returned), primary_available = sum(x$available))
  }))
  imported <- identical(run$manifest$origin, "imported")
  sources <- run$design$provenance$declared$data_sources
  data_source_declarations(sources)
  original <- if (imported) lapply(run$manifest$models, function(x) x$declaration$environment)
  declared_original <- any(!vapply(original, is.null, logical(1)))
  status <- c(predictions = "verified", data_sources = if (length(sources)) "declared" else "missing",
    environments = if (length(run$operations$environments)) "recorded" else "missing",
    original_environment = if (imported) {
      if (declared_original) "declared" else "missing"
    } else if (length(run$operations$environments)) "recorded" else "missing",
    rng = if (imported) "not_applicable" else "recorded",
    implementation = if (length(resume)) "declared" else "unresolved",
    snapshot = if (snapshot_verified) "verified" else if (is.null(run$storage)) "not_applicable" else "recorded",
    assessment = if (is.null(assessment)) "not_applicable" else "verified")
  report <- structure(list(version = 1L, run_id = run$id, manifest_id = run$manifest$id,
    origin = if (imported) "imported" else "native execution",
    design = run$design$provenance, design_summary = c(
      observations = length(run$design$registry$obs_id), splits = nrow(run$design$splits),
      held_out_tasks = nrow(run$design$tasks)),
    models = run$manifest$models, status = status,
    rng = run$manifest$rng, implementation = resume, original_environment = original,
    environments = run$operations$environments, processes = run$operations$processes,
    attempt_id = run$attempt_id, attempt = run$scheduling$attempt,
    snapshot = run$storage[setdiff(names(run$storage), "path")],
    collections = lapply(run$predictions, function(x) list(id = x$identity,
      task_coverage_id = x$expected_coverage_id,
      records = vapply(x$records, function(record) record$record_id, character(1)))),
    coverage = coverage, incomplete = identical(run$storage$status, "partial") ||
      identical(run$scheduling$attempt$status, "budget_stopped") ||
      any(coverage$returned < coverage$expected),
    checks = checks, estimates = primary$estimates, components = primary$components,
    support_adjusted = primary$support_adjusted),
    class = "sperrorest_reproducibility")
  if (snapshot_verified && !is.null(report_utc(saved$checkpoint_at))) {
    report$snapshot$checkpoint_at <- report_utc(saved$checkpoint_at)
  }
  research <- merge_research(run$operations$research, metadata, replace_metadata)
  if (!all(names(research$models) %in% models)) {
    stop("Research model declarations must refer to validation model entries.")
  }
  report$scientific <- scientific_report_projection(report, run, weights, assessments, research,
                                                    history, final_fit, deployment)
  list(run = run, report = report, assessments = assessments)
}

# Check the retained assessment's prediction identity, population and weight
# inputs before reporting it as part of the archive.
verify_archived_assessment <- function(value, predictions, prepared, solutions, context) {
  source <- value$provenance
  if (!inherits(value, "sperrorestperformance") ||
      !identical(source$collection_id, predictions$identity) ||
      !identical(source$expected_coverage_id, predictions$expected_coverage_id) ||
      !identical(source$source, predictions$source)) {
    stop("Assessment uses a different prediction collection.")
  }
  expected_coverage <- prepared$tasks[names(value$coverage)]
  if (!identical(value$coverage, expected_coverage) ||
      !identical(value$selection$task_id, prepared$tasks$task_id)) {
    stop("Assessment coverage and selection do not match the retained tasks.")
  }
  id <- source$estimator_id
  source$estimator_id <- NULL
  assessed <- list(source, value$coverage, value$selection, value$metric_eligibility,
    value$reference_context, value[c("estimates", "components", "conditions")])
  if (!is.null(value$probabilistic_coverage)) {
    assessed$probabilistic_coverage <- value$probabilistic_coverage
  }
  if (!identical(id, design_fingerprint("performance-estimate", prediction_payload(assessed)))) {
    stop("Assessment fingerprint does not match the retained estimate.")
  }
  for (name in names(source$weights)) {
    solution <- solutions[[name]]
    masses <- value$masses[[name]]
    recorded <- source$weights[[name]]
    if (is.null(solution) || !identical(recorded, solution[names(recorded)]) ||
        !identical(masses, data.frame(task_id = prepared$tasks$task_id,
          base_mass = solution$base_mass, weight_eligible = solution$eligible, expected_mass = solution$mass))) {
      stop("Assessment requires the original named weight solutions and masses.")
    }
  }
  adjusted <- value$support_adjusted
  if (!is.null(adjusted)) {
    settings <- adjusted$provenance
    adjusted$provenance$estimator_id <- NULL
    scenario <- if (is.null(settings$scenario_name)) settings$scenario else settings$scenario_name
    support <- prepare_assessment_support(scenario, prepared, context)
    if (!identical(settings$raw_estimator_id, id) || !identical(settings$scenario_id, support$id) ||
        !identical(settings$scenario, support$scenario) || !identical(adjusted$eligibility, support$ledger) ||
        !identical(settings$estimator_id,
          design_fingerprint("support-adjusted-performance", prediction_payload(adjusted)))) {
      stop("Support assessment is inconsistent with its estimate or scenario.")
    }
  }
}

# Check that combined raw and support-adjusted tables match the corresponding
# per-model tables.
verify_archived_run_tables <- function(assessment) {
  adjusted <- assessment$support_adjusted
  good <- Filter(Negate(is.null), assessment$models)
  for (field in c("estimates", "components")) {
    # Reconstruct one run table by adding model names to the nonempty
    # per-model results.
    combine <- function(get) {
      rows <- lapply(names(good), function(model) {
        table <- get(good[[model]])[[field]]
        if (!is.null(table) && nrow(table)) {
          data.frame(model = model, table, row.names = NULL)
        }
      })
      do.call(rbind, rows)
    }
    if (!identical(assessment[[field]], combine(identity)) ||
        !identical(adjusted[[field]], combine(function(x) x$support_adjusted))) {
      stop("Assessment tables disagree with the model-level estimates.")
    }
  }
  if (!identical(assessment$comparison, validation_assessment_comparison(good)) ||
      (!is.null(adjusted) && !identical(adjusted$comparison,
        validation_assessment_comparison(good, adjusted = TRUE)))) {
    stop("Assessment comparison does not match the retained model results.")
  }
  if (!is.null(adjusted)) {
    ids <- lapply(good, function(x) x$support_adjusted$provenance$estimator_id)
    expected <- design_fingerprint("run-support-adjusted-performance",
      prediction_payload(list(version = 1L, assessment$run_id, ids)))
    if (!identical(adjusted$provenance$estimator_id, expected) ||
        !identical(adjusted$provenance$model_estimators, ids) ||
        !identical(adjusted$provenance$run_id, assessment$run_id)) {
      stop("Support assessment run identity does not match.")
    }
  }
}
