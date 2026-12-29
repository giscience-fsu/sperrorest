# Research metadata and archives. Project run and research metadata into
# report sections that can be represented consistently across output formats.

# Normalize display text and mask recognizable locator paths and typical
# access tokens before export.
report_text <- function(text) {
  text <- enc2utf8(text)
  # Locator paths and typical access tokens deliberately lose their contents.
  # A human still needs to check scientific free text before publication.
  url <- grepl("^https?://", text, ignore.case = TRUE)
  secret <- grepl("(?i)(api[_ -]?key|access[_ -]?token|password|bearer)[ :=]+\\S|--[[:alpha:]][[:alnum:]-]*[ =]", text, perl = TRUE)
  without_scheme <- gsub("https?://", "https:", text, ignore.case = TRUE)
  path <- grepl("(?i)(file:|[a-z]:[/\\\\]|\\\\\\\\|(?:^|[[:space:]\"'=(])(?:~[/\\\\]|/[^/[:space:]]))", without_scheme, perl = TRUE)
  protected_url <- url & grepl("https?://[^/]*@|[?#]", text, ignore.case = TRUE)
  text[which(secret | path | protected_url)] <- "[redacted]"
  gsub("[[:cntrl:]]", " ", text)
}

# Represent scientific report values as portable lists and row records while
# preserving missing values and masking sensitive display text.
report_data <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), function(i) report_data(as.list(x[i, , drop = FALSE]))))
  }
  if (is.list(x) && !is.object(x)) {
    labels <- names(x)
    if (!is.null(labels)) {
      sensitive <- grepl("(?i)(^pid$|hostname|username|^path$|^paths$|command|token|password|^obs_id$|^task_id$|raw_response|^coordinates$|^environment_variables$)", labels, perl = TRUE)
      x <- x[!sensitive]
      names(x) <- make.unique(report_text(names(x)))
    }
    return(lapply(x, report_data))
  }
  if (is.factor(x) || is.character(x)) {
    return(unname(report_text(as.character(x))))
  }
  if (is.atomic(x) && !is.object(x) && (is.numeric(x) || is.logical(x))) {
    if (is.numeric(x)) {
      x[!is.finite(x)] <- NA_real_
    }
    if (is.null(names(x))) {
      return(x)
    }
    return(as.list(x))
  }
  NULL
}

# Assemble the structured study, methods, computation and results sections
# shared by all human-readable and JSON reports.
scientific_report_projection <- function(report, run, weights, assessments, research, history,
                                         final_fit, deployment) {
  design <- run$design
  registry <- design$registry
  fields <- list(title = NULL, description = NULL, objectives = NULL, creators = list(),
    analysts = list(), related = list(), sources = list(), funding = list(), keywords = character(), license = NULL)
  fields[names(report_fields(research, names(fields)))] <- report_fields(research, names(fields))
  source_fields <- c("title", "identifier", "provider", "version", "url", "license", "licence",
    "preprocessing", "checksum", "checksum_sha256", "sha256", "doi")
  sources <- lapply(design$provenance$declared$data_sources, report_fields, fields = source_fields)
  response <- run$manifest$source$response
  crs <- registry$crs
  # Reading a saved spatial run does not register sf's is.na and $ methods.
  # Without sf, leave the display fields unknown rather than inspecting the
  # underlying two-element list as a scalar.
  crs <- if (!is.null(crs) && requireNamespace("sf", quietly = TRUE) && !is.na(crs)) {
    list(epsg = crs$epsg, name = crs$Name)
  }
  validation <- report_validation_design(design, research$design)
  validation$coverage <- report$coverage
  validation$coverage$available_cases <- vapply(run$predictions, function(collection) {
    ids <- collection$expected_tasks$obs_id
    if (is.null(ids)) NA_integer_ else length(unique(ids[collection$coverage$available]))
  }, integer(1))
  validation$incomplete <- report$incomplete
  validation$response <- response
  models <- lapply(names(report$models), function(model) {
    original <- report$models[[model]]
    captured <- run$operations$model_evidence[[model]]
    list(model_entry = model, declaration = research$models[[model]],
         procedure_id = original$configuration$spec_id,
         backend = original$configuration$adapter$name,
         supplied_settings = captured, library_versions = as.list(original$versions),
         training = report_model_training(run$predictions[[model]], design, run$learner_inputs[[model]]))
  })
  names(models) <- names(report$models)
  backend <- run$scheduling$backend
  participants <- unique(unlist(lapply(run$attempts, function(entries) {
    lapply(entries, "[[", "process")
  }), use.names = FALSE))
  process_count <- length(intersect(participants, names(run$operations$processes)))
  environment <- lapply(report$environments, report_environment)
  if (identical(report$origin, "imported")) {
    original <- lapply(report$original_environment, function(x) {
      if (is.null(x)) list(state = "unknown") else list(state = "declared",
        details = report_fields(x, c("R", "platform", "OS", "packages", "software")))
    })
    imported <- unname(environment)
  } else {
    original <- if (length(environment)) unname(environment) else list(list(state = "unknown"))
    imported <- list(state = "not_applicable")
  }
  link <- report_final_link(report, final_fit, deployment)
  snapshot <- report$snapshot
  if (is.null(history) && !identical(report$origin, "imported")) {
    history <- list(report_attempt(run$operations, run$scheduling$attempt))
  }
  snapshot_fields <- report_fields(snapshot, c("snapshot_id", "sequence", "status", "checkpoint_at"))
  x <- list(schema_version = 1L, generated_at = report_utc(Sys.time()),
    study = c(list(state = if (length(research)) "declared" else "unknown"), fields),
    prediction_problem = list(response = response, declaration = research$prediction_problem,
      analysis_input = list(state = "verified", dataset_id = design$identity$dataset_id,
        distinct_cases = length(registry$obs_id), geometry = if (is.null(registry$xy)) "nonspatial" else "points",
        crs = crs, available_predictor_columns = setdiff(names(registry$attributes), response)),
      sources = list(state = if (length(sources)) "declared" else "unknown", declarations = sources),
      deployment = lapply(design$deployment, function(d) list(task_count = nrow(d$tasks)))),
    validation = validation, models = models, task_characterization = report_descriptors(design, weights),
    weighting = lapply(report$checks, "[[", "summaries"),
    assessments = lapply(assessments, report_assessment, design = design, unit = research$prediction_problem$response_unit,
                         metric_declarations = research$metrics),
    final_fit = if (is.null(link$fit)) list(state = "not_applicable") else link$fit,
    deployment_predictions = if (is.null(link$deployment)) list(state = "not_applicable") else link$deployment,
    computation = list(report_environment = report_environment(validation_environment("jsonlite", role = "report")$content),
      original = original, prediction_import = imported, backend = backend,
      future_strategy = run$scheduling$future_strategy,
      archive_export = list(state = "not_applicable"),
      configured_worker_capacity = run$scheduling$available_workers,
      scheduler_worker_limit = run$scheduling$workers,
      observed_participating_workers = if (process_count > 0) process_count,
      scheduling = report_fields(run$scheduling, c("batch_size", "dispatched_jobs", "elapsed_s")),
      attempts = history, rng = list(state = if (is.null(report$rng)) "not_applicable" else "recorded",
        settings = report_fields(report$rng, c("master_seed", "kinds", "source", "common_random_numbers")))),
    evidence = list(run_id = report$run_id, manifest_id = report$manifest_id, origin = report$origin,
      snapshot = if (is.null(snapshot)) list(state = "not_applicable") else
        c(list(state = report$status[["snapshot"]]), snapshot_fields),
      collections = report$collections, implementation_state = report$status[["implementation"]],
      implementation = report_fields(report$implementation, "implementation"),
      limitations = c("Retained predictions support reassessment under the documented assessment settings.",
        "Refitting and workflow reproduction require independently retained data, software and implementation evidence.",
        if (report$incomplete) "Incomplete coverage can introduce selection bias into available-case estimates.",
        if (identical(report$origin, "imported") && identical(report$status[["original_environment"]], "missing"))
          "The original execution environment was not supplied.",
        "Cross-validation estimates apply to the learning procedure under the validation design.",
        "Publication text and archives require a disclosure review.")))
  report_data(x)
}
