# Research metadata and archives. Format scientific reports for console,
# Markdown and JSON while retaining stable collection types.

#' Write a scientific reproducibility report
#'
#' @param report A report produced by [reproducibility_report()].
#' @param path A new file in an existing writable directory.
#' @param format Write UTF-8 Markdown or versioned scientific JSON.
#' @return Invisibly, the absolute path of the published file.
#' @details Both formats use the same portable report. Scientific values and
#'   recorded timestamps are retained when formatting it again. JSON retains
#'   finite double precision and uses null for missing or undefined numeric
#'   values. Accompanying states explain distinctions such as an undefined
#'   metric versus an unavailable source. Technical identities are available
#'   in the appendix and structured metadata.
#'   The portable projection excludes raw task and case identifiers, response
#'   values, coordinates, model objects and process details. It also removes
#'   private path and access-token patterns. Review declared text before
#'   publication. A validation archive may retain sensitive underlying evidence
#'   even when its report has been redacted.
#' @seealso [reproducibility_report()], [export_validation()]
#' @export
write_reproducibility_report <- function(report, path, format = c("markdown", "json")) {
  if (!inherits(report, "sperrorest_reproducibility") || is.null(report$scientific)) {
    stop("Supply a scientific report from reproducibility_report().")
  }
  format <- match.arg(format)
  if (!prediction_label(path)) {
    stop("Supply a report file path.")
  }
  path <- path.expand(path)
  parent <- normalizePath(dirname(path), winslash = "/", mustWork = TRUE)
  path <- file.path(parent, basename(path))
  if (file.exists(path)) {
    stop("The report path already exists.")
  }
  stage <- tempfile(".writing-report-", tmpdir = parent)
  on.exit(unlink(stage))
  write_scientific_report(report_data(report$scientific), stage, format)
  publish_validation_file(stage, path)
  invisible(path)
}

# Validate the version and required sections before writing a human- or
# machine-readable report.
check_scientific_report <- function(x) {
  expected <- c("schema_version", "generated_at", "study", "prediction_problem",
    "validation", "models", "task_characterization", "weighting", "assessments",
    "final_fit", "deployment_predictions", "computation", "evidence")
  if (!identical(names(x), expected) || !isTRUE(x$schema_version == 1L) ||
      is.null(report_utc(x$generated_at)) || !prediction_label(x$evidence$run_id) ||
      !all(vapply(x[expected[3:length(expected)]], is.list, logical(1)))) {
    stop("Scientific report does not satisfy schema version 1.")
  }
  invisible(TRUE)
}

# JSON's unboxing applies to scalars only. Shape the documented collection
# fields on a publication copy, leaving the verified R report untouched.
report_json_collections <- function(x) {
  # Represent designated fields as JSON arrays even when they have only one
  # element.
  as_arrays <- function(item, fields) {
    for (field in fields) {
      item[field] <- list(as.list(unname(item[[field]])))
    }
    item
  }
  # Keep keyed collections as JSON objects, including the empty collection.
  as_map <- function(item) {
    if (length(item)) item else stats::setNames(list(), character())
  }
  x$study <- as_arrays(x$study, c("keywords", "creators", "analysts",
    "related", "sources", "funding"))
  x$prediction_problem$analysis_input <- as_arrays(x$prediction_problem$analysis_input,
    "available_predictor_columns")
  x$prediction_problem$sources$declarations <- as_map(x$prediction_problem$sources$declarations)
  x$prediction_problem$deployment <- as_map(x$prediction_problem$deployment)
  x$validation <- as_arrays(x$validation, "coverage")
  x$models <- as_map(lapply(x$models, function(model) {
    model$supplied_settings <- as_arrays(model$supplied_settings, "predictors")
    model$training <- as_arrays(model$training, c("supplied_predictors", "realized"))
    model$training$realized <- lapply(model$training$realized, as_arrays, "features")
    model
  }))
  x$task_characterization$attached <- as_map(lapply(x$task_characterization$attached,
    as_arrays, c("columns", "dependencies")))
  x$task_characterization$weighting_sources <- as_map(x$task_characterization$weighting_sources)
  x$weighting <- as_map(lapply(x$weighting, function(model) {
    as_map(lapply(model, function(solution) {
      if (length(solution$details)) {
        solution$details <- as_arrays(solution$details, c("columns", "column_definitions"))
        if (!is.null(solution$details$descriptor_selection)) {
          solution$details$descriptor_selection <- as_arrays(solution$details$descriptor_selection,
            c("candidates", "mandatory", "selected", "omitted"))
        }
      }
      solution
    }))
  }))
  x$assessments <- as_map(lapply(x$assessments, as_arrays,
    c("estimates", "components", "adjusted_estimates", "adjusted_components")))
  if (identical(x$final_fit$state, "verified")) {
    x$final_fit <- as_arrays(x$final_fit, "model_entries")
    x$final_fit$model <- as_arrays(x$final_fit$model, "predictors")
    x$final_fit$rng <- as_arrays(x$final_fit$rng, "kinds")
  }
  if (identical(x$deployment_predictions$state, "recorded")) {
    x$deployment_predictions$schema <- as_arrays(x$deployment_predictions$schema, c("class", "auxiliary"))
    x$deployment_predictions$semantics <- as_arrays(x$deployment_predictions$semantics, "class_levels")
    x$deployment_predictions$rng <- as_arrays(x$deployment_predictions$rng, "kinds")
  }
  x$computation <- as_arrays(x$computation, c("original", "attempts"))
  if (identical(x$evidence$origin, "imported")) {
    x$computation <- as_arrays(x$computation, "prediction_import")
  }
  if (identical(x$computation$rng$state, "recorded")) {
    x$computation$rng$settings <- as_arrays(x$computation$rng$settings, "kinds")
  }
  x$evidence <- as_arrays(x$evidence, "limitations")
  x
}

# Write a verified scientific report in the requested portable format from the
# same structured sections.
write_scientific_report <- function(x, file, format) {
  check_scientific_report(x)
  if (format == "json") {
    content <- jsonlite::toJSON(report_json_collections(x), auto_unbox = TRUE, digits = I(17L), na = "null",
      null = "null", pretty = TRUE)
    if (!jsonlite::validate(content)) {
      stop("Could not serialize the scientific report as JSON.")
    }
  } else {
    content <- scientific_markdown(x)
  }
  writeLines(enc2utf8(as.character(content)), file, useBytes = TRUE)
}

# Format scalar or vector report fields concisely while allowing unknown
# values to be omitted.
report_display <- function(x) {
  if (!length(x) || all(is.na(x))) {
    return("")
  }
  if (is.numeric(x)) {
    return(paste(format(x, digits = 6L, trim = TRUE, decimal.mark = "."), collapse = ", "))
  }
  paste(x, collapse = ", ")
}

# Express available fractions as percentages using the common report
# formatting.
report_percentage <- function(x) {
  if (!length(x) || all(is.na(x))) {
    return(character())
  }
  paste0(report_display(100 * x), "%")
}

# Summarize the learner implementation and recorded library versions for a
# model.
report_backend <- function(model) {
  versions <- unlist(model$library_versions, use.names = TRUE)
  package <- if (length(versions)) paste(names(versions), versions)
  paste(c(model$backend, package), collapse = ", ")
}

# Assemble model-specific weighting and concentration summaries in display
# order.
scientific_weight_labels <- function(x, percent = FALSE) {
  rows <- list()
  for (model in names(x)) {
    for (name in names(x[[model]])) {
      item <- x[[model]][[name]]
      if (percent) {
        for (field in c("maximum_task_mass_share", "maximum_case_mass_share")) {
          item$concentration[[field]] <- report_percentage(item$concentration[[field]])
        }
      }
      rows[[length(rows) + 1L]] <- c(list(model = model, solution = name, method = item$method),
                                     item$concentration)
    }
  }
  rows
}

# Produce the compact progress, methodology and results summary used by the
# report print method.
scientific_console <- function(x) {
  design <- x$validation
  computation <- x$computation
  runs <- vapply(design$coverage, function(row) {
    sprintf("  %s  %d of %d primary predictions available", row$model,
      row$primary_available, row$expected)
  }, character(1))
  count <- if (is.null(design$bootstrap_replicates)) {
    paste(design$test_folds, ngettext(design$test_folds, "test fold", "test folds"))
  } else paste(design$bootstrap_replicates,
    ngettext(design$bootstrap_replicates, "bootstrap replicate", "bootstrap replicates"))
  a <- if (length(x$assessments)) x$assessments[[1L]]
  estimates <- utils::head(a$estimates, 5L)
  model_lines <- vapply(x$models, function(m) {
    training <- m$training
    counts <- training$supplied_training_size
    settings <- m$supplied_settings$settings
    label <- if (length(m$declaration$label)) m$declaration$label else m$model_entry
    details <- c(m$declaration$method, report_backend(m))
    details <- unique(details[nzchar(details)])
    paste0("  ", label, if (length(details)) paste0(" (", paste(details, collapse = "; "), ")"),
      if (length(counts)) paste0(". Supplied: ", counts$min,
        if (counts$min != counts$max) paste0("\u2013", counts$max), " training rows per fit"),
      if (length(settings)) paste0(". ", paste(paste(names(settings),
        vapply(settings, report_display, character(1)), sep = "="), collapse = ", ")))
  }, character(1))
  scores <- vapply(estimates, function(r) {
    value <- report_display(r$estimate)
    if (!nzchar(value)) {
      value <- r$status
    }
    parts <- c(r$model, r$solution, r$metric, value, report_display(r$unit),
      if (length(r$retained_mass)) sprintf("(mass %s of %s)",
        report_display(r$retained_mass), report_display(r$expected_mass)))
    paste0("  ", paste(parts[nzchar(parts)], collapse = " "))
  }, character(1))
  weighted <- Filter(function(w) w$method != "unweighted", scientific_weight_labels(x$weighting))
  concentration <- vapply(utils::head(weighted, 4L), function(w) {
    sprintf("  %s / %s  task ESS %s, case ESS %s", w$model, w$solution,
      report_display(w$task_kish_ess), report_display(w$case_kish_ess))
  }, character(1))
  version <- computation$report_environment$packages$sperrorest$version
  c(if (length(x$study$title)) x$study$title,
    paste("Reproducibility evidence for model validation | sperrorest", version),
    paste(c("Response", design$response,
      if (length(x$prediction_problem$declaration$response_unit))
        paste0("(", x$prediction_problem$declaration$response_unit, ")")), collapse = " "),
    paste("Design", design$label),
    if (length(design$declaration$label) && !identical(design$declaration$label, design$label))
      paste("Declared study design:", design$declaration$label),
    sprintf("%d %s, %s and %d planned tasks across %d cases",
      design$repetitions, ngettext(design$repetitions, "repetition", "repetitions"), count,
      design$planned_tasks, design$distinct_validation_cases),
    if (length(model_lines)) c("Learning procedures", model_lines),
    "Prediction coverage", runs,
    if (length(concentration)) c("Assessment weight concentration", concentration),
    if (length(scores)) c("Performance estimates", scores),
    if (length(a$estimates) > length(estimates) || length(x$assessments) > 1L)
      "Additional assessment results appear in the detailed report.",
    if (length(x$assessments)) {
      if (any(vapply(x$assessments, function(a) length(a$adjusted_estimates) > 0L, logical(1)))) {
        "Support-adjusted estimates appear in the detailed report."
      } else "Support adjustment was not applied."
    },
    if (identical(x$final_fit$state, "verified")) sprintf("Final fit  %d observations supplied for training.",
      x$final_fit$supplied_cases),
    if (identical(x$deployment_predictions$state, "recorded")) sprintf("Deployment  %d of %d predictions available.",
      x$deployment_predictions$available_rows, x$deployment_predictions$input_rows),
    if (isTRUE(design$incomplete)) "Incomplete coverage can introduce selection bias.",
    if (identical(x$evidence$origin, "imported")) "Imported predictions. See the report for the original execution evidence.",
    "Retained predictions support reassessment. Refitting and workflow reproduction require additional evidence.",
    "")
}

# Escape user-supplied values so their punctuation cannot break Markdown
# tables and links.
markdown_text <- function(x) {
  text <- report_display(x)
  replacements <- c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;", "|" = "&#124;",
                    "[" = "&#91;", "]" = "&#93;", "*" = "&#42;", "_" = "&#95;",
                    "\x60" = "&#96;", "\\" = "&#92;", "#" = "&#35;")
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  at <- match(chars, names(replacements))
  replace <- !is.na(at)
  chars[replace] <- unname(replacements[at[replace]])
  paste(chars, collapse = "")
}

# List the known report fields using readable labels, omitting unavailable
# fields.
markdown_fields <- function(fields, labels = names(fields)) {
  content <- vapply(fields, markdown_text, character(1))
  keep <- nzchar(content)
  if (any(keep)) {
    c(paste0("- **", labels[keep], "**  ", content[keep]), "")
  }
}

# Render a readable table using the populated fields and retaining the
# estimate column when appropriate.
markdown_table <- function(rows, columns) {
  if (!length(rows)) {
    return(character())
  }
  keep <- vapply(names(columns), function(key) identical(key, "estimate") ||
    any(vapply(rows, function(x) nzchar(report_display(x[[key]])), logical(1))), logical(1))
  columns <- columns[keep]
  if (!length(columns)) {
    return(character())
  }
  # Join escaped table cells using Markdown table delimiters.
  line <- function(value) paste("|", paste(value, collapse = " | "), "|")
  body <- vapply(rows, function(row) {
    line(vapply(names(columns), function(key) markdown_text(row[[key]]), character(1)))
  }, character(1))
  c(line(unname(columns)), line(rep("---", length(columns))), body, "")
}

# Render structured study, methods, results and computational sections as a
# standalone report.
scientific_markdown <- function(x) {
  study <- x$study
  problem <- x$prediction_problem
  v <- x$validation
  c <- x$computation
  title <- if (length(study$title)) markdown_text(study$title) else "Reproducibility report for model validation"
  person <- c(name = "Name", affiliation = "Affiliation", orcid = "ORCID", role = "Role")
  sources <- unname(problem$sources$declarations)
  r <- c(paste("#", title), "",
    if (length(study$description)) c(markdown_text(study$description), ""),
    markdown_fields(study[c("objectives", "keywords", "license")], c("Objectives", "Keywords", "Research-output licence")),
    if (length(study$creators)) c("## Creators", "", markdown_table(study$creators, person)),
    if (length(study$analysts)) c("### Analysts", "", markdown_table(study$analysts, person)),
    if (length(study$funding)) c("### Funding", "", markdown_table(study$funding,
      c(funder = "Funder", award = "Award", identifier = "Identifier", url = "URL"))),
    if (length(study$related)) c("### Related work", "", markdown_table(study$related,
      c(title = "Title", identifier = "Identifier", scheme = "Scheme", relationship = "Relationship", url = "URL"))),
    "## Data and prediction problem", "",
    markdown_fields(list(v$response, problem$analysis_input$distinct_cases,
      problem$analysis_input$geometry, problem$analysis_input$crs$epsg, problem$analysis_input$crs$name,
      problem$analysis_input$available_predictor_columns),
      c("Response", "Distinct input cases", "Geometry", "EPSG", "CRS name", "Available input columns")),
    markdown_fields(problem$declaration, gsub("_", " ", names(problem$declaration), fixed = TRUE)),
    if (length(sources) || length(study$sources)) c("### Declared source resources", "",
      markdown_table(c(sources, study$sources), c(title = "Source", identifier = "Identifier",
        provider = "Provider", version = "Version", url = "Access", preprocessing = "Preparation",
        license = "Licence", licence = "Licence (source)", sha256 = "Source SHA-256",
        checksum = "Source checksum", checksum_sha256 = "Declared source SHA-256"))),
    "## Validation methodology", "",
    markdown_fields(list(v$label, v$declaration$label, v$declaration$rationale, v$repetitions,
      v$test_folds, v$bootstrap_replicates, v$planned_tasks, v$distinct_validation_cases),
      c("Recorded design", "Study design label", "Rationale", "Repetitions", "Test folds",
        "Bootstrap replicates", "Planned prediction tasks", "Distinct validation cases")),
    markdown_fields(v$settings, gsub("_", " ", names(v$settings), fixed = TRUE)),
    if (length(v$guard_radius_m)) markdown_fields(v$guard_radius_m[c("min","median","max")],
      c("Minimum guard radius (m)", "Median guard radius (m)", "Maximum guard radius (m)")),
    markdown_table(v$coverage, c(model = "Model", expected = "Planned", recorded = "Recorded",
      returned = "Returned", primary_available = "Primary predictions available",
      available_cases = "Cases with a primary prediction")))
  model_sections <- lapply(x$models, function(m) {
    t <- m$training
    d <- m$declaration
    details <- c(markdown_fields(list(d$method, report_backend(m), m$supplied_settings$formula,
        m$supplied_settings$predictors, t$supplied_predictors, d$preprocessing,
        d$feature_selection, d$tuning, d$inner_resampling, t$weighting,
        t$distinct_supplied_cases, t$supplied_training_size$min, t$supplied_training_size$median,
        t$supplied_training_size$max, t$distinct_training_sets, t$distinct_ordered_inputs),
        c("Method", "Backend", "Formula", "Declared predictors", "Columns supplied to the learner",
          "Preprocessing", "Feature selection", "Tuning", "Inner resampling", "Fitting weights",
          "Distinct cases supplied for training", "Minimum training occurrences per fit",
          "Median training occurrences per fit", "Maximum training occurrences per fit",
          "Distinct supplied training sets", "Distinct ordered training inputs")),
      markdown_fields(m$supplied_settings$settings),
      if (length(t$effective_training_size)) markdown_fields(list(t$effective_training_size$count,
        t$effective_training_size$median), c("Fits with explicitly recorded effective membership",
          "Median effective training occurrences for those fits")))
    if (length(details)) {
      c(paste("###", markdown_text(if (is.null(d$label)) m$model_entry else d$label)), "", details)
    }
  })
  if (any(lengths(model_sections) > 0L)) {
    r <- c(r, "## Prediction models", "", unlist(model_sections, use.names = FALSE))
  }
  r <- c(r, "## Prediction-task characterization and assessment weighting", "",
    "Weight concentration describes how assessment mass is distributed. Case-level Kish ESS sums task mass by case before calculating ESS. Both are concentration diagnostics.", "",
    markdown_table(scientific_weight_labels(x$weighting, percent = TRUE), c(model = "Model", solution = "Solution",
      method = "Method", eligible_tasks = "Eligible tasks", positive_tasks = "Positive tasks",
      eligible_cases = "Eligible cases", positive_cases = "Positive cases", task_kish_ess = "Task ESS",
      case_kish_ess = "Case ESS", maximum_task_mass_share = "Largest task share",
      maximum_case_mass_share = "Largest case share")))
  for (name in names(x$task_characterization$attached)) {
    d <- x$task_characterization$attached[[name]]
    r <- c(r, paste("### Available descriptors from", markdown_text(name)), "",
      markdown_table(d$columns, c(column = "Column", type = "Type", unit = "Unit",
        units = "Units", definition = "Definition", transformation = "Transformation")))
  }
  for (model in names(x$weighting)) {
    for (solution in names(x$weighting[[model]])) {
      d <- x$weighting[[model]][[solution]]$details
      if (length(d)) {
        r <- c(r, paste("###", markdown_text(model), "/", markdown_text(solution)), "",
          markdown_fields(list(d$columns, d$target_tasks, d$target_mass, d$unsupported_marginal_mass,
            d$balance_max_residual), c("Selected task descriptors", "Deployment tasks",
              "Eligible deployment mass", "Unsupported deployment mass from marginal calibration cells", "Maximum balance residual")),
          if (!is.null(d$descriptor_selection)) {
            selection <- d$descriptor_selection
            markdown_fields(list(selection$method, selection$candidates, selection$mandatory,
              selection$omitted, selection$max_descriptors, selection$reference_observations),
              c("Descriptor screening", "Candidate descriptors", "Mandatory descriptors",
                "Omitted descriptors", "Maximum descriptors", "Reference observations"))
          },
          markdown_fields(d$classifier), markdown_fields(d$estimator),
          markdown_fields(d$classifier_settings),
          if (length(d$selected_penalties)) markdown_fields(
            d$selected_penalties[c("min", "median", "max")],
            c("Minimum selected penalty", "Median selected penalty", "Maximum selected penalty")),
          markdown_fields(d$regularization[setdiff(names(d$regularization), names(d$estimator))]))
      }
    }
  }
  r <- c(r, "## Performance estimates and support adjustment", "")
  if (!length(x$assessments)) {
    r <- c(r, "Assessment results were not supplied with this report.", "")
  }
  columns <- c(model = "Model", solution = "Assessment", metric = "Metric", group_label = "Group",
    estimate = "Estimate", raw_estimate = "Raw comparator", status = "Status", unit = "Unit",
    expected_mass = "Expected mass", retained_mass = "Retained mass")
  for (name in names(x$assessments)) {
    a <- x$assessments[[name]]
    r <- c(r, paste("###", markdown_text(name)), "",
      markdown_fields(list(a$execution_environment$packages$sperrorest$version,
        a$execution_environment$runtime$R), c("Assessment package version", "Assessment R version")),
      markdown_table(a$estimates, columns),
      if (length(a$components)) c("#### Assessment components", "", markdown_table(a$components, columns)),
      if (length(a$adjusted_estimates)) c("#### Support-adjusted estimates", "",
        markdown_table(a$adjusted_estimates, columns)) else c("Support adjustment was not applied.", ""),
      if (length(a$adjusted_components)) c("#### Support-adjusted components", "",
        markdown_table(a$adjusted_components, columns)))
    for (model in names(a$models)) {
      m <- a$models[[model]]
      if (!identical(m$state, "verified")) {
        next
      }
      settings <- m$support$settings
      r <- c(r, markdown_fields(list(model, m$evaluation$aggregation, m$evaluation$missing,
        m$evaluation$event, if (length(m$evaluation$event)) m$evaluation$threshold,
        m$support$tier, settings$assumptions,
        settings$measurement_error_variance, settings$support_difference),
        c("Model evaluation", "Aggregation", "Missing-prediction rule", "Event label",
          "Probability threshold", "Support-adjustment tier", "Support assumptions",
          "Measurement-error variance", "Latent reference minus target-support variance")),
        markdown_table(unname(lapply(names(m$metrics), function(key) c(list(metric = key), m$metrics[[key]]))),
          c(metric = "Metric key", label = "Measure", definition = "Definition", unit = "Unit",
            implementation = "Implementation declaration")))
    }
    if (length(a$adjusted_estimates)) {
      r <- c(r, "Target-to-observed and target-to-latent-reference variance ratios use different denominators.", "",
        markdown_table(a$adjusted_components,
          c(model = "Model", solution = "Assessment", metric = "Metric",
            observation_variance = "Observed variance", assessment_variance = "Target variance",
            target_to_observed_variance_ratio = "Target / observed",
            target_to_latent_reference_variance_ratio = "Target / latent reference")))
    }
  }
  if (identical(x$final_fit$state, "verified")) {
    r <- c(r, "## Final fitting and deployment", "",
      markdown_fields(list(x$final_fit$model_entries, x$final_fit$supplied_cases,
        x$final_fit$effective_cases, x$deployment_predictions$input_rows,
        x$deployment_predictions$available_rows, x$deployment_predictions$semantics$response_scale),
        c("Linked model entries", "Observations supplied for training",
          "Observations with explicitly recorded effective membership",
          "Deployment rows", "Available deployment predictions", "Prediction response scale")))
  }
  r <- c(r, "## Computational environment and execution", "",
    markdown_fields(list(c$report_environment$packages$sperrorest$version, c$backend, c$future_strategy,
      c$configured_worker_capacity, c$observed_participating_workers,
      c$rng$settings$master_seed, c$rng$settings$kinds),
      c("sperrorest report version", "Validation backend", "Future strategy", "Configured worker capacity",
        "Observed participating processes", "Validation seed", "R random-number kinds")),
    markdown_table(c$attempts, c(started_at = "Started (UTC)", finished_at = "Ended (UTC)",
      status = "Attempt state", elapsed_seconds = "Dispatch elapsed (s)", dispatched_jobs = "Dispatched jobs")),
    "## Reproducibility evidence and limitations", "",
    paste("-", vapply(x$evidence$limitations, markdown_text, character(1))), "",
    "## Technical appendix", "",
    markdown_fields(list(x$generated_at, x$evidence$exported_at, x$evidence$run_id,
      x$evidence$manifest_id, problem$analysis_input$dataset_id, x$evidence$snapshot$snapshot_id),
      c("Report generated (UTC)", "Archive prepared (UTC)", "Validation run identifier",
        "Execution manifest identifier", "Processed analysis input identifier", "Publication snapshot identifier")))
  for (phase in c("original", "prediction_import")) {
    for (env in c[[phase]]) {
      if (is.list(env) && identical(env$state, "declared")) {
        r <- c(r, paste("###", gsub("_", " ", phase, fixed = TRUE), "environment (declared)"), "",
          markdown_fields(report_fields(env$details, c("R", "platform", "OS"))))
      }
      if (is.list(env) && length(env$runtime)) {
        r <- c(r, paste("###", gsub("_", " ", phase, fixed = TRUE), "environment"), "",
          markdown_fields(env$runtime[c("R", "platform", "architecture")]),
          markdown_table(lapply(names(env$packages), function(p) c(list(package = p), env$packages[[p]])),
            c(package = "Package", version = "Version", built = "Build", revision = "Source revision")))
      }
    }
  }
  r
}
