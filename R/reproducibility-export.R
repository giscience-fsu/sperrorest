# Research metadata and archives. Export compatible evidence for independent
# reassessment, with explicit data and artifact inclusion and content
# checksums.

#' Export retained validation evidence
#'
#' @inheritParams reproducibility_report
#' @param path A new directory in an existing writable parent directory.
#' @param include Optional character vector drawn from observations, design,
#'   native, artifacts, final_fit and deployment. Design requires observations.
#'   Native requires design. Final-fit and deployment objects are saved only
#'   with explicit inclusion and may contain private data or executable state.
#' @return Invisibly, the absolute path of the published archive.
#' @details Read evidence.rds using readRDS(). By default, its predictions
#'   field contains the named raw prediction collections. With a design,
#'   its run field contains a reduced run with a shared registry. The design
#'   retains support scenarios and omits downstream attachments. Select
#'   weights explicitly with weights. Without the design, some weight
#'   solutions require additional support compatibility evidence.
#'
#'   Even a compact export contains held-out responses and observation
#'   identifiers. Provenance, conditions, support scenarios and weights can
#'   also contain sensitive information. Review the export before sharing.
#'   Observations include attributes and any normalized spatial coordinates. Native
#'   objects and retained artifacts can contain more data and executable
#'   objects. Fitted artifacts are opt-in. The model specification and
#'   external resources are never collected automatically.
#'
#'   The README shows how to verify SHA-256 files and reassess predictions.
#'   Open archives from trusted producers. The complete staging directory
#'   is renamed into place on the same local filesystem.
#' @seealso [reproducibility_report()], [estimate_performance()]
#' @examples
#' d <- data.frame(x = 1:6, y = 0, z = 2 * (1:6))
#' v <- validation_design(d, c("x", "y"),
#'   partitions = list(list(train = 1:4, test = 5:6)))
#' run <- run_validation(v, model_spec(stats::lm, formula = z ~ x), seed = 41L)
#' score <- estimate_performance(run, "rmse")
#' reproducibility_report(run, assessment = score)
#' path <- export_validation(run, tempfile("validation-archive-"), assessment = score)
#' saved <- readRDS(file.path(path, "evidence.rds"))
#' estimate_performance(saved$predictions$model, "rmse")
#' @export
export_validation <- function(run, path, weights = list(), assessment = NULL,
                              include = character(), metadata = list(), replace_metadata = FALSE,
                              final_fit = NULL, deployment = NULL) {
  options <- c("observations", "design", "native", "artifacts", "final_fit", "deployment")
  if (!is.character(include) || anyNA(include) || anyDuplicated(include) ||
      !all(include %in% options) || ("design" %in% include && !"observations" %in% include) ||
      ("native" %in% include && !"design" %in% include)) {
    stop("Select unique export options. Design requires observations and native requires design.")
  }
  if (!prediction_label(path)) {
    stop("Supply an archive directory path.")
  }
  path <- path.expand(path)
  parent <- normalizePath(dirname(path), winslash = "/", mustWork = TRUE)
  path <- file.path(parent, basename(path))
  if (file.exists(path)) {
    stop("The archive path already exists.")
  }
  if (("final_fit" %in% include && is.null(final_fit)) ||
      ("deployment" %in% include && is.null(deployment))) {
    stop("Explicit final-fit or deployment artifact inclusion requires the corresponding object.")
  }
  verified <- collect_reproducibility_evidence(run, weights, assessment, metadata,
                                               replace_metadata, final_fit, deployment)
  run <- verified$run
  report <- verified$report
  report$scientific$evidence$exported_at <- report_utc(Sys.time())
  report$scientific$computation$archive_export <- list(state = "recorded",
    environment_reference = "computation.report_environment")
  # Remove retained classifier objects from a weight solution or nested set
  # while preserving the scientific weights.
  strip <- function(w) {
    if (inherits(w, "sperrorestweights")) {
      attr(w, "fitted_models") <- NULL
      return(w)
    }
    lapply(w, strip)
  }
  evidence <- list(version = 1L, run_id = run$id, snapshot_id = run$storage$snapshot_id,
    record_ids = lapply(report$collections, "[[", "records"),
    include = include, weights = lapply(weights, strip), assessment = assessment,
    implementation = report$implementation)
  if ("design" %in% include) {
    design <- run$design
    design[c("deployment", "descriptors", "weights", "diagnostics")] <- rep(list(list()), 4)
    if (!"native" %in% include) {
      design$registry$native <- NULL
    }
    run$design <- design
    run$artifacts <- NULL
    run$storage <- report$snapshot
    run$scheduling$unassembled_records <- NULL
    evidence$run <- run
  } else {
    evidence$predictions <- run$predictions
    evidence$manifest <- run$manifest
    evidence$operations <- run$operations
    evidence$snapshot <- report$snapshot
    evidence$design_provenance <- report$design
    if ("observations" %in% include) {
      evidence$observations <- run$design$registry[c("obs_id", "attributes", "xy", "crs")]
    }
  }

  stage <- tempfile(".validation-export-", tmpdir = parent)
  if (!dir.create(stage)) {
    stop("Could not create archive staging directory.")
  }
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  save_validation_archive_object(evidence, file.path(stage, "evidence.rds"))
  if ("artifacts" %in% include) {
    # Extract optional fitted weight models for separate archive retention
    # when requested.
    retained <- function(w) {
      if (inherits(w, "sperrorestweights")) attr(w, "fitted_models") else lapply(w, retained)
    }
    save_validation_archive_object(list(models = verified$run$artifacts,
      weighting = lapply(weights, retained)), file.path(stage, "artifacts.rds"))
  }
  if ("final_fit" %in% include) {
    save_validation_archive_object(final_fit, file.path(stage, "final-fit.rds"))
  }
  if ("deployment" %in% include) {
    save_validation_archive_object(deployment, file.path(stage, "deployment-predictions.rds"))
  }
  writeLines(enc2utf8(utils::capture.output(print(report))), file.path(stage, "report.txt"), useBytes = TRUE)
  write_scientific_report(report$scientific, file.path(stage, "report.md"), "markdown")
  write_scientific_report(report$scientific, file.path(stage, "report.json"), "json")
  named <- !is.null(assessment) && !inherits(assessment, "sperrorest_run_performance")
  for (name in names(verified$assessments)) {
    value <- verified$assessments[[name]]
    prefix <- if (named) paste0("assessment-", match(name, names(verified$assessments)), "-") else ""
    for (field in c("estimates", "components")) {
      if (!is.null(value[[field]])) {
        utils::write.csv(value[[field]], file.path(stage, paste0(prefix, field, ".csv")), row.names = FALSE)
      }
      if (!is.null(value$support_adjusted[[field]])) {
        utils::write.csv(value$support_adjusted[[field]],
          file.path(stage, paste0(prefix, "support-", field, ".csv")), row.names = FALSE)
      }
    }
  }
  writeLines(validation_archive_readme(report), file.path(stage, "README.txt"))
  files <- list.files(stage)
  checksums <- vapply(file.path(stage, files), function(file) {
    digest::digest(file, algo = "sha256", file = TRUE, serialize = FALSE)
  }, character(1))
  utils::write.csv(data.frame(file = files, sha256 = unname(checksums)),
    file.path(stage, "checksums.csv"), row.names = FALSE)
  publish_validation_file(stage, path)
  invisible(path)
}

# Serialize one archive object with compression and the package's transport
# handling for supported native objects.
save_validation_archive_object <- function(object, path) {
  withCallingHandlers({
    connection <- gzfile(path, "wb")
    tryCatch(validation_transport(object, connection), finally = close(connection))
  }, warning = function(w) stop(conditionMessage(w), call. = FALSE))
  invisible(NULL)
}

# Describe the archive contents, run identity and optional snapshot to help
# readers reassess predictions.
validation_archive_readme <- function(report) {
  c("sperrorest validation archive, version 1", "",
    paste("Run identity:", report$run_id),
    if (!is.null(report$snapshot)) paste("Verified publication snapshot:", report$snapshot$snapshot_id),
    if (report$incomplete) "Incomplete coverage. Available-case assessment may be affected by selection bias.",
    "", "UTF-8 report.md and report.json present the same projected scientific evidence.",
    "Review both declarations and underlying RDS/CSV files for sensitive information.",
    "Report redaction does not anonymize the archive.",
    "Evidence contains retained predictions and the explicitly selected data.",
    "Use a trusted archive. Compare SHA-256 checksums before deserializing:",
    "  checks <- read.csv('checksums.csv')",
    "  stopifnot(all(checks$file == basename(checks$file)), !anyDuplicated(checks$file))",
    "  sha <- function(f) digest::digest(f, 'sha256', file = TRUE, serialize = FALSE)",
    "  stopifnot(identical(unname(vapply(checks$file, sha, character(1))), checks$sha256))",
    "  saved <- readRDS('evidence.rds')",
    "Reuse saved$run when included, or select a model from saved$predictions.",
    "Pass the relevant weights and assessment settings to estimate_performance().",
    "Recorded settings are in saved$assessment. Custom metrics require original code.",
    "For optional artifacts with data.table references, use the transport reader:",
    "  con <- gzfile('artifacts.rds', 'rb')",
    "  artifacts <- tryCatch(sperrorest:::validation_untransport(con), finally = close(con))",
    "This archive supports reassessment. Refitting and workflow reproduction",
    "require independently retained implementations, resources and environments.")
}
