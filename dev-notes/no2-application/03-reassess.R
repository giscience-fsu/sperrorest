# Launch separately from 02. This process loads scoring code and retained
# evidence only. It never sources fitting callbacks or opens the TWCV data.
if (!isNamespaceLoaded("sperrorest")) {
  pkgload::load_all(".", quiet = TRUE, helpers = FALSE)
}
root <- normalizePath("dev-notes/no2-application", mustWork = TRUE)
out <- Sys.getenv("NO2_OUTPUT", file.path(root, "output"))
source(file.path(root, "metrics.R"))
state <- readRDS(file.path(out, "extension-state.rds"))
stopifnot(Sys.getpid() != state$writer_pid)
timed_read <- function(id) {
  start <- proc.time()[["elapsed"]]
  run <- read_validation_run(state$store, snapshot = id)
  cat("Snapshot", id, "read seconds", proc.time()[["elapsed"]] - start, "\n")
  run
}
partial <- timed_read(state$partial_snapshot)
full <- timed_read(state$full_snapshot)
stopifnot(partial$storage$coverage$primary_available_mass < full$storage$coverage$primary_available_mass,
  identical(full$storage$snapshot_id, state$full_snapshot))
partial_score <- estimate_performance(partial, qrf_metrics, state$weights, missing = "available")
stopifnot(any(partial_score$estimates$retained_mass < partial_score$estimates$expected_mass))
utils::write.csv(partial_score$estimates, file.path(out, "qrf-partial-scores.csv"), row.names = FALSE)
start <- proc.time()[["elapsed"]]
score <- estimate_performance(full, qrf_metrics, state$weights)
cat("Reassessment seconds", proc.time()[["elapsed"]] - start, "\n")
print(score$estimates[c("solution", "metric", "estimate", "expected_mass", "retained_mass")])
task <- prediction_table(full$predictions$qrf)
binary <- task$tasks$observed > threshold
brier <- mean((binary - task$auxiliary$p_exceed)^2)
stopifnot(isTRUE(all.equal(brier, subset(score$estimates,
  solution == "unweighted" & metric == "exceedance_brier")$estimate, tolerance = 1e-12)))

report <- reproducibility_report(full, state$weights, score)
print(report)
archive <- file.path(out, paste0("qrf-archive-", state$id))
if (!dir.exists(archive)) {
  export_validation(full, archive, state$weights, score, include = c("design", "observations"))
}
files <- read.csv(file.path(archive, "checksums.csv"))
actual <- vapply(file.path(archive, files$file), function(file) {
  digest::digest(file, "sha256", file = TRUE, serialize = FALSE)
}, character(1))
stopifnot(identical(unname(actual), files$sha256))
saved <- readRDS(file.path(archive, "evidence.rds"))
stopifnot(identical(saved$snapshot_id, state$full_snapshot), identical(saved$run_id, full$id),
  identical(saved$record_ids, lapply(report$collections, "[[", "records")),
  is.null(saved$run$artifacts),
  identical(estimate_performance(saved$run, qrf_metrics, saved$weights), score))
cat("Verified archive", archive, "\n")
utils::write.csv(score$estimates, file.path(out, "qrf-scores.csv"), row.names = FALSE)
