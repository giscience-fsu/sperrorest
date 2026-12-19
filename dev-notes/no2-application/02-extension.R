source("dev-notes/no2-application/common.R")
source(file.path(root, "metrics.R"))
d <- prepared()
target <- cache("target", list(hashes, app_hashes[["common.R"]], software), function() {
  attach_descriptors(deployment(d))
})
buffer <- cache("target-buffer", list(hashes, software, seed, app_hashes[["02-extension.R"]]), function() {
  target_buffered_loo_design(d$sample, target, c("x", "y"), id = "id",
    crs = crs, min_train = 450L, seed = seed, target_descriptor = "geography",
    predictors = vars, comparison_buffer_m = 10000)
})
print(buffer$diagnostics$buffered_loo$comparison)
utils::write.csv(buffer$diagnostics$buffered_loo$comparison,
  file.path(out, "target-buffer.csv"), row.names = FALSE)

# Keep the random bridge folds so the case-study weights can be reused.
set.seed(seed)
folds <- ref$make_random_folds(nrow(d$sample), 10L)
partitions <- lapply(sort(unique(folds)), function(fold) {
  list(train = which(folds != fold), test = which(folds == fold))
})
key <- list(hashes, app_hashes[c("common.R", "01-reference.R")], software, folds, seed)
design <- cache("design-random", key, function() {
  attach_descriptors(validation_design(d$sample, c("x", "y"), id = "id", crs = crs,
    partitions = partitions, predictors = vars, source_provenance = provenance))
})
modern <- cache("modern-weights", key, function() {
  list(calibration = weight_calibration(design, target),
    density = weight_density_ratio(design, target, folds = 3L, seed = seed))
})
print(lapply(modern, function(w) list(status = w$status, fit_status = w$fit$status)))
weights <- Filter(function(w) identical(w$status, "success"), modern)
if (!is.null(weights$calibration)) {
  weights$calibration <- regularize_weights(weights$calibration, method = "shrinkage", lambda = .2)
}
stopifnot(length(weights) > 0L)
trees <- as.integer(Sys.getenv("NO2_TREES", "250"))
workers <- as.integer(Sys.getenv("NO2_WORKERS", "2"))
stopifnot(!is.na(trees), trees >= 100L, !is.na(workers), workers >= 1L)

fit_qrf <- function(formula, data, trees) {
  ranger::ranger(formula, data = data, num.trees = trees, min.node.size = 5L,
    num.threads = 1L, quantreg = TRUE)
}
pred_qrf <- function(object, newdata, threshold) {
  empirical <- function(y) {
    c(mean(y), stats::quantile(y, c(.1, .5, .9), names = FALSE),
      mean(y > threshold))
  }
  p <- predict(object, data = newdata, type = "quantiles",
    what = empirical, num.threads = 1L)$predictions
  if (is.null(dim(p))) {
    p <- matrix(p, ncol = 5L, byrow = TRUE)
  }
  unit <- "ug/m^3"
  prediction_result(p[, 1L],
    auxiliary = data.frame(q10 = p[, 2L], q50 = p[, 3L], q90 = p[, 4L], p_exceed = p[, 5L]),
    metadata = list(response_scale = "original", primary_unit = unit,
      auxiliary = list(p_exceed = list(meaning = paste("Probability of z >", threshold, unit))),
      probabilistic = list(version = 1L, location = list(column = ".primary", parameter = "mean"),
        unit = unit, quantiles = data.frame(probability = c(.1, .5, .9),
          column = c("q10", "q50", "q90")),
        intervals = data.frame(coverage = .8, lower = "q10", upper = "q90", type = "central"))))
}
qrf <- model_spec(fit_qrf, formula = stats::reformulate(vars, "z"),
  model_args = list(trees = trees), pred_fun = pred_qrf, pred_args = list(threshold = threshold),
  predictors = vars, packages = "ranger",
  fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))))

id <- substr(digest::digest(list(hashes, software, app_hashes[c("common.R", "02-extension.R")],
  folds, seed, trees), algo = "sha256"), 1, 16)
store <- file.path(out, paste0("qrf-store-", id))
journal <- file.path(out, paste0("qrf-budget-", id, ".rds"))
settings <- list(path = store, jobs = 2L, implementation = app_hashes[["02-extension.R"]],
  resources = as.list(c(hashes, twcv_revision = twcv_revision)))
if (!dir.exists(store)) {
  start <- proc.time()[["elapsed"]]
  partial <- run_validation(design, list(qrf = qrf), seed = seed,
    execution = list(logging = "summary", storage = settings, budget = list(jobs = 2L)))
  stopifnot(identical(partial$storage$attempt$status, "budget_stopped"),
    partial$storage$attempt$dispatched_jobs == 2L)
  saveRDS(list(snapshot = partial$storage$snapshot_id, elapsed_s = proc.time()[["elapsed"]] - start),
    journal)
}
partial_info <- readRDS(journal)
latest <- read_validation_run(store)
if (latest$storage$attempt$status != "complete") {
  settings$resume <- TRUE
  resume <- function() {
    previous <- future::plan()
    on.exit(future::plan(previous), add = TRUE)
    if (workers > 1L) {
      future::plan(future::multisession, workers = workers)
    }
    start <- proc.time()[["elapsed"]]
    result <- run_validation(design, list(qrf = qrf), seed = seed,
      execution = list(backend = if (workers > 1L) "future" else "sequential",
        batch_size = 2L, logging = "summary", storage = settings))
    saveRDS(c(list(elapsed_s = proc.time()[["elapsed"]] - start),
      result$scheduling), file.path(out, paste0("qrf-resume-timings-", id, ".rds")))
    result
  }
  latest <- resume()
}
stopifnot(latest$storage$attempt$status == "complete",
  latest$storage$coverage$primary_available_mass == nrow(d$sample))
print(latest)
saveRDS(list(store = store, partial_snapshot = partial_info$snapshot,
  full_snapshot = latest$storage$snapshot_id, weights = weights, id = id,
  writer_pid = Sys.getpid(), partial_elapsed_s = partial_info$elapsed_s,
  store_bytes = sum(file.size(list.files(store, full.names = TRUE)))),
  file.path(out, "extension-state.rds"))
