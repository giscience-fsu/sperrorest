source("dev-notes/no2-application/common.R")
sys.source(file.path(twcv, "R", "models_simstudy.R"), envir = ref)
# The original helper sets a seed but leaves RNGkind unchanged. Pin the
# standalone reference RNG convention in both arms of this matched replay.
fit_rf <- ref$fit_rf_no2
ref$fit_rf_no2 <- function(...) {
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  fit_rf(...)
}
d <- prepared()
print(d$audit[setdiff(names(d$audit), "station_ids")])
saveRDS(d$audit, file.path(out, "data-audit.rds"))

# The paper files do not retain the realized random or spatial folds. Keep
# these newly seeded bridge folds fixed for both implementations.
designs <- strsplit(Sys.getenv("NO2_DESIGNS", "random,spatial"), ",", fixed = TRUE)[[1]]
stopifnot(length(designs) > 0L, all(designs %in% c("random", "spatial")))
target <- cache("target", list(hashes, app_hashes[["common.R"]], software), function() {
  attach_descriptors(deployment(d))
})
models <- original_models()
metrics <- c("rmse", "mse", "mae", "bias")
for (design_name in designs) {
  set.seed(seed)
  folds <- if (design_name == "random") ref$make_random_folds(nrow(d$sample), 10L) else {
    ref$make_spatial_folds(d$sample, 10L)
  }
  partitions <- lapply(sort(unique(folds)), function(fold) {
    list(train = which(folds != fold), test = which(folds == fold))
  })
  key <- list(hashes, app_hashes[c("common.R", "01-reference.R")], software, folds, seed)
  design <- cache(paste0("design-", design_name), key, function() {
    attach_descriptors(validation_design(d$sample, c("x", "y"), id = "id", crs = crs,
      partitions = partitions, predictors = vars, source_provenance = provenance))
  })
  reference <- cache(paste0("reference-", design_name), key, function() {
    result <- lapply(names(models), function(kind) {
      fixed_fit <- function(train_dat, model, ...) {
        if (model == "rf") ref$fit_rf_no2(train_dat, seed = seed) else ref$fit_ked_no2(train_dat)
      }
      ref$compute_cv_estimators(d$sample, d$grid, folds, model = kind, response = "z",
        fit_fun = fixed_fit, predict_fun = ref$predict_model,
        predictor_vars = vars, env_vars = vars,
        twcv_specs = ref$make_twcv_specs(vars, include_distance = TRUE, balance_by = .2,
          shrink_lambda = .2, name = "twcv"), iwcv_vars = vars, run_iwcv = TRUE)
    })
    setNames(result, names(models))
  })
  run <- cache(paste0("run-", design_name), key, function() run_validation(design, models, seed = seed))
  for (model in names(models)) {
    table <- prediction_table(run$predictions[[model]])$tasks
    expected <- reference[[model]]$losses
    idx <- match(table$obs_id, expected$id)
    stopifnot(!anyNA(idx), all(table$observed == expected$obs[idx]))
    max_delta <- max(abs(table$prediction - expected$pred[idx]))
    cat(design_name, model, "prediction max delta", max_delta, "\n")
    stopifnot(max_delta < 1e-8)
  }
  # Prescribed reference masses retain the original pooled loss estimand.
  # Confirm the reference raking result separately from modern calibration.
  weights <- cache(paste0("reference-weights-", design_name), key, function() {
    setNames(lapply(c("dwcv", "twcv", "iwcv"), function(method) {
      lapply(reference, function(result) {
        idx <- match(run$design$tasks$obs_id, result$losses$id)
        base <- setNames(result$weights[[method]]$weights[idx], run$design$tasks$task_id)
        weight_uniform(design, target, base_mass = base)
      })
    }), c("dwcv", "twcv", "iwcv"))
  })
  scores <- estimate_performance(run, metrics, weights)
  stopifnot(nrow(scores$estimates) == 32)
  tab <- scores$estimates[c("model", "solution", "metric", "estimate", "expected_mass", "retained_mass", "kish_ess")]
  tab$reference <- mapply(function(model, solution, metric) {
    unname(reference[[model]]$estimators[[solution]][[metric]])
  }, tab$model, tab$solution, tab$metric)
  # The paper reports observed minus predicted; sperrorest uses the opposite sign.
  tab$reference_aligned <- ifelse(tab$metric == "bias", -tab$reference, tab$reference)
  tab$delta <- tab$estimate - tab$reference_aligned
  stopifnot(max(abs(tab$delta)) < 1e-8)
  print(subset(tab, metric == "rmse"))
  utils::write.csv(tab, file.path(out, paste0("comparison-", design_name, ".csv")), row.names = FALSE)
  if (design_name == "random") {
    modern <- cache("modern-weights", key, function() {
      list(calibration = weight_calibration(design, target),
        density = weight_density_ratio(design, target, folds = 3L, seed = seed))
    })
    print(lapply(modern, function(w) list(status = w$status, fit = w$fit$status)))
    ok <- Filter(function(w) identical(w$status, "success"), modern)
    if (!is.null(ok$calibration)) {
      ok$calibration <- regularize_weights(ok$calibration, method = "shrinkage", lambda = .2)
    }
    start <- proc.time()[["elapsed"]]
    bal <- diagnose_shift(design, target, weights = ok)
    cat("diagnostic seconds", proc.time()[["elapsed"]] - start, "\n")
    saveRDS(bal$marginal, file.path(out, "random-shift.rds"))
    start <- proc.time()[["elapsed"]]
    modern_scores <- estimate_performance(run, c("rmse", "mae"), ok)
    cat("reassessment seconds", proc.time()[["elapsed"]] - start, "\n")
    utils::write.csv(modern_scores$estimates, file.path(out, "modern-weights.csv"), row.names = FALSE)
  }
}
