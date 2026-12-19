# Performance estimation. Estimate metrics from verified held-out predictions
# and optional assessment weights or support scenarios.

#' Estimate performance from retained prediction records
#'
#' @param predictions A [run_validation()], [import_predictions()] or
#'   [import_mlr3()], [import_caret()] or [import_tidymodels()] result, or a raw prediction-record
#'   collection. The legacy
#'   [sperrorest_legacy()] runner uses a
#'   separate result structure.
#' @param metrics Built-in metric names, optionally named, or a named list
#'   of built-in names and custom specifications. See Details.
#' @param weights Named list of successful [weight_uniform()],
#'   [weight_calibration()], [weight_density_ratio()] or [regularize_weights()]
#'   results with verified descriptor provenance for a planned or
#'   [realized_task_design()]. With a run, an alternative may also be a list
#'   named by model entry, so different models can use different solutions.
#'   An equal-occurrence comparison named `unweighted` is always included.
#' @param aggregation One of `"pooled"`, `"repetition"`, `"split"`,
#'   `"equal_repetition"`, `"equal_split"`, `"mass_repetition"` or
#'   `"mass_split"`.
#' @param missing `"strict"` makes a statistic undefined when positive
#'   selected assessment mass is lost. `"available"` conditions on the
#'   retained eligible mass and reports all excluded mass.
#' @param compatibility `"confirmed"` requires evidence that inputs used
#'   by the weighting descriptors agree with the available prediction
#'   tasks. `"assumed"` allows the declared cases of incomplete evidence
#'   described by [check_task_compatibility()]. Relevant known changes or
#'   unresolved contexts require compatible weights or additional evidence.
#'   This argument affects weighted assessments only.
#' @param event Explicit event label as a character string for binary metrics.
#'   May be omitted if declared on the structured [prediction_result()].
#'   For plain numeric predictions, supplying the event to a binary metric
#'   declares that the predictions are probabilities of that event.
#' @param threshold Numeric probability cutoff. Predictions at the cutoff
#'   are classified as events. Class-label predictions ignore the cutoff.
#' @param tasks Optional subset of expected held-out task IDs, for example
#'   a prespecified common set for comparing models. This selection is
#'   applied to all metrics and solutions, with its removed mass reported
#'   separately. Compare the returned eligibility masks as well when
#'   availability or metric eligibility may still differ.
#' @param support Optional assessment-support scenario list, or the name
#'   of a support scenario in the run's validation design. See Support adjustment.
#' @details
#' For each solution, task occurrence masses provide the assessment
#' distribution. Uniform relative multipliers keep nonuniform base masses,
#' while the unweighted comparison assigns one unit per occurrence. These are
#' assessment weights. The model was already fitted using its own procedure.
#' Target-weighted cross-validation motivates deployment-oriented assessment
#' (Brenning and Suesse, 2026). Predictive performance, task balance and
#' probability calibration describe different properties. The reported Kish
#' effective sample size measures concentration of retained weights. Assessment
#' uncertainty for repeated and spatially dependent predictions needs a
#' separate inferential procedure.
#'
#' The assessment response is the verified registry column carried by the
#' collection. Primary predictions must be on that recorded scale. A
#' transformed model may return back-transformed predictions declared on
#' the original scale. Older records with no scale declaration follow the
#' original-scale convention. Declared primary units and support must agree
#' across splits. Their agreement alone cannot verify compatibility with the
#' observations. The ordinary estimates use the recorded values and scale.
#'
#' Regression metrics are `bias` (prediction minus observation), `mae`,
#' `mse`, `rmse`, `r_squared`, `pearson` and `r2_cor` (squared Pearson).
#' Bias, MAE and MSE are
#' mass-weighted means. RMSE is the square root of MSE. Predictive R squared
#' is one minus MSE divided by weighted population variance of the observed
#' response and may be negative. Pearson is the weighted covariance
#' standardized by the weighted standard deviations. A required zero
#' variance makes the corresponding statistic undefined.
#'
#' Binary metrics are `brier`, `log_loss`, `auroc`, `misclassification`,
#' `sensitivity`, `specificity`, and `balanced_accuracy`. Brier score and
#' logarithmic loss take mass-weighted means of event squared error and
#' negative log probability of the observed class, respectively. A wrong
#' endpoint at positive mass gives infinite logarithmic loss. AUROC is the
#' probability that the score of a positive task exceeds the score of an
#' independently drawn negative task, with half credit for ties and masses
#' normalized within each class (Hanley and McNeil, 1982). These three
#' metrics require event probabilities. The remaining metrics also accept
#' class labels. Sensitivity and specificity use the event and non-event
#' masses, respectively. Mean sensitivity and specificity defines balanced
#' accuracy. AUROC and balanced accuracy require positive mass in both
#' classes. Brier score and logarithmic loss can use a single class.
#'
#' Pooled estimation computes the statistic on all selected eligible tasks.
#' Group-specific estimates use their own retained denominators. Equal group
#' averages assign one unit per positive expected-mass group. Mass-weighted
#' group averages weight these same groups by their retained assessment mass.
#' A group with positive expected mass and an undefined estimate makes
#' the average undefined. Pooled RMSE differs in general from mean group
#' RMSE. Pooled AUROC can compare scores from different fitted models.
#'
#' A custom specification has `evaluate(data, mass, args)` and a declared
#' `version` string, with optional `eligible(data, args)`, named `args`
#' list and `type` string. The data list contains keyed `tasks` (including
#' `observed` and `prediction`), a row-aligned `auxiliary` table when
#' available, split-keyed `prediction_metadata`, the event and threshold.
#' Eligibility receives available predictions and returns one nonmissing
#' logical per supplied row. The default admits every available row. The
#' evaluator sees only eligible rows with positive mass, aligned with the raw
#' `mass` vector. It returns a list with scalar numeric `estimate` and
#' `status` of `"ok"` (finite estimate), `"undefined"` (missing estimate)
#' or `"infinite_loss"` (positive infinity), plus an optional `message`.
#' Callback errors and warnings are recorded. The declared version identifies
#' the caller's implementation, and arbitrary callback code or external state
#' cannot be verified by the result fingerprint.
#' @section Probabilistic metrics:
#' Use [prediction_result()] to declare predictive semantics. Specify a
#' level-dependent metric with `list(metric = ..., probability = ...)`
#' in the named metric list. The supported names are `pinball`,
#' `quantile_coverage`, `interval_coverage`, `interval_width`, and
#' `interval_score`. The probability represents a quantile level or the
#' nominal coverage of the selected interval. Each list name uniquely
#' identifies one requested metric and level.
#'
#' Pinball loss at level tau is tau times underprediction by the quantile
#' and (1 - tau) times overprediction (Koenker and Bassett, 1978). Empirical
#' quantile coverage credits observations at or below the quantile. Ties
#' and discrete outcomes complicate comparison with nominal levels.
#' Interval coverage includes both endpoints. Mean width measures sharpness.
#' The standard interval score for a central interval uses width plus each
#' excursion beyond the bounds multiplied by two divided by one minus
#' nominal coverage (Gneiting and Raftery, 2007). An interval with only
#' nominal coverage can contribute to coverage and width.
#'
#' Select `gaussian_nll`, `gaussian_crps`,
#' `standardized_residual_mean` or `standardized_residual_second_moment`
#' by name. These require explicit Gaussian declarations with predictive
#' mean and standard deviation (or the square root of predictive variance).
#' The first two average negative log predictive density and the continuous
#' ranked probability score. The latter uses the Gaussian closed form
#' (Gneiting et al., 2005). Standardized residuals divide observation minus
#' predictive mean by predictive standard deviation. Their first and second
#' raw moments are descriptive. A zero scale is a point distribution for
#' CRPS, giving absolute error. It is ineligible for a continuous-density
#' score or standardized residuals. Representational overflow is reported
#' explicitly.
#'
#' Available-case probabilities, scores and residuals use the retained
#' eligible assessment mass. Auxiliary-only outputs can be used after a
#' successful prediction call even if the primary value is missing. Point
#' metrics retain their own eligibility. Crossing invalidates each
#' participating declared quantile on that task. Other quantiles can remain
#' usable. A reversed interval invalidates only that interval, for which
#' both bounds are needed. Gaussian scores require both parameters.
#' Probabilities match declarations exactly. Units and declared support must
#' agree across matching declarations.
#' Neither calibration nor compatible observation support follows simply
#' from declaring a distribution. Coverage describes calibration, and
#' width describes sharpness. Performance-estimate uncertainty and
#' change-of-support adjustments require separate methods.
#'
#' The additional `probabilistic_coverage` table list records per-task
#' availability, eligibility and reasons. Marginal coverage is reported
#' on the same eligible rows as the corresponding quantile or interval
#' metric. The auxiliary mass columns detail exclusions already counted
#' in the general mass ledger. With a custom metric, set
#' `availability = "returned"` and supply an explicit eligibility callback
#' to inspect auxiliary-only predictions.
#' @return An object of class `sperrorestperformance` with estimates, optional
#'   group components, keyed coverage, task eligibility and assessment masses,
#'   reference-context status, numerical conditions and provenance. The
#'   denominator column records the mass used in a single normalization.
#'   The event and non-event columns give class denominators for AUROC
#'   and balanced accuracy. A run returns a sperrorest_run_performance list
#'   with model-labelled summaries, each model's independent estimates or
#'   assessment condition, and a comparison of metric-eligible task keys
#'   and normalized assessment distributions. Incompatible weighting
#'   alternatives in a run appear as model-specific weight conditions.
#'   A direct assessment of one prediction collection rejects an
#'   incompatible alternative with an error.
#' @references
#' Brenning, A. and Suesse, T. (2026). Support-adjusted validation metrics
#' in environmental prediction: A minimal-information framework \[Preprint\].
#' SSRN. \doi{10.2139/ssrn.7477848}.
#' [Pinned companion implementation](https://github.com/alexanderbrenning/support-adjusted-validation/tree/a258d1ba1e13ff1823304466384e9001c1fda8a7).
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Brier, G. W. (1950). Verification of forecasts expressed in terms of
#' probability. Monthly Weather Review, 78(1), 1-3.
#' \doi{10.1175/1520-0493(1950)078<0001:VOFEIT>2.0.CO;2}
#'
#' Gneiting, T. and Raftery, A. E. (2007). Strictly proper scoring rules,
#' prediction, and estimation. Journal of the American Statistical Association,
#' 102(477), 359-378. \doi{10.1198/016214506000001437}
#'
#' Koenker, R. and Bassett, G., Jr. (1978). Regression quantiles.
#' Econometrica, 46(1), 33-50. \doi{10.2307/1913643}
#'
#' Gneiting, T., Raftery, A. E., Westveld, A. H., III and Goldman, T. (2005).
#' Calibrated probabilistic forecasting using ensemble model output
#' statistics and minimum CRPS estimation. Monthly Weather Review,
#' 133(5), 1098-1118. \doi{10.1175/MWR2904.1}
#'
#' Hanley, J. A. and McNeil, B. J. (1982). The meaning and use of the area under
#' a receiver operating characteristic (ROC) curve. Radiology, 143(1), 29-36.
#' \doi{10.1148/radiology.143.1.7063747}
#' @seealso [prediction_table()], [prediction_result()], [validation_design()], [diagnose_shift()],
#'   [weight_calibration()]
#' @examples
#' # Construct a tiny record fixture. The predictions below are supplied.
#' d <- data.frame(x = 1:4, y = 0, response = c(0, 0, 2, 4),
#'                 context_type = factor(c("near", "far", "near", "far")))
#' design <- validation_design(d, c("x", "y"), predictors = "context_type",
#'   partitions = list(list(list(train = 1:2, test = 3:4))))
#' collect <- function(output) {
#'   spec <- model_spec(function(data) output, response = "response",
#'     fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))),
#'     pred_fun = function(object, newdata) object)
#'   run_validation(design, spec, seed = 41L)
#' }
#' records <- collect(c(3, 2))
#' target <- deployment_task(d, d[1:2, ], coords = c("x", "y"), training = 1:2,
#'   predictors = "context_type", mass = c(1, 3))
#' describe <- function(object) {
#'   attach_task_descriptors(object, "size",
#'     characterize_tasks(object, descriptor_training_size))
#' }
#' weights <- weight_uniform(describe(design), describe(target),
#'   base_mass = setNames(c(1, 3), split_membership(design, roles = "test")$task_id))
#' assessment <- estimate_performance(records, c("bias", "mae", "rmse"),
#'   weights = list(base_mass = weights))
#' assessment$estimates[c("solution", "metric", "estimate", "denominator")]
#'
#' # Match the represented near/far task frequencies in the deployment target.
#' describe_context <- function(object) {
#'   attach_task_descriptors(object, "context",
#'     characterize_tasks(object, descriptor_predictors, list(columns = "context_type")))
#' }
#' target_weights <- weight_calibration(describe_context(design), describe_context(target))
#'
#' # Declare illustrative Gaussian forecasts with a predictive mean and scale.
#' gaussian <- prediction_result(c(3, 2), data.frame(sd = c(1, 2)),
#'   list(probabilistic = list(version = 1L, family = "gaussian",
#'     location = list(column = ".primary", parameter = "mean"),
#'     scale = list(column = "sd", parameter = "sd"))))
#' estimate_performance(collect(gaussian), c("rmse", "gaussian_nll", "gaussian_crps"),
#'   weights = list(target = target_weights))$estimates[c("solution", "metric", "estimate")]
#'
#' # A quantile model can supply quantiles and equal-tailed intervals.
#' # The narrow interval covers one observation and misses the other.
#' q <- prediction_result(c(3, 2), data.frame(median = c(2, 3),
#'     narrow_lo = c(1, 1), narrow_hi = c(3, 3), wide_lo = c(-8, -8),
#'     wide_hi = c(12, 12)),
#'   list(probabilistic = list(version = 1L,
#'     quantiles = data.frame(probability = .5, column = "median"),
#'     intervals = data.frame(coverage = c(.8, .9), type = "central",
#'       lower = c("narrow_lo", "wide_lo"), upper = c("narrow_hi", "wide_hi")))))
#' metrics <- list(median_loss = list(metric = "pinball", probability = .5),
#'   narrow = list(metric = "interval_score", probability = .8),
#'   wide = list(metric = "interval_score", probability = .9))
#' scores <- estimate_performance(collect(q), metrics, weights = list(target = target_weights))
#' scores$estimates[c("solution", "metric", "nominal_probability", "empirical_coverage", "estimate")]
#' @examples
#' # Score the same predictions under ordinary, weighted and support scenarios.
#' d <- data.frame(x = 1:6, y = 0, z = c(0, 2, 4, 6, 0, 2),
#'   forecast = c(1, 0, 6, 6, 1, 0), band = factor(rep(c("a", "b"), 3)))
#' v <- validation_design(d, c("x", "y"), assessment = "bootstrap",
#'   partitions = list(list(train = 5:6, test = 1:4)), predictors = "band")
#' target <- deployment_task(d, d[5:6, ], c("x", "y"), predictors = "band", mass = c(1, 3))
#' attach_band <- function(x) {
#'   attach_task_descriptors(x, "band", characterize_tasks(x, descriptor_predictors,
#'     list(columns = "band"), predictors = "band"))
#' }
#' w <- weight_calibration(attach_band(v), attach_band(target))
#' model <- model_spec(function(data) 0, response = "z", predictors = "forecast",
#'   pred_fun = function(object, newdata) newdata$forecast)
#' run <- run_validation(v, model, seed = 41)
#' s <- list(unit = "m", target = "assessment_support", assumptions = "conditional_moments",
#'   assessment_support = list(type = "grid_cell", width = 100),
#'   measurement_error_variance = .1, support_difference = .3)
#' scores <- estimate_performance(run, "rmse", weights = list(target = w), support = s)
#' scores$estimates[c("solution", "estimate")]
#' scores$support_adjusted$estimates[c("solution", "estimate")]
#' s$measurement_error_variance <- .2
#' revised <- estimate_performance(run, "rmse", weights = list(target = w), support = s)
#' revised$support_adjusted$estimates
#' @section Support adjustment:
#'   With `support`, `support_adjusted` contains estimates and components
#'   for MSE, RMSE, Pearson, squared Pearson and predictive R squared.
#'   The ordinary estimates and their identities remain available. The
#'   adjusted rows use the ordinary assessment population after additional
#'   support eligibility. Their `raw_estimate` uses that same restricted
#'   population. Inspect expected and retained mass, support missing and
#'   incompatible mass, the correction terms and the admissibility status.
#'   For a run, the adjusted comparison reports model-specific task sets
#'   and distributions. Group averages transform each component first.
#'
#'   Supply a response `unit`, `assumptions = "conditional_moments"`, and a
#'   `target` of `"latent_reference"` or `"assessment_support"`. Declare
#'   `measurement_error_variance` as a common scalar or in a `measurement`
#'   data frame keyed by `obs_id`. For `"assessment_support"`, declare the
#'   `assessment_support` description as a named list and supply a common
#'   `support_difference` or a `prediction` data frame with that column keyed
#'   by `task_id`. The latter quantity is latent reference variance minus
#'   latent assessment variance, including any relevant true microscale
#'   contribution and excluding measurement error. All variance inputs are
#'   in squared response units. Unavailable keyed entries exclude positive
#'   assessment mass under the selected missingness policy. Geometry,
#'   covariance parameterization and provenance can be recorded in the
#'   scenario. Known prediction-unit or block-support conflicts are reported.
#'   Support-dependent weights must match the selected scenario.
#'
#'   The declaration assumes zero conditional mean measurement error and
#'   orthogonality to predictions and both latent quantities under the
#'   selected masses and within the relevant weighting and support contexts.
#'   For block adjustment the reference-minus-block discrepancy must also
#'   be conditionally mean zero and uncorrelated with the block prediction.
#'   RMSE takes the square root after subtracting the mass-weighted error
#'   variance and support variance difference from MSE. Pearson, squared
#'   Pearson and predictive R squared require a common support difference
#'   within each retained component and use the pooled observed response
#'   variance, including between-context variation. For externally supplied
#'   pooled moments and contrasts see [support_adjust_performance()].
#'
#' @section Incomplete validation runs:
#'   For a run stopped by a dispatch budget or an incomplete persistent
#'   snapshot, available-case assessment warns about potential selection
#'   bias. Availability can depend on dispatch order, cost, prediction
#'   difficulty or failure. Expected mass is preserved. See [read_validation_run()].
#' @export
estimate_performance <- function(predictions, metrics, weights = list(),
                                 aggregation = "pooled", missing = c("strict", "available"),
                                 compatibility = c("confirmed", "assumed"),
                                 event = NULL, threshold = 0.5, tasks = NULL, support = NULL) {
  aggregation <- match.arg(aggregation, c("pooled", "repetition", "split", "equal_repetition",
                                         "equal_split", "mass_repetition", "mass_split"))
  missing <- match.arg(missing)
  compatibility <- match.arg(compatibility)
  if (!is.null(event) && (!is.character(event) || length(event) != 1L ||
      is.na(event) || !nzchar(event))) {
    stop("Supply the binary event label as one nonempty character string.")
  }
  if (!performance_numeric(threshold) || length(threshold) != 1L ||
      !is.finite(threshold) || threshold < 0 || threshold > 1) {
    stop("Supply a finite probability threshold in [0, 1].")
  }
  if (inherits(predictions, "sperrorestrun")) {
    return(estimate_validation_run(predictions, metrics, weights, aggregation,
                                   missing, compatibility, event, threshold, tasks, support))
  }
  estimate_prediction_collection(predictions, metrics, weights, aggregation, missing,
                                  compatibility, event, threshold, tasks, support = support)
}

# Verify one model's expected prediction population, align assessment masses
# and use metric-specific eligibility to compute grouped or pooled estimates.
estimate_prediction_collection <- function(predictions, metrics, weights, aggregation, missing,
                                           compatibility, event, threshold, tasks, capture = FALSE,
                                           context = NULL, support = NULL) {
  specs <- performance_metric_specs(metrics)
  prepared <- performance_predictions(predictions, context)
  data <- prepared$tasks
  keys <- data$task_id
  if (!is.null(tasks) && (!is.character(tasks) || anyNA(tasks) || anyDuplicated(tasks) ||
      !all(tasks %in% keys))) {
    stop("Comparison tasks must be unique expected held-out task IDs.")
  }
  selection <- if (is.null(tasks)) rep(TRUE, nrow(data)) else keys %in% tasks
  solutions <- performance_assessment_masses(weights, predictions, prepared, keys, capture)
  failed <- vapply(solutions, inherits, logical(1), "error")
  conditions <- lapply(solutions[failed], conditionMessage)
  solutions <- solutions[!failed]
  contexts <- performance_contexts(predictions$records, prepared$splits)

  binary_specs <- Filter(function(x) x$family == "binary", specs)
  binary <- NULL
  if (length(binary_specs)) {
    binary <- performance_binary(data, prepared$schema, event, threshold,
                                 vapply(binary_specs, `[[`, character(1), "builtin"))
    event <- binary$event
  }
  probabilistic <- vapply(specs, function(spec) spec$family == "probabilistic", logical(1))
  batches <- if (any(probabilistic)) {
    quantiles <- any(vapply(specs[probabilistic], function(spec) spec$component == "quantile", logical(1)))
    probabilistic_batches(prepared, quantiles)
  }
  masks <- lapply(specs, function(spec) {
    if (spec$family == "probabilistic") {
      probabilistic_metric_input(spec, prepared, batches)
    } else performance_metric_mask(spec, prepared, binary, event, threshold)
  })
  usable <- data$available
  for (mask in masks) {
    if (!is.null(mask$available)) {
      usable <- usable | mask$available
    }
  }
  weighted <- setdiff(names(solutions), "unweighted")
  evidence <- list()
  solution_status <- c(unweighted = "unweighted")
  for (name in weighted) {
    solution <- solutions[[name]]
    assessed <- unique(data$split_id[selection & solution$mass > 0 & usable])
    details <- weight_descriptor_compatibility(solution, predictions, prepared)
    detailed <- !is.null(solution$bridge) ||
      (any(vapply(solution$descriptors, function(x) !is.null(x$dependencies), logical(1))) &&
       any(vapply(predictions$records, function(x) {
         !is.null(x$realized$version) && x$realized$version >= 2L
       }, logical(1))))
    population <- if (detailed) unique(data$split_id[solution$base_mass > 0]) else assessed
    if (detailed || capture) {
      details$assessed <- details$split_id %in% assessed
      details$weighting_input <- details$split_id %in% population
      evidence[[name]] <- details
    }
    # Summarize descriptor compatibility for the selected weighted assessment
    # population only.
    evaluate <- function() assessment_compatibility(details, compatibility, assessed, population)
    status <- if (capture) tryCatch(evaluate(), error = identity) else evaluate()
    if (inherits(status, "error")) {
      conditions[[name]] <- conditionMessage(status)
      solutions[[name]] <- NULL
    } else {
      solution_status[name] <- status
    }
  }
  rows <- performance_estimates(specs, prepared, selection, solutions, masks,
                                 aggregation, missing, binary, event, threshold)
  adjusted <- if (!is.null(support)) {
    support <- prepare_assessment_support(support, prepared, context)
    supported <- assessment_support_specs(specs)
    support$weight_status <- vapply(solutions, function(solution) {
      decisions <- descriptor_support_decisions(solution$descriptors,
        list(scenarios = list(support$scenario)), solution$bridge)
      if (any(vapply(decisions, function(x) !is.null(x), logical(1)))) "incompatible" else "compatible"
    }, character(1))
    performance_estimates(specs[supported], prepared, selection, solutions, masks[supported],
      aggregation, missing, binary, event, threshold, support)
  }
  metric_settings <- lapply(specs, function(spec) spec[!names(spec) %in% c("evaluate", "eligible")])
  weight_settings <- lapply(solutions, function(x) x[c("id", "input_id", "descriptors")])
  masses <- lapply(solutions, function(x) data.frame(task_id = keys, base_mass = x$base_mass,
    weight_eligible = x$eligible, expected_mass = x$mass))
  eligibility <- data.frame(task_id = keys, selected = selection)
  coverage <- data[c("task_id", "obs_id", "repetition_id", "split_id",
                     "recorded", "supplied", "returned", "available", "status")]
  probabilistic_coverage <- lapply(masks[probabilistic], function(mask) data.frame(
    task_id = keys, available = mask$available, eligible = mask$mask, status = mask$output_status))
  for (metric in names(masks)) {
    # Keep arbitrary metric names separate from reserved coverage columns.
    masks[[metric]] <- masks[[metric]]$mask
  }
  provenance <- list(version = 1L, source = predictions$source, collection_id = prepared$collection_id,
    expected_coverage_id = prepared$expected_coverage_id, metrics = metric_settings,
    weights = weight_settings, compatibility = compatibility, solution_status = solution_status,
    missing = missing, aggregation = aggregation, event = event, threshold = threshold)
  if (length(evidence) || length(conditions)) {
    provenance$version <- 2L
    provenance$descriptor_compatibility <- evidence
    provenance$weight_conditions <- conditions
  }
  assessed <- list(provenance, coverage, eligibility, masks, contexts, rows)
  if (any(probabilistic)) {
    declarations <- lapply(prepared$metadata, function(metadata) metadata[["probabilistic"]])
    provenance$probabilistic <- list(version = 1L, declarations = declarations)
    assessed[[1L]] <- provenance
    assessed$probabilistic_coverage <- probabilistic_coverage
  }
  provenance$estimator_id <- design_fingerprint("performance-estimate", prediction_payload(assessed))
  result <- list(estimates = rows$estimates, components = rows$components, coverage = coverage,
    selection = eligibility, metric_eligibility = masks, masses = masses,
    reference_context = contexts, conditions = rows$conditions, provenance = provenance)
  if (length(evidence) || length(conditions)) {
    result$descriptor_compatibility <- evidence
    result$weight_conditions <- conditions
  }
  if (any(probabilistic)) {
    result$probabilistic_coverage <- probabilistic_coverage
  }
  if (!is.null(adjusted)) {
    adjusted$eligibility <- support$ledger
    adjusted$provenance <- list(version = 1L, raw_estimator_id = provenance$estimator_id,
      scenario_id = support$id, scenario = support$scenario, scenario_name = support$name,
      weight_status = support$weight_status, metric_eligibility = lapply(masks[supported], function(mask) mask & support$eligible))
    adjusted$provenance$estimator_id <- design_fingerprint("support-adjusted-performance",
      prediction_payload(adjusted))
    result$support_adjusted <- adjusted
  }
  structure(result, class = "sperrorestperformance")
}

# Evaluate selected metric and weighting combinations on the requested
# partitions of assessment mass, then apply any group-averaging convention.
performance_estimates <- function(specs, prepared, selection, solutions, masks,
                                  aggregation, missing, binary, event, threshold, support = NULL) {
  level <- sub("^(equal|mass)_", "", aggregation)
  average <- level != aggregation
  tasks <- prepared$tasks
  keys <- switch(level, pooled = rep("all", nrow(tasks)), split = tasks$split_id,
                 repetition = tasks$repetition_id)
  group_keys <- unique(keys)
  groups <- split(seq_along(keys), match(keys, group_keys))
  estimates <- components <- conditions <- list()
  include_probabilistic <- any(vapply(masks, function(mask) !is.null(mask$info), logical(1)))
  for (solution in names(solutions)) {
    for (metric in names(specs)) {
      adjusted_support <- support
      if (!is.null(support) && support$weight_status[[solution]] == "incompatible") {
        adjusted_support$eligible[] <- FALSE
        adjusted_support$ledger$status[] <- "incompatible"
      }
      computed <- lapply(groups, function(rows) {
        performance_group(specs[[metric]], prepared, selection, rows, solutions[[solution]],
                          masks[[metric]], missing, binary, event, threshold, adjusted_support)
      })
      grouped <- do.call(rbind, unname(lapply(computed, `[[`, "summary")))
      labels <- data.frame(solution = solution, metric = metric, aggregation = level,
                           group_key = group_keys, stringsAsFactors = FALSE)
      if (include_probabilistic) {
        info <- masks[[metric]]$info
        if (is.null(info)) {
          info <- list(nominal_probability = NA_real_, interval_type = NA_character_,
                       family = NA_character_, unit = NA_character_)
          for (field in c("metric_available_tasks", "auxiliary_available_mass",
                          "auxiliary_absent_mass", "auxiliary_invalid_mass", "degenerate_scale_mass",
                          "noncentral_interval_mass", "observation_excluded_mass", "empirical_coverage")) {
            grouped[[field]] <- NA_real_
          }
        }
        labels <- cbind(labels, as.data.frame(info, stringsAsFactors = FALSE))
      }
      component <- cbind(labels, grouped)
      conditions[[length(conditions) + 1L]] <- list(
        solution = solution, metric = metric,
        warnings = stats::setNames(lapply(computed, `[[`, "warnings"), group_keys))
      if (average) {
        components[[length(components) + 1L]] <- component
        summary_labels <- labels[1L, , drop = FALSE]
        summary_labels$aggregation <- aggregation
        summary_labels$group_key <- "all"
        weighted <- startsWith(aggregation, "mass_")
        summary <- performance_group_average(grouped, weighted)
        if (!is.null(support)) {
          raw_grouped <- grouped
          raw_grouped$estimate <- grouped$raw_estimate
          raw_grouped$status <- grouped$raw_status
          summary$raw_estimate <- performance_group_average(raw_grouped, weighted)$estimate
        }
        estimates[[length(estimates) + 1L]] <- cbind(summary_labels, summary)
      } else {
        estimates[[length(estimates) + 1L]] <- component
      }
    }
  }
  list(estimates = do.call(rbind, estimates), components = do.call(rbind, components),
       conditions = conditions)
}

# Display assessment-weight compatibility and a short table of performance
# estimates; return the assessment invisibly.
#' @rdname estimate_performance
#' @param x An assessment result to print.
#' @param ... Additional arguments passed to table printing.
#' @export
print.sperrorestperformance <- function(x, ...) {
  cat("Validation assessment\n")
  status <- x$provenance$solution_status
  if (length(status)) {
    print_summary_rows(data.frame(solution = names(status), compatibility = unname(status)), ...)
  }
  print_performance_rows(x$estimates, ...)
  invisible(x)
}

# Display a preview of the combined performance estimates from the
# model-specific results.
#' @rdname estimate_performance
#' @export
print.sperrorest_run_performance <- function(x, ...) {
  cat("Validation assessment |", length(x$models), "model entries\n")
  rows <- lapply(names(x$models), function(model) {
    status <- x$models[[model]]$provenance$solution_status
    rejected <- names(x$weight_conditions[[model]])
    if (length(c(status, rejected))) {
      data.frame(model = model, solution = c(names(status), rejected),
                 compatibility = c(unname(status), rep("rejected (see weight_conditions)", length(rejected))))
    }
  })
  print_summary_rows(do.call(rbind, rows), ...)
  failed <- names(Filter(function(phase) identical(phase$status, "failed"), x$status))
  if (length(failed)) {
    cat(length(failed), "model assessments failed (see status).\n")
  }
  different <- sum(x$comparison$identical_assessment_distribution == FALSE, na.rm = TRUE)
  if (different) {
    cat(different, "comparisons have different retained distributions (see comparison).\n")
  }
  print_performance_rows(x$estimates, ...)
  invisible(x)
}
