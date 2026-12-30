# Final fitting and deployment. Fit a declared learning procedure to the
# complete training population and predict on independent deployment data via
# the shared adapters.

#' Fit a learning procedure to the full training data
#'
#' @param spec Executable [model_spec()] or [model_spec_mlr3()] object.
#' @param data Full training data as a data frame or a supported native
#'   spatial point object.
#' @param response Response column if it cannot be resolved from the
#'   specification or the single variable on its formula's left-hand side.
#' @param id Optional name of a unique row identifier column. Otherwise,
#'   IDs are the character representation of the supplied row positions.
#'   Prediction IDs identify the independent data supplied to that call.
#' @param coords,crs Optional coordinate columns and CRS for a data frame,
#'   as in [validation_design()]. Native point inputs supply their own
#'   geometry and CRS.
#' @param seed Optional integer seed. Fitting defaults to the specification
#'   seed or a newly generated, recorded seed. Prediction defaults to an
#'   independent substream of the fit. Supply a seed to replay a different
#'   predictive draw. The caller's RNG kinds and `.Random.seed` are restored.
#' @param object A fitted object returned by `fit_model()`.
#' @param newdata Prediction data, in the order to use for the result.
#'   Declared response columns are excluded before any prediction callback.
#' @param ... Unused. Configure learner arguments in the model specification.
#'
#' @details Validation assesses the learning procedure under its design's
#'   training and prediction conditions. The realized error of a particular
#'   full-data fit is a separate quantity. Averaging predictions from fold
#'   fits defines another procedure that needs appropriate assessment.
#'
#'   Fitting re-runs the specification, including training-local preparation,
#'   feature selection and tuning where declared. Supply eligible input rows
#'   or declare the eligibility rule in `prepare`. Missing values are handled
#'   by that procedure and the learner, as in validation. Supplied membership
#'   is recorded separately from effective membership, which requires explicit
#'   adapter or callback evidence. The specification alone controls fitting
#'   weights. Validation assessment weights are separate.
#'
#'   Feature columns follow the specification, including its formula and
#'   predictor selection. Use explicit predictors to exclude identifier
#'   attributes for dot formulas or learners that use all columns. Native
#'   spatial prediction inputs must have compatible point class and a known
#'   equivalent CRS when fitting used native point geometry. Convert
#'   coordinates yourself when necessary. New factor levels are rejected.
#'   For opaque learners without declared features, the callback is responsible
#'   for requirements the adapter cannot infer.
#'
#'   Prediction is returned in input order. Explicit callback keys are
#'   reconciled against the rows actually supplied. Reordered or filtered
#'   preprocessing results are mapped back, with unavailable rows kept in
#'   the result. Unavailable auxiliary values remain distinguishable from the
#'   primary prediction's availability. A failed operation raises an error.
#'   mlr3 needs a backend target column, which is initialized with typed
#'   missing values without reference to outcomes in `newdata`.
#'
#'   A seed controls R randomness, subject to the backend and external
#'   state. Repeating the same prediction call replays its stream. Stochastic
#'   or batch-dependent callbacks can give different results when predictions
#'   are split into chunks, even if the same seed is used. Callbacks and
#'   formula environments can read external data or overwrite global state.
#'   Configuration IDs and declarations do not establish equivalence of
#'   opaque code. Fitted objects can be saved using ordinary R serialization
#'   when the backend supports it. Declare required namespaces in the
#'   model specification so fresh sessions can load learner methods.
#'   Package versions, custom code, external pointers, temporary files and
#'   learner-specific resources can limit reuse.
#'
#' @return `fit_model()` returns a `sperrorest_fitted_model`. Its `model`
#'   is the trained learner. `training` identifies input rows and their
#'   supplied and effective membership. `provenance` records the specification,
#'   data and fit identifiers, phases, RNG, environment and realized settings.
#'   Declared optional artifacts are available under `artifacts`.
#'
#'   `predict()` returns a `sperrorest_deployment_prediction` with the same
#'   `prediction`, `auxiliary` and `metadata` fields as [prediction_result()].
#'   `rows` provides `id`, `supplied` and `available` for the primary
#'   prediction. `provenance` identifies the fit, independent inputs and the
#'   returned payload. An entirely filtered input has unavailable primary values
#'   and no inferred output schema.
#' @seealso [run_validation()], [prediction_result()], [estimate_performance()]
#' @examples
#' observations <- data.frame(distance = c(1, 2, 4, 5), response = c(3, 5, 6, 8))
#' spec <- model_spec(stats::lm, formula = response ~ distance)
#' final_model <- fit_model(spec, observations, seed = 41)
#' predict(final_model, data.frame(distance = c(2.5, 3.5)))$prediction
#' @export
fit_model <- function(spec, data, response = NULL, coords = NULL, id = NULL, crs = NULL,
                      seed = NULL) {
  started <- Sys.time()
  executable <- if (inherits(spec, "sperrorest_mlr3_spec")) {
    inherits(spec$learner, "Learner") || is.function(spec$learner_factory)
  } else {
    inherits(spec, "sperrorest_model_spec") && is.function(spec$model_fun) && is.function(spec$pred_fun)
  }
  if (!executable) {
    stop("Supply an executable model_spec() or model_spec_mlr3() to refit a learning procedure.")
  }
  verify_model_spec(spec)
  final_model_namespaces(spec)
  registry <- observation_registry(data, coords, id, crs)
  rows <- final_model_rows(registry, "train")
  formula_response <- if (!is.null(spec$formula)) all.vars(spec$formula[[2L]])
  if (is.null(response)) {
    response <- spec$response
    if (is.null(response) && length(formula_response) == 1L) {
      response <- formula_response
    }
  }
  if (!prediction_label(response) || !response %in% names(registry$attributes)) {
    stop("Supply the name of a training response column.")
  }
  outcomes <- model_outcome_columns(spec, list(response = response))
  input <- final_model_view(spec, registry, rows, outcomes, "train")
  id_data <- dataset_fingerprint(registry)
  rng <- final_model_rng(seed, spec$seed, "fit")
  adapter <- model_adapter(spec)
  fitted <- with_validation_rng(adapter$fit(spec, NULL, NULL,
    training_input = function() input, fit_rng = rng$state), rng$state)
  final_model_conditions(fitted, "Fit")

  used <- fitted$supplied$tasks$occurrence
  effective <- fitted$evidence$effective
  membership <- data.frame(id = rows$obs_id, supplied = rows$occurrence %in% used,
    effective = if (is.null(effective)) NA else rows$occurrence %in% effective,
    stringsAsFactors = FALSE)
  result <- fitted[c("model", "state", "backend", "status")]
  result$preparation <- list(effect = fitted$preparation$effect)
  result$preprocessing <- list(effect = fitted$preprocessing$effect)
  result$evidence <- list(external_effect = fitted$evidence$external_effect)
  result$spec <- spec
  result$training <- membership
  result$response <- list(name = response, outcomes = outcomes,
    schema = final_response_schema(registry$attributes[[response]]))
  result$schema <- final_model_schema(spec, input, fitted)
  result$artifacts <- merge_model_artifacts(spec, fitted, list())
  environment <- validation_environment(spec$packages, validation_spatial_packages(registry),
    role = "final_fit")
  result$provenance <- list(version = 1L, procedure = spec$provenance,
    training_data_id = id_data, id_source = if (is.null(id)) "input_order" else id,
    fit_id = design_fingerprint("final-model-fit",
      prediction_payload(list(id_data, fitted$provenance$id, used))),
    fit = fitted$provenance, execution = fitted$execution,
    rng = rng, environment = environment, phases = fitted$phases,
    supplied_order = rows$obs_id[used],
    effective_order = if (!is.null(effective)) rows$obs_id[effective],
    effective_status = if (is.null(effective)) "unknown" else "reported",
    started = started, completed = Sys.time())
  class(result) <- "sperrorest_fitted_model"
  result
}

# Predict on independent rows using the same fitted adapter and preprocessing
# as the final fit.
#' @rdname fit_model
#' @export
predict.sperrorest_fitted_model <- function(object, newdata, id = NULL, coords = NULL,
                                            crs = NULL, seed = NULL, ...) {
  started <- Sys.time()
  if (...length()) {
    stop("Configure prediction arguments in model_spec(), outside predict().")
  }
  spec <- object$spec
  verify_model_spec(spec)
  final_model_namespaces(spec)
  outcomes <- object$response$outcomes
  if (any(c(id, coords) %in% outcomes)) {
    stop("Deployment identifiers and coordinates must be separate from response columns.")
  }
  if (any(outcomes %in% names(newdata))) {
    newdata <- model_select_columns(newdata, setdiff(names(newdata), outcomes))
  }
  registry <- observation_registry(newdata, coords, id, crs)
  rows <- final_model_rows(registry, "deployment")
  input <- final_model_view(spec, registry, rows, outcomes, "deployment")
  schema <- object$schema
  if (!is.null(schema$native)) {
    if (!identical(class(input$data), schema$native$class) || is.na(input$crs) ||
        is.na(schema$native$crs) || !isTRUE(sf::st_crs(input$crs) == sf::st_crs(schema$native$crs))) {
      stop("Native deployment inputs require the fitted point class and an equivalent known CRS.")
    }
  }
  final_check_features(model_attributes(input$data), schema$input, spec$predictors)
  input_id <- model_realized_identity("deployment-input", list(rows$obs_id, input$xy,
    input$crs, model_data_snapshot(input$data)))$id
  rng <- if (is.null(seed)) {
    list(version = 1L, master_seed = object$provenance$rng$master_seed, source = "fit_substream",
      kinds = object$provenance$rng$kinds, state = parallel::nextRNGSubStream(object$provenance$rng$state))
  } else final_model_rng(seed, NULL, "prediction")
  adapter <- model_adapter(spec)
  executed <- with_validation_rng(adapter$predict(spec, NULL, NULL, object, adapter$normalize,
    # Reuse the independent deployment data already prepared for this
    # prediction.
    prediction_input = function() input,
    # Validate predictor schema after applying the fitted preparation steps.
    check_view = function(attributes) final_check_features(attributes, schema$prepared, schema$required),
    # Check the declared probabilistic response against the fitted schema.
    check_output = function(result, view) final_check_response(result, object$response$schema)),
    rng$state)
  final_model_conditions(executed, "Deployment prediction")
  supplied <- executed$supplied$tasks$occurrence
  position <- match(rows$occurrence, supplied)
  output <- executed$output
  if (is.null(output)) {
    output <- prediction_result(rep(NA_real_, nrow(rows)))
  } else {
    output$prediction <- output$prediction[position]
    if (!is.null(output$auxiliary)) {
      output$auxiliary <- output$auxiliary[position, , drop = FALSE]
      rownames(output$auxiliary) <- NULL
    }
  }
  available <- if (is.numeric(output$prediction)) is.finite(output$prediction) else !is.na(output$prediction)
  output$rows <- data.frame(id = rows$obs_id, supplied = !is.na(position), available = available,
                            stringsAsFactors = FALSE)
  fit_id <- object$provenance$fit_id
  output$provenance <- list(version = 1L, procedure_id = spec$provenance$spec_id,
    fit_id = fit_id, input_id = input_id, prepared_input = executed$provenance,
    prediction_id = design_fingerprint("deployment-prediction", prediction_payload(list(
      fit_id, input_id, rng$state, executed$provenance$id, executed$provenance$output_id, output$rows))),
    output_schema = if (!is.null(executed$output)) list(
      kind = prediction_kind(output$prediction, output$metadata), class = class(output$prediction),
      auxiliary = lapply(output$auxiliary, class), metadata = output$metadata),
    id_source = if (is.null(id)) "input_order" else id, rng = rng,
    environment = validation_environment(spec$packages, validation_spatial_packages(registry),
      role = "deployment_prediction"),
    phases = executed$phases, started = started, completed = Sys.time())
  class(output) <- c("sperrorest_deployment_prediction", class(output))
  output
}

# Show the fitted procedure, training size and available membership
# information without printing the model object.
#' @export
print.sperrorest_fitted_model <- function(x, ...) {
  cat("Full-data fit (", class(x$model)[1L], ")\n", sep = "")
  cat(sum(x$training$supplied), "of", nrow(x$training), "training rows supplied.\n")
  if (identical(x$provenance$effective_status, "unknown")) {
    cat("Effective training membership is unknown.\n")
  } else {
    cat(sum(x$training$effective), "rows reported as used by the learner.\n")
  }
  invisible(x)
}

# Summarize available and missing deployment predictions on the retained row
# population.
#' @export
print.sperrorest_deployment_prediction <- function(x, ...) {
  cat("Deployment predictions\n")
  cat(sum(x$rows$available), "of", nrow(x$rows), "primary predictions available.\n")
  invisible(x)
}
