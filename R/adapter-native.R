# Learner adapters and imports. Call user-supplied training and prediction
# functions with their declared data representation and argument lists.

# Connect user-supplied fitting and prediction functions to verified inputs.
# Views preserve occurrence order. The shared executor owns stage RNG and
# records phase failures.

# Prepare the data argument for the native callback and retain a comparable
# snapshot of those supplied rows.
native_backend_fit_input <- function(spec, view, weights) {
  data <- model_fitting_data(spec, view)
  list(data = data, snapshot = model_data_snapshot(data))
}

# Call the declared fitting function with its formula, training data and
# optional fitting weights when specified.
native_backend_train <- function(spec, input, weights) {
  args <- spec$model_args
  args$data <- input$data
  if (!is.null(spec$formula)) {
    args$formula <- spec$formula
  }
  if (!is.null(weights)) {
    args$weights <- weights
  }
  do.call(spec$model_fun, args)
}

# Call the declared prediction function on the new data with its fitted model
# and any requested occurrence keys.
native_backend_predict <- function(spec, view, fitted) {
  args <- spec$pred_args
  args["object"] <- list(fitted$model)
  args$newdata <- view$data
  if ("prediction_keys" %in% names(formals(spec$pred_fun))) {
    args$prediction_keys <- view$tasks$task_id
  }
  do.call(spec$pred_fun, args)
}

# Fit an ordinary R learner on the training rows for one split (or the full
# sample when called by fit_model). Reuse model_adapter_fit for preprocessing,
# fitting weights and RNG. Return the fitted model, supplied row membership,
# preprocessing state and recorded fit status. An optional user callback can
# report which supplied rows were actually used; otherwise this is unknown.
native_model_fit <- function(spec, context, split_id, ...) {
  evidence <- if (!is.null(spec$fit_evidence)) function(spec, model, input, view) {
    view$data <- input$data
    model_fit_evidence(spec$fit_evidence, model, view)
  }
  model_adapter_fit(spec, context, split_id, native_backend_fit_input,
                    native_backend_train, evidence, "native-model-fit", ...)
}

# Predict with an already fitted ordinary R learner. Reuse its preprocessing
# state and the shared adapter code to select the requested prediction rows,
# normalize outputs and record failures without losing the intended row keys.
native_model_predict <- function(spec, context, split_id, fitted, normalize, role = "test", ...) {
  model_adapter_predict(spec, context, split_id, fitted, native_backend_predict, normalize,
                        "native-prediction-input", "native-prediction-output", role, ...)
}

# Expose the fit, prediction and configuration operations of a specification
# based on ordinary R functions.
native_model_adapter <- function() {
  list(identity = native_model_adapter_id(), fit = native_model_fit,
       predict = native_model_predict, normalize = normalize_model_prediction)
}
