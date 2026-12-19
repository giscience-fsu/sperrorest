# Model declarations and input preparation. Declare learning and prediction
# functions, preprocessing, fitting options and optional artifact retention
# for reuse across splits and final fitting.

#' Specify a reusable native R model
#'
#' @param model_fun Function called with named `data` and, when specified,
#'   `formula`, plus `model_args`. A wrapper can translate the data into
#'   separate predictor and response arguments for a non-formula learner.
#' @param model_args,pred_args Named lists of fixed arguments or NULL. Use
#'   `model_args$weights` for a numeric vector in supplied training order
#'   or `fit_weights` for fold-local calculation. Supply the formula with
#'   `formula`. Input arguments owned by the adapter are reserved. Use
#'   `prepare` for explicit outer training subsetting.
#' @param pred_fun Function called with named `object` and `newdata` and
#'   `pred_args`. The default (also selected by NULL) is [stats::predict()]. Return a positional
#'   vector or a [prediction_result()]. Optional `prediction_keys` is
#'   supplied only if the function explicitly declares that argument.
#' @param formula Optional R formula, evaluated in its original environment.
#' @param response Assessment response column. A bare formula response
#'   supplies the default. Otherwise the verified assessment context can
#'   supply the name. An explicit name must agree with that context.
#' @param predictors Optional names of model input predictors. The default
#'   keeps all user attributes, subject to removing outcomes at prediction.
#'   Formula response variables and the assessment response are reserved
#'   for training. Internal keys are carried separately.
#' @param prepare Optional `function(data, tasks)`, called on outer training
#'   data. See the callback contract below.
#' @param preprocess Optional named list with `apply(data, state, role, tasks)`
#'   and optional `fit(data, tasks)`. Fitting occurs on prepared outer
#'   training rows. Without `fit`, `state` is NULL. Supply `effect` as
#'   `"algorithm_only"`, `"changed"` or `"unknown"` (default) to describe
#'   the relevance of the transformation to task descriptors.
#' @param fit_weights Optional `function(data, tasks)` returning finite
#'   nonnegative model-fitting weights in supplied occurrence order, or
#'   named by exact training occurrence keys. The adapter passes them as
#'   `weights`. The total must be positive.
#' @param model_data,pred_data Representation for fitting/preparation and
#'   prediction, respectively. `"attributes"` supplies a data frame.
#'   `"native"` preserves the input class and geometry.
#' @param prediction_metadata Optional default declarations for
#'   [prediction_result()]. Returned metadata can supplement these defaults.
#'   Conflicting declarations are rejected. Only the prediction callback
#'   may declare task keys.
#' @param response_scale Optional description of the intended assessment
#'   response scale. `"original"` identifies the recorded response scale.
#'   A transformed formula response requires an explicit declaration here
#'   or in returned prediction metadata. To assess on the registry response,
#'   use `pred_fun` to back-transform as needed and declare `"original"`.
#'   The fitted formula scale and the returned prediction scale are distinct.
#' @param packages Names of required packages. Their versions are recorded
#'   and the adapter loads their namespaces on execution.
#' @param provenance Canonical named declarations, such as a model
#'   implementation version and settings for feature selection or tuning.
#' @param seed Optional integer seed for the single-split computation.
#' @param fit_evidence Optional `function(model, data, tasks)` returning a
#'   list of `effective` positions in the supplied training view,
#'   `settings`, `internal_subsampling` and `artifacts` as applicable.
#'   Omitted effective positions leave effective membership unknown.
#' @param retain Optional artifact names from `"model"`, `"preprocessing"`,
#'   `"tuning"`, `"features"` and `"diagnostics"`. Retention applies after
#'   prediction. The default retains only essential provenance and records.
#'
#' @details Use the model function, prediction function and their argument
#'   lists directly from a conventional configuration. The native adapter
#'   maintains a fit and a fitted preprocessing state for prediction.
#'   Formulas can use ordinary R terms, including dots and transformed
#'   predictors. Formula environments and callbacks may access external
#'   state. The adapter does not provide a sandbox or infer response
#'   transformations. Return predictions suitable for the recorded
#'   assessment response.
#'
#'   Preparation and transformation callbacks return `list(data, rows)`.
#'   `rows` is an explicit ordered subset or permutation of incoming row
#'   positions, including when order stays the same. Optional `settings`
#'   and `artifacts` describe realized preparation, feature selection or
#'   tuning. The prepare callback can additionally declare its descriptor
#'   `effect` with the same convention as preprocessing. Point geometry
#'   and native class must agree with the mapped input. Feature columns
#'   may change. The callback attests to the alignment of changed values.
#'
#'   Fit and preprocessing-fit callbacks receive only the outer training
#'   view. Prediction callbacks and transformations receive an input
#'   without the declared outcome columns. The caller must prevent leakage
#'   through closures, formula environments, fixed arguments and external
#'   resources. Feature selection and tuning belong within the outer
#'   training sample (Varma and Simon, 2006).
#'
#'   Training occurrences may repeat. Model-fitting weights apply to their
#'   supplied order and are interpreted by the backend. Deployment-oriented
#'   assessment weighting is separate (Brenning and Suesse, 2026).
#'
#'   Fingerprints identify verified configuration and declared provenance.
#'   Executable functions, formula environments and opaque argument
#'   objects have explicit unverified entries. Their fingerprints do not
#'   certify reproducibility. The current legacy [sperrorest()] path uses
#'   its established function interface. Pass this specification to
#'   [run_validation()] to fit and retain modern validation predictions, or
#'   [fit_model()] to refit the procedure for deployment.
#' @return A `sperrorest_model_spec` containing callable settings,
#'   declarations, artifact policy and versioned provenance.
#' @seealso [prediction_result()], [validation_design()], [estimate_performance()]
#' @references
#' Varma, S. and Simon, R. (2006). Bias in error estimation when using
#' cross-validation for model selection. BMC Bioinformatics, 7, 91.
#' \doi{10.1186/1471-2105-7-91}
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @examples
#' spec <- model_spec(stats::lm, formula = response ~ feature,
#'                   model_args = list(model = FALSE))
#' d <- data.frame(x = 1:5, y = 0, feature = 1:5, response = 2 * (1:5))
#' design <- validation_design(d, c("x", "y"), partitions =
#'   list(list(list(train = 1:3, test = 4:5))))
#' run <- run_validation(design, spec, seed = 41L)
#' estimate_performance(run, "mae")$estimates[c("metric", "estimate")]
#'
#' model_spec(function(data) list(center = mean(data$response)),
#'            response = "response",
#'            pred_fun = function(object, newdata) rep(object$center, nrow(newdata)))
#' @export
model_spec <- function(model_fun, model_args = list(), pred_fun = stats::predict,
                       pred_args = list(), formula = NULL, response = NULL, predictors = NULL,
                       prepare = NULL, preprocess = NULL, fit_weights = NULL,
                       model_data = c("attributes", "native"), pred_data = model_data,
                       prediction_metadata = NULL, response_scale = NULL, packages = character(),
                       provenance = list(), seed = NULL, fit_evidence = NULL, retain = character()) {
  if (is.null(model_args)) {
    model_args <- list()
  }
  if (is.null(pred_args)) {
    pred_args <- list()
  }
  if (is.null(pred_fun)) {
    pred_fun <- stats::predict
  }
  model_data <- match.arg(model_data)
  pred_data <- match.arg(pred_data, c("attributes", "native"))
  if (!is.function(model_fun) || !is.function(pred_fun)) {
    stop("Supply native model_fun and pred_fun functions.")
  }
  for (callback in list(prepare, fit_weights, fit_evidence)) {
    if (!is.null(callback) && !is.function(callback)) {
      stop("Preparation, fitting weights and fit evidence must be functions when supplied.")
    }
  }
  check_model_arguments(model_args, c("data", "formula", "subset"), "model_args")
  check_model_arguments(pred_args, c("object", "newdata", "prediction_keys"), "pred_args")
  if (!is.null(fit_weights) && "weights" %in% names(model_args)) {
    stop("Choose either fit_weights or model_args$weights.")
  }
  if (!is.null(formula)) {
    if (!inherits(formula, "formula") || length(formula) != 3L) {
      stop("Supply a two-sided model formula.")
    }
    if (is.null(response) && is.symbol(formula[[2L]])) {
      response <- as.character(formula[[2L]])
    }
  }
  if (!is.null(preprocess)) {
    check_model_arguments(preprocess, character(), "preprocess")
    if (any(!names(preprocess) %in% c("fit", "apply", "effect")) ||
        !is.function(preprocess$apply) || (!is.null(preprocess$fit) && !is.function(preprocess$fit))) {
      stop("Supply preprocess$apply and optionally preprocess$fit and preprocess$effect.")
    }
    preprocess$effect <- model_task_effect(preprocess$effect)
  }
  check_model_controls(response, response_scale, predictors, packages, provenance, seed, retain,
                       prediction_metadata)
  spec <- list(model_fun = model_fun, model_args = model_args, pred_fun = pred_fun,
    pred_args = pred_args, formula = formula, response = response, predictors = predictors,
    prepare = prepare, preprocess = preprocess, fit_weights = fit_weights,
    model_data = model_data, pred_data = pred_data, prediction_metadata = prediction_metadata,
    response_scale = response_scale, packages = packages, seed = as.integer(seed),
    fit_evidence = fit_evidence, retain = retain, declared = provenance,
    declared_package_versions = model_package_versions(packages))
  spec$provenance <- model_spec_identity(spec)
  structure(spec, class = "sperrorest_model_spec")
}

# Validate unique nonmissing names used to select predictor, package or
# retained artifact fields.
model_labels <- function(x, label) {
  if (!is.character(x) || !is.null(dim(x)) ||
      (length(x) && (anyNA(x) || any(!nzchar(x)) || anyDuplicated(x)))) {
    stop(label, " must be unique nonempty labels.")
  }
}

# Require named arguments and reject collisions with arguments reserved for
# the adapter.
check_model_arguments <- function(x, reserved, label) {
  if (!is.list(x) || is.object(x) ||
      (length(x) && (is.null(names(x)) || anyNA(names(x)) || any(!nzchar(names(x))) ||
        anyDuplicated(names(x)) || any(names(x) %in% reserved)))) {
    stop(label, " must be a named list without duplicate or reserved arguments.")
  }
}

# Validate the declaration of whether a model-side operation changes
# descriptor-relevant task conditions.
model_task_effect <- function(x) {
  if (is.null(x)) {
    return("unknown")
  }
  if (!prediction_label(x) || !x %in% c("algorithm_only", "changed", "unknown")) {
    stop("Task effect must be 'algorithm_only', 'changed' or 'unknown'.")
  }
  x
}


# Check response, predictor and other execution controls before recording a
# native model specification.
check_model_controls <- function(response, response_scale, predictors, packages, provenance,
                                 seed, retain, prediction_metadata) {
  for (label in list(response, response_scale)) {
    if (!is.null(label) && !prediction_label(label)) {
      stop("Response and response scale must be single nonempty labels.")
    }
  }
  if (!is.null(predictors)) {
    model_labels(predictors, "Predictors")
  }
  model_labels(packages, "Package names")
  model_labels(retain, "Retained artifacts")
  if (any(!retain %in% c("model", "preprocessing", "tuning", "features", "diagnostics"))) {
    stop("Unknown retained model artifact.")
  }
  if (!is.null(prediction_metadata)) {
    prediction_declaration(prediction_metadata, "Default prediction metadata")
    if ("task_id" %in% names(prediction_metadata)) {
      stop("Prediction task IDs must be supplied by the prediction callback.")
    }
    if (!is.null(prediction_metadata$response_scale) &&
        (!prediction_label(prediction_metadata$response_scale) ||
         (!is.null(response_scale) && !identical(response_scale, prediction_metadata$response_scale)))) {
      stop("Conflicting or invalid assessment response scale.")
    }
  }
  if (!is.null(seed) && (!performance_numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed != floor(seed) || seed < 0 || seed > .Machine$integer.max)) {
    stop("Supply a nonnegative integer model seed.")
  }
  prediction_declaration(provenance, "Model provenance")
}
