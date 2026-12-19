# Learner adapters and imports. Declare mlr3 learner settings through a model
# specification while keeping mlr3 an optional dependency.

#' Specify an optional mlr3 learner
#'
#' @param learner An unfitted mlr3 regression or binary classification
#'   learner, or a registered learner key accepted by `mlr3::lrn()`.
#'   Configure its fixed parameters and prediction type before constructing
#'   the specification.
#' @param response Name of the assessment response in the verified registry.
#' @param predictors Optional user feature names. By default all user
#'   attributes except the response enter the task. Geometry remains separate.
#' @param event_level Required event label for probability predictions.
#'   The assessment response must be a binary factor for classification.
#' @param fit_weights A numeric vector in supplied occurrence order, named
#'   occurrence weights, or a fold-local callback as in [model_spec()].
#'   Fitting-weight support covers the verified core learners
#'   `regr.rpart`, `classif.rpart` and `regr.featureless`, plus
#'   `regr.lm` with mlr3learners 0.11.0 or newer. The version gate
#'   protects against the older `regr.lm` implementation, which ignored
#'   the current learner-weight role. The package checks weighted
#'   predictions against `stats::lm()` in its regression tests.
#' @param prepare Optional training-only occurrence preparation callback
#'   using the [model_spec()] contract.
#' @param prediction_metadata Optional default [prediction_result()]
#'   metadata. Regression `"se"` outputs retain their backend field name
#'   and have no predictive-distribution interpretation by default. A
#'   probabilistic interpretation of this field requires a scientifically
#'   justified declaration in `provenance$uncertainty`.
#' @param packages Extra namespaces used for learner registration or callbacks.
#'   Declared learner packages are included automatically.
#' @param provenance Canonical user declarations. Include a version or
#'   relevant settings for custom learners, graph operations or tuning code.
#' @param seed Optional integer seed for this single-split computation.
#' @param retain Artifact policy as in [model_spec()]. A fitted graph or
#'   tuning instance is optional and separate from the raw records. For an
#'   AutoTuner, the fitted model artifact is the trained final learner.
#'
#' @details The adapter uses one verified outer training split and fresh
#'   backend row IDs for each supplied occurrence. Repeated observations
#'   keep distinct IDs. The learner receives a separate held-out task
#'   with typed missing targets for prediction, and output row IDs must
#'   match exactly. Regression responses, regression response with SE,
#'   binary response labels and binary event probabilities are supported.
#'
#'   Both the specification prototype and each split's learner are deep
#'   clones. This isolates the tested standard learners, graphs and
#'   AutoTuners. Custom R6 fields, callbacks and external state require
#'   independent verification. Fitted prototypes, configured fallback
#'   learners, non-default encapsulation and pre-instantiated inner
#'   resampling are unsupported. Repeated outer occurrences use the
#'   grouping role when a top-level AutoTuner uses inner CV. An AutoTuner
#'   inside a graph or another AutoTuner is outside this interface.
#'   The adapter does not infer effective membership. Use [fit_model()]
#'   to train a fresh learner on the full eligible population, including
#'   repeating any declared graph training and tuning.
#'
#'   mlr3 and optional graph and tuning packages perform training and
#'   inner model selection. Spatial designs and post-hoc assessment
#'   remain the responsibility of sperrorest. Model-fitting weights
#'   are separate from inner measure weights and deployment-oriented
#'   assessment masses (Brenning and Suesse, 2026).
#' @return A `sperrorest_model_spec` usable for validation and final-model fitting.
#' @seealso [model_spec()], [prediction_result()], [validation_design()],
#'   [estimate_performance()], [import_mlr3()]
#' @references
#' Lang, M., Binder, M., Richter, J., et al. (2019). mlr3: A modern
#' object-oriented machine learning framework in R. Journal of Open Source
#' Software, 4(44), 1903. \doi{10.21105/joss.01903}
#'
#' Binder, M., Pfisterer, F., Lang, M., Schneider, L., Kotthoff, L. and
#' Bischl, B. (2021). mlr3pipelines: Flexible machine learning pipelines in R.
#' Journal of Machine Learning Research, 22(184), 1-7.
#' \url{https://jmlr.org/papers/v22/21-0281.html}
#'
#' Software implementation: [mlr3tuning](https://CRAN.R-project.org/package=mlr3tuning).
#' See citation("mlr3tuning") for the installed version.
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @examples
#' if (requireNamespace("mlr3", quietly = TRUE) && packageVersion("mlr3") >= "1.2.0") {
#'   spec <- model_spec_mlr3("regr.featureless", response = "outcome",
#'                          predictors = "feature")
#'   d <- data.frame(x = 1:5, y = 0, feature = 1:5, outcome = 2 * (1:5))
#'   design <- validation_design(d, c("x", "y"), partitions =
#'     list(list(list(train = 1:3, test = 4:5))))
#'   run <- run_validation(design, spec, seed = 41L)
#'   estimate_performance(run, "mae")$estimates[c("metric", "estimate")]
#' }
#' @export
model_spec_mlr3 <- function(learner, response, predictors = NULL, event_level = NULL,
                           fit_weights = NULL, prepare = NULL, prediction_metadata = NULL,
                           packages = character(), provenance = list(), seed = NULL,
                           retain = character()) {
  require_mlr3()
  if (!prediction_label(response)) {
    stop("Supply the assessment response column for an mlr3 specification.")
  }
  check_model_controls(response, NULL, predictors, packages, provenance, seed, retain,
                       prediction_metadata)
  if (!is.null(prepare) && !is.function(prepare)) {
    stop("Training preparation must be a function.")
  }
  if (!is.null(event_level) && !prediction_label(event_level)) {
    stop("Supply one binary event label.")
  }
  if (!is.null(fit_weights) && !is.function(fit_weights) && !performance_numeric(fit_weights)) {
    stop("Fitting weights must be numeric or a fold-local function.")
  }
  for (package in packages) {
    loadNamespace(package)
  }
  if (prediction_label(learner)) {
    learner <- mlr3::lrn(learner)
  }
  mlr3_check_learner(learner)
  if (learner$task_type == "classif" && learner$predict_type == "prob" && is.null(event_level)) {
    stop("Probability predictions require an explicit event_level.")
  }
  if (learner$task_type == "regr" && !is.null(event_level)) {
    stop("An event label is only applicable to binary classification.")
  }
  if (!is.null(prediction_metadata$probabilistic) && !prediction_label(provenance$uncertainty)) {
    stop("An mlr3 probabilistic declaration requires provenance$uncertainty explaining the interpretation.")
  }

  tuning_packages <- if (inherits(learner, "AutoTuner")) {
    args <- mlr3_inner_args(learner)
    c("bbotk", "paradox", args$measure$packages, learner$tuner$packages)
  }
  packages <- unique(c("mlr3", learner$packages, tuning_packages, packages))
  prototype <- learner$clone(deep = TRUE)
  mlr3_check_learner(prototype)
  spec <- structure(list(learner = prototype, response = response, predictors = predictors,
    event_level = event_level, fit_weights = if (is.function(fit_weights)) fit_weights,
    model_args = if (!is.null(fit_weights) && !is.function(fit_weights)) list(weights = fit_weights),
    prepare = prepare, model_data = "attributes", pred_data = "attributes",
    prediction_metadata = prediction_metadata, packages = packages, declared = provenance,
    declared_package_versions = model_package_versions(packages), seed = as.integer(seed),
    retain = retain), class = c("sperrorest_mlr3_spec", "sperrorest_model_spec"))
  spec$provenance <- model_spec_identity(spec)
  spec
}

# Check the installed mlr3 namespace and minimum version on entry to an
# optional learner operation.
require_mlr3 <- function() {
  if (!requireNamespace("mlr3", quietly = TRUE) || package_version(as.character(getNamespaceVersion("mlr3"))) < "1.2.0") {
    stop("The optional mlr3 adapter requires mlr3 (>= 1.2.0).")
  }
}
