# Learner adapters and imports. Declare mlr3 learner settings through a model
# specification while keeping mlr3 an optional dependency.

#' Specify an optional mlr3 learner
#'
#' @param learner An unfitted mlr3 regression or binary classification
#'   learner, or a registered learner key accepted by `mlr3::lrn()`.
#'   Configure its fixed parameters and prediction type before constructing
#'   the specification. Omit this argument when supplying a factory.
#' @param learner_factory Instead of supplying `learner`, supply a function that
#'   returns a new, unfitted mlr3 Learner on every call. Build the whole graph,
#'   tuner, uninstantiated resampling, measure and terminator inside it.
#'   It receives only `factory_args`, with no training or assessment data.
#' @param factory_args Plain list of distinct named constants passed to
#'   `learner_factory`. Use portable values such as strings and integers.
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
#'   For a key or object, reported learner dependencies are included
#'   automatically. For a factory, explicitly list the backend, graph and
#'   tuning dependencies so versions can be recorded before dispatch.
#'   For example, a tuned rpart regression with RMSE needs `rpart`,
#'   `mlr3tuning`, `bbotk`, `paradox` and `mlr3measures` in addition to
#'   the automatically included `mlr3`. Declare any additional filters and
#'   graph packages too. Missing declarations are diagnosed at fit input.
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
#'   A factory runs once per fit, including [fit_model()], in the fitting
#'   process under the assigned RNG stream. It must return a fresh procedure
#'   even when a worker handles several splits. Factory or configuration
#'   errors appear in the `fit_input` phase. A registered key or object
#'   instead supplies a prototype. Both it and each split's learner are deep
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
#'
#'   For multisession validation prefer a top-level function with qualified
#'   package calls. Avoid capturing data, learner objects, plans, connections
#'   or external pointers in its enclosing environment. Statically visible
#'   globals are discovered as for other model callbacks. Pass settings
#'   explicitly instead of looking them up dynamically. The factory body,
#'   arguments and declared versions contribute to identity. Captured state
#'   and custom implementations remain unverified. Declare their versions
#'   in `provenance` and the storage implementation and resources for resume.
#'
#'   Retained fitted objects have a separate transport check. Inspect
#'   `run$scheduling$artifact_errors` if a model or tuning instance cannot
#'   return from a worker. Recorded predictions remain usable. Use
#'   [fit_model()] locally for independent prediction when the fitted
#'   backend must stay in the process that trained it.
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
#'   spec <- model_spec_mlr3(response = "outcome", predictors = "feature",
#'     learner_factory = function() mlr3::lrn("regr.featureless"))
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
                           retain = character(), learner_factory = NULL, factory_args = list()) {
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
  deferred <- !is.null(learner_factory)
  if (deferred) {
    if (!missing(learner) || !is.function(learner_factory)) {
      stop("Supply either learner or a learner_factory function.")
    }
    if (!is.list(factory_args) || is.object(factory_args) || (length(factory_args) &&
        (is.null(names(factory_args)) || anyNA(names(factory_args)) ||
         any(!nzchar(names(factory_args))) || anyDuplicated(names(factory_args))))) {
      stop("Supply factory_args as a plain list of distinct named arguments.")
    }
    prototype <- NULL
    packages <- unique(c("mlr3", packages))
  } else {
    if (missing(learner) || !identical(factory_args, list())) {
      stop("Supply a learner or use learner_factory with factory_args.")
    }
    if (prediction_label(learner)) {
      learner <- mlr3::lrn(learner)
    }
    mlr3_check_procedure(learner, event_level)
    packages <- unique(c(mlr3_procedure_packages(learner), packages))
    prototype <- learner$clone(deep = TRUE)
    mlr3_check_learner(prototype)
  }
  if (!is.null(prediction_metadata$probabilistic) && !prediction_label(provenance$uncertainty)) {
    stop("An mlr3 probabilistic declaration requires provenance$uncertainty explaining the interpretation.")
  }

  spec <- structure(list(learner = prototype, response = response, predictors = predictors,
    event_level = event_level, fit_weights = if (is.function(fit_weights)) fit_weights,
    model_args = if (!is.null(fit_weights) && !is.function(fit_weights)) list(weights = fit_weights),
    prepare = prepare, model_data = "attributes", pred_data = "attributes",
    prediction_metadata = prediction_metadata, packages = packages, declared = provenance,
    declared_package_versions = model_package_versions(packages), seed = as.integer(seed),
    retain = retain), class = c("sperrorest_mlr3_spec", "sperrorest_model_spec"))
  # Prototype specifications retain their original fields and identity.
  if (deferred) {
    spec$learner_factory <- learner_factory
    spec$factory_args <- factory_args
  }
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
