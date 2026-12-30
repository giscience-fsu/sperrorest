# Learner adapters and imports. Validate and configure optional mlr3 learners
# and parameters before fitting.

# Verify supported learner graphs and retain portable configuration for
# procedure identity. Learners are cloned by the execution adapter.

# Return the versioned adapter identifier stored with mlr3 fit and prediction
# records.
mlr3_adapter_id <- function() list(name = "mlr3", version = 1L)

# Inspect pipeline operations only for graph learners; ordinary learners have
# no graph nodes to visit.
mlr3_graph_nodes <- function(learner) {
  if (inherits(learner, "GraphLearner")) {
    return(learner$graph$pipeops)
  }
  list()
}

# Read and check the resampling and measure settings used to configure an
# inner mlr3 tuning instance.
mlr3_inner_args <- function(learner) {
  args <- learner$instance_args
  if (is.null(args$resampling) || is.null(args$measure)) {
    stop("Unsupported AutoTuner configuration: expected inner resampling and measure declarations.")
  }
  args
}

# Reject unsupported learner or tuning settings before an outer validation
# split is fitted.
mlr3_check_learner <- function(learner) {
  if (!inherits(learner, "Learner")) {
    stop("Supply an mlr3 learner or registered learner key.")
  }
  if (!is.null(learner$state) || !is.null(learner$hotstart_stack)) {
    stop("The mlr3 adapter requires an unfitted learner and no hotstart state.")
  }
  if (!is.null(learner$fallback) || any(learner$encapsulation != "none")) {
    stop("Fallback learners and non-default mlr3 encapsulation are unsupported.")
  }
  supported <- if (learner$task_type == "regr") c("response", "se") else c("response", "prob")
  if (!learner$task_type %in% c("regr", "classif") || !learner$predict_type %in% supported) {
    stop("Unsupported mlr3 task or prediction type.")
  }
  if (inherits(learner, "AutoTuner")) {
    args <- mlr3_inner_args(learner)
    if (inherits(learner$learner, "AutoTuner")) {
      stop("The adapter does not support nested AutoTuners.")
    }
    if (!identical(args$resampling$is_instantiated, FALSE)) {
      stop("AutoTuner inner resampling must be uninstantiated.")
    }
    mlr3_check_learner(learner$learner)
  }
  for (node in mlr3_graph_nodes(learner)) {
    if (!is.null(node$state)) {
      stop("The GraphLearner must contain unfitted graph operations.")
    }
    if (!is.null(node$learner)) {
      if (inherits(node$learner, "AutoTuner")) {
        stop("The adapter does not support an AutoTuner inside a graph.")
      }
      mlr3_check_learner(node$learner)
    }
  }
  invisible(learner)
}

# Extract the class and parameter values of a backend component in a form
# suitable for the model declaration.
mlr3_parameter_settings <- function(object) {
  if (is.null(object)) {
    return(NULL)
  }
  list(id = object$id, class = as.character(class(object)), parameters = object$param_set$values)
}

# Record learner prediction type, configurable parameters and nested learner
# settings for reproducibility.
mlr3_learner_settings <- function(learner) {
  settings <- c(mlr3_parameter_settings(learner), list(task_type = learner$task_type,
    predict_type = learner$predict_type, use_weights = learner$use_weights,
    encapsulation = learner$encapsulation, timeout = learner$timeout))
  if (inherits(learner, "GraphLearner")) {
    settings$graph <- list(edges = as.data.frame(learner$graph$edges),
      operations = lapply(mlr3_graph_nodes(learner), function(node) {
        c(mlr3_parameter_settings(node), list(learner = if (!is.null(node$learner)) {
          mlr3_learner_settings(node$learner)
        }))
      }))
  }
  if (inherits(learner, "AutoTuner")) {
    args <- mlr3_inner_args(learner)
    search_space <- args$search_space
    settings$tuning <- list(learner = mlr3_learner_settings(learner$learner),
      resampling = mlr3_parameter_settings(args$resampling),
      measure = mlr3_parameter_settings(args$measure), tuner = mlr3_parameter_settings(learner$tuner),
      terminator = mlr3_parameter_settings(args$terminator), callbacks = args$callbacks,
      search_space = if (!is.null(search_space)) as.data.frame(search_space$data))
  }
  settings
}

# Apply the same fitted-state, nested resampling and response checks to
# declared prototypes and learners made in the execution process.
mlr3_check_procedure <- function(learner, event_level) {
  mlr3_check_learner(learner)
  if (learner$task_type == "classif" && learner$predict_type == "prob" && is.null(event_level)) {
    stop("Probability predictions require an explicit event_level.")
  }
  if (learner$task_type == "regr" && !is.null(event_level)) {
    stop("An event label is only applicable to binary classification.")
  }
}

# Include the tuning components whose versions affect inner resampling.
mlr3_procedure_packages <- function(learner) {
  tuning <- if (inherits(learner, "AutoTuner")) {
    args <- mlr3_inner_args(learner)
    c("bbotk", "paradox", args$measure$packages, learner$tuner$packages)
  }
  c("mlr3", learner$packages, tuning)
}

# Replace the mutable prototype with its settings for identity. A factory
# has no prototype and must never be invoked while inspecting a declaration.
mlr3_model_configuration <- function(config) {
  if (!is.null(config$learner_factory)) {
    return(config)
  }
  mlr3_check_learner(config$learner)
  config$learner <- mlr3_learner_settings(config$learner)
  config
}

# Keep serializable parameter values directly and describe opaque values
# explicitly when necessary.
mlr3_canonical_settings <- function(x) {
  tryCatch({
    prediction_payload(x)
    x
  }, error = function(e) model_configuration(x))
}
