# Learner adapters and imports. Construct training-local mlr3 tasks and adapt
# fitted learners and predictions to the shared model execution path.

# Create unique mlr3 row IDs for task occurrences, including repeated draws of
# the same original observation.
mlr3_occurrence_rows <- function(view) {
  rows <- data.frame(backend_id = seq_len(nrow(view$tasks)),
                     view$tasks[c("task_id", "obs_id", "occurrence")], stringsAsFactors = FALSE)
  if (!is.null(view$xy)) {
    rows$x <- view$xy[, 1L]
    rows$y <- view$xy[, 2L]
  }
  rows
}

# Choose a synthetic backend column name that does not overwrite an existing
# data variable.
mlr3_unique_column <- function(existing, name) {
  keys <- make.unique(c(existing, name))
  keys[length(keys)]
}

# Create the backend task and assign row identifiers and any declared weight
# role within the supplied training data.
mlr3_make_task <- function(data, backend, response, event, role, weights = NULL, groups = NULL) {
  row_key <- mlr3_unique_column(names(data), ".sperrorest_row")
  data[[row_key]] <- backend$rows$backend_id
  weight_key <- group_key <- NULL
  if (!is.null(weights)) {
    weight_key <- mlr3_unique_column(names(data), ".sperrorest_weight")
    data[[weight_key]] <- weights
  }
  if (!is.null(groups)) {
    group_key <- mlr3_unique_column(names(data), ".sperrorest_group")
    data[[group_key]] <- groups
  }
  store <- mlr3::as_data_backend(data, primary_key = row_key)
  id <- paste0("sperrorest_", role)
  task <- if (is.null(backend$class_levels)) {
    mlr3::TaskRegr$new(id, store, target = response)
  } else {
    mlr3::TaskClassif$new(id, store, target = response, positive = event)
  }
  if (!is.null(weight_key)) {
    task$set_col_roles(weight_key, roles = "weights_learner")
    w <- task$weights_learner
    if (!identical(w$row_id, backend$rows$backend_id) || !identical(w$weight, weights) ||
        length(task$col_roles$weights_measure)) {
      stop("The backend did not preserve the separate learner weights.")
    }
  }
  if (!is.null(group_key)) {
    task$set_col_roles(group_key, roles = "group")
  }
  if (!setequal(task$feature_names, backend$features) ||
      !identical(task$row_ids, backend$rows$backend_id)) {
    stop("The backend changed the model features or supplied occurrence mapping.")
  }
  task
}

# Clone the learner and build its outer-training input so state and inner
# tuning never carry across splits.
mlr3_fit_input <- function(spec, view, weights) {
  require_mlr3()
  learner <- if (is.null(spec$learner_factory)) {
    copy <- spec$learner$clone(deep = TRUE)
    mlr3_check_learner(copy)
    copy
  } else {
    # This phase runs under the assigned fit stream, before any task exists.
    # Only declared constants enter the factory, including for final fitting.
    fresh <- do.call(spec$learner_factory, spec$factory_args, quote = TRUE, envir = baseenv())
    mlr3_check_procedure(fresh, spec$event_level)
    absent <- setdiff(mlr3_procedure_packages(fresh), spec$packages)
    if (length(absent)) {
      stop("Declare the factory learner dependencies in packages: ", paste(absent, collapse = ", "))
    }
    fresh
  }
  data <- model_fitting_data(spec, view)
  truth <- data[[spec$response]]
  classes <- event <- NULL
  if (learner$task_type == "classif") {
    if (!is.factor(truth) || is.ordered(truth) || nlevels(truth) != 2L ||
        length(unique(stats::na.omit(truth))) != 2L) {
      stop("The initial mlr3 adapter requires a binary factor response with both classes in training.")
    }
    classes <- levels(truth)
    event <- if (is.null(spec$event_level)) classes[1L] else spec$event_level
    if (!event %in% classes) {
      stop("The mlr3 event label must agree with the assessment response levels.")
    }
  } else if (!performance_numeric(truth)) {
    stop("An mlr3 regression learner requires a numeric response.")
  }

  if (!is.null(weights)) {
    if (!"weights" %in% learner$properties || !identical(learner$use_weights, "use")) {
      stop("This mlr3 learner cannot use the declared model-fitting weights.")
    }
    # Capability metadata alone did not catch the retired weight accessor
    # in older mlr3learners versions. Keep this explicit verified allowlist.
    verified <- c("LearnerRegrRpart", "LearnerClassifRpart", "LearnerRegrFeatureless")
    learner_class <- class(learner)[1L]
    if (identical(learner_class, "LearnerRegrLM")) {
      version <- model_package_versions("mlr3learners")[[1L]]
      if (is.na(version) || package_version(version) < "0.11.0") {
        stop("Weighted mlr3 regr.lm requires mlr3learners (>= 0.11.0).")
      }
      verified <- c(verified, "LearnerRegrLM")
    }
    if (!learner_class %in% verified) {
      stop("Learner weights have not been verified for mlr3 learner '", learner$id,
           "'. Use a verified core learner or the native model adapter.")
    }
  }
  rows <- mlr3_occurrence_rows(view)
  groups <- NULL
  if (inherits(learner, "AutoTuner") && anyDuplicated(rows$obs_id)) {
    if (!identical(mlr3_inner_args(learner)$resampling$id, "cv")) {
      stop("Repeated outer occurrences require grouped inner CV for this AutoTuner adapter.")
    }
    groups <- factor(rows$obs_id)
  }
  backend <- list(rows = rows, crs = view$crs, class_levels = classes, event = event,
    features = setdiff(names(data), spec$response),
    internal_effect = if (inherits(learner, "GraphLearner") || inherits(learner, "AutoTuner")) {
      "algorithm_only"
    })
  task <- mlr3_make_task(data, backend, spec$response, event, "train", weights, groups)
  settings <- list(learner = learner$id, task_type = learner$task_type,
    predict_type = learner$predict_type, number_rows = nrow(rows), features = task$feature_names,
    class_levels = classes, event = event, grouped_inner_occurrences = !is.null(groups),
    zero_weight_rows = if (!is.null(weights)) sum(weights == 0),
    weight_role = if (!is.null(weights)) "verified weights_learner",
    row_mapping_id = design_fingerprint("mlr3-row-map", prediction_payload(list(rows, view$crs))))
  if (!is.null(spec$learner_factory)) {
    settings$factory_configuration <- model_realized_identity("mlr3-factory", mlr3_learner_settings(learner))
  }
  list(data = data, snapshot = model_data_snapshot(data), learner = learner,
       task = task, backend = backend, settings = settings,
       learner_weights = if (!is.null(weights) && "diagnostics" %in% spec$retain) {
         as.data.frame(task$weights_learner)
       })
}

# Promote backend-reported fit or prediction errors into the shared
# phase-condition handling.
mlr3_check_errors <- function(learner, stage) {
  conditions <- learner$errors
  if (is.data.frame(conditions) && nrow(conditions)) {
    stop("mlr3 ", stage, " reported an error: ", paste(conditions$msg, collapse = "; "))
  }
}

# Train the cloned learner on exactly the supplied outer-training row IDs.
mlr3_train_backend <- function(spec, input, weights) {
  learner <- input$learner
  learner$train(input$task, row_ids = input$backend$rows$backend_id)
  mlr3_check_errors(learner, "fit")
  if (is.null(learner$model)) {
    stop("The mlr3 learner did not return a fitted model.")
  }
  learner
}

# Check which backend training rows were used and translate retained IDs back
# to package training occurrences.
mlr3_fit_evidence <- function(spec, model, input, view) {
  expected <- input$backend$rows$backend_id
  stored <- model$state$train_task$row_ids
  current <- input$task$row_ids
  changed <- !identical(current, expected) || (!is.null(stored) && !identical(stored, expected))
  settings <- list(learner_id = model$id, predict_type = model$predict_type,
    parameters = mlr3_canonical_settings(model$state$param_vals),
    task_rows_modified = !identical(current, expected),
    stored_training_rows = if (is.null(stored)) "unknown" else if (identical(stored, expected)) {
      "supplied"
    } else "changed")
  artifacts <- list()
  preprocessing <- model_artifact <- NULL
  if (inherits(model, "AutoTuner")) {
    tuning <- model$tuning_result
    if (!is.null(tuning) && nrow(tuning)) {
      settings$selected_parameters <- mlr3_canonical_settings(tuning$learner_param_vals[[1L]])
    }
    if ("tuning" %in% spec$retain) {
      artifacts$tuning <- model$tuning_instance
    }
    # Keep the fitted final learner as the model artifact. The wrapper can
    # embed an otherwise unrequested tuning instance and benchmark archive.
    if ("model" %in% spec$retain) {
      model_artifact <- model$learner
    }
  }
  if (inherits(model, "GraphLearner") && "preprocessing" %in% spec$retain) {
    preprocessing <- model$graph_model
  }
  if ("diagnostics" %in% spec$retain) {
    artifacts$diagnostics <- list(training_rows = input$backend$rows, crs = input$backend$crs,
      feature_names = input$task$feature_names, col_roles = input$task$col_roles,
      learner_weights = input$learner_weights,
      current_row_ids = current, stored_row_ids = stored, log = as.data.frame(model$log))
  }
  list(effective = NULL, settings = settings, artifacts = artifacts, preprocessing = preprocessing,
       model_artifact = model_artifact,
       external_effect = if (changed) "changed",
       internal_subsampling = if (inherits(model, "AutoTuner")) list(inner_resampling = TRUE))
}

# Build the independent backend prediction input with the fitted predictor
# columns and new occurrence IDs.
mlr3_predict_backend <- function(spec, view, fitted) {
  backend <- fitted$backend
  backend$rows <- mlr3_occurrence_rows(view)
  data <- view$data[backend$features]
  a <- backend$class_levels
  # The backend gets an empty target of the appropriate type. Genuine
  # held-out outcomes never enter its Task, including for graph prediction.
  data[[spec$response]] <- if (is.null(a)) rep(NA_real_, nrow(data)) else {
    factor(rep(NA_character_, nrow(data)), levels = a)
  }
  deployment <- identical(view$role, "deployment")
  role <- if (deployment) "deployment" else "test"
  task <- mlr3_make_task(data, backend, spec$response, backend$event, role)
  learner <- if (deployment) fitted$model$clone(deep = TRUE) else fitted$model
  prediction <- learner$predict(task, row_ids = backend$rows$backend_id)
  mlr3_check_errors(learner, "prediction")
  list(prediction = prediction, rows = backend$rows, class_levels = a,
       predict_type = learner$predict_type)
}

# Reorder mlr3 predictions by backend row ID and translate them into the
# package prediction schema.
mlr3_normalize_prediction <- function(spec, output, keys) {
  prediction <- output$prediction
  ids <- prediction$row_ids
  expected <- output$rows
  accepted <- match(ids, expected$backend_id)
  if (!is.numeric(ids) || !is.null(dim(ids)) || length(ids) != nrow(expected) ||
      anyNA(accepted) || anyDuplicated(accepted) || !identical(expected$task_id, keys)) {
    stop("mlr3 prediction row IDs do not exactly match the supplied backend occurrences.")
  }
  metadata <- list(task_id = expected$task_id[accepted])
  primary <- prediction$response
  auxiliary <- NULL
  if (!is.null(output$class_levels)) {
    a <- output$class_levels
    if (output$predict_type == "prob") {
      prob <- prediction$prob
      if (!is.matrix(prob) || !is.numeric(prob) || nrow(prob) != length(ids) ||
          ncol(prob) != 2L || !setequal(colnames(prob), a) || !spec$event_level %in% a) {
        stop("mlr3 probabilities must have two columns identified by the declared class labels.")
      }
      primary <- prob[, spec$event_level]
      metadata <- c(metadata, list(kind = "probability", event_level = spec$event_level, class_levels = a))
    } else {
      label <- as.character(primary)
      if (any(!is.na(label) & !label %in% a)) {
        stop("mlr3 returned undeclared class labels.")
      }
      primary <- factor(label, levels = a)
    }
  } else if (output$predict_type == "se") {
    if (!performance_numeric(prediction$se) || length(prediction$se) != length(ids)) {
      stop("mlr3 standard errors must align with the returned row IDs.")
    }
    auxiliary <- data.frame(se = prediction$se)
  }
  normalize_model_prediction(spec, prediction_result(primary, auxiliary, metadata), keys)
}

# Provide the mlr3 implementation of the common configuration, fit, prediction
# and normalization operations.
mlr3_model_adapter <- function() {
  list(identity = mlr3_adapter_id(), configuration = mlr3_model_configuration,
    unverified = "input/learner/backend implementation, R6 environments and external state",
    # Connect shared split fitting to mlr3 task construction, training and
    # membership extraction.
    fit = function(spec, context, split_id, ...) {
      model_adapter_fit(spec, context, split_id, mlr3_fit_input, mlr3_train_backend,
                        mlr3_fit_evidence, "mlr3-model-fit", ...)
    },
    # Connect shared split prediction to the fitted mlr3 learner.
    predict = function(spec, context, split_id, fitted, normalize, role = "test", ...) {
      model_adapter_predict(spec, context, split_id, fitted, mlr3_predict_backend, normalize,
                            "mlr3-prediction-input", "mlr3-prediction-output", role, ...)
    },
    normalize = mlr3_normalize_prediction)
}
