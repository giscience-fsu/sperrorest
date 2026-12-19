# Learner adapters and imports. Run preparation, fit, prediction and optional
# result extraction in declared phases. Capture conditions and separate
# optional artifact failures from unusable predictions.

# Evaluate one operation, collecting warnings and any error as structured
# phase information alongside its returned value.
model_call <- function(fun) {
  warnings <- list()
  failed <- FALSE
  result <- tryCatch(withCallingHandlers(fun(), warning = function(condition) {
    warnings[[length(warnings) + 1L]] <<- condition
    invokeRestart("muffleWarning")
  }), error = function(condition) {
    failed <<- TRUE
    condition
  })
  if (failed) {
    return(list(value = NULL, phase = prediction_phase("failed", error = result, warnings = warnings)))
  }
  list(value = result, phase = prediction_phase("success", warnings = warnings))
}

# Evaluate operations in order, passing each phase the values already produced.
# Retain a status, warnings and any error for the parent collector and run
# reports. Failure to extract an optional artifact need not invalidate a fit.
model_operations <- function(steps, optional = character()) {
  values <- list()
  phases <- lapply(steps, function(step) prediction_phase("not_run"))
  failed <- NULL
  for (name in names(steps)) {
    if (is.null(steps[[name]])) {
      next
    }
    attempt <- model_call(function() steps[[name]](values))
    phases[[name]] <- attempt$phase
    values[name] <- list(attempt$value)
    if (attempt$phase$status == "failed" && !name %in% optional) {
      failed <- name
      break
    }
  }
  list(values = values, phases = phases, failed = failed)
}

# Summarize the required operations separately from optional artifact
# operations that may fail independently.
model_primary_phase <- function(operations, main, optional = character()) {
  phases <- operations$phases[!names(operations$phases) %in% optional]
  warnings <- unlist(lapply(phases, `[[`, "warnings"), recursive = FALSE, use.names = FALSE)
  result <- if (is.null(operations$failed)) phases[[main]] else phases[[operations$failed]]
  result$warnings <- warnings
  result
}

# Choose the most advanced usable training view from preprocessing,
# preparation or the original input.
model_training_view <- function(values) {
  if (!is.null(values$preprocess_train)) {
    return(values$preprocess_train$view)
  }
  if (!is.null(values$prepare)) {
    return(values$prepare$view)
  }
  values$training_input
}

# Align learner fitting weights to the supplied training occurrences,
# independently of assessment weights.
model_fit_masses <- function(spec, view) {
  source <- if (is.null(spec$fit_weights)) "model_args" else "callback"
  values <- if (is.null(spec$fit_weights)) spec$model_args[["weights"]] else
    spec$fit_weights(view$data, view$tasks)
  if (!performance_numeric(values) || length(values) != nrow(view$tasks)) {
    stop("Model-fitting weights require one numeric value per supplied training occurrence.")
  }
  if (!is.null(names(values))) {
    values <- shift_keyed_vector(values, view$tasks$task_id, "Model-fitting weights")
  }
  values <- check_buffer_masses(values, nrow(view$tasks), "Model-fitting weights")
  list(values = values, evidence = list(source = source, count = length(values),
    positive = sum(values > 0), total = sum(values),
    id = design_fingerprint("model-fitting-masses",
      prediction_payload(list(view$tasks$task_id, values)))))
}

# Validate the learner's report of effective training draws, metadata and
# optional artifacts.
model_fit_evidence <- function(callback, model, view) {
  x <- callback(model, view$data, view$tasks)
  check_model_arguments(x, character(), "Fit evidence")
  if (any(!names(x) %in% c("effective", "settings", "internal_subsampling", "artifacts"))) {
    stop("Unknown fit evidence field.")
  }
  for (field in c("settings", "internal_subsampling")) {
    if (!is.null(x[[field]])) {
      prediction_declaration(x[[field]], paste("Realized fit", field))
    }
  }
  effective <- prediction_membership(x$effective, nrow(view$tasks))
  if (identical(effective, "planned")) {
    stop("Effective membership evidence must explicitly identify supplied positions.")
  }
  list(effective = if (!is.null(effective)) view$tasks$occurrence[effective],
       settings = x$settings, internal_subsampling = x$internal_subsampling,
       artifacts = model_artifacts(x$artifacts))
}

# Run the shared ordered fitting operations, retaining supplied data, reported
# effective membership and conditions for later verification.
model_adapter_fit <- function(spec, context, split_id, prepare_fit, train, fit_evidence, domain,
                              training_input = NULL, fit_rng = NULL) {
  has_weights <- !is.null(spec$fit_weights) || "weights" %in% names(spec$model_args)
  steps <- list(
    # Obtain the original training population before callbacks can change its
    # rows.
    training_input = function(values) {
      if (is.null(context$job_versions)) {
        for (package in spec$packages) {
          loadNamespace(package)
        }
      }
      if (is.null(training_input)) model_input(spec, context, split_id, "train") else training_input()
    },
    prepare = if (!is.null(spec$prepare)) function(values) {
      model_transform(values$training_input, spec$prepare)
    },
    preprocess_fit = if (!is.null(spec$preprocess$fit)) function(values) {
      view <- model_training_view(values)
      spec$preprocess$fit(view$data, view$tasks)
    },
    preprocess_train = if (!is.null(spec$preprocess)) function(values) {
      view <- model_training_view(values)
      model_transform(view, function(data, tasks) {
        spec$preprocess$apply(data, values$preprocess_fit, "train", tasks)
      }, spec$preprocess$effect)
    },
    fit_weights = if (has_weights) function(values) {
      model_fit_masses(spec, model_training_view(values))
    },
    # Use the adapter to turn the transformed training view into backend
    # input.
    fit_input = function(values) {
      prepare_fit(spec, model_training_view(values), values$fit_weights$values)
    },
    # Fit on the prepared input with the training weights computed for these
    # draws.
    fit = function(values) train(spec, values$fit_input, values$fit_weights$values),
    fit_evidence = if (!is.null(fit_evidence)) function(values) {
      fit_evidence(spec, values$fit, values$fit_input, model_training_view(values))
    })
  operations <- model_operations(steps, optional = "fit_evidence")
  values <- operations$values
  supplied <- model_training_view(values)
  if (!"fit" %in% names(values)) {
    supplied <- NULL
  }
  if (!is.null(supplied)) {
    supplied$data <- values$fit_input$data
  }
  evidence <- values$fit_evidence
  if (!is.null(context$job_rng) &&
      identical(evidence$effective, seq_len(context$design$splits$n_train[
        prediction_split_position(context, split_id)]))) {
    evidence$effective <- "planned"
  }
  package_versions <- context$job_versions
  if (is.null(package_versions)) {
    package_versions <- model_package_versions(unique(c("sperrorest", "stats", spec$packages)))
  }
  execution <- list(spec_id = spec$provenance$spec_id, adapter_id = spec$provenance$adapter_id,
    package_versions = package_versions, r_version = as.character(getRversion()),
    unverified_spec = spec$provenance$unverified)
  fit_settings <- list(
    spec_id = execution$spec_id, split_id = split_id,
    supplied = if (!is.null(supplied)) supplied$tasks$task_id,
    data = values$fit_input$snapshot,
    seed = spec$seed, rng = base::RNGkind(), packages = package_versions,
    prepare = values$prepare$settings,
    preprocessing = values$preprocess_train$settings, state = values$preprocess_fit,
    weights = values$fit_weights$evidence,
    effective = evidence$effective, realized = evidence$settings,
    internal_subsampling = evidence$internal_subsampling)
  if (!is.null(values$fit_input$settings)) {
    fit_settings$backend <- values$fit_input$settings
  }
  if (!is.null(context$job_rng)) {
    fit_settings$seed <- NULL
    fit_settings$stream <- context$job_rng$fit
  }
  if (!is.null(fit_rng)) {
    fit_settings$seed <- NULL
    fit_settings$stream <- fit_rng
  }
  fit_identity <- model_realized_identity(domain, fit_settings)
  realized <- fit_settings[!names(fit_settings) %in% c("data", "state", "supplied")]

  state <- if (is.null(evidence$preprocessing)) values$preprocess_fit else evidence$preprocessing
  training_columns <- if (!is.null(supplied)) {
    setdiff(names(values$fit_input$snapshot$attributes), supplied$outcomes)
  }
  list(model = values$fit, state = state, supplied = supplied, backend = values$fit_input$backend,
       training_columns = training_columns,
       weights = values$fit_weights$values, preparation = values$prepare,
       preprocessing = values$preprocess_train, evidence = evidence,
       split_id = split_id, context_id = context$identity, execution = execution,
       provenance = c(fit_identity, list(settings = realized)),
       status = model_primary_phase(operations, "fit", "fit_evidence"),
       phases = operations$phases)
}

# Run the shared ordered prediction operations on a prepared input or the
# selected split role, and retain checks on returned predictions.
model_adapter_predict <- function(spec, context, split_id, fitted, predict, normalize,
                                  input_domain, output_domain, role = "test",
                                  prediction_input = NULL, check_view = NULL,
                                  check_output = NULL) {
  if (is.null(prediction_input)) {
    if (!identical(fitted$split_id, split_id) || !identical(fitted$context_id, context$identity) ||
        !identical(fitted$execution$spec_id, spec$provenance$spec_id)) {
      stop("The prediction context does not match the fitted split and specification.")
    }
    # Select the intended prediction population or the training occurrences
    # supplied to the fit when requesting training predictions.
    prediction_input <- function() {
      membership <- if (role == "train") fitted$supplied$tasks$occurrence else "planned"
      model_input(spec, context, split_id, role, membership, for_prediction = TRUE)
    }
    # Check that normalized predictions correspond to the intended ordered
    # split rows before accepting them.
    check_output <- function(result, view) {
      split <- prediction_split_position(context, split_id)
      rows <- if (role == "test") planned_fold(context$design, split)$test else {
        prediction_occurrences(context, split, role, view$tasks$occurrence)$rows
      }
      prediction_check_response(result, context$design$registry$attributes[[context$response]][rows])
    }
  }
  can_fit <- identical(fitted$status$status, "success")
  steps <- list(
    prediction_input = if (can_fit) function(values) prediction_input(),
    preprocess_test = if (can_fit && !is.null(spec$preprocess)) function(values) {
      model_transform(values$prediction_input, function(data, tasks) {
        spec$preprocess$apply(data, fitted$state, "test", tasks)
      }, spec$preprocess$effect)
    },
    prediction_ready = if (can_fit) function(values) {
      view <- model_test_view(values)
      snapshot <- model_data_snapshot(view$data)
      if (!is.null(check_view)) {
        check_view(snapshot$attributes)
      }
      snapshot
    },
    predict = if (can_fit) function(values) {
      view <- model_test_view(values)
      if (!nrow(view$tasks)) {
        return(NULL)
      }
      predict(spec, view, fitted)
    },
    normalize = if (can_fit) function(values) {
      view <- model_test_view(values)
      if (!nrow(view$tasks)) {
        return(NULL)
      }
      result <- normalize(spec, values$predict, view$tasks$task_id)
      check_output(result, view)
      result
    })
  operations <- model_operations(steps)
  values <- operations$values
  view <- model_test_view(values)
  supplied <- if ("predict" %in% names(values)) view
  status <- model_primary_phase(operations, "normalize")
  if (is.null(values$normalize) && status$status == "success") {
    status$status <- "not_run"
    operations$phases$predict <- prediction_phase("not_run")
    operations$phases$normalize <- prediction_phase("not_run")
  }
  evidence <- model_prediction_effect(fitted, values$preprocess_test)
  settings <- values$preprocess_test$settings
  input_identity <- model_realized_identity(input_domain, list(
    spec_id = spec$provenance$spec_id, split_id = split_id,
    keys = if (!is.null(supplied)) supplied$tasks$task_id, effect = evidence,
    settings = settings, data = values$prediction_ready))
  output_id <- if (!is.null(values$normalize)) {
    design_fingerprint(output_domain,
      prediction_payload(list(1L, supplied$tasks$task_id, unclass(values$normalize))))
  }
  list(output = values$normalize, supplied = supplied, transformed = values$preprocess_test,
       status = status, phases = operations$phases, evidence = evidence,
       provenance = c(input_identity, list(settings = settings, output_id = output_id)))
}

# Use the preprocessed test data when available, otherwise retain the original
# independent prediction input.
model_test_view <- function(values) {
  if (!is.null(values$preprocess_test)) values$preprocess_test$view else values$prediction_input
}

# Combine declared and observed transformations to describe which descriptor
# inputs may have changed.
model_prediction_effect <- function(fitted, transformed) {
  # A declaration from an external learner does not prove that the covariates
  # or training rows used by a descriptor were unchanged.
  effects <- list(training_prepare = fitted$preparation$effect,
    training_preprocess = fitted$preprocessing$effect, prediction_preprocess = transformed$effect)
  if (!is.null(fitted$backend$internal_effect)) {
    effects$backend <- fitted$backend$internal_effect
  }
  if (!is.null(fitted$evidence$external_effect)) {
    effects$backend_reference <- fitted$evidence$external_effect
  }
  kind <- unlist(effects[names(effects) != "backend"], use.names = FALSE)
  compatible <- if ("changed" %in% kind) "transformed" else if (all(kind == "unchanged")) "unchanged"
  list(declarations = effects, compatibility = compatible)
}

# Combine fit and prediction artifacts under the requested retention policy
# independently of the raw predictions.
merge_model_artifacts <- function(spec, fitted, prediction) {
  model <- if (is.null(fitted$evidence$model_artifact)) fitted$model else fitted$evidence$model_artifact
  available <- c(list(model = model, preprocessing = fitted$state),
    fitted$preparation$artifacts, fitted$preprocessing$artifacts,
    fitted$evidence$artifacts, prediction$transformed$artifacts)
  # Later phases can also report an artifact of the same kind. Keep these
  # by phase rather than silently replacing an earlier result.
  multiple <- intersect(unique(names(available)[duplicated(names(available))]), spec$retain)
  out <- available[!duplicated(names(available)) & names(available) %in% spec$retain]
  for (field in multiple) {
    out[[field]] <- list(prepare = fitted$preparation$artifacts[[field]],
      preprocess_train = fitted$preprocessing$artifacts[[field]],
      evidence = fitted$evidence$artifacts[[field]],
      preprocess_test = prediction$transformed$artifacts[[field]])
  }
  out[!vapply(out, is.null, logical(1))]
}

# This is a private single-split bridge, deliberately independent of the
# legacy workers, assessment weights and downstream metrics.
# Standalone adapter boundary for worker and profiling probes without a run
# manifest. Use the declared specification seed when present.
run_model_split <- function(spec, context, split_id) {
  verify_model_spec(spec)
  adapter <- model_adapter(spec)
  # Invoke the selected adapter with the prepared split, allowing the caller
  # to wrap the invocation in its declared RNG stream.
  execute <- function() execute_model_split(spec, context, split_id, adapter)
  if (!length(spec$seed)) {
    return(execute())
  }
  with_design_seed(spec$seed, execute())
}

# Fit and predict for one split, preserving separate fit, test and optional
# training prediction phases.
execute_model_split <- function(spec, context, split_id, adapter,
                                training_predictions = FALSE, execution_entry = NULL) {
  split <- prediction_split_position(context, split_id)
  sizes <- context$design$splits[split, , drop = FALSE]
  streams <- context$job_rng
  # Evaluate a split operation in its assigned role-specific stream when the
  # run supplied one.
  stage <- function(expr, role) {
    if (is.null(streams)) {
      return(force(expr))
    }
    with_validation_rng(expr, streams[[role]])
  }
  fitted <- stage(adapter$fit(spec, context, split_id), "fit")
  prediction <- stage(adapter$predict(spec, context, split_id, fitted, adapter$normalize), "test")
  training <- if (training_predictions) {
    stage(adapter$predict(spec, context, split_id, fitted, adapter$normalize, role = "train"), "train")
  }
  callback <- if (!is.null(fitted$preparation)) fitted$preparation$view else fitted$preprocessing$view
  train <- list(callback = model_membership_slots(callback, sizes$n_train),
                fit = model_membership_slots(fitted$supplied, sizes$n_train),
                effective = fitted$evidence$effective)
  if (training_predictions) {
    train$supplied <- model_membership_slots(training$supplied, sizes$n_train)
    train$output <- training$output
  }
  test <- list(callback = model_membership_slots(prediction$transformed$view, sizes$n_test),
               supplied = model_membership_slots(prediction$supplied, sizes$n_test),
               output = prediction$output, input = prediction$evidence$compatibility)
  phases <- list(fit = fitted$status, test_prediction = prediction$status)
  realized <- list(version = 1L, fit = fitted$provenance, prediction = prediction$provenance,
                   transformation = prediction$evidence)
  execution <- fitted$execution
  if (!is.null(execution_entry)) {
    execution <- c(execution, execution_entry)
    realized$version <- 2L
    realized$rng <- streams[c("fit", "test")]
    changes <- list(training_prepare = fitted$preparation$changed_columns,
      training_preprocess = fitted$preprocessing$changed_columns,
      prediction_preprocess = prediction$transformed$changed_columns)
    effects <- prediction$evidence$declarations[names(changes)]
    if (any(lengths(changes)) || any(unlist(effects) %in% c("changed", "algorithm_only", "unknown"))) {
      realized$version <- 3L
      realized$changed_columns <- changes
    }
  }
  if (training_predictions) {
    phases$train_prediction <- training$status
    realized$training_prediction <- training$provenance
    realized$rng$train <- streams$train
  }
  record <- new_prediction_record(context, split_id, train = train, test = test, phases = phases,
                                  execution = execution, realized = realized)
  training_phases <- if (length(training$phases)) {
    stats::setNames(training$phases, paste0("train_", names(training$phases)))
  }
  list(record = record, phases = c(fitted$phases, prediction$phases, training_phases),
       fitting = record$realized$fit, prediction = prediction$provenance,
       training_columns = fitted$training_columns,
       artifacts = merge_model_artifacts(spec, fitted, prediction),
       instance = list(id = tempfile("sperrorest-execution-"), pid = Sys.getpid()))
}
