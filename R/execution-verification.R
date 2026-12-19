# Validation execution. Check job plans and returned prediction evidence for
# consistent model, split, data and scientific fingerprints before reuse.

# Hash the execution declarations independently of their stored checksum
# field.
validation_manifest_id <- function(manifest) {
  design_fingerprint("validation-execution-manifest",
    prediction_payload(manifest[names(manifest) != "id"]))
}

# Record each verified model configuration in stable UTF-8 key order for the
# execution plan.
validation_manifest_models <- function(models) {
  keys <- sort(enc2utf8(names(models)), method = "radix")
  lapply(models[keys], function(spec) {
    list(configuration = spec$provenance,
         versions = model_package_versions(unique(c("sperrorest", "stats", spec$packages))),
         model_data = spec$model_data, pred_data = spec$pred_data, declared_seed = spec$seed)
  })
}

# Check that the rehydrated worker's scientific declarations, models and
# design match their expected identities.
verify_transported_validation_plan <- function(plan) {
  manifest <- plan$manifest
  models <- plan$models
  if (!identical(manifest$version, 1L) || !is.null(manifest$origin) ||
      !identical(manifest$id, validation_manifest_id(manifest)) ||
      !is.logical(manifest$training_predictions) || length(manifest$training_predictions) != 1L ||
      is.na(manifest$training_predictions) || !is.list(models) || !length(models) ||
      length(names(models)) != length(models)) {
    stop("Invalid transported validation manifest.")
  }
  shift_keys(names(models), "Transported model entries")
  context <- prediction_context(plan$context$design, plan$context$response)
  if (!identical(plan$context$identity, context$identity) ||
      !identical(manifest$source, context$identity)) {
    stop("Transported validation context disagrees with the manifest source.")
  }
  for (spec in models) {
    verify_model_spec(spec)
  }
  dependencies <- unique(unlist(lapply(models, function(spec) spec$packages), use.names = FALSE))
  if (!identical(dependencies, plan$dependencies)) {
    stop("Transported dependencies disagree with the model specifications.")
  }
  for (package in dependencies) {
    loadNamespace(package)
  }
  if (!identical(manifest$models, validation_manifest_models(models))) {
    stop("Model specifications or local package versions disagree with the validation manifest.")
  }
  verify_validation_rng(manifest$rng, context$design$splits$split_id, models)
  context
}

# These comparisons bind duplicate declarations at trust boundaries. They
# cannot authenticate an opaque learner or establish how a worker ran it.
verify_record_manifest <- function(record, manifest, model, split) {
  if (!identical(record$identity, manifest$source) ||
      !identical(record$split$split_id, split)) {
    stop("Prediction record split or source disagrees with the validation manifest.")
  }
  entry <- manifest$models[[model]]
  if (identical(manifest$origin, "imported")) {
    expected <- list(origin = "imported", schema = 1L, model_entry = model,
                     declaration_id = entry$configuration$id)
    output <- record$batches$test$output
    metadata <- if (length(manifest$metadata)) manifest$metadata
    if (!identical(record$execution, expected) ||
        !identical(record$realized$import_schema, manifest$import_schema) ||
        !identical(record$realized$external$input_context, manifest$inputs) ||
        !identical(record$realized$transformation$declarations, import_input_declarations(manifest$inputs)) ||
        (!is.null(output) && !identical(output$metadata, metadata))) {
      stop("Imported prediction record disagrees with its validation manifest declarations.")
    }
  } else {
    spec <- entry$configuration
    expected <- list(spec_id = spec$spec_id, adapter_id = spec$adapter_id,
      package_versions = entry$versions, r_version = manifest$rng$r_version,
      unverified_spec = spec$unverified, model_entry = model)
    if (!identical(record$execution, expected)) {
      stop("Prediction record model, adapter or software disagrees with the validation manifest.")
    }
    stream <- manifest$rng$states[[split]][[model]]
    fit <- record$realized$fit$settings
    roles <- if (isTRUE(manifest$training_predictions)) c("fit", "test", "train") else c("fit", "test")
    if (is.null(stream) || !identical(record$realized$rng, stream[roles]) ||
        !identical(fit$stream, stream$fit) || !identical(fit$spec_id, spec$spec_id) ||
        !identical(fit$split_id, split) || !identical(fit$packages, entry$versions) ||
        (!isTRUE(manifest$training_predictions) &&
          (!is.null(record$batches$train) || !identical(record$phases$train_prediction$status, "not_run")))) {
      stop("Prediction record fitting or assigned RNG evidence disagrees with the validation manifest.")
    }
  }
  invisible(TRUE)
}

# Reconstruct the data and split lookup from the execution declarations and
# verify the referenced design.
validation_manifest_context <- function(manifest, design, models) {
  if (!identical(manifest$version, 1L) ||
      !(is.null(manifest$origin) || identical(manifest$origin, "imported")) ||
      !identical(manifest$id, validation_manifest_id(manifest)) || !length(models) ||
      length(models) != length(manifest$models) || !setequal(models, names(manifest$models))) {
    stop("Invalid validation run identity.")
  }
  shift_keys(models, "Model entries")
  context <- prediction_context(design, manifest$source$response)
  if (!identical(context$identity, manifest$source)) {
    stop("Validation run design disagrees with the manifest source.")
  }
  for (model in models) {
    entry <- manifest$models[[model]]
    if (identical(manifest$origin, "imported") &&
        (!identical(manifest$import_schema, 1L) || !prediction_label(manifest$inputs) ||
          !manifest$inputs %in% c("unchanged", "changed", "unknown") ||
          !identical(entry$configuration$id, external_model_declaration_id(entry$declaration)))) {
      stop("Invalid imported model declaration in the validation manifest.")
    }
    if (is.null(manifest$origin) &&
        (!prediction_label(entry$configuration$spec_id) ||
          !identical(entry$configuration$adapter_id, design_fingerprint("model-adapter",
            prediction_payload(entry$configuration$adapter))))) {
      stop("Invalid model or adapter declaration in the validation manifest.")
    }
  }
  context
}

# Verify a stored run's model and manifest information before using its
# retained prediction collections.
validation_run_context <- function(run) {
  manifest <- run$manifest
  models <- names(run$predictions)
  if (!inherits(run, "sperrorestrun") || !identical(run$version, 1L) ||
      length(models) != length(run$predictions) ||
      !identical(run$id, validation_run_id(manifest, run$predictions))) {
    stop("Invalid validation run identity.")
  }
  context <- validation_manifest_context(manifest, run$design, models)
  for (model in models) {
    collection <- run$predictions[[model]]
    if (!identical(collection$source, context$identity) ||
        !identical(collection$expected_tasks, context$design$tasks)) {
      stop("Prediction collection does not match the validation manifest source or expected task coverage.")
    }
    for (split in names(collection$records)) {
      verify_record_manifest(collection$records[[split]], manifest, model, split)
    }
  }
  context
}
