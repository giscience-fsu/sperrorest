# Final fitting and deployment. Prepare and check final fitting and deployment
# prediction inputs, including response separation and native spatial
# representations.

# Construct ordered row and task identities for the independent final-training
# or deployment population.
final_model_rows <- function(registry, role) {
  ids <- canonical_text(registry$obs_id)
  if (!length(ids)) {
    stop("Supply at least one ", role, " row.")
  }
  shift_keys(ids, "Model input IDs")
  # Callback occurrence keys are local to this operation. There is no split
  # or repetition, and the same user ID can be used in either population.
  data.frame(task_id = ids, obs_id = ids, occurrence = seq_along(ids), role = role,
             stringsAsFactors = FALSE)
}

# Recover the native rows and build the model input view used for final
# fitting and independent prediction.
final_model_view <- function(spec, registry, tasks, outcomes, role) {
  native <- registry_native(registry)
  snapshot <- model_registry_view(native, registry, tasks$occurrence)
  training <- role == "train"
  if (training && !all(outcomes %in% names(snapshot$attributes))) {
    stop("The training model view does not contain its declared outcome columns.")
  }
  if (!is.null(spec$predictors) &&
      (any(spec$predictors %in% outcomes) || !all(spec$predictors %in% names(snapshot$attributes)))) {
    stop("Declared predictors must be present user columns distinct from the outcomes.")
  }
  representation <- if (training) spec$model_data else spec$pred_data
  data <- if (representation == "native") native else snapshot$attributes
  view <- model_ordered_view(spec, data, tasks, outcomes, registry$xy, snapshot$crs, role, !training)
  view$role <- role
  view
}

# Record predictor types and factor levels for checking independent deployment
# inputs against the final fit.
final_feature_schema <- function(attributes) {
  lapply(attributes, function(x) {
    list(type = if (performance_numeric(x)) "numeric" else class(x), levels = levels(x))
  })
}

# Determine the predictor columns actually required by the final formula or
# fitted backend and retain their input schema.
final_model_schema <- function(spec, input, fitted) {
  attrs <- model_attributes(fitted$supplied$data)
  required <- fitted$backend$features
  if (!is.null(spec$formula)) {
    terms <- stats::delete.response(stats::terms(spec$formula, data = attrs))
    required <- intersect(all.vars(terms), setdiff(names(attrs), input$outcomes))
  }
  columns <- setdiff(names(attrs), input$outcomes)
  if (!is.null(required)) {
    columns <- intersect(columns, required)
  }
  raw <- model_attributes(input$data)
  raw <- raw[intersect(names(raw), c(spec$predictors, required))]
  native <- if (spec$pred_data == "native" && !is.null(model_geometry(input$data))) {
    list(class = class(input$data), crs = input$crs)
  }
  list(input = final_feature_schema(raw), prepared = final_feature_schema(attrs[columns]),
       required = required, native = native)
}

# Validate presence and compatibility of the required final predictors before
# calling the deployment adapter.
final_check_features <- function(attributes, schema, required) {
  missing <- setdiff(required, names(attributes))
  if (length(missing)) {
    stop("Missing required deployment predictors: ", paste(missing, collapse = ", "), ".")
  }
  for (name in intersect(names(schema), names(attributes))) {
    a <- schema[[name]]
    b <- final_feature_schema(attributes[name])[[1L]]
    if (!identical(a$type, b$type)) {
      stop("Incompatible deployment predictor type for '", name, "'.")
    }
    if (length(setdiff(b$levels, a$levels)) ||
        (identical(a$type, c("ordered", "factor")) &&
         !identical(b$levels, intersect(a$levels, b$levels)))) {
      stop("Incompatible deployment factor levels for '", name, "'.")
    }
  }
  invisible(TRUE)
}

# Record observed response labels and binary applicability for checking
# probabilistic deployment metadata.
final_response_schema <- function(x) {
  labels <- if (is.factor(x)) levels(x) else unique(x[!is.na(x)])
  binary <- length(labels) <= 2L
  list(binary = binary, labels = if (binary) {
    if (is.factor(x)) x[integer()] else labels
  })
}

# Reject probability or event declarations incompatible with the response
# schema of the final fit.
final_check_response <- function(result, schema) {
  if (identical(result$metadata$kind, "probability") && !schema$binary) {
    stop("Binary probabilities disagree with the nonbinary training response.")
  }
  prediction_check_response(result, schema$labels)
}

# Replay recorded phase conditions as appropriate for the interactive
# final-fit interface.
final_model_conditions <- function(execution, label) {
  for (step in names(execution$phases)) {
    phase <- execution$phases[[step]]
    for (record in phase$warnings) {
      warning(label, " (", step, "): ", record$message, call. = FALSE)
    }
    if (phase$status == "failed") {
      message <- paste0(label, " (", step, "): ", phase$error$message)
      if (step != "fit_evidence") {
        stop(message, call. = FALSE)
      }
      warning(message, call. = FALSE)
    }
  }
}

# Determine whether final fitting or prediction uses an explicit seed, a
# specification seed, or the caller's RNG.
final_model_rng <- function(seed, default, stage) {
  source <- "argument"
  if (is.null(seed)) {
    seed <- if (length(default)) default
    source <- if (is.null(seed)) "generated" else "specification"
  }
  if (!is.null(seed) && (!performance_numeric(seed) || length(seed) != 1L ||
      is.na(seed) || seed < 0 || seed > .Machine$integer.max || seed != floor(seed))) {
    stop("Supply a finite integer seed in [0, 2147483647].")
  }
  with_validation_rng({
    kinds <- c("L'Ecuyer-CMRG", "Inversion", "Rejection")
    if (is.null(seed)) {
      set.seed(NULL, kinds[1L], kinds[2L], kinds[3L])
      seed <- sample.int(.Machine$integer.max, 1L)
    }
    # Derive a stage-specific seed independently of the validation split manifest.
    key <- design_fingerprint(paste0("final-model-", stage, "-rng"), 1L)
    mask <- strtoi(substr(key, 1L, 7L), 16L) * 8 + strtoi(substr(key, 8L, 8L), 16L) %% 8L
    set.seed(bitwXor(as.integer(seed), as.integer(mask)), kinds[1L], kinds[2L], kinds[3L])
    list(version = 1L, master_seed = as.integer(seed), source = source, kinds = kinds,
         state = get(".Random.seed", .GlobalEnv, inherits = FALSE))
  })
}

# A serialized S3 learner can require its namespace to register prediction
# methods in a fresh session. Initialization is outside the operation stream.
final_model_namespaces <- function(spec) {
  with_validation_rng({
    for (package in spec$packages) {
      loadNamespace(package)
    }
  })
}
