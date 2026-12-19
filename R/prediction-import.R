# Retained predictions. Map externally supplied held-out predictions to a
# verified design while distinguishing declared and original execution
# information.

#' Import externally generated held-out predictions
#'
#' @param design Verified [validation_design()] with an explicit observation ID
#'   column and the original ordered train and test partitions.
#' @param predictions Data frame with one row per returned occurrence. Required
#'   columns are `task_id`, `prediction`, and either `obs_id` or `row_id`.
#'   `task_id` comes from `design$tasks` and distinguishes repeated draws.
#'   `obs_id` is the stable observation label. `row_id` is an external key
#'   resolved using `row_map`. If both are given they must agree. Optional
#'   `observed` values are checked against the registry. Other columns are
#'   typed auxiliary predictions. A row with a missing value is still a return.
#' @param response The assessment response column in the registry.
#' @param memberships Named list keyed by `design$splits$split_id`. Each
#'   recorded split requires ordered `train` and `test` vectors of original
#'   observation IDs, or external row IDs when using `row_map`. For compact
#'   sorted training sets, supply `train = list(exclude = ids)` to specify
#'   inclusion in registry order after exclusions. Each split may also declare
#'   `fit`, `effective` and `prediction_supplied` as ordered positions within
#'   the split's planned occurrences, or `"planned"` for all in planned order.
#'   Effective membership requires a supplied fitting membership. Use
#'   `fit_weights` for explicitly retained nonnegative fitting weights, aligned
#'   to `fit` in supplied order. When backend fitting weights are also
#'   available, both sources must agree. All-zero weights can document an
#'   unsuccessful or unknown fit without returns. Optional `fit_phase` and
#'   `prediction_phase` lists accept
#'   `status`, `error` and `warnings`. Status is one of `"unknown"`,
#'   `"success"`, `"failed"` or `"not_run"`. An optional `evidence` list
#'   records further source declarations per split.
#' @param row_map Optional data frame with unique `row_id` and `obs_id`
#'   columns. An ID is a nonempty character label or finite number. Keep this
#'   correspondence from the original experiment. Registry positions alone do
#'   not establish it. Matching outcomes can detect contradictions. They do
#'   not independently identify observations with equal outcomes.
#' @param model Name of the single imported model entry.
#' @param metadata Prediction semantics as in [prediction_result()]. Declare
#'   binary probability orientation explicitly. Primary predictions must be on
#'   the recorded response scale. Supply any auxiliary, unit and support
#'   declarations relevant to assessment.
#' @param inputs Whether the original descriptor inputs describe the external
#'   context. Use `"unchanged"` only when there is evidence that the external
#'   predictors, geometry and support agree with the registry. Learner-internal
#'   preprocessing can be consistent with unchanged external inputs. Use
#'   `"changed"` for known external changes. Reconstruction uses original data.
#' @param provenance Named list of serializable original execution declarations,
#'   for example framework and version, model, preprocessing, tuning, environment,
#'   experiment identifier and randomization. Save relevant evidence with the
#'   original experiment. Import records its own software versions separately.
#'
#' @details Import verifies keys, ordered membership, and available responses.
#'   An omitted split has no record. A recorded split can distinguish failure,
#'   no execution, unknown execution, missing rows and missing prediction values.
#'   Omitted phase declarations mean unknown. When actual prediction input
#'   membership is unavailable, the held-out allocation supplies request
#'   coverage for the mass ledger. This convention does not confirm the backend
#'   received every requested row. Effective fitting membership remains unknown
#'   unless explicitly supported and declared. Missing returns preserve the
#'   expected validation population. Stored fitting evidence can represent
#'   an ordered subset as exclusions or reference the supplied order when
#'   effective membership was independently declared. The original order,
#'   repeated occurrences and unknown evidence remain distinguishable.
#'
#'   Use [estimate_performance()] with the imported run and compatible
#'   assessment weights. [check_task_compatibility()] distinguishes declared
#'   effective/reference evidence from assumptions. [realized_task_design()]
#'   can recover registry-backed context where the recorded evidence supports
#'   it. Known zero fitting weights without effective membership and known
#'   descriptor-relevant external transformations require further evidence.
#'   Importing predictions preserves later reassessment and does not verify
#'   original model code, environment or reproducibility. The importing
#'   process has a separate computational environment in `run$operations`.
#'   Its package and runtime metadata describe the import. The original
#'   execution environment is known only to the extent archived and declared
#'   in `provenance`.
#'
#' @return A `sperrorestrun` with an imported manifest, the verified design and
#'   one existing prediction collection. There is no fitted model or RNG
#'   allocation generated by import.
#' @seealso [import_mlr3()], [import_caret()], [import_tidymodels()],
#'   [run_validation()], [estimate_performance()],
#'   [check_task_compatibility()], [realized_task_design()]
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Schlögl, M., Waltersdorfer, L., Regner, P., Siposova, A., and Brenning, A.
#' (2026). Overcoming barriers to reproducibility in geoscientific data analysis:
#' Challenges and practical implementation strategies. Environmental Modelling
#' & Software, 200, 106962. \doi{10.1016/j.envsoft.2026.106962}
#' \url{https://rexthor.gitlab.io/reproducibility-in-geosciences/checklist.html}
#' @examples
#' d <- data.frame(id = letters[1:4], x = 1:4, y = 0, response = 2 * (1:4))
#' design <- validation_design(d, c("x", "y"), id = "id",
#'   partitions = list(list(train = 1:2, test = 3:4)))
#' forecasts <- data.frame(design$tasks[c("task_id", "obs_id")],
#'                          prediction = c(5, 6))
#' splits <- setNames(list(list(train = c("a", "b"), test = c("c", "d"))),
#'                    design$splits$split_id)
#' imported <- import_predictions(design, forecasts, "response", splits)
#' estimate_performance(imported, "mae")$estimates$estimate
#' @export
import_predictions <- function(design, predictions, response, memberships,
                               row_map = NULL, model = "external", metadata = NULL,
                               inputs = c("unknown", "unchanged", "changed"),
                               provenance = list()) {
  import_external_predictions(design, predictions, response, memberships, row_map, model,
                              metadata, match.arg(inputs), provenance)
}

# Verify the supplied design, match externally keyed rows and build native
# prediction collections with explicit import provenance.
import_external_predictions <- function(design, predictions, response, memberships,
                                        row_map, model, metadata, inputs, provenance, backend = NULL,
                                        backend_weights = NULL) {
  context <- prediction_context(design, response)
  if (!is.null(design$registry$id_scope)) {
    stop("External import requires a validation design with explicit stable observation IDs.")
  }
  if (!prediction_label(model)) {
    stop("Supply one external model entry name.")
  }
  prediction_declaration(provenance, "Original execution provenance")
  if (!is.null(metadata)) {
    prediction_declaration(metadata, "Prediction metadata")
    if (!is.null(metadata[["task_id"]]) ||
        !identical(prediction_response_context(metadata)$scale, "original")) {
      stop("Use keyed table rows and predictions on the original recorded response scale.")
    }
  }

  registry_ids <- canonical_text(design$registry$obs_id)
  map <- import_observation_map(row_map, registry_ids)
  keys <- import_prediction_keys(predictions, context, map)
  if (!length(keys)) {
    prediction_result(predictions$prediction, import_auxiliary(predictions), metadata)
  }
  split_ids <- design$splits$split_id
  if (!is.list(memberships) || is.object(memberships) ||
      (length(memberships) && length(names(memberships)) != length(memberships)) ||
      anyNA(names(memberships)) || anyDuplicated(names(memberships)) ||
      !all(names(memberships) %in% split_ids) ||
      !all(design$tasks$split_id[keys] %in% names(memberships))) {
    stop("External memberships must be keyed by known splits and cover every returned prediction.")
  }
  names_by_split <- split(seq_along(keys), design$tasks$split_id[keys])
  context$split_lookup <- validation_split_lookup(split_ids)
  # One external execution declaration per model. The import environment and
  # mapping live on the shared manifest; records bind the mapped task content.
  identity <- external_model_declaration_id(provenance)
  execution <- list(origin = "imported", schema = 1L, model_entry = model, declaration_id = identity)
  recorded <- split_ids[split_ids %in% names(memberships)]
  records <- lapply(recorded, function(split) {
    i <- prediction_split_position(context, split)
    member <- memberships[[split]]
    rows <- names_by_split[[split]]
    slots <- design$tasks$occurrence[keys[rows]]
    # Canonicalize return order without losing correspondence to the caller's
    # row identities or the order of the supplied memberships.
    order <- order(slots)
    import_prediction_record(context, i, member, predictions[rows[order], , drop = FALSE],
                             slots[order], map, metadata, inputs, execution, backend_weights)
  })
  collection <- new_prediction_collection(context, records)
  env <- list(R = as.character(getRversion()), platform = R.version$platform,
              packages = model_package_versions(c("sperrorest", backend)))
  entry <- list(configuration = list(id = identity, unverified = "original execution"),
                declaration = provenance)
  manifest <- list(version = 1L, origin = "imported", import_schema = 1L,
    source = context$identity, models = stats::setNames(list(entry), model),
    observation_map = map, metadata = metadata, inputs = inputs, import_environment = env)
  manifest$id <- validation_manifest_id(manifest)
  collections <- stats::setNames(list(collection), model)
  log <- new_validation_operations(manifest)
  log$parent <- register_validation_environment(log,
    validation_environment(backend, validation_spatial_packages(design$registry), role = "import"))
  operations <- validation_operations_snapshot(log)
  operations$original_environment <- if (is.null(provenance$environment)) "unknown" else "declared"
  structure(list(version = 1L, id = validation_run_id(manifest, collections),
    design = design, manifest = manifest, predictions = collections,
    phases = stats::setNames(list(lapply(collection$records, function(record) record$phases)), model),
    artifacts = stats::setNames(list(list()), model), attempts = list(),
    attempt_id = log$attempt_id, operations = operations), class = "sperrorestrun")
}

# Hash the model description declared by the importer independently of the
# exact raw prediction records.
external_model_declaration_id <- function(provenance) {
  design_fingerprint("external-model-declaration", prediction_payload(provenance))
}

# Normalize plain string or finite numeric keys into usable registry and
# prediction identifiers.
import_key <- function(x, label) {
  if (is.object(x) || !is.null(dim(x)) ||
      !(is.character(x) || (is.numeric(x) && all(is.finite(x)))) ||
      anyNA(x) || any(!nzchar(as.character(x)))) {
    stop(label, " must contain nonempty character labels or finite numeric keys.")
  }
  canonical_text(as.character(x))
}

# Check the explicit mapping from backend row IDs to unique original
# observation identities.
import_observation_map <- function(row_map, registry_ids) {
  if (is.null(row_map)) {
    return(NULL)
  }
  if (!is.data.frame(row_map) || anyDuplicated(names(row_map)) ||
      !setequal(names(row_map), c("row_id", "obs_id")) || !nrow(row_map)) {
    stop("Supply an observation map with unique row_id and obs_id columns.")
  }
  map <- data.frame(row_id = import_key(row_map$row_id, "Backend row IDs"),
                    obs_id = import_key(row_map$obs_id, "Mapped observation IDs"))
  if (anyDuplicated(map$row_id) || anyDuplicated(map$obs_id) ||
      !all(map$obs_id %in% registry_ids)) {
    stop("Observation mapping must be one-to-one and use known registry observation IDs.")
  }
  map[order(map$row_id, method = "radix"), , drop = FALSE]
}

# Translate retained backend membership or prediction IDs to package
# observation IDs, rejecting unmapped keys.
import_mapped_observations <- function(keys, map) {
  keys <- import_key(keys, "Membership or prediction row IDs")
  if (is.null(map)) {
    return(keys)
  }
  index <- match(keys, map$row_id)
  if (anyNA(index)) {
    stop("Unexpected backend row ID in the external memberships or predictions.")
  }
  map$obs_id[index]
}

# Compare the externally reported and registered outcomes on the assessment
# response scale.
import_same_response <- function(observed, original) {
  if (is.numeric(observed) && !is.object(observed) && is.numeric(original) && !is.object(original)) {
    return(is.null(dim(observed)) && identical(as.double(observed), as.double(original)))
  }
  if ((is.factor(observed) || is.character(observed)) &&
      (is.factor(original) || is.character(original))) {
    return(is.null(dim(observed)) &&
      identical(canonical_text(as.character(observed)), canonical_text(as.character(original))))
  }
  identical(unname(observed), unname(original))
}

# Verify the required retained prediction columns and match each row to the
# intended held-out task.
import_prediction_keys <- function(predictions, context, map) {
  if (!is.data.frame(predictions) || anyDuplicated(names(predictions)) ||
      !all(c("task_id", "prediction") %in% names(predictions)) ||
      !any(c("obs_id", "row_id") %in% names(predictions))) {
    stop("Supply a prediction table with task_id, prediction and observation or backend row IDs.")
  }
  prediction_keys(predictions$task_id, nrow(predictions))
  design <- context$design
  keys <- match(predictions$task_id, design$tasks$task_id)
  if (anyNA(keys)) {
    stop("Unexpected prediction task ID.")
  }
  expected <- design$tasks$obs_id[keys]
  if ((!is.null(predictions[["obs_id"]]) &&
       !identical(import_key(predictions[["obs_id"]], "Prediction observation IDs"), expected)) ||
      (!is.null(predictions[["row_id"]]) &&
       (is.null(map) || !identical(import_mapped_observations(predictions[["row_id"]], map), expected)))) {
    stop("Prediction observation or backend row ID disagrees with its expected task.")
  }
  if (!is.null(predictions[["observed"]])) {
    original <- design$registry$attributes[[context$response]][match(expected, design$registry$obs_id)]
    if (!import_same_response(predictions[["observed"]], original)) {
      stop("External observed responses disagree with the verified registry.")
    }
  }
  keys
}

# Match externally recorded ordered IDs to registry positions or a verified
# compact exclusion list without removing duplicate draws.
import_ordered_membership <- function(ids, map, registry_ids, compact = FALSE) {
  if (compact && is.list(ids) && identical(names(ids), "exclude")) {
    excluded <- import_ordered_membership(ids$exclude, map, registry_ids)
    if (anyDuplicated(excluded)) {
      stop("Compact membership exclusions must be unique.")
    }
    return(exclusion_membership(sort(excluded)))
  }
  positions <- match(import_mapped_observations(ids, map), registry_ids)
  if (anyNA(positions)) {
    stop("External membership contains an unknown observation ID.")
  }
  positions
}

# Convert an optional external execution status and conditions to the shared
# phase format.
import_phase <- function(x, default = "unknown") {
  if (is.null(x)) {
    return(prediction_phase(default))
  }
  prediction_declaration(x, "External phase declaration")
  if (!all(names(x) %in% c("status", "error", "warnings"))) {
    stop("Use only status, error and warnings in an external phase declaration.")
  }
  if (is.null(x$status)) {
    x$status <- default
  }
  do.call(prediction_phase, x)
}

# Translate the importer's account of model input changes into training and
# prediction transformation declarations.
import_input_declarations <- function(inputs) {
  switch(inputs,
    unchanged = list(training_prepare = "unchanged", training_preprocess = "unchanged",
                     prediction_preprocess = "unchanged"),
    changed = list(backend_reference = "changed"), unknown = NULL)
}

# Construct one imported split record with keyed rows and the supplied
# membership, phase and fitting provenance.
import_prediction_record <- function(context, i, member, rows, slots, map, metadata,
                                     inputs, execution, backend_weights) {
  design <- context$design
  info <- design$splits[i, , drop = FALSE]
  prediction_declaration(member, "External split membership")
  allowed <- c("train", "test", "fit", "effective", "prediction_supplied", "fit_weights",
               "fit_phase", "prediction_phase", "evidence")
  if (!all(c("train", "test") %in% names(member)) || !all(names(member) %in% allowed)) {
    stop("Each recorded split requires ordered external train and test memberships.")
  }
  registry_ids <- design$registry$obs_id
  train <- import_ordered_membership(member$train, map, registry_ids, compact = TRUE)
  test <- import_ordered_membership(member$test, map, registry_ids)
  fold <- planned_fold(design, i)
  same_train <- if (is_exclusion_membership(train) && is_exclusion_membership(fold$train)) {
    identical(train, fold$train)
  } else {
    n <- length(registry_ids)
    identical(training_positions(train, n), training_positions(fold$train, n))
  }
  if (!same_train || !identical(test, as.integer(fold$test))) {
    stop("External ordered train or test membership disagrees with verified split ", i, ".")
  }

  train_slots <- prediction_membership(member[["fit"]], info$n_train)
  effective <- prediction_membership(member$effective, info$n_train, train_slots)
  requested <- member$prediction_supplied
  request_evidence <- if (is.null(requested)) "external test allocation" else "declared request"
  phases <- list(fit = import_phase(member$fit_phase), test_prediction = import_phase(member$prediction_phase))
  if (is.null(requested)) {
    requested <- if (phases$test_prediction$status == "not_run") integer() else "planned"
  }
  if (phases$fit$status == "not_run" && !is.null(train_slots)) {
    stop("An unexecuted fit cannot declare supplied-to-fit membership.")
  }
  if (phases$test_prediction$status == "not_run" && length(requested)) {
    stop("An unexecuted prediction cannot declare a prediction request.")
  }
  fit_weights <- member$fit_weights
  n <- if (identical(train_slots, "planned")) info$n_train else length(train_slots)
  if (!is.null(fit_weights)) {
    check_import_fit_weights(fit_weights, train_slots, n)
  }
  if (!is.null(backend_weights) && !is.null(train_slots)) {
    positions <- training_positions(fold$train, length(registry_ids))
    if (!identical(train_slots, "planned")) {
      positions <- positions[train_slots]
    }
    archived <- backend_weights[positions]
    check_import_fit_weights(archived, train_slots, n)
    if (!is.null(fit_weights) && !identical(as.double(fit_weights), as.double(archived))) {
      stop("Split fitting weights disagree with the backend evidence in supplied occurrence order.")
    }
    fit_weights <- archived
  }
  weights <- NULL
  if (!is.null(fit_weights)) {
    if (!any(fit_weights > 0) && (length(slots) ||
        phases$fit$status == "success" || phases$test_prediction$status == "success")) {
      stop("All-zero fitting weights cannot accompany a successful fit or returned predictions.")
    }
    weights <- list(count = length(fit_weights), positive = sum(fit_weights > 0),
      id = design_fingerprint("external-fitting-weights", prediction_payload(fit_weights)))
  }
  output <- NULL
  if (length(slots)) {
    metadata$task_id <- rows$task_id
    output <- prediction_result(rows$prediction, import_auxiliary(rows), metadata)
    import_check_class_response(output, design$registry$attributes[[context$response]])
  }
  realized <- list(version = 3L, import_schema = 1L,
    fit = list(settings = list(weights = weights)),
    transformation = list(declarations = import_input_declarations(inputs)),
    external = list(input_context = inputs, prediction_request = request_evidence,
                    original_membership = "verified ordered correspondence",
                    effective_membership = if (is.null(effective)) "unknown" else "externally declared",
                    evidence = member$evidence))
  # Full ordered membership is already represented by the design and split
  # fingerprint. Preserve changed supplied/effective occurrence slots.
  compact <- function(x, n) {
    if (performance_is_planned(x, n) && !is.null(x)) "planned" else x
  }
  new_prediction_record(context, info$split_id,
    train = list(fit = compact(train_slots, info$n_train), effective = compact(effective, info$n_train)),
    test = list(supplied = requested, returned = slots, output = output,
                input = switch(inputs, unchanged = "unchanged", changed = "transformed", unknown = NULL)),
    phases = phases, execution = execution, realized = realized)
}

# Check supplied fitting weights against the known training membership and the
# expected number of draws.
check_import_fit_weights <- function(weights, supplied, n) {
  if (!performance_numeric(weights) || is.null(supplied) || length(weights) != n ||
      any(!is.finite(weights) | weights < 0)) {
    stop("Fitting weights must be finite nonnegative values in supplied fitting order.")
  }
}

# Collect extra external prediction columns in the structured output schema,
# separately from IDs, outcomes and primary predictions.
import_auxiliary <- function(rows) {
  columns <- setdiff(names(rows), c("task_id", "obs_id", "row_id", "prediction", "observed"))
  if (length(columns)) as.data.frame(rows)[columns] else NULL
}

# Check that imported class or probability declarations are consistent with
# the registered outcome labels.
import_check_class_response <- function(result, original) {
  kind <- prediction_kind(result$prediction, result$metadata)
  if (kind == "class") {
    labels <- if (is.factor(original)) levels(original) else unique(as.character(original[!is.na(original)]))
    values <- as.character(result$prediction[!is.na(result$prediction)])
    if (length(labels) != 2L || !all(values %in% labels) ||
        (is.factor(result$prediction) && !setequal(levels(result$prediction), labels))) {
      stop("External class predictions require labels from the binary registry response.")
    }
  }
  if (kind == "numeric" && !is.numeric(original)) {
    stop("Declare explicit event orientation for numeric predictions of a binary response.")
  }
}
