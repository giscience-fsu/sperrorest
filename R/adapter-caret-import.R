# Learner adapters and imports. Adapt caret resampling predictions and
# settings to the shared prediction import path.

#' Import saved caret resampling predictions
#'
#' @param result A caret [caret::train()] result from ordinary regression or
#'   binary classification CV, repeated CV or bootstrap, with saved predictions
#'   and both retained `control$index` and `control$indexOut`. Recipe-based
#'   results, sampling inside resamples and special aggregated bootstrap
#'   variants require separate evidence and are outside this interface.
#' @param data Original observations from which the caret input was made.
#' @param row_map Data frame mapping every caret input position (`row_id`, as
#'   reported by `rowIndex`) to a unique stable original `obs_id`. If formula
#'   preparation omitted observations, map the rows after that preparation.
#' @param response Original observed response column in `data`.
#' @param coords,id,crs,predictors,source_provenance As in [validation_design()].
#'   Supply an explicit stable observation ID column using `id`.
#' @param configuration Optional one-row data frame or named list of scalar
#'   tuning values. Include every tuning parameter, with exact stored values.
#'   When `savePredictions = "all"` and several candidates were evaluated,
#'   choose a configuration explicitly, for example `result$bestTune`.
#'   With `"final"`, caret retained only the selected configuration.
#' @param event_level Required binary event label when caret retained class
#'   probabilities. The corresponding column is selected by label. For
#'   class-label output, declare the event at assessment.
#' @param inputs,metadata,provenance External input evidence, prediction
#'   semantics and original execution declarations as in [import_predictions()].
#'   Metadata must agree with the verified binary probability orientation.
#' @param effective Optional named list of independently supported effective
#'   fitting memberships, keyed by caret resample label. Each entry gives
#'   ordered occurrence positions within that resample's training index, or
#'   `"planned"` for all positions in order.
#' @param fit_weights Optional original fitting weights, named by caret
#'   `rowIndex` values (the keys in `row_map$row_id`). These must agree with
#'   any weights retained by caret. Their units are those used during fitting.
#'
#' @details Import preserves ordered indices and joins predictions by
#'   resample, row and full tuning configuration. It requires the retained
#'   test indices even when caret originally generated them from a complement.
#'   Standard caret `Fold*.Rep*` labels retain repetition identity.
#'   Missing saved rows and returned missing values have separate coverage.
#'   Original fit and prediction phase status remain unknown.
#'
#'   A single evaluated configuration gives fixed-configuration resampling.
#'   When several configurations were evaluated, the imported predictions
#'   come from the resamples used for tuning. Assessing `bestTune` on those
#'   same observations can be optimistic. Target weighting does not remove
#'   this selection bias. For independent outer assessment, run tuning within
#'   each outer training set using [model_spec()] and [run_validation()], or
#'   import separately retained outer predictions with [import_predictions()].
#'
#'   Retained or declared fitting weights supply reference evidence and do not
#'   become assessment masses. Keep original input identities, memberships,
#'   tuning choices, preprocessing, software and RNG declarations with the
#'   experiment. Import records its software environment separately.
#'
#' @return An imported `sperrorestrun` with a verified design and one prediction
#'   collection for the selected configuration.
#' @seealso [import_predictions()], [import_mlr3()], [import_tidymodels()], [model_spec()],
#'   [estimate_performance()], [check_task_compatibility()]
#' @references
#' Kuhn, M. (2008). Building Predictive Models in R Using the caret Package.
#' Journal of Statistical Software, 28(5), 1-26. \doi{10.18637/jss.v028.i05}
#' \url{https://CRAN.R-project.org/package=caret}
#'
#' Varma, S. and Simon, R. (2006). Bias in error estimation when using
#' cross-validation for model selection. BMC Bioinformatics, 7, 91.
#' \doi{10.1186/1471-2105-7-91}
#'
#' Schratz, P., Muenchow, J., Iturritxa, E., Richter, J. and Brenning, A.
#' (2019). Hyperparameter tuning and performance assessment of statistical
#' and machine-learning algorithms using spatial data. Ecological Modelling,
#' 406, 109-120. \doi{10.1016/j.ecolmodel.2019.06.002}
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @examples
#' if (requireNamespace("caret", quietly = TRUE)) {
#'   d <- data.frame(id = letters[1:8], x = 1:8, y = 0, feature = 1:8, z = (1:8)^2)
#'   folds <- list(Fold1 = 1:4, Fold2 = 5:8)
#'   control <- caret::trainControl(method = "cv", number = 2,
#'     index = folds, savePredictions = "final", allowParallel = FALSE)
#'   external <- caret::train(d["feature"], d$z, method = "lm", trControl = control)
#'   map <- data.frame(row_id = seq_len(nrow(d)), obs_id = d$id)
#'   imported <- import_caret(external, d, map, "z", c("x", "y"), id = "id")
#'   estimate_performance(imported, "rmse")$estimates$estimate
#' }
#' @export
import_caret <- function(result, data, row_map, response, coords = NULL, id = NULL, crs = NULL,
                         predictors = character(), configuration = NULL, event_level = NULL,
                         inputs = c("unknown", "unchanged", "changed"), metadata = NULL,
                         provenance = list(), source_provenance = NULL,
                         effective = NULL, fit_weights = NULL) {
  if (!requireNamespace("caret", quietly = TRUE)) {
    stop("The optional caret package is required to import a train result.")
  }
  if (!inherits(result, "train") || inherits(result, "train.recipe") ||
      !is.null(result$control$sampling) ||
      !isTRUE(result$control$method %in% c("cv", "repeatedcv", "boot")) ||
      !isTRUE(result$modelType %in% c("Regression", "Classification"))) {
    stop("Supply an ordinary caret regression or classification CV, repeated CV or bootstrap result.")
  }
  if (!prediction_label(response)) {
    stop("Supply one original response column name.")
  }
  prediction_declaration(provenance, "Original caret execution provenance")
  registry <- observation_registry(data, coords, id, crs)
  if (!is.null(registry$id_scope) || !response %in% names(registry$attributes)) {
    stop("Supply original observations with a stable ID and the original response.")
  }
  check_task_predictors(predictors, registry, registry)
  map <- import_observation_map(row_map, registry$obs_id)
  if (is.null(map) || !setequal(map$row_id, as.character(seq_len(nrow(map))))) {
    stop("The observation map must identify the complete 1-based caret input row domain.")
  }
  map <- map[match(as.character(seq_len(nrow(map))), map$row_id), , drop = FALSE]
  registry_rows <- match(map$obs_id, registry$obs_id)
  original <- registry$attributes[[response]]
  retained <- result$trainingData
  if (!is.null(retained) && (!is.data.frame(retained) || nrow(retained) != nrow(map) ||
      is.null(retained[[".outcome"]]) || !import_same_response(retained[[".outcome"]], original[registry_rows]))) {
    stop("Retained caret training responses disagree with the original registry or observation map.")
  }

  split <- caret_import_splits(result$control, registry_rows, effective)
  chosen <- caret_import_configuration(result, configuration, split)
  rows <- chosen$rows
  metadata <- caret_import_metadata(result, original, rows, event_level, metadata)
  design <- new_validation_design(registry, partitions = split$partitions,
                                  assessment = if (result$control$method == "boot") "bootstrap" else "heldout",
                                  allow_overlap = FALSE)
  design$predictors <- predictors
  design$provenance$declared$data_sources <- data_source_declarations(source_provenance)
  split_ids <- stats::setNames(design$splits$split_id, design$splits$label)
  task_ids <- if (nrow(rows)) {
    paste0(split_ids[as.character(rows$Resample)], "/test/", chosen$occurrences)
  } else character()
  primary <- if (is.null(event_level)) rows$pred else rows[[event_level]]
  if (result$modelType == "Classification" && is.null(event_level)) {
    labels <- if (is.factor(original)) levels(original) else as.character(result$levels)
    if (!all(as.character(primary[!is.na(primary)]) %in% labels)) {
      stop("Unexpected caret class label.")
    }
    primary <- factor(primary, levels = labels, ordered = is.ordered(original))
  }
  forecasts <- data.frame(task_id = task_ids, row_id = rows$rowIndex, prediction = primary,
                          observed = rows$obs, stringsAsFactors = FALSE)

  weights <- caret_import_case_weights(fit_weights, retained[[".weights"]], result$pred, map$row_id)
  backend_weights <- NULL
  if (!is.null(weights$values)) {
    backend_weights <- rep(NA_real_, length(registry$obs_id))
    backend_weights[registry_rows] <- weights$values
    weights$values <- stats::setNames(weights$values, map$row_id)
  }
  config <- model_configuration(list(metric = result$metric, maximize = result$maximize,
    selection = result$control$selectionFunction, search = result$control$search,
    preProcess = result$preProcess[c("method", "options")], seeds = result$control$seeds,
    model_arguments = result$dots))
  declaration <- list(framework = "caret", model = result$method,
    resampling = result$control$method, prediction_storage = chosen$storage,
    assessment_use = chosen$assessment_use, configuration = chosen$selected,
    best_tune = chosen$best, candidate_configurations = chosen$candidates,
    settings = config, original_fitting_weights = weights, declared = provenance)
  import_external_predictions(design, forecasts, response,
    stats::setNames(split$memberships[design$splits$label], design$splits$split_id),
    row_map, result$method, metadata, match.arg(inputs), declaration, backend = "caret",
    backend_weights = backend_weights)
}

# Pair caret's saved training and assessment indices by resample label and
# require unambiguous membership for import.
caret_import_splits <- function(control, registry_rows, effective) {
  train <- control$index
  test <- control$indexOut
  labels <- names(train)
  if (!is.list(train) || !is.list(test) || !length(train) || length(train) != length(test) ||
      length(labels) != length(train) || anyNA(labels) || any(!nzchar(labels)) ||
      anyDuplicated(labels)) {
    stop("Retain both ordered caret index and indexOut lists with unique training resample labels.")
  }
  # caret pairs the lists by slot. Automatically generated indexOut names
  # are positional Resample labels, even if index has custom names.
  positional <- sprintf(paste0("Resample%0", nchar(length(test)), "d"), seq_along(test))
  if (!is.null(names(test)) && !identical(names(test), labels) && !identical(names(test), positional)) {
    stop("Ordered caret indexOut labels contradict the training resample labels.")
  }
  if (!is.null(effective) && (!is.list(effective) || is.object(effective) ||
      length(names(effective)) != length(effective) || anyNA(names(effective)) ||
      anyDuplicated(names(effective)) || !all(names(effective) %in% labels))) {
    stop("Supply effective membership as a named list keyed by caret resample labels.")
  }
  parts <- memberships <- stats::setNames(vector("list", length(labels)), labels)
  for (i in seq_along(train)) {
    rows <- train[[i]]
    holdout <- test[[i]]
    check_positions(rows, length(registry_rows))
    check_positions(holdout, length(registry_rows))
    if (!length(rows) || !length(holdout) || anyDuplicated(holdout) ||
        any(holdout %in% rows) || (control$method != "boot" && anyDuplicated(rows))) {
      stop("Invalid or ambiguous ordered caret membership in ", labels[i], ".")
    }
    parts[[i]] <- list(train = registry_rows[rows], test = registry_rows[holdout])
    memberships[[i]] <- list(train = as.integer(rows), test = as.integer(holdout), fit = "planned",
      effective = effective[[labels[i]]], evidence = list(resample = labels[i],
        fit_membership = "caret outer training request", prediction_request = "caret indexOut"))
  }
  repeats <- rep("1", length(labels))
  if (control$method == "repeatedcv") {
    if (!all(grepl("^Fold[0-9]+\\.Rep[0-9]+$", labels))) {
      stop("Repeated caret CV requires standard Fold*.Rep* labels or a separately keyed import.")
    }
    repeats <- sub("^.*\\.(Rep[0-9]+)$", "\\1", labels)
    identities <- sub("^Fold0*", "", sub("\\.Rep0*", ".", labels))
    aliases <- unique(data.frame(label = repeats, number = sub("^Rep0*", "", repeats)))
    if (anyDuplicated(identities) || anyDuplicated(aliases$number) ||
        any(!grepl("^[1-9][0-9]*\\.[1-9][0-9]*$", identities))) {
      stop("Repeated caret CV has ambiguous repetition or fold labels.")
    }
  }
  groups <- split(seq_along(parts), factor(repeats, levels = unique(repeats)))
  list(partitions = lapply(groups, function(at) parts[at]), memberships = memberships,
       test = stats::setNames(test, labels))
}

# Resolve which configuration produced the retained caret predictions before
# selecting the rows to import.
caret_import_configuration <- function(result, selection, split) {
  storage <- result$control$savePredictions
  if (identical(storage, TRUE)) {
    storage <- "all"
  }
  rows <- result$pred
  keys <- as.character(result$modelInfo$parameters$parameter)
  if (!isTRUE(storage %in% c("final", "all")) || !is.data.frame(rows) ||
      anyDuplicated(names(rows)) || !all(c("pred", "obs", "rowIndex", "Resample", keys) %in% names(rows))) {
    stop("The caret result must retain keyed predictions with savePredictions = 'all' or 'final'.")
  }
  if (!length(keys) || anyNA(keys) || anyDuplicated(keys) ||
      any(keys %in% c("pred", "obs", "rowIndex", "Resample", "weights")) ||
      !is.data.frame(result$results) || !all(keys %in% names(result$results)) ||
      !nrow(result$results)) {
    stop("The caret result lacks an unambiguous original tuning grid.")
  }
  candidates <- unique(result$results[keys])
  best <- caret_configuration_row(result$bestTune, keys)
  if (is.null(selection)) {
    if (storage == "all" && nrow(candidates) > 1L) {
      stop("Several caret tuning configurations were evaluated. Select one configuration explicitly.")
    }
    selection <- best
  } else {
    selection <- caret_configuration_row(selection, keys)
  }

  # Match all parameter columns, including columns used for caret submodels.
  # Integer codes avoid formatting or comparing floating tuning values by text.
  codes <- lapply(keys, function(key) {
    original <- caret_tuning_values(candidates[[key]])
    values <- caret_tuning_values(rows[[key]])
    selected <- caret_tuning_values(selection[[key]])
    winner <- caret_tuning_values(best[[key]])
    if (!identical(typeof(original), typeof(values)) ||
        !identical(typeof(original), typeof(selected)) ||
        !identical(typeof(original), typeof(winner))) {
      stop("Caret tuning parameter types disagree for ", key, ".")
    }
    match(c(original, values, selected, winner), unique(original))
  })
  combos <- do.call(paste, c(codes, sep = "/"))
  n <- nrow(candidates)
  available <- combos[seq_len(n)]
  observed <- combos[n + seq_len(nrow(rows))]
  selected <- combos[n + nrow(rows) + 1L]
  winner <- combos[n + nrow(rows) + 2L]
  if (anyNA(unlist(codes, use.names = FALSE)) ||
      !all(c(observed, selected, winner) %in% available) || anyDuplicated(available) ||
      (storage == "final" && (selected != winner || any(observed != winner)))) {
    stop("Selected or saved caret predictions disagree with the recorded tuning configurations.")
  }
  if (!is.numeric(rows$rowIndex) || is.object(rows$rowIndex) || anyNA(rows$rowIndex)) {
    stop("Saved caret predictions require integer rowIndex keys.")
  }
  resample <- as.character(rows$Resample)
  if (anyNA(resample) || !all(resample %in% names(split$test))) {
    stop("Unknown caret saved-prediction resample label.")
  }
  occurrences <- integer(nrow(rows))
  groups <- base::split(seq_len(nrow(rows)), resample)
  for (name in names(groups)) {
    at <- groups[[name]]
    occurrences[at] <- match(rows$rowIndex[at], split$test[[name]])
  }
  if (anyNA(occurrences) ||
      anyDuplicated(data.frame(resample = resample, occurrence = occurrences, tuning = observed))) {
    stop("Unexpected or duplicate caret rowIndex within a resample and tuning configuration.")
  }
  keep <- observed == selected

  list(rows = rows[keep, , drop = FALSE], occurrences = occurrences[keep],
       selected = candidates[match(selected, available), , drop = FALSE],
       best = candidates[match(winner, available), , drop = FALSE],
       candidates = candidates, storage = storage,
       assessment_use = if (nrow(candidates) == 1L) "fixed_configuration" else "tuning_resample_reuse")
}

# Normalize a single recorded tuning setting for comparison against the
# retained caret configuration columns.
caret_configuration_row <- function(x, keys) {
  if (is.list(x) && !is.object(x) && all(lengths(x) == 1L)) {
    x <- as.data.frame(x, check.names = FALSE)
  }
  if (!is.data.frame(x) || nrow(x) != 1L || anyDuplicated(names(x)) ||
      !setequal(names(x), keys)) {
    stop("Supply exactly one caret tuning configuration containing every model tuning key.")
  }
  x[keys]
}

# Make tuning parameter labels comparable across factor, numeric and other
# storage types without changing their meaning.
caret_tuning_values <- function(x) {
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (is.numeric(x) && !is.object(x)) {
    x <- as.double(x)
  }
  if (is.object(x) || !is.null(dim(x)) ||
      !typeof(x) %in% c("double", "logical", "character") || anyNA(x) ||
      (is.double(x) && any(!is.finite(x)))) {
    stop("Caret tuning values must be finite scalar numbers, strings or logical values.")
  }
  x
}

# Combine declared prediction metadata with the caret response or probability
# columns retained in the result.
caret_import_metadata <- function(result, original, rows, event_level, metadata) {
  if (!is.null(metadata)) {
    prediction_declaration(metadata, "Caret prediction metadata")
  }
  probability <- result$modelType == "Classification" && isTRUE(result$control$classProbs)
  if (result$modelType == "Classification") {
    labels <- as.character(result$levels)
    original_labels <- if (is.factor(original)) levels(original) else unique(as.character(original[!is.na(original)]))
    if (length(labels) != 2L || !setequal(labels, original_labels)) {
      stop("Only binary class labels compatible with the original response can be imported.")
    }
  }
  if (!probability && (!is.null(event_level) || identical(metadata$kind, "probability"))) {
    stop("An event label is only used for saved probabilities. For class labels declare it at assessment.")
  }
  if (probability) {
    if (!prediction_label(event_level) || !event_level %in% labels ||
        !all(labels %in% names(rows)) ||
        any(labels %in% c("pred", "obs", "rowIndex", "Resample", "weights",
                          result$modelInfo$parameters$parameter))) {
      stop("Supply an explicit event label with unambiguous saved binary probability columns.")
    }
    for (column in labels) {
      scores <- rows[[column]]
      if (!is.numeric(scores) || any(!is.na(scores) & (!is.finite(scores) | scores < 0 | scores > 1))) {
        stop("Invalid caret class probabilities.")
      }
    }
    total <- rows[[labels[1L]]] + rows[[labels[2L]]]
    if (any(abs(total - 1) > 1e-8, na.rm = TRUE)) {
      stop("Saved binary caret probabilities must sum to one on complete rows.")
    }
    declaration <- list(kind = "probability", event_level = event_level,
      class_levels = if (is.factor(original)) levels(original) else labels)
    for (field in names(declaration)) {
      if (!is.null(metadata[[field]]) && !identical(metadata[[field]], declaration[[field]])) {
        stop("Caret probability metadata contradicts the verified event declaration.")
      }
      metadata[[field]] <- declaration[[field]]
    }
  }
  metadata
}

# Collect stored caret fitting weights for the selected training populations
# separately from assessment mass.
caret_import_case_weights <- function(declared, retained, saved, keys) {
  # Require one finite nonnegative fitting weight for each relevant training
  # row.
  check <- function(x, n) {
    if (!is.numeric(x) || is.object(x) || !is.null(dim(x)) || length(x) != n ||
        any(!is.finite(x) | x < 0)) {
      stop("Caret fitting-weight evidence must contain finite nonnegative weights.")
    }
    as.double(x)
  }
  if (!is.null(declared)) {
    supplied <- shift_keys(names(declared), "Archived caret case weight keys")
    if (!setequal(supplied, keys)) {
      stop("Archived caret fitting weights must cover the caret input rows.")
    }
    declared <- check(declared[match(keys, supplied)], length(keys))
  }
  if (!is.null(retained)) {
    retained <- check(retained, length(keys))
  }
  saved_weights <- saved[["weights"]]
  from_predictions <- rep(NA_real_, length(keys))
  if (!is.null(saved_weights)) {
    saved_weights <- check(saved_weights, nrow(saved))
    index <- match(as.character(saved$rowIndex), keys)
    from_predictions[index] <- saved_weights
    if (anyNA(index) || !identical(from_predictions[index], saved_weights)) {
      stop("Saved caret case weights disagree across returns for the same row.")
    }
  }
  known <- !is.na(from_predictions)
  values <- if (!is.null(declared)) declared else retained
  if (!is.null(values) &&
      ((!is.null(retained) && !identical(retained, values)) ||
       !identical(values[known], from_predictions[known]))) {
    stop("Archived and retained caret case weights disagree.")
  }
  if (!is.null(values)) {
    source <- if (is.null(retained)) "externally declared" else "retained training data"
  } else if (all(known)) {
    values <- from_predictions
    source <- "complete saved prediction weight evidence"
  } else {
    if (any(from_predictions == 0, na.rm = TRUE)) {
      stop("Archive the full keyed caret fitting weights when saved zero-weight evidence is incomplete.")
    }
    source <- "unknown or incomplete"
  }
  list(source = source, values = values)
}
