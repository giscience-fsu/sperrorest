# Learner adapters and imports. Adapt tidymodels resampling predictions and
# memberships to the shared prediction import path.

#' Import saved tidymodels resampling predictions
#'
#' @param result An ordinary [tune::fit_resamples()] or [tune::tune_grid()]
#'   result with retained splits and `save_pred = TRUE`. Saving the unfitted
#'   workflow with `save_workflow = TRUE` also retains preprocessing and
#'   case-weight declarations. Adaptive searches, nested results, postprocessing
#'   workflows and nonstandard predictive distributions are outside scope.
#' @param data Original observations from which the rsample input was made.
#'   Keep classed case weights in the retained rsample data and supply ordinary
#'   registry attributes here.
#' @param row_map Data frame mapping every rsample input position (`row_id`,
#'   reported by tune as `.row`) to a unique stable original `obs_id`. Keep
#'   the original ID column in the rsample data and exclude it from predictors.
#' @param response The original assessment response column.
#' @param coords,id,crs,predictors,source_provenance As in [validation_design()].
#'   Supply the stable ID column name shared by the original and rsample data.
#' @param configuration Exact `.config` label. Required when tuning parameters are
#'   recorded or more than one configuration is present. Use the label for the
#'   original tuning settings, for example from [tune::select_best()].
#' @param event_level Binary event label for probability output. Uses the
#'   corresponding exact `.pred_<level>` column. Omitting it selects saved
#'   `.pred_class` for classification if available. Declare the assessment
#'   event separately for class labels.
#' @param inputs,metadata,provenance As in [import_predictions()]. Original
#'   execution declarations can include package builds, seeds, fitting evidence,
#'   the tuning strategy and selection metric.
#' @param auxiliary Optional names of retained output columns to preserve as
#'   auxiliary predictions. Supply explicit semantics through `metadata`.
#' @param evidence Optional list of per-resample evidence keyed by `id`, or
#'   `id/id2` when both identifiers are present. Each entry can contain
#'   `fit`, `effective`, `prediction_supplied`, `fit_phase` and
#'   `prediction_phase` as in [import_predictions()]. Membership evidence
#'   uses positions within the ordered analysis or assessment occurrences.
#' @param case_weights Optional column name of the archived hardhat case-weight
#'   vector in the rsample data. It must agree with the saved workflow's
#'   declaration when available. It is never used as assessment mass.
#'
#' @details Import uses [tune::collect_predictions()] with `summarize = FALSE`.
#'   It verifies ordered rsample analysis and assessment membership and maps
#'   each saved row to its original observation and resample. Bootstrap
#'   analysis draws preserve multiplicity. Duplicate assessment row IDs within
#'   a split require independent occurrence keys and the generic importer.
#'   Missing saved rows and returned missing predictions are separate states.
#'   An unchanged-input declaration must agree with the archived values of
#'   matching declared predictor columns.
#'
#'   Saved formula workflows supply evidence of an outer training request.
#'   A saved recipe or an absent workflow leaves supplied learner membership
#'   unknown without further evidence. Recipes may alter or remove rows.
#'   Import retains backend notes and records a known prediction failure for
#'   a fixed configuration when verified by the backend stage. Predictions
#'   alone do not establish phase success. Use the original reference context and existing
#'   compatibility checks before weighting.
#'
#'   Tuning and assessment on the same resamples can yield optimistic
#'   performance, including after target weighting. For independent
#'   outer assessment, tune inside each outer split through [model_spec()]
#'   and [run_validation()] or import independently archived outer predictions.
#'
#' @return An imported `sperrorestrun` for one model configuration.
#' @seealso [import_predictions()], [import_mlr3()], [import_caret()],
#'   [estimate_performance()], [check_task_compatibility()]
#' @references
#' Kuhn, M. and Silge, J. (2022). Tidy Modeling with R. O'Reilly Media.
#' \url{https://www.tmwr.org/}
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
#' if (requireNamespace("tune", quietly = TRUE)) {
#'   d <- data.frame(id = letters[1:8], x = 1:8, y = 0, feature = 1:8, z = (1:8)^2)
#'   splits <- rsample::manual_rset(
#'     list(rsample::make_splits(list(analysis = 1:4, assessment = 5:8), d)),
#'     "Fold1")
#'   set.seed(41)
#'   external <- tune::fit_resamples(parsnip::set_engine(parsnip::linear_reg(), "lm"),
#'     z ~ feature, resamples = splits, control = tune::control_resamples(save_pred = TRUE))
#'   map <- data.frame(row_id = seq_len(nrow(d)), obs_id = d$id)
#'   imported <- import_tidymodels(external, d, map, "z", c("x", "y"), id = "id")
#'   estimate_performance(imported, "rmse")$estimates$estimate
#' }
#' @export
import_tidymodels <- function(result, data, row_map, response, coords = NULL, id = NULL,
                              crs = NULL, predictors = character(), configuration = NULL,
                              event_level = NULL, inputs = c("unknown", "unchanged", "changed"),
                              metadata = NULL, provenance = list(), source_provenance = NULL,
                              auxiliary = character(), evidence = NULL, case_weights = NULL) {
  if (!requireNamespace("tune", quietly = TRUE)) {
    stop("The optional tune package and its dependencies are required for tidymodels import.")
  }
  if (!is.data.frame(result) || !class(result)[1L] %in% c("tune_results", "resample_results") ||
      anyDuplicated(names(result)) || !all(c("id", "splits", ".metrics", ".predictions") %in% names(result)) ||
      !nrow(result) || ".iter" %in% names(result)) {
    stop("Supply an ordinary fit_resamples() or tune_grid() result with saved predictions.")
  }
  if (!prediction_label(response) || !identical(attr(result, "outcomes", exact = TRUE), response)) {
    stop("Supply the single original outcome recorded by tune.")
  }
  prediction_declaration(provenance, "Original tidymodels execution provenance")
  registry <- observation_registry(data, coords, id, crs)
  if (!is.null(registry$id_scope) || !response %in% names(registry$attributes)) {
    stop("Supply original observations with a stable ID and the original response.")
  }
  check_task_predictors(predictors, registry, registry)
  map <- import_observation_map(row_map, registry$obs_id)
  if (is.null(map) || !setequal(map$row_id, as.character(seq_len(nrow(map))))) {
    stop("The observation map must identify the complete 1-based rsample input row domain.")
  }
  map <- map[match(as.character(seq_len(nrow(map))), map$row_id), , drop = FALSE]
  registry_rows <- match(map$obs_id, registry$obs_id)
  source <- result$splits[[1L]]$data
  original <- registry$attributes[[response]]
  if (!is.data.frame(source) || nrow(source) != nrow(map) || !id %in% names(source) ||
      !identical(canonical_text(as.character(source[[id]])), map$obs_id)) {
    stop("The observation map disagrees with the stable IDs in the retained rsample data.")
  }
  if (!response %in% names(source) || !import_same_response(source[[response]], original[registry_rows])) {
    stop("The retained rsample outcomes disagree with the original registry.")
  }

  inputs <- match.arg(inputs)
  if (inputs == "unchanged") {
    comparable <- intersect(predictors, names(source))
    same <- vapply(comparable, function(column) {
      import_same_response(source[[column]], registry$attributes[[column]][registry_rows])
    }, logical(1))
    if (any(!same)) {
      stop("The unchanged-input declaration disagrees with archived predictor values.")
    }
  }

  workflow <- attr(result, "workflow", exact = TRUE)
  preprocessor <- if (!is.null(workflow)) workflows::extract_preprocessor(workflow)
  if (!is.null(workflow) && length(workflow$post$actions)) {
    stop("Postprocessing workflows require separately archived membership and prediction evidence.")
  }
  split <- tidymodels_import_splits(result, source, registry_rows, length(registry$obs_id),
                                     evidence, inherits(preprocessor, "formula"))
  chosen <- tidymodels_import_configuration(result, configuration, split)
  rows <- chosen$rows
  if (!response %in% names(rows)) {
    stop("Saved tidymodels predictions require the original observed response column.")
  }
  names_reserved <- c("task_id", "obs_id", "row_id", "prediction", "observed")
  if (!is.character(auxiliary) || anyNA(auxiliary) || anyDuplicated(auxiliary) ||
      any(auxiliary %in% c(names_reserved, response, split$id_columns, ".row", ".config", ".case_weights")) ||
      !all(auxiliary %in% names(rows))) {
    stop("Supply unique retained auxiliary prediction columns distinct from task and outcome fields.")
  }
  output <- tidymodels_import_output(rows, original, event_level, metadata)
  partitions <- split$partitions
  if (split$compact) {
    partitions <- compact_partition_plan(partitions)
  }
  design <- new_validation_design(registry, partitions = partitions,
    assessment = if (split$replacement) "bootstrap" else "heldout", allow_overlap = FALSE)
  design$predictors <- predictors
  design$provenance$declared$data_sources <- data_source_declarations(source_provenance)

  split_ids <- stats::setNames(design$splits$split_id, split$order)
  tasks <- if (nrow(rows)) paste0(split_ids[as.character(chosen$positions)], "/test/", chosen$occurrences) else character()
  predictions <- data.frame(task_id = tasks, row_id = rows$.row, prediction = output$value,
                            observed = rows[[response]], stringsAsFactors = FALSE)
  predictions[auxiliary] <- rows[auxiliary]
  weights <- tidymodels_import_weights(source, workflow, case_weights, rows)
  backend_weights <- NULL
  if (!is.null(weights$values)) {
    backend_weights <- rep(NA_real_, length(registry$obs_id))
    backend_weights[registry_rows] <- weights$values
    weights$values <- stats::setNames(weights$values, map$row_id)
  }

  notes <- as.data.frame(tune::collect_notes(result))
  if (nrow(notes)) {
    at <- tidymodels_split_positions(notes, split)
    note_columns <- intersect(c("location", "type", "note", ".config"), names(notes))
    for (i in unique(at)) {
      retained <- notes[at == i, note_columns, drop = FALSE]
      split$memberships[[i]]$evidence$backend_notes <- retained
      # In a fixed configuration this specific backend stage identifies a
      # failed assessment prediction rather than merely an absent saved row.
      failed <- which(retained$type == "error" &
                        grepl("(prediction data)", retained$location, fixed = TRUE))
      if (!chosen$tuned && nrow(chosen$candidates) == 1L && length(failed) &&
          !i %in% chosen$positions && is.null(split$memberships[[i]]$prediction_phase)) {
        split$memberships[[i]]$prediction_phase <- list(
          status = "failed", error = retained$note[failed[1L]])
      }
    }
  }
  model <- if (is.null(workflow)) NULL else workflows::extract_spec_parsnip(workflow)
  declaration <- list(framework = "tidymodels", model_class = class(model),
    tuning = chosen$candidates, configuration = chosen$id,
    assessment_use = if (chosen$tuned || nrow(chosen$candidates) > 1L) "tuning_resample_reuse" else "fixed_configuration",
    workflow = model_configuration(list(preprocessor = preprocessor, model = model)),
    original_fitting_weights = weights, declared = provenance)
  import_external_predictions(design, predictions, response,
    stats::setNames(split$memberships[split$order], design$splits$split_id), row_map,
    "tidymodels", output$metadata, inputs, declaration, backend = c("tune", "rsample", "workflows"),
    backend_weights = backend_weights)
}

# Identify individual resamples using the available tidymodels ID columns and
# the retained split membership.
tidymodels_import_splits <- function(result, data, registry_rows, n_registry, evidence, formula) {
  id_columns <- intersect(c("id", "id2"), names(result))
  labels <- as.data.frame(result)[id_columns]
  keys <- lapply(labels, import_key, label = "rsample identifiers")
  combined <- do.call(paste, c(unname(keys), sep = "/"))
  if (anyDuplicated(combined) || any(grepl("/", unlist(keys, use.names = FALSE), fixed = TRUE))) {
    stop("Ambiguous rsample repetition or split identifiers.")
  }
  if (!is.null(evidence) && (!is.list(evidence) || is.object(evidence) ||
      length(names(evidence)) != length(evidence) || anyNA(names(evidence)) ||
      anyDuplicated(names(evidence)) || !all(names(evidence) %in% combined))) {
    stop("Supply archived evidence keyed by unambiguous rsample identifiers.")
  }
  n <- length(registry_rows)
  inverse <- match(seq_len(n_registry), registry_rows)
  complete <- !anyNA(inverse)
  parts <- memberships <- tests <- vector("list", nrow(result))
  compact <- replacement <- FALSE
  for (i in seq_len(nrow(result))) {
    split <- result$splits[[i]]
    if (!inherits(split, "rsplit") || !is.null(split$col_id) || !identical(split$data, data)) {
      stop("Each rsample split must refer to the same retained observation data.")
    }
    train <- as.integer(split, data = "analysis")
    test <- as.integer(split, data = "assessment")
    check_positions(train, n)
    check_positions(test, n)
    if (!length(train) || !length(test) || anyDuplicated(test) || any(test %in% train)) {
      stop("Invalid or ambiguous rsample assessment membership in ", combined[i], ".")
    }
    replacement <- replacement || anyDuplicated(train) > 0L
    registry_train <- registry_rows[train]
    if (complete && length(train) > n / 2 && !is.unsorted(registry_train, strictly = TRUE)) {
      excluded <- setdiff(seq_len(n), registry_train)
      registry_train <- exclusion_membership(excluded)
      train <- list(exclude = inverse[excluded])
      compact <- TRUE
    }
    supplied <- evidence[[combined[i]]]
    if (!is.null(supplied)) {
      prediction_declaration(supplied, "Archived rsample membership evidence")
      if (!all(names(supplied) %in% c("fit", "effective", "prediction_supplied", "fit_phase", "prediction_phase"))) {
        stop("Unsupported rsample membership evidence field.")
      }
    } else if (formula) {
      supplied <- list(fit = "planned")
    }
    tests[[i]] <- test
    parts[[i]] <- list(train = registry_train, test = registry_rows[test])
    memberships[[i]] <- c(list(train = train, test = test, evidence = list(
      rsample = combined[i], fitting_request = if (formula) "rsample analysis rows for formula workflow" else "unverified",
      archived_membership = !is.null(evidence[[combined[i]]]))), supplied)
  }
  reps <- if (length(keys) == 2L) keys$id else rep("1", length(combined))
  groups <- split(seq_along(combined), factor(reps, levels = unique(reps)))
  order <- unname(unlist(groups))
  fold_labels <- if (length(keys) == 2L) keys$id2 else keys$id
  list(partitions = lapply(groups, function(at) stats::setNames(parts[at], fold_labels[at])),
       order = order, id_columns = id_columns, keys = combined, tests = tests,
       memberships = memberships, compact = compact, replacement = replacement)
}

# Match saved prediction rows to resamples using the explicit ID fields and
# reject unsupported iteration layouts.
tidymodels_split_positions <- function(rows, split) {
  if (!all(split$id_columns %in% names(rows)) || ".iter" %in% names(rows)) {
    stop("The retained tidymodels table lacks ordinary rsample identifiers.")
  }
  key <- lapply(as.data.frame(rows)[split$id_columns], import_key, label = "rsample identifiers")
  if (length(key[[1L]]) && any(grepl("/", unlist(key, use.names = FALSE), fixed = TRUE))) {
    stop("Invalid resample labels in the retained tidymodels table.")
  }
  at <- match(do.call(paste, c(unname(key), sep = "/")), split$keys)
  if (anyNA(at)) {
    stop("A saved tidymodels row refers to an unknown rsample.")
  }
  at
}

# Identify the selected workflow configuration among unsummarized retained
# predictions.
tidymodels_import_configuration <- function(result, configuration, split) {
  if (!any(lengths(result$.predictions))) {
    stop("Retain unsummarized tidymodels predictions with save_pred = TRUE.")
  }
  rows <- as.data.frame(tune::collect_predictions(result, summarize = FALSE))
  metrics <- as.data.frame(tune::collect_metrics(result, summarize = FALSE))
  positions <- tidymodels_split_positions(rows, split)
  tidymodels_split_positions(metrics, split)
  parameters <- attr(result, "parameters", exact = TRUE)$id
  fields <- c(".config", parameters)
  if (anyDuplicated(fields) || !all(fields %in% names(metrics)) ||
      !all(c(".row", fields) %in% names(rows))) {
    stop("Missing saved tidymodels occurrence or tuning configuration fields.")
  }
  if (!is.numeric(rows$.row) || is.object(rows$.row) ||
      any(!is.finite(rows$.row) | rows$.row < 1 | rows$.row != floor(rows$.row))) {
    stop("Saved tidymodels predictions require positive integer .row keys.")
  }
  candidates <- unique(metrics[fields])
  ids <- shift_keys(candidates$.config, "tidymodels configuration IDs")
  if (is.null(configuration)) {
    if (length(parameters) || length(ids) != 1L) {
      stop("Select one saved tidymodels configuration explicitly by .config.")
    }
    configuration <- ids
  }
  if (!prediction_label(configuration) || !configuration %in% ids) {
    stop("Unknown tidymodels configuration ID.")
  }
  config_row <- match(rows$.config, ids)
  if (anyNA(config_row) || !all(vapply(parameters, function(key) {
    import_same_response(rows[[key]], candidates[[key]][config_row])
  }, logical(1)))) {
    stop("Saved predictions disagree with the recorded tidymodels tuning values.")
  }
  slots <- integer(nrow(rows))
  groups <- base::split(seq_len(nrow(rows)), positions)
  for (i in names(groups)) {
    at <- groups[[i]]
    slots[at] <- match(rows$.row[at], split$tests[[as.integer(i)]])
  }
  if (anyNA(slots) || anyDuplicated(data.frame(split = positions, slot = slots, configuration = config_row))) {
    stop("Unexpected or duplicate .row within an rsample and tuning configuration.")
  }
  selected <- rows$.config == configuration
  list(rows = rows[selected, , drop = FALSE], positions = positions[selected],
       occurrences = slots[selected], candidates = candidates, id = configuration,
       tuned = length(parameters) > 0L)
}

# Map tidymodels prediction columns to the requested primary and probabilistic
# outputs, retaining event metadata.
tidymodels_import_output <- function(rows, original, event, metadata) {
  if (!is.null(metadata)) {
    prediction_declaration(metadata, "Tidymodels prediction metadata")
  }
  if (!is.null(event)) {
    labels <- levels(original)
    if (!prediction_label(event) || length(labels) != 2L || !event %in% labels ||
        !all(paste0(".pred_", labels) %in% names(rows))) {
      stop("Supply an explicit event label with exact binary .pred_<level> columns.")
    }
    scores <- rows[paste0(".pred_", labels)]
    if (!all(vapply(scores, function(x) {
      is.numeric(x) && all(is.na(x) | (is.finite(x) & x >= 0 & x <= 1))
    }, logical(1))) || any(abs(rowSums(scores) - 1) > 1e-8, na.rm = TRUE)) {
      stop("Invalid binary probabilities in the saved tidymodels predictions.")
    }
    declared <- list(kind = "probability", event_level = event, class_levels = labels)
    for (field in names(declared)) {
      if (!is.null(metadata[[field]]) && !identical(metadata[[field]], declared[[field]])) {
        stop("Tidymodels probability metadata contradicts the verified event declaration.")
      }
      metadata[[field]] <- declared[[field]]
    }
    value <- rows[[paste0(".pred_", event)]]
  } else if (is.numeric(original) && ".pred" %in% names(rows)) {
    value <- rows$.pred
  } else if (is.factor(original) && length(levels(original)) == 2L && ".pred_class" %in% names(rows)) {
    value <- rows$.pred_class
    if (!all(as.character(value[!is.na(value)]) %in% levels(original))) {
      stop("Unexpected tidymodels class label.")
    }
    value <- factor(value, levels = levels(original), ordered = is.ordered(original))
  } else {
    stop("Retain ordinary regression or binary class predictions, or declare the probability event explicitly.")
  }
  list(value = value, metadata = metadata)
}

# Read the recorded workflow's case-weight selection for the supplied training
# population when it is identifiable.
tidymodels_import_weights <- function(data, workflow, column, predictions) {
  action <- workflow$pre$actions$case_weights
  selector <- action$col
  expression <- if (is.call(selector) && length(selector) == 2L) unclass(selector)[[2L]]
  saved_name <- if (is.symbol(expression)) as.character(expression)
  if (!is.null(column) && (!prediction_label(column) ||
      (!is.null(saved_name) && !identical(column, saved_name)) ||
      (!is.null(workflow) && is.null(action)))) {
    stop("Archived case-weight evidence contradicts the tidymodels workflow.")
  }
  if (is.null(column)) {
    column <- saved_name
  }
  saved <- predictions[[".case_weights"]]
  if (is.null(column)) {
    if (!is.null(saved) && any(as.numeric(saved) == 0, na.rm = TRUE)) {
      stop("Archive the full tidymodels case-weight column when saved evidence includes zero weights.")
    }
    return(list(source = if (is.null(workflow) || !is.null(action)) "unknown" else "none declared"))
  }
  weight <- data[[column]]
  type <- if (inherits(weight, "hardhat_frequency_weights")) "frequency" else
    if (inherits(weight, "hardhat_importance_weights")) "importance"
  if (is.null(type) || any(!is.finite(as.numeric(weight)) | as.numeric(weight) < 0)) {
    stop("Archive the original hardhat frequency or importance case-weight column.")
  }
  values <- as.numeric(weight)
  if (!is.null(saved) && (!inherits(saved, class(weight)[1L]) ||
      !identical(as.numeric(saved), values[predictions$.row]))) {
    stop("Saved case-weight evidence disagrees with the original tidymodels inputs.")
  }
  list(source = if (is.null(saved_name)) "externally declared" else "saved workflow",
       column = column, type = type, values = values)
}
