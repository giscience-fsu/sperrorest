# Learner adapters and imports. Adapt mlr3 prediction and resampling result
# objects to the shared prediction import path.

#' Import an mlr3 resampling experiment
#'
#' @param result A single mlr3 `ResampleResult` with its task, instantiated
#'   resampling and held-out predictions. Optional mlr3 1.2.0 or later is
#'   required. Regression and binary classification are supported.
#' @param data Original observations from which the backend task was made.
#' @param row_map Map from backend `row_id` to stable original `obs_id` as in
#'   [import_predictions()]. The map must cover exactly the backend task rows.
#' @param coords,id,crs,predictors,source_provenance As in [validation_design()].
#'   Supply an explicit original observation ID column using `id`.
#' @param event_level Required positive event label for binary probabilities.
#'   Probabilities are selected by this column label. The default for class
#'   labels is to specify the event later in [estimate_performance()].
#' @param inputs,provenance As in [import_predictions()]. Declare original
#'   software and RNG settings here when known. The version reading the result
#'   is recorded as import software, separately from original declarations.
#'
#' @details Import uses the actual ordered `train_set()` and `test_set()`
#'   memberships, the original task response, and the per-iteration Prediction
#'   row IDs. Repeated CV retains the backend repetition and fold labels.
#'   Bootstrap training duplicates are retained. Duplicate test row IDs within
#'   one iteration require occurrence keys beyond those supplied by mlr3.
#'   Those results can be imported from a separately keyed table.
#'
#'   Retained `se` values are preserved as auxiliary output without
#'   predictive-distribution semantics. Fitting weights, when available, are
#'   read from the learner role, with zero weights retained as compatibility
#'   evidence. Measure weights are separate and do not become assessment weights.
#'   Backend conditions are retained by iteration. Effective fitting membership
#'   remains unknown. Configured fallback learners, multiclass and arbitrary
#'   predictive distributions are unsupported by this importer.
#'
#' @return An imported `sperrorestrun` with a reconstructed validation design
#'   and one held-out prediction collection as in [import_predictions()].
#' @seealso [model_spec_mlr3()], [import_predictions()], [import_caret()],
#'   [import_tidymodels()], [estimate_performance()]
#' @references
#' Lang, M., Binder, M., Richter, J., Schratz, P., Pfisterer, F., Coors, S.,
#' Au, Q., Casalicchio, G., Kotthoff, L., and Bischl, B. (2019). mlr3: A modern
#' object-oriented machine learning framework in R. Journal of Open Source
#' Software, 4(44), 1903. \doi{10.21105/joss.01903}
#' \url{https://mlr3.mlr-org.com/reference/ResampleResult.html}
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @examples
#' if (requireNamespace("mlr3", quietly = TRUE) && packageVersion("mlr3") >= "1.2.0") {
#'   d <- data.frame(id = letters[1:4], x = 1:4, y = 0, z = 2 * (1:4))
#'   task <- mlr3::as_task_regr(d["z"], target = "z")
#'   split <- mlr3::rsmp("custom")
#'   split$instantiate(task, train_sets = list(1:2), test_sets = list(3:4))
#'   external <- mlr3::resample(task, mlr3::lrn("regr.featureless"), split)
#'   map <- data.frame(row_id = task$row_ids, obs_id = d$id)
#'   imported <- import_mlr3(external, d, map, coords = c("x", "y"), id = "id")
#'   estimate_performance(imported, "mae")$estimates$estimate
#' }
#' @export
import_mlr3 <- function(result, data, row_map, coords = NULL, id = NULL, crs = NULL,
                        predictors = character(), event_level = NULL,
                        inputs = c("unknown", "unchanged", "changed"),
                        provenance = list(), source_provenance = NULL) {
  if (!requireNamespace("mlr3", quietly = TRUE) || utils::packageVersion("mlr3") < "1.2.0") {
    stop("mlr3 >= 1.2.0 is required to import a ResampleResult.")
  }
  if (!inherits(result, "ResampleResult") || result$iters < 1L ||
      !result$task_type %in% c("regr", "classif")) {
    stop("Supply a nonempty mlr3 regression or binary classification ResampleResult.")
  }
  learner <- result$learner
  if (!is.null(learner$fallback)) {
    stop("Import of a resampling result with a configured fallback learner is unsupported.")
  }
  resampling <- result$resampling
  task <- result$task
  response <- task$target_names
  type <- learner$predict_type
  if (!prediction_label(response) ||
      !type %in% if (result$task_type == "regr") c("response", "se") else c("response", "prob")) {
    stop("The mlr3 target or prediction type is unsupported.")
  }
  registry <- observation_registry(data, coords, id, crs)
  if (!is.null(registry$id_scope) || !response %in% names(registry$attributes)) {
    stop("Supply original observations with a stable ID and the original response column.")
  }
  check_task_predictors(predictors, registry, registry)
  map <- import_observation_map(row_map, registry$obs_id)
  if (!setequal(map$row_id, import_key(task$row_ids, "mlr3 task row IDs"))) {
    stop("The observation map must cover exactly the mlr3 task rows.")
  }
  original <- registry$attributes[[response]]
  observed <- task$data(rows = task$row_ids, cols = response)[[response]]
  positions <- match(import_mapped_observations(task$row_ids, map), registry$obs_id)
  if (!import_same_response(observed, original[positions])) {
    stop("mlr3 task responses disagree with the original registry or observation map.")
  }
  labels <- NULL
  metadata <- NULL
  if (result$task_type == "classif") {
    labels <- task$class_names
    source_levels <- if (is.factor(original)) levels(original) else labels
    if (length(labels) != 2L || !setequal(source_levels, labels)) {
      stop("Only binary class labels compatible with the original response can be imported.")
    }
    labels <- source_levels
    if (type == "prob") {
      if (!prediction_label(event_level) || !event_level %in% labels) {
        stop("Supply an explicit event label for mlr3 binary probabilities.")
      }
      metadata <- list(kind = "probability", event_level = event_level, class_levels = labels)
    } else if (!is.null(event_level)) {
      stop("Declare the event at assessment for returned class labels.")
    }
  } else if (!is.null(event_level)) {
    stop("An event label is only used for binary probability predictions.")
  }

  iters <- seq_len(result$iters)
  reps <- if (identical(resampling$id, "repeated_cv")) resampling$repeats(iters) else rep(1L, length(iters))
  folds <- if (identical(resampling$id, "repeated_cv")) resampling$folds(iters) else iters
  if (length(reps) != length(iters) || length(folds) != length(iters) ||
      anyNA(reps) || anyNA(folds) || anyDuplicated(data.frame(reps, folds))) {
    stop("Invalid mlr3 resampling iteration labels.")
  }
  learned_weights <- task$weights_learner
  batches <- result$predictions(predict_sets = "test")
  if (length(batches) != length(iters)) {
    stop("The mlr3 result does not provide per-iteration held-out predictions.")
  }
  errors <- result$errors
  warnings <- result$warnings
  reverse_map <- map$row_id[match(registry$obs_id, map$obs_id)]
  backend_weights <- NULL
  if (!is.null(learned_weights)) {
    ids <- import_key(learned_weights$row_id, "mlr3 learner weight row IDs")
    if (anyDuplicated(ids) || !setequal(ids, map$row_id) ||
        any(!is.finite(learned_weights$weight) | learned_weights$weight < 0)) {
      stop("mlr3 learner weights lack valid task row correspondence.")
    }
    backend_weights <- learned_weights$weight[match(reverse_map, ids)]
  }
  parts <- membership <- vector("list", length(iters))
  replacement <- overlap <- FALSE
  for (i in iters) {
    train_ids <- resampling$train_set(i)
    test_ids <- resampling$test_set(i)
    train <- import_ordered_membership(train_ids, map, registry$obs_id)
    test <- import_ordered_membership(test_ids, map, registry$obs_id)
    if (anyDuplicated(test)) {
      stop("Duplicated mlr3 test row IDs need independent occurrence keys.")
    }
    replacement <- replacement || anyDuplicated(train) > 0L
    overlap <- overlap || any(test %in% train)
    member <- list(train = train_ids, test = test_ids, fit = "planned")
    if (!anyNA(reverse_map) && length(train) > length(registry$obs_id) / 2 &&
        !is.unsorted(train, strictly = TRUE)) {
      exclude <- setdiff(seq_along(registry$obs_id), train)
      train <- exclusion_membership(exclude)
      member$train <- list(exclude = reverse_map[exclude])
    }

    e <- as.character(errors$condition[errors$iteration == i])
    w <- as.character(warnings$condition[warnings$iteration == i])
    member$evidence <- list(iteration = i, observed_test_membership = "mlr3 resampling allocation",
      fit_membership = "outer training request from mlr3 resampling",
      backend_conditions = list(errors = e, warnings = w))
    if (length(e) && is.null(batches[[i]])) {
      member$evidence$split_status <- "failed"
    }
    parts[[i]] <- list(train = train, test = test)
    membership[[i]] <- member
  }
  order_by_rep <- split(iters, factor(reps, levels = unique(reps)))
  order <- unname(unlist(order_by_rep))
  partitions <- lapply(order_by_rep, function(at) stats::setNames(parts[at], as.character(folds[at])))
  compact <- any(vapply(parts, function(part) is_exclusion_membership(part$train), logical(1)))
  if (compact) {
    partitions <- compact_partition_plan(partitions)
  }
  assessment <- if (identical(resampling$id, "bootstrap")) "bootstrap" else if (replacement || overlap) {
    "custom"
  } else "heldout"
  design <- new_validation_design(registry, partitions = partitions, assessment = assessment,
    allow_overlap = overlap, replacement = replacement || assessment == "bootstrap")
  design$predictors <- predictors
  design$provenance$declared$data_sources <- data_source_declarations(source_provenance)

  tables <- lapply(seq_along(order), function(j) {
    i <- order[j]
    info <- design$splits[j, , drop = FALSE]
    tasks <- design$tasks[info$first_task + seq_len(info$n_test) - 1L, , drop = FALSE]
    import_mlr3_batch(batches[[i]], membership[[i]]$test, tasks$task_id,
                      result$task_type, type, labels, event_level)
  })
  predictions <- do.call(rbind, Filter(Negate(is.null), tables))
  if (is.null(predictions)) {
    predictions <- data.frame(task_id = character(), row_id = character(), prediction = numeric())
  }
  settings <- model_configuration(list(learner = learner$param_set$values,
                                            resampling = resampling$param_set$values))
  original_provenance <- list(framework = "mlr3", result_id = result$uhash, task = task$id, learner = learner$id,
    resampling = resampling$id, response = response, predict_type = type,
    settings = settings, declared = provenance, measure_weights_present = !is.null(task$weights_measure))
  if (!is.null(backend_weights)) {
    original_provenance$learner_weights <- stats::setNames(
      backend_weights[match(map$obs_id, registry$obs_id)], map$row_id)
  }
  import_external_predictions(design, predictions, response,
    stats::setNames(membership[order], design$splits$split_id), row_map, learner$id,
        metadata, match.arg(inputs), original_provenance, backend = "mlr3",
    backend_weights = backend_weights)
}

# Verify the backend's prediction class and match its row IDs to the intended
# resampling occurrences.
import_mlr3_batch <- function(batch, test_ids, tasks, task_type, type, labels, event) {
  if (is.null(batch)) {
    return(NULL)
  }
  expected_class <- if (task_type == "regr") "PredictionRegr" else "PredictionClassif"
  if (!inherits(batch, expected_class) || !type %in% batch$predict_types ||
      !all(batch$predict_types %in% if (task_type == "regr") c("response", "se") else c("response", "prob"))) {
    stop("Unsupported mlr3 prediction object or semantics.")
  }
  row_ids <- batch$row_ids
  at <- match(row_ids, test_ids)
  if (anyNA(at) || anyDuplicated(at)) {
    stop("Ambiguous or unexpected mlr3 prediction row ID.")
  }
  value <- batch$response
  if (identical(type, "prob")) {
    probabilities <- batch$prob
    if (!is.matrix(probabilities) || ncol(probabilities) != 2L ||
        !setequal(colnames(probabilities), labels) || nrow(probabilities) != length(row_ids)) {
      stop("mlr3 probability columns do not match the declared binary labels.")
    }
    value <- probabilities[, event]
  } else if (task_type == "classif") {
    if (!all(as.character(value[!is.na(value)]) %in% labels)) {
      stop("Unexpected mlr3 class label.")
    }
    value <- factor(value, levels = labels)
  }
  if (length(value) != length(row_ids) || length(batch$truth) != length(row_ids)) {
    stop("mlr3 prediction values or observed responses lack exact row correspondence.")
  }
  rows <- data.frame(task_id = tasks[at], row_id = row_ids,
                     prediction = unname(value), observed = batch$truth)
  if ("se" %in% batch$predict_types) {
    rows$se <- batch$se
  }
  rows
}
