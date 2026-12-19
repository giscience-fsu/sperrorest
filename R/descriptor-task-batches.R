# Task descriptors. Represent shared reference sets and task positions so
# characterization can work in batches without copying training tables for
# individual tasks.

# Build the execution-independent input once at the trust boundary. Future
# model-confirmed membership can supply the same ordered batch structure.
characterization_source <- function(object, support_scenario) {
  if (inherits(object, "sperrorestdesign")) {
    validate_validation_design(object)
    registry <- object$registry
    locations <- registry
    splits <- object$splits
    batches <- map_planned_folds(object, function(fold, k) {
      list(rows = splits$first_task[k] - 1 + seq_len(splits$n_test[k]),
           test = fold$test, train = fold$train, context_id = splits$fingerprint[k])
    })
    id <- object$identity$design_id
    dataset_id <- object$identity$dataset_id
    locations_id <- dataset_id
    membership_kind <- "planned"
    if (!is.null(support_scenario) &&
        (!is.character(support_scenario) || length(support_scenario) != 1L ||
         !support_scenario %in% names(object$support))) {
      stop("Unknown validation support scenario.")
    }
    support <- if (is.null(support_scenario)) NULL else object$support[[support_scenario]]
  } else if (inherits(object, "sperrorestdeployment")) {
    registry <- object$registry
    locations <- object$locations
    plan <- build_deployment_plan(registry, locations, object$membership, object$tasks$mass,
                                  object$prediction_support)
    for (field in names(plan)) {
      if (!identical(object[[field]], plan[[field]])) {
        stop("Inconsistent deployment ", field, ".")
      }
    }
    if (!is.null(support_scenario)) {
      stop("Deployment support comes from prediction_support in deployment_task().")
    }
    membership <- object$membership
    contexts <- unique(membership$context)
    groups <- split(seq_len(nrow(object$tasks)), match(membership$context, contexts))
    batches <- lapply(seq_along(groups), function(k) {
      list(rows = groups[[k]], test = groups[[k]], train = membership$train[[contexts[k]]],
           context_id = object$context_ids[contexts[k]])
    })
    id <- object$identity$deployment_id
    dataset_id <- object$identity$dataset_id
    locations_id <- object$identity$locations_id
    membership_kind <- "specified"
    support <- list(prediction = object$prediction_support)
  } else {
    stop("Supply a validation_design() or deployment_task() object.")
  }

  identity <- list(task_set_id = id, dataset_id = dataset_id, locations_id = locations_id,
                   membership_kind = membership_kind,
                   reference_ids = vapply(batches, function(batch) batch$context_id, character(1)))
  list(registry = registry, locations = locations, tasks = object$tasks[c("task_id", "obs_id")],
       batches = batches, identity = identity, support = support,
       reference_units = task_xy_units(registry$crs), prediction_units = task_xy_units(locations$crs))
}

# Native data are held once in the registry. Callbacks see normalized point
# geometry and a projection of the declared predictors, without native objects
# that could carry undeclared responses.
task_xy_units <- function(crs) {
  xy_units <- NA_character_
  if (!is.null(crs) && !is.na(crs[["wkt"]])) {
    loadNamespace("sf")
    xy_units <- crs$units_gdal
  }
  xy_units
}

# Extract keyed coordinates and chosen predictors in the specified occurrence
# order for descriptor evaluation.
task_geometry_view <- function(registry, index, predictors, units) {
  list(obs_id = registry$obs_id[index], xy = geometry_rows(registry$xy, index),
       attributes = registry$attributes[index, predictors, drop = FALSE],
       crs = registry$crs, xy_units = units, id_scope = registry$id_scope)
}

# Select known keyed support declarations for the requested tasks or
# observation IDs.
batch_support <- function(table, key, ids) {
  if (is.null(table)) {
    return(NULL)
  }
  rows <- match(ids, table[[key]])
  table[rows[!is.na(rows)], , drop = FALSE]
}

# Prepare the shared reference sample and aligned query rows for descriptor
# callbacks; size-only requests avoid expanding training membership.
make_task_batch <- function(source, batch, predictors, reference_predictors = predictors,
                            size_only = FALSE) {
  n <- length(source$registry$obs_id)
  if (size_only) {
    return(list(tasks = source$tasks[batch$rows, , drop = FALSE],
                training_counts = c(occurrences = training_size(batch$train, n),
                                    unique = training_unique_size(batch$train, n))))
  }
  train <- training_positions(batch$train, n)
  ref <- task_geometry_view(source$registry, train, reference_predictors,
                            source$reference_units)
  query <- task_geometry_view(source$locations, batch$test, predictors, source$prediction_units)
  tasks <- source$tasks[batch$rows, , drop = FALSE]
  # Support remains keyed. Absent specifications have no matching record.
  key <- if (source$identity$membership_kind == "planned") "task_id" else "obs_id"
  list(tasks = tasks, prediction = query, reference = ref,
       reference_positions = train, context_id = batch$context_id,
       membership_kind = source$identity$membership_kind,
       support = list(prediction = batch_support(source$support[["prediction"]], key, tasks[[key]]),
                      measurement = batch_support(source$support[["measurement"]], "obs_id", ref$obs_id)))
}
