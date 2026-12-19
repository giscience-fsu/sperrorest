# Model declarations and input preparation. Verify transformed training and
# test inputs and preserve the identities of supplied and effective
# observations.

# Build ordered learner views from registry rows and prediction occurrences.
# Check native geometry against the registry before passing data to callbacks.
# Keep occurrence keys alongside the data and remove outcomes from predictors
# supplied at prediction time.

# Extract data columns while omitting native geometry columns from the
# ordinary model attribute view.
model_attributes <- function(data) {
  if (inherits(data, "sf")) {
    values <- sf::st_drop_geometry(data)
    return(as.data.frame(values[!vapply(values, inherits, logical(1), "sfc")]))
  }
  if (inherits(data, "SpatialPointsDataFrame")) {
    return(data@data)
  }
  if (inherits(data, "SpatVector") && ncol(data) == 0L) {
    return(data.frame(row.names = seq_len(nrow(data))))
  }
  as.data.frame(data)
}

# Read the geometry of supported native point data for snapshot and
# transformation checks.
model_geometry <- function(data) {
  if (!inherits(data, c("sf", "SpatVector", "SpatialPointsDataFrame"))) {
    return(NULL)
  }
  geometry <- sf::st_geometry(sf::st_as_sf(data))
  if (!inherits(geometry, "sfc_POINT") || any(sf::st_is_empty(geometry))) {
    stop("Native model inputs require one nonempty point per occurrence.")
  }
  xy <- sf::st_coordinates(geometry)
  if (nrow(xy) != nrow(data) || ncol(xy) != 2L || any(!is.finite(xy))) {
    stop("Native model inputs require aligned finite XY coordinates.")
  }
  list(xy = unname(xy), wkt = sf::st_crs(geometry)[["wkt"]])
}

# Extract comparable attribute and geometry views so changes to model inputs
# can be recorded reliably.
model_data_snapshot <- function(data) {
  if (!is.data.frame(data) && !inherits(data, c("SpatVector", "SpatialPointsDataFrame"))) {
    stop("Model callbacks must return data frames or supported native point data.")
  }
  if (anyDuplicated(names(data))) {
    stop("Model data column names must be unique.")
  }
  list(class = as.character(class(data)), attributes = model_attributes(data), geometry = model_geometry(data))
}

# Select declared model columns while preserving the native geometry for
# spatial callbacks.
model_select_columns <- function(data, columns) {
  if (inherits(data, "sf")) {
    # sf retains active geometry through column selection.
    return(data[, columns, drop = FALSE])
  }
  if (inherits(data, "SpatVector")) {
    if (!length(columns)) {
      terra::values(data) <- NULL
      return(data)
    }
    return(data[, columns])
  }
  if (inherits(data, "SpatialPointsDataFrame") && !length(columns)) {
    data@data <- data@data[, columns, drop = FALSE]
    return(data)
  }
  data[, columns, drop = FALSE]
}

# Check that training data contain all outcomes required by the declaration
# and present the appropriate selected inputs to fitting.
model_fitting_data <- function(spec, view) {
  outcomes <- if (is.null(spec$formula)) view$outcomes else all.vars(spec$formula[[2L]])
  if (!all(outcomes %in% names(model_attributes(view$data)))) {
    stop("Prepared fitting data must contain the outcome columns used to fit the model.")
  }
  # When a different variable supplies the formula response, do not allow
  # the assessment response to enter the fitted formula through a dot.
  model_select_columns(view$data, setdiff(names(view$data), setdiff(view$outcomes, outcomes)))
}

# Resolve the response declaration and prevent outcome inputs from being
# quietly exposed to prediction.
model_outcome_columns <- function(spec, context) {
  if (!is.null(spec$response) && !identical(spec$response, context$response)) {
    stop("Model specification and assessment context disagree on the response column.")
  }
  unique(c(context$response, if (!is.null(spec$formula)) all.vars(spec$formula[[2L]])))
}

# Check that the recovered native rows match the registry attributes before
# making them available to an adapter.
model_registry_view <- function(native, registry, rows) {
  snapshot <- model_data_snapshot(native)
  expected <- registry$attributes[rows, , drop = FALSE]
  if (!all(names(expected) %in% names(snapshot$attributes)) ||
      !identical(prediction_payload(snapshot$attributes[names(expected)]), prediction_payload(expected))) {
    stop("Native model attributes disagree with the verified registry rows.")
  }
  if (is.null(registry$xy)) {
    if (!is.null(snapshot$geometry)) {
      stop("Unexpected native geometry for a coordinate-free registry.")
    }
    return(list(attributes = snapshot$attributes, crs = NA_character_))
  }
  expected_wkt <- if (is.null(registry$crs)) NA_character_ else registry$crs[["wkt"]]
  if (is.null(snapshot$geometry)) {
    xy <- unname(as.matrix(snapshot$attributes[registry$coord_names]))
    wkt <- expected_wkt
  } else {
    xy <- snapshot$geometry$xy
    wkt <- snapshot$geometry$wkt
  }
  if (!identical(as.double(xy), as.double(registry$xy[rows, , drop = FALSE])) ||
      !identical(wkt, expected_wkt)) {
    stop("Native model geometry or CRS disagrees with the verified registry.")
  }
  list(attributes = snapshot$attributes, crs = wkt)
}

# Subset in occurrence order using the native class's indexing convention.
model_subset_rows <- function(data, rows) {
  if (inherits(data, "SpatVector")) {
    return(data[rows, ])
  }
  data[rows, , drop = FALSE]
}

# Prepare one role of a split using the original registry, ordered membership
# and appropriate response access.
model_input <- function(spec, context, split_id, role, membership = "planned",
                        for_prediction = role == "test") {
  split <- prediction_split_position(context, split_id)
  registry <- context$design$registry
  selected <- prediction_occurrences(context, split, role, membership)
  representation <- if (for_prediction) spec$pred_data else spec$model_data
  if (is.null(context$input_cache)) {
    native <- model_subset_rows(registry_native(registry), selected$rows)
    snapshot <- model_registry_view(native, registry, selected$rows)
    data <- if (representation == "native") native else snapshot$attributes
    crs <- snapshot$crs
    outcomes <- model_outcome_columns(spec, context)
    if (!for_prediction && !all(outcomes %in% names(snapshot$attributes))) {
      stop("The training model view does not contain its declared outcome columns.")
    }
    predictors <- spec$predictors
    if (!is.null(predictors) &&
        (any(predictors %in% outcomes) || !all(predictors %in% names(snapshot$attributes)))) {
      stop("Declared predictors must be present user columns distinct from the outcomes.")
    }
  } else {
    cache <- context$input_cache
    crs <- cache$crs
    if (representation == "native") {
      data <- model_subset_rows(cache$native, selected$rows)
    } else {
      data <- cache$attributes[selected$rows, , drop = FALSE]
      if (inherits(cache$native, "SpatVector")) {
        rownames(data) <- NULL
      }
    }
  }
  model_ordered_view(spec, data, selected$tasks, model_outcome_columns(spec, context),
                     geometry_rows(registry$xy, selected$rows), crs, role, for_prediction)
}

# Apply predictor selection and role-specific outcome handling while retaining
# the ordered task metadata passed to callbacks.
model_ordered_view <- function(spec, data, tasks, outcomes, xy, crs, role, for_prediction) {
  columns <- names(data)
  if (!is.null(spec$predictors)) {
    columns <- columns[columns %in% c(spec$predictors, outcomes)]
  }
  if (for_prediction) {
    columns <- setdiff(columns, outcomes)
  }
  list(data = model_select_columns(data, columns), tasks = tasks, outcomes = outcomes,
       role = if (for_prediction) "test" else role, xy = xy, crs = crs)
}


# Check the named artifact collection and reject fields outside the supported
# retention choices.
model_artifacts <- function(x) {
  if (is.null(x)) {
    return(list())
  }
  check_model_arguments(x, character(), "Model artifacts")
  if (any(!names(x) %in% c("tuning", "features", "diagnostics"))) {
    stop("Callback artifacts must be named tuning, features or diagnostics.")
  }
  x
}

# The map is relative to the incoming occurrences, never to observation IDs.
# The transform must maintain the active point geometry and native class.
model_transform <- function(view, callback, effect = NULL) {
  before <- model_data_snapshot(view$data)
  result <- callback(view$data, view$tasks)
  check_model_arguments(result, character(), "Model transformation output")
  if (any(!names(result) %in% c("data", "rows", "settings", "artifacts", "effect")) ||
      !all(c("data", "rows") %in% names(result))) {
    stop("Model transformations must return data and explicit occurrence positions in rows.")
  }
  if (!is.null(effect) && !is.null(result$effect) && !identical(result$effect, effect)) {
    stop("The transformation effect contradicts the preprocessing declaration.")
  }
  effect <- model_task_effect(if (is.null(effect)) result$effect else effect)
  rows <- prediction_membership(result$rows, nrow(view$tasks))
  after <- model_data_snapshot(result$data)
  if (is.null(rows) || identical(rows, "planned") ||
      (view$role == "train" && !length(rows)) || nrow(after$attributes) != length(rows)) {
    stop("Transformed data must align with explicit occurrence positions.")
  }
  geometry <- before$geometry
  if (!is.null(geometry)) {
    geometry$xy <- geometry$xy[rows, , drop = FALSE]
  }
  if (!identical(geometry, after$geometry) ||
      (!is.null(geometry) && !identical(before$class, after$class))) {
    stop("A transformation changed the mapped native geometry, CRS or spatial class.")
  }
  if (view$role != "train" && any(view$outcomes %in% names(result$data))) {
    stop("Prediction inputs cannot contain the declared outcome columns.")
  }
  changed <- !identical(model_configuration(before$attributes[rows, , drop = FALSE])$payload,
                        model_configuration(after$attributes)$payload) ||
    !identical(before$class, after$class)
  if (!is.null(result$settings)) {
    prediction_declaration(result$settings, "Realized transformation settings")
  }
  changed_columns <- if (changed) model_changed_columns(before$attributes, after$attributes, rows)
  view$data <- result$data
  view$tasks <- view$tasks[rows, , drop = FALSE]
  view["xy"] <- list(geometry_rows(view$xy, rows))
  list(view = view, settings = result$settings, artifacts = model_artifacts(result$artifacts),
       changed_columns = changed_columns,
       effect = if (effect == "unknown" && !changed) "unchanged" else effect)
}

# Describe training membership by slots within the original ordered draw list
# so repeated observation IDs remain distinguishable.
model_membership_slots <- function(view, planned_size) {
  if (is.null(view)) {
    return(NULL)
  }
  slots <- view$tasks$occurrence
  if (identical(slots, seq_len(planned_size))) "planned" else slots
}
