# Task descriptors. Define reusable specifications for descriptors of a
# prediction location and its reference sample.

#' Describe geographic nearest-neighbour distances
#'
#' @param batch Task batch supplied by [characterize_tasks()].
#' @param reference_model Reserved for the common descriptor callback contract.
#' @param ranks Distinct positive integer ranks, in requested output order.
#' @param exclude_self Exclude all reference occurrences with the query's
#'   observation ID. For deployment, enable only when both inputs have supplied
#'   IDs from a common domain.
#' @return Values with one column per rank in metres, with accompanying
#'   metadata. Projected distances are planar in the declared CRS converted
#'   to metres. Geographic distances are spherical great-circle distances.
#'   Counts include repeated reference draws. Distinct coincident observations
#'   can have distance zero. Unavailable ranks return NA.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = c(0, 3, 6), y = c(0, 4, 8))
#'   target <- deployment_task(d, d[1, ], coords = c("x", "y"), crs = 3857,
#'     training = 2:3)
#'   characterize_tasks(target, descriptor_neighbours, list(ranks = 1:2))$values
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [characterize_tasks()], [descriptor_feature_distance()],
#'   [descriptor_local_density()]
#' @export
descriptor_neighbours <- function(batch, reference_model = NULL, ranks = 1L,
                                  exclude_self = FALSE) {
  neighbours <- registry_neighbours(batch$prediction, batch$reference, ranks, exclude_self,
                                    batch$distance_spec)
  names <- paste0("nn_", format(ranks, scientific = FALSE, trim = TRUE), "_m")
  distances <- matrix(neighbours$distance_m, ncol = length(ranks), byrow = TRUE,
                      dimnames = list(NULL, names))
  values <- data.frame(task_id = batch$tasks$task_id, distances, check.names = FALSE,
                       stringsAsFactors = FALSE)
  list(values = values, columns = neighbour_distance_columns(names, ranks))
}

# Record units and missing-rank behavior for each selected neighbour-distance
# column.
neighbour_distance_columns <- function(columns, ranks) {
  descriptor_columns(columns, paste("Distance to reference occurrence rank", ranks),
                     "m", "NA when the requested rank is unavailable")
}

#' Describe reference training sample size
#'
#' @inheritParams descriptor_neighbours
#' @return Values giving the number of ordered reference occurrences and
#'   the number of unique observation IDs, with column metadata.
#' @examples
#' d <- data.frame(x = 1:4, y = 0)
#' target <- deployment_task(d, d[1, ], coords = c("x", "y"), training = c(2, 2, 3))
#' characterize_tasks(target, descriptor_training_size)$values
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [characterize_tasks()], [descriptor_neighbours()],
#'   [descriptor_predictors()]
#' @export
descriptor_training_size <- function(batch, reference_model = NULL) {
  counts <- batch$training_counts
  if (is.null(counts)) {
    ids <- batch$reference$obs_id
    counts <- c(occurrences = length(ids), unique = length(unique(ids)))
  }
  values <- data.frame(task_id = batch$tasks$task_id,
                       training_occurrences = counts[["occurrences"]],
                       training_unique = counts[["unique"]], stringsAsFactors = FALSE)
  columns <- descriptor_columns(c("training_occurrences", "training_unique"),
                               c("Number of reference draws", "Number of unique reference observations"),
                               "count", "Always defined")
  list(values = values, columns = columns)
}

#' Describe selected prediction-location predictors
#'
#' @inheritParams descriptor_neighbours
#' @param columns Names of predictors declared by the task constructor and
#'   made available to this descriptor.
#' @return Typed predictor values and metadata. Missing values and factor
#'   levels, including ordered levels, follow the prediction attributes.
#' @examples
#' d <- data.frame(x = 1:4, y = 0, forest = factor(c("yes", "no", "yes", "no")))
#' target <- deployment_task(d, d[1:2, ], coords = c("x", "y"), predictors = "forest")
#' characterize_tasks(target, descriptor_predictors, list(columns = "forest"))$values
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [characterize_tasks()], [descriptor_feature_distance()],
#'   [diagnose_shift()]
#' @export
descriptor_predictors <- function(batch, reference_model = NULL, columns) {
  attrs <- batch$prediction$attributes
  if (!is.character(columns) || !length(columns) || anyNA(columns) ||
      anyDuplicated(columns) || "task_id" %in% columns || !all(columns %in% names(attrs))) {
    stop("Select unique declared predictor columns other than task_id.")
  }
  values <- data.frame(task_id = batch$tasks$task_id, stringsAsFactors = FALSE)
  values[columns] <- attrs[columns]
  metadata <- descriptor_columns(columns, paste("Prediction-location predictor", columns),
                                 NA_character_, "Missing values preserved from the input")
  list(values = values, columns = metadata)
}

# Construct the shared table of result column definitions, units and
# missingness conventions.
descriptor_columns <- function(column, definition, unit, missing) {
  data.frame(column = column, definition = definition, unit = unit, missing = missing,
             stringsAsFactors = FALSE)
}
