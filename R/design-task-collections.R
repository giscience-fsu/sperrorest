# Design, task populations and membership. Construct deployment and validation
# task collections and associate prediction positions with their reference
# observations. Align downstream quantities by task ID.

#' Construct a reusable validation design
#'
#' @param data Observation data frame or native point data (sf POINT,
#'   terra SpatVector points or sp SpatialPointsDataFrame).
#' @param coords Two coordinate column names for spatial data frames. Omit
#'   for native spatial objects or for ordinary nonspatial data frames and
#'   tibbles. Column names alone do not declare coordinates.
#' @param id Name of a unique observation ID column. The default uses local
#'   row labels.
#' @param crs CRS of the data-frame coordinates, accepted by sf. Omit for
#'   native spatial or coordinate-free inputs. Spatial distance descriptors
#'   require a known CRS with usable units.
#' @param partitions Realized resampling partitions with train and test row
#'   positions. Supply these or a sampling function.
#' @param smp_fun Resampling function accepting data and, if needed, coords.
#'   A coordinate-free design supports random or grouped folds, ordinary
#'   leave-one-out and nonspatial bootstrap. Supply coords or native point
#'   geometry to use a spatial resampler.
#' @param smp_args Named arguments to pass to the sampling function.
#' @param assessment One of "heldout", "bootstrap" or "custom".
#' @param allow_overlap,replacement Whether split membership may overlap or
#'   contain repeated draws. Defaults permit both for bootstrap designs.
#' @param predictors Names of attributes allowed into characterization
#'   callbacks. Only declare predictors here. IDs, coordinates and response
#'   columns should be kept separate. The default exposes no attributes.
#' @param support Named support scenarios. Each may contain a measurement
#'   table keyed by obs_id and a prediction table keyed by task_id.
#' @param ... Reserved. Supply the source declaration argument by its exact name.
#' @param source_provenance Optional uniquely named list of source declarations.
#'   Each source is a named list of nonempty text fields drawn from
#'   `title`, `provider`, `identifier`, `url`, `version`, `acquired`,
#'   `licence`, `preprocessing` and `checksum`. The declarations are stored
#'   under `provenance$declared$data_sources` and do not affect dataset, design
#'   or target identities. Identifiers, licences and checksums are user
#'   declarations. The package does not validate them or retrieve source files.
#' @return A sperrorestdesign object with planned memberships. Use
#'   [characterize_tasks()] to compute descriptors before model fitting.
#' @examples
#' design <- validation_design(iris, smp_fun = partition_cv,
#'   smp_args = list(nfold = 5, seed1 = 42), predictors = "Sepal.Length")
#' characterize_tasks(design, descriptor_training_size)$values
#' @references
#' Brenning, A. (2012). Spatial cross-validation and bootstrap for the
#' assessment of prediction rules in remote sensing: The R package sperrorest.
#' 2012 IEEE International Geoscience and Remote Sensing Symposium, 5372–5375.
#' \doi{10.1109/IGARSS.2012.6352393}
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [split_membership()], [deployment_task()], [characterize_tasks()],
#'   [partition_cv()]
#' @export
validation_design <- function(data, coords = NULL, id = NULL, crs = NULL,
                              partitions = NULL, smp_fun = NULL, smp_args = list(),
                              assessment = "heldout", allow_overlap = NULL,
                              replacement = NULL, predictors = character(),
                              support = list(), ..., source_provenance = NULL) {
  if (length(suppressWarnings(match.call(expand.dots = FALSE))[["..."]])) {
    stop("Unused arguments. Use the exact name 'source_provenance' for data source declarations.")
  }
  sources <- data_source_declarations(source_provenance)
  registry <- observation_registry(data, coords, id, crs)
  check_task_predictors(predictors, registry, registry)
  design <- new_validation_design(registry, partitions, smp_fun, smp_args,
                                  assessment, allow_overlap, replacement, support)
  design$provenance$declared$data_sources <- sources
  design$predictors <- predictors
  design
}

#' Construct deployment prediction tasks
#'
#' @inheritParams validation_design
#' @param newdata Deployment cases and their attributes. Responses are
#'   optional. The rows can be a sample of a larger target population.
#'   Use coordinate-free data frames for both data and newdata when the
#'   task has no spatial location.
#' @param newcoords Coordinate column names for a prediction data frame.
#'   Defaults to coords for a data frame and to NULL for native point data.
#' @param newid Name of a unique prediction-location ID column.
#' @param newcrs Prediction data-frame CRS. Defaults to crs for a data frame
#'   and to NULL for native point data. Transform differing CRSs explicitly.
#' @param training Ordered vector of reference positions or supplied IDs, or
#'   a named list of such vectors. NULL explicitly defaults to all rows of
#'   data. Repeated training occurrences are retained.
#' @param context For multiple reference samples, a character vector naming
#'   the training sample for each prediction row.
#' @param mass Finite nonnegative target mass per prediction row. Defaults to
#'   one per row. Masses must total a finite positive value and are stored
#'   on the supplied scale.
#' @param prediction_support Optional data frame of support metadata keyed by
#'   prediction obs_id. It can cover a subset of locations.
#' @return A sperrorestdeployment object with task keys, reference memberships,
#'   target masses and provenance. Use [characterize_tasks()] with this object
#'   or with a [validation_design()].
#' @examples
#' d <- data.frame(x = 1:6, y = 0)
#' p <- data.frame(x = c(2.5, 5.5), y = 1)
#' target <- deployment_task(d, p, coords = c("x", "y"), training = c(1, 3, 5),
#'   mass = c(1, 2))
#' characterize_tasks(target, descriptor_training_size)$values
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [validation_design()], [characterize_tasks()],
#'   [diagnose_shift()]
#' @export
deployment_task <- function(data, newdata, coords = NULL, id = NULL, crs = NULL,
                            newcoords = NULL, newid = NULL, newcrs = NULL,
                            training = NULL, context = NULL, mass = NULL,
                            predictors = character(), prediction_support = NULL, ...,
                            source_provenance = NULL) {
  if (length(suppressWarnings(match.call(expand.dots = FALSE))[["..."]])) {
    stop("Unused arguments. Use the exact name 'source_provenance' for data source declarations.")
  }
  sources <- data_source_declarations(source_provenance)
  registry <- observation_registry(data, coords, id, crs)
  if (is.data.frame(newdata) && !inherits(newdata, "sf")) {
    if (is.null(newcoords)) {
      newcoords <- coords
    }
    if (is.null(newcrs)) {
      newcrs <- crs
    }
  }
  locations <- observation_registry(newdata, newcoords, newid, newcrs)
  check_task_predictors(predictors, locations, registry)
  n <- length(locations$obs_id)
  if (is.null(mass)) {
    mass <- rep(1, n)
  }
  membership <- deployment_membership(registry, n, training, context)
  plan <- build_deployment_plan(registry, locations, membership, mass, prediction_support)
  if (!is.null(sources)) {
    plan$provenance <- list(declared = list(data_sources = sources))
  }
  structure(c(list(registry = registry, locations = locations, membership = membership,
                   predictors = predictors, prediction_support = prediction_support,
                   descriptors = list()), plan), class = "sperrorestdeployment")
}

# Require unique predictor names present in both query and reference
# attributes before comparing descriptor inputs.
check_task_predictors <- function(predictors, locations, registry) {
  if (!is.character(predictors) || anyNA(predictors) || anyDuplicated(predictors) ||
      !all(predictors %in% names(locations$attributes)) ||
      !all(predictors %in% names(registry$attributes))) {
    stop("Predictors must be unique attribute names present in both views.")
  }
}

# Normalize shared or named deployment reference training draws and validate
# them against the reference registry.
deployment_membership <- function(registry, n, training, context) {
  if (is.null(training)) {
    training <- seq_along(registry$obs_id)
  }
  if (!is.list(training)) {
    training <- list(reference = training)
  }
  labels <- names(training)
  if (!length(training) || is.null(labels) || anyNA(labels) ||
      any(!nzchar(labels)) || anyDuplicated(labels)) {
    stop("Training contexts must have unique nonempty names.")
  }
  if (is.null(context) && length(labels) == 1L) {
    context <- rep(labels, n)
  }
  if (!is.character(context) || length(context) != n || !setequal(context, labels)) {
    stop("Supply one training context per prediction row and use every context.")
  }
  train <- lapply(training, function(index) {
    if (is.character(index)) {
      if (!is.null(registry$id_scope)) {
        stop("Training by ID requires a supplied observation ID column.")
      }
      index <- match(index, registry$obs_id)
    }
    if (!length(index) || is.object(index)) {
      stop("Training contexts require nonempty ordered membership.")
    }
    check_positions(index, length(registry$obs_id))
    as.integer(index)
  })
  list(train = train, context = as.integer(match(context, labels)))
}

# Create stable deployment task and reference membership keys after checking
# coordinate and population compatibility.
build_deployment_plan <- function(registry, locations, membership, mass, prediction_support) {
  dataset_id <- dataset_fingerprint(registry)
  locations_id <- dataset_fingerprint(locations)
  if (xor(is.null(registry$xy), is.null(locations$xy))) {
    stop("Training and deployment must both supply coordinates or both be coordinate-free.")
  }
  check_task_crs(registry$crs, locations$crs)
  n <- length(locations$obs_id)
  if (!is.numeric(mass) || is.object(mass) || !is.null(dim(mass)) ||
      length(mass) != n || any(!is.finite(mass) | mass < 0) ||
      !is.finite(sum(mass)) || sum(mass) <= 0) {
    stop("Supply finite nonnegative target masses with one per row and a positive total.")
  }
  if (!is.null(prediction_support)) {
    keys <- if (is.data.frame(prediction_support)) prediction_support[["obs_id"]] else NULL
    if (!is.character(keys) || anyNA(keys) || anyDuplicated(keys) ||
        !all(keys %in% locations$obs_id)) {
      stop("Prediction support requires unique, known prediction obs_id keys.")
    }
  }
  mass <- as.double(mass)
  contexts <- membership$train
  context <- membership$context
  check_positions(context, length(contexts))
  if (length(context) != n || !setequal(context, seq_along(contexts))) {
    stop("Invalid deployment training contexts.")
  }
  context_ids <- vapply(contexts, function(train) {
    check_positions(train, length(registry$obs_id))
    if (!length(train) || !is.integer(train)) {
      stop("Invalid deployment training membership.")
    }
    design_fingerprint("deployment-reference", list(dataset_id, train))
  }, character(1), USE.NAMES = FALSE)
  row_context <- context_ids[context]
  grouping <- match(context, unique(context))
  deployment_id <- design_fingerprint("deployment", list(
    dataset_id, locations_id, row_context, grouping
  ))
  identity <- list(schema = 1L, dataset_id = dataset_id, locations_id = locations_id,
                   deployment_id = deployment_id,
                   support_id = design_fingerprint("deployment-support",
                                                   descriptor_payload(prediction_support)),
                   target_id = design_fingerprint("deployment-mass", list(deployment_id, mass)))
  tasks <- data.frame(task_id = paste0(deployment_id, "/prediction/", seq_len(n)),
                      context_id = row_context, obs_id = canonical_text(locations$obs_id),
                      mass = mass, stringsAsFactors = FALSE)
  list(identity = identity, context_ids = context_ids, tasks = tasks)
}

# Check whether task and reference CRS declarations describe the same geometry
# system before distance operations.
check_task_crs <- function(a, b) {
  # Access the serialized WKT directly, including on fresh workers.
  wkt <- function(crs) {
    if (is.null(crs)) NA_character_ else crs[["wkt"]]
  }
  wa <- wkt(a)
  wb <- wkt(b)
  if (!identical(wa, wb) &&
      (is.na(wa) || is.na(wb) || !isTRUE(sf::st_crs(wa) == sf::st_crs(wb)))) {
    stop("Incompatible training and prediction CRS. Transform inputs explicitly.")
  }
}

#' @rdname validation_design
#' @param x A validation design to print.

# Summarize the planned repetitions, splits and held-out task population
# without expanding membership.
#' @export
print.sperrorestdesign <- function(x, ...) {
  cat("Validation design |", length(x$registry$obs_id), "observations |",
      nrow(x$splits), "splits |", nrow(x$tasks), "expected held-out tasks\n")
  cat(length(x$descriptors), "descriptor attachments |",
      length(x$provenance$declared$data_sources), "declared data sources\n")
  invisible(x)
}
