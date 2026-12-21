# Task descriptors. Evaluate the same descriptor definitions on validation or
# deployment tasks. Keep results keyed to occurrence IDs and attach their
# input provenance.

#' Characterize validation or deployment prediction tasks
#'
#' @param object A [validation_design()] or [deployment_task()] object.
#' @param descriptor_fun Function accepting batch and reference_model first,
#'   followed by descriptor-specific arguments. It returns a list with values
#'   and columns data frames. See Details.
#' @param descriptor_args Named descriptor settings, including any
#'   preprocessing settings. Use plain lists, data frames or typed vectors.
#' @param predictors Predictor columns needed for this descriptor. By default
#'   uses the predictors declared by the task constructor. A subset can be
#'   supplied to restrict the attributes delivered to the callback.
#' @param version User-declared version for a custom descriptor function.
#'   The built-in functions have an implementation version.
#' @param reference_model Optional reference object passed to the function.
#' @param reference_provenance A user-declared reference model specification
#'   if reference_model is supplied. Include how it was estimated. It must
#'   use the same supported types as descriptor_args.
#' @param support_scenario Optional name of a validation support scenario.
#'   Deployment uses its prediction_support table.
#' @details A callback is called once per split or deployment context. The
#'   batch contains tasks with task_id and obs_id, aligned prediction and
#'   reference views with obs_id, xy, crs, xy_units and attributes, ordered
#'   reference_positions, context_id, membership_kind and keyed support.
#'   Coordinate-free views have NULL xy and crs. For spatial views,
#'   point geometry can be reconstructed from xy and crs. The callback
#'   receives only explicitly allowed predictor columns. Callers must also
#'   keep held-out responses out of custom function environments, arguments,
#'   supplied support records and reference models.
#'
#'   Return values with one row per task_id. Row order is immaterial. The
#'   remaining columns can be logical, integer, double, character, raw,
#'   factor, ordered factor, Date or POSIXct. Return columns with the
#'   character fields column, definition, unit and missing. Use
#'   NA_character_ for inapplicable units. Each batch must agree on column
#'   definitions, types and factor levels.
#'
#'   For a custom descriptor used in realized-task compatibility, set its
#'   sperrorest_dependencies attribute to a character vector and supply a
#'   version. Supported labels are prediction_predictors, reference_predictors,
#'   reference_membership, reference_size, coordinates, prediction_coordinates
#'   and support. Coordinates and support include the ordered reference
#'   context. Prediction_coordinates refers to the verified held-out geometry.
#'   Predictor
#'   dependencies cover all declared predictors supplied to the callback.
#'   An undeclared custom dependency leaves compatibility unresolved.
#' @return An object containing keyed values, column metadata and provenance.
#'   Validation membership comes from the supplied design, including a
#'   [realized_task_design()] when reconstructible. Deployment membership
#'   is specified.
#'   Use [attach_task_descriptors()] to store a named result on a task object.
#' @examples
#' d <- data.frame(x = 1:6, y = 0, habitat = factor(rep(c("dry", "wet"), 3)))
#' target <- deployment_task(d, d[1:2, ], coords = c("x", "y"),
#'   training = 3:6, predictors = "habitat")
#' design <- validation_design(d, coords = c("x", "y"),
#'   partitions = list(fold = list(train = 3:6, test = 1:2)), predictors = "habitat")
#' settings <- list(columns = "habitat")
#' v <- characterize_tasks(design, descriptor_predictors, settings)
#' p <- characterize_tasks(target, descriptor_predictors, settings)
#' identical(v$columns, p$columns)
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [validation_design()], [deployment_task()],
#'   [attach_task_descriptors()], [descriptor_neighbours()], [descriptor_training_size()], [descriptor_predictors()]
#' @details Built-in definitions include only predictor columns they use.
#'   Training size and geographic descriptors can therefore be compared across
#'   task populations with different declared model predictors. Settings, units,
#'   missing-value conventions and applicable preprocessing must still agree.
#'   Stored results retain their original definitions and identifiers. Custom
#'   descriptors still compare their full declared predictor inputs.
#' @export
characterize_tasks <- function(object, descriptor_fun, descriptor_args = list(),
                               predictors = object$predictors, version = NULL,
                               reference_model = NULL, reference_provenance = NULL,
                               support_scenario = NULL) {
  function_arg <- substitute(descriptor_fun)
  label <- if (is.symbol(function_arg)) as.character(function_arg) else NULL
  source <- characterization_source(object, support_scenario)
  if (is.null(predictors)) {
    predictors <- character()
  }
  check_task_predictors(predictors, source$locations, source$registry)
  if (!all(predictors %in% object$predictors)) {
    stop("Only predictors declared by the task constructor are available.")
  }
  if (!is.function(descriptor_fun) || !is.list(descriptor_args) ||
      is.object(descriptor_args) || (length(descriptor_args) &&
      (is.null(names(descriptor_args)) || anyNA(names(descriptor_args)) ||
       any(!nzchar(names(descriptor_args))) || anyDuplicated(names(descriptor_args)))) ||
      any(c("batch", "reference_model") %in% names(descriptor_args))) {
    stop("Supply a descriptor function and unique named descriptor_args.")
  }
  if (!is.null(reference_model) && is.null(reference_provenance)) {
    stop("Supply reference_provenance for the reference model.")
  }
  implementation <- descriptor_implementation(descriptor_fun, version)
  geographic <- identical(implementation$kind, "builtin") &&
    implementation$function_id %in% c("neighbours", "local_density", "angular_coverage", "semivariogram")
  if (geographic) {
    require_spatial_geometry(source$locations, "This spatial descriptor")
    require_spatial_geometry(source$registry, "This spatial descriptor")
  }
  feature_descriptor <- identical(implementation$function_id, "feature_distance")
  if (feature_descriptor) {
    check_feature_columns(descriptor_args[["columns"]], predictors)
    predictors <- descriptor_args[["columns"]]
  }
  definition <- list(implementation = implementation, settings = descriptor_args,
                     predictors = predictors, reference = reference_provenance)
  dependencies <- descriptor_dependency_declaration(descriptor_fun, implementation)
  if (!is.null(dependencies)) {
    definition$dependencies <- dependencies
  }
  semivariogram <- NULL
  if (identical(implementation$function_id, "semivariogram")) {
    semivariogram <- do.call(prepare_semivariogram,
                            c(list(reference_model = reference_model), descriptor_args))
    definition$semivariogram <- semivariogram$settings
    definition$distance <- list(unit = "m", projected = "grid Euclidean",
                                geographic = "spherical great-circle",
                                spherical_radius_m = earth_radius_metres)
  }
  definition <- descriptor_definition_inputs(definition)
  descriptor_id <- design_fingerprint("descriptor", descriptor_payload(definition))
  support_id <- design_fingerprint("descriptor-support", descriptor_payload(source$support))

  # Select the views needed by built-ins. Custom callbacks keep the full
  # declared view, including when a callback wraps a built-in descriptor.
  reference_predictors <- predictors
  distance_spec <- NULL
  if (identical(implementation$kind, "builtin") && !feature_descriptor) {
    reference_predictors <- character()
    if (implementation$function_id != "predictors") {
      predictors <- character()
    }
    if (geographic) {
      distance_spec <- spatial_distance_spec(source$locations$crs, source$registry$crs)
    }
  }

  results <- vector("list", length(source$batches))
  preprocessing <- if (feature_descriptor) vector("list", length(source$batches)) else NULL
  schema <- NULL
  for (i in seq_along(source$batches)) {
    batch <- make_task_batch(source, source$batches[[i]], predictors, reference_predictors,
                             size_only = identical(implementation$function_id, "training_size"))
    if (!is.null(distance_spec)) {
      batch$distance_spec <- distance_spec
    }
    if (!is.null(semivariogram)) {
      batch$semivariogram <- semivariogram
    }
    output <- do.call(descriptor_fun, c(list(batch = batch, reference_model = reference_model),
                                      descriptor_args))
    if (feature_descriptor) {
      preprocessing[[i]] <- list(context_id = batch$context_id,
                                 first_task_id = batch$tasks$task_id[1],
                                 settings = output$preprocessing)
    }
    checked <- check_descriptor_output(output, batch$tasks$task_id)
    if (i == 1L) {
      schema <- checked$schema
      columns <- checked$columns
    } else if (!identical(schema, checked$schema) || !identical(columns, checked$columns)) {
      stop("Descriptor column types and definitions must agree across batches.")
    }
    results[[i]] <- checked$values
  }
  values <- do.call(rbind, results)
  values <- values[match(source$tasks$task_id, values$task_id), , drop = FALSE]
  rownames(values) <- NULL
  provenance <- list(verified = list(source = source$identity, descriptor_id = descriptor_id,
                                     support_id = support_id),
                     declared = list(function_version = version, reference = reference_provenance),
                     recorded = list(function_label = label, definition = definition,
                                     support_scenario = support_scenario))
  if (feature_descriptor) {
    provenance$recorded$preprocessing <- preprocessing
    provenance$verified$preprocessing_id <- design_fingerprint(
      "descriptor-preprocessing", descriptor_payload(preprocessing)
    )
  }
  provenance$verified$result_id <- descriptor_result_id(provenance$verified, values, columns)
  structure(list(values = values, columns = columns, provenance = provenance),
            class = "sperrorest_characterization")
}

#' Attach a named descriptor result to a task object
#'
#' @param object A [validation_design()] or [deployment_task()] object.
#' @param name Name for the descriptor collection.
#' @param result A result from [characterize_tasks()] for this task set.
#' @return A copy of the input object with the named result in descriptors.
#' @examples
#' d <- data.frame(x = 1:4, y = 0)
#' target <- deployment_task(d, d[1:2, ], coords = c("x", "y"), training = 3:4)
#' result <- characterize_tasks(target, descriptor_training_size)
#' attach_task_descriptors(target, "size", result)$descriptors$size$values
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [task_descriptor_columns()], [characterize_tasks()], [diagnose_shift()],
#'   [weight_calibration()]
#' @export
attach_task_descriptors <- function(object, name, result) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name) ||
      !inherits(result, "sperrorest_characterization")) {
    stop("Supply one collection name and a characterization result.")
  }
  provenance <- result$provenance
  source <- characterization_source(object, provenance$recorded$support_scenario)
  verified <- provenance$verified
  support_id <- design_fingerprint("descriptor-support", descriptor_payload(source$support))
  definition <- provenance$recorded$definition
  descriptor_id <- design_fingerprint("descriptor", descriptor_payload(definition))
  preprocessing_id <- NULL
  if (!is.null(provenance$recorded$preprocessing)) {
    preprocessing_id <- design_fingerprint(
      "descriptor-preprocessing", descriptor_payload(provenance$recorded$preprocessing)
    )
  }
  if (!identical(preprocessing_id, verified$preprocessing_id) ||
      !identical(source$identity, verified$source) ||
      !identical(source$tasks$task_id, result$values$task_id) ||
      !all(definition$predictors %in% object$predictors) ||
      !identical(support_id, verified$support_id) ||
      !identical(descriptor_id, verified$descriptor_id) ||
      !identical(descriptor_result_id(verified, result$values, result$columns), verified$result_id)) {
    stop("Incompatible or modified descriptor result.")
  }
  object$descriptors[[name]] <- result
  object
}
