# Task descriptors. Record descriptor definitions and their inputs so stored
# columns can be checked before being reused.

# Canonicalize declared settings and result tables. Arbitrary objects,
# functions and their environments cannot serve as automatically verified keys.
descriptor_payload <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (identical(class(x), "data.frame")) {
    return(list("data.frame", nrow(x), canonical_text(names(x)),
                unname(lapply(x, descriptor_payload))))
  }
  if (is.list(x) && all(names(attributes(x)) %in% "names")) {
    return(list("list", canonical_text(names(x)), unname(lapply(x, descriptor_payload))))
  }
  canonical_attribute(x, seq_along(x), "descriptor values or configuration")
}

# Record a declared descriptor version and inspectable function implementation
# for later comparison of independently created results.
descriptor_implementation <- function(fun, version) {
  if (!is.null(version) &&
      (!is.character(version) || length(version) != 1L || is.na(version) || !nzchar(version))) {
    stop("A descriptor version must be one nonempty string.")
  }
  builtin <- list(neighbours = descriptor_neighbours, local_density = descriptor_local_density,
                  angular_coverage = descriptor_angular_coverage,
                  feature_distance = descriptor_feature_distance,
                  semivariogram = descriptor_semivariogram,
                  training_size = descriptor_training_size, predictors = descriptor_predictors)
  matched <- names(builtin)[vapply(builtin, identical, logical(1), fun)]
  if (length(matched)) {
    return(list(kind = "builtin", function_id = matched, version = 1L))
  }
  list(kind = "custom", declared_version = version)
}

# Require keyed value and column-metadata tables that identify exactly the
# tasks and descriptor columns produced by the callback.
check_descriptor_output <- function(output, keys) {
  if (!is.list(output) || !is.data.frame(output$values) || !is.data.frame(output$columns)) {
    stop("A descriptor must return values and columns data frames.")
  }
  values <- as.data.frame(output$values)
  columns <- as.data.frame(output$columns)
  ids <- values[["task_id"]]
  if (!is.character(ids) || anyNA(ids) || anyDuplicated(ids) || !setequal(ids, keys)) {
    stop("Descriptor values require exactly one row per supplied task_id.")
  }
  fields <- names(values)[names(values) != "task_id"]
  if (!length(fields) || anyNA(names(values)) || any(!nzchar(names(values))) ||
      anyDuplicated(names(values))) {
    stop("Descriptor values require unique, nonempty column names.")
  }
  if (!identical(names(columns), c("column", "definition", "unit", "missing")) ||
      !all(vapply(columns, is.character, logical(1))) ||
      !identical(columns$column, fields) || anyNA(columns$definition) ||
      any(!nzchar(columns$definition)) || anyNA(columns$missing) || any(!nzchar(columns$missing))) {
    stop("Provide column, definition, unit and missing metadata for each descriptor column in order.")
  }
  rownames(columns) <- NULL
  values <- values[match(keys, ids), c("task_id", fields), drop = FALSE]
  schema <- lapply(fields, function(name) canonical_attribute(values[[name]], integer(), name))
  list(values = values, columns = columns, schema = schema)
}

# Hash the descriptor definition, input sources, support declarations and
# recorded values as one reusable attachment.
descriptor_result_id <- function(verified, values, columns) {
  payload <- list(verified$source, verified$descriptor_id, verified$support_id,
                  descriptor_payload(columns), descriptor_payload(values))
  if (!is.null(verified$preprocessing_id)) {
    payload <- c(payload, list(verified$preprocessing_id))
  }
  design_fingerprint("descriptor-result", payload)
}
