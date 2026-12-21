# Task descriptors. Identify which data and membership changes can invalidate
# each descriptor rather than treating every model-side change alike.

# Dependency declarations describe the actual attachment input, including
# fields used by complete-case eligibility. Distances conservatively use
# ordered occurrences, including multiplicity and tied neighbour positions.
task_descriptor_dependencies <- function(definition) {
  type <- definition$implementation$function_id
  columns <- definition$settings$columns
  if (is.null(type)) {
    rule <- definition$dependencies
    if (is.null(rule)) {
      return(list(version = 1L, kind = "unknown"))
    }
    columns <- definition$predictors
    kind <- "declared"
  } else {
    kind <- "builtin"
    rule <- switch(type, predictors = "prediction_predictors",
      training_size = "reference_size",
      feature_distance = c("prediction_predictors", "reference_predictors", "reference_membership"),
      c("coordinates", "reference_membership"))
  }
  list(version = 1L, kind = kind, needs = rule,
       prediction = if ("prediction_predictors" %in% rule) columns,
       reference = if ("reference_predictors" %in% rule) columns)
}

# Keep only the predictor inputs used by recognized built-in descriptors.
# This projection also permits comparison of verified older definitions
# without changing their stored identifiers or result provenance.
descriptor_definition_inputs <- function(definition) {
  implementation <- definition$implementation
  if (identical(implementation$kind, "builtin") && identical(implementation$version, 1L)) {
    inputs <- task_descriptor_dependencies(definition)
    definition$predictors <- unique(c(inputs$prediction, inputs$reference, character()))
  }
  definition
}

# Validate a custom function's declared input dependencies before using them
# to decide whether stored descriptors remain compatible.
descriptor_dependency_declaration <- function(fun, implementation) {
  rule <- attr(fun, "sperrorest_dependencies", exact = TRUE)
  if (is.null(rule)) {
    return(NULL)
  }
  allowed <- c("prediction_predictors", "reference_predictors", "reference_membership",
               "reference_size", "coordinates", "prediction_coordinates", "support")
  if (!identical(implementation$kind, "custom") || !is.character(rule) ||
      !is.null(dim(rule)) || anyNA(rule) || anyDuplicated(rule) || !all(rule %in% allowed) ||
      is.null(implementation$declared_version)) {
    stop("Supply recognized dependencies and an explicit version for a custom descriptor.")
  }
  sort(rule, method = "radix")
}

# Examine row-aligned attributes, independently of row removal and ordering.
# Return names only. Opaque column content is conservatively considered changed.
model_changed_columns <- function(before, after, rows) {
  fields <- union(names(before), names(after))
  changed <- vapply(fields, function(field) {
    if (!field %in% names(before) || !field %in% names(after)) {
      return(TRUE)
    }
    tryCatch(!identical(descriptor_payload(before[[field]][rows]), descriptor_payload(after[[field]])),
             error = function(e) TRUE)
  }, logical(1))
  fields[changed]
}
