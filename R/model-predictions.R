# Model declarations and input preparation. Convert adapter predictions into a
# normalized prediction schema and check row order, availability and declared
# prediction type.

# Normalize backend predictions against ordered scientific task keys.
# Declared and returned schema fields must agree when both are supplied.

# Combine declared prediction metadata with the returned fields and check for
# incompatible declarations.
model_merge_metadata <- function(default, observed, path = "prediction metadata") {
  if (is.null(default)) {
    return(observed)
  }
  if (is.null(observed)) {
    return(default)
  }
  check_model_arguments(default, character(), path)
  check_model_arguments(observed, character(), path)
  result <- default
  for (field in names(observed)) {
    a <- default[[field]]
    b <- observed[[field]]
    if (is.null(a)) {
      result[field] <- list(b)
    } else if (is.list(a) && is.list(b) && !is.object(a) && !is.object(b) &&
               all(names(attributes(a)) %in% "names") && all(names(attributes(b)) %in% "names") &&
               (!length(a) || !is.null(names(a))) && (!length(b) || !is.null(names(b)))) {
      result[[field]] <- model_merge_metadata(a, b, paste0(path, "$", field))
    } else if (!identical(prediction_payload(a), prediction_payload(b))) {
      stop("Conflicting ", path, "$", field, ".")
    }
  }
  result
}

# Convert native point or structured output to the common primary, auxiliary
# and availability representation.
normalize_model_prediction <- function(spec, output, keys) {
  metadata <- spec$prediction_metadata
  auxiliary <- NULL
  primary <- output
  if (inherits(output, "sperrorestprediction")) {
    if (!is.null(output$metadata)) {
      prediction_declaration(output$metadata, "Returned prediction metadata")
    }
    metadata <- model_merge_metadata(metadata, output$metadata)
    auxiliary <- output$auxiliary
    primary <- output$prediction
  }
  metadata <- model_merge_metadata(metadata, if (!is.null(spec$response_scale)) {
    list(response_scale = spec$response_scale)
  })
  scale <- metadata[["response_scale"]]
  transformed <- !is.null(spec$formula) && (!is.symbol(spec$formula[[2L]]) ||
    (!is.null(spec$response) && !identical(as.character(spec$formula[[2L]]), spec$response)))
  if (is.null(scale)) {
    if (transformed) {
      stop("Declare the assessment-response scale for a transformed model response.")
    }
    metadata$response_scale <- "original"

  }
  normalize_prediction(prediction_result(primary, auxiliary, metadata), keys)
}
