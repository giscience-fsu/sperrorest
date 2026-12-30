# Model declarations and input preparation. Record model implementation, phase
# results and transform declarations so prediction records can be verified and
# reused.

# Return the versioned identifier recorded for native R model function
# execution.
native_model_adapter_id <- function() list(name = "native-r", version = 1L)

# Collect available package versions for the declared model dependencies
# without attaching those packages.
model_package_versions <- function(packages) {
  stats::setNames(vapply(packages, function(package) {
    if (isNamespaceLoaded(package)) {
      return(as.character(getNamespaceVersion(package)))
    }
    tryCatch(as.character(utils::packageVersion(package)), error = function(e) NA_character_)
  }, character(1)), packages)
}

# Canonicalize supported configuration and make opaque inputs visible at
# their exact paths. Language is recorded as syntax, with its evaluation
# context explicitly unverified. Never serialize executable objects to hash.
model_configuration <- function(x) {
  unverified <- character()
  # Record the path and type of a value that the recursive model declaration
  # cannot verify from its contents.
  opaque <- function(path, value, kind) {
    unverified <<- c(unverified, path)
    list(kind, typeof(value), as.character(class(value)))
  }
  # Traverse declared configuration values using stable representations,
  # identifying objects such as closures that require external declarations.
  visit <- function(value, path) {
    if (is.function(value)) {
      return(opaque(path, value, "function"))
    }
    if (is.language(value)) {
      tag <- opaque(path, value, "syntax")
      return(c(tag, list(canonical_text(deparse(value, width.cutoff = 500L,
                                                control = c("keepInteger", "keepNA"))))))
    }
    if (identical(class(value), "data.frame") ||
        (is.list(value) && all(names(attributes(value)) %in% c("names", "class")))) {
      if (is.object(value) && !is.data.frame(value)) {
        opaque(path, value, "list methods")
      }
      columns <- names(value)
      parts <- lapply(seq_along(value), function(i) {
        field <- if (is.null(columns) || is.na(columns[i]) || !nzchar(columns[i])) i else columns[i]
        visit(value[[i]], paste(path, field, sep = "/"))
      })
      return(list(as.character(class(value)), canonical_text(columns),
                  if (is.data.frame(value)) canonical_text(rownames(value)), parts))
    }
    if (is.array(value) && all(names(attributes(value)) %in% c("dim", "dimnames"))) {
      return(list("array", dim(value), prediction_payload(dimnames(value)),
                  visit(as.vector(value), path)))
    }
    tryCatch(prediction_payload(value), error = function(e) opaque(path, value, "opaque"))
  }
  payload <- visit(x, "input")
  list(payload = payload, unverified = unique(unverified))
}

# Select the implementation for a checked native or mlr3 model specification.
model_adapter <- function(spec) {
  if (inherits(spec, "sperrorest_mlr3_spec")) {
    return(mlr3_model_adapter())
  }
  native_model_adapter()
}

# Compute scientific configuration identity independently of artifact
# retention settings.
model_spec_identity <- function(spec) {
  config <- unclass(spec)
  config[c("retain", "provenance")] <- NULL
  operations <- model_adapter(spec)
  if (!is.null(operations$configuration)) {
    config <- operations$configuration(config)
  }
  # Include visible factory syntax alongside its arguments. The callback
  # itself stays opaque so captured bindings are still marked unverified.
  if (!is.null(config[["learner_factory"]])) {
    config$factory_syntax <- validation_callable_ids(list(factory = list(config$learner_factory)))
  }
  canonical <- model_configuration(config)
  canonical$unverified <- unique(c(canonical$unverified, operations$unverified))
  adapter <- operations$identity
  adapter_id <- design_fingerprint("model-adapter", prediction_payload(adapter))
  configuration_id <- design_fingerprint("model-specification",
    list(1L, adapter_id, canonical$payload))
  list(version = 1L, spec_id = configuration_id, adapter_id = adapter_id, adapter = adapter,
       declared = spec$declared, declared_package_versions = spec$declared_package_versions,
       unverified = canonical$unverified)
}

# Reject incompatible or changed specifications by recomputing the model's
# declared configuration identity.
verify_model_spec <- function(spec) {
  if (!inherits(spec, "sperrorest_model_spec") || !identical(spec$provenance, model_spec_identity(spec))) {
    stop("Supply an intact model_spec() object.")
  }
  model_labels(spec$retain, "Retained artifacts")
  if (any(!spec$retain %in% c("model", "preprocessing", "tuning", "features", "diagnostics"))) {
    stop("Unknown retained model artifact.")
  }
  invisible(spec)
}

# Fingerprint the canonical realized input or fitting metadata and retain the
# locations of values that cannot be verified.
model_realized_identity <- function(domain, fields) {
  canonical <- model_configuration(fields)
  list(id = design_fingerprint(domain, list(1L, canonical$payload)), unverified = canonical$unverified)
}
