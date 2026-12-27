# Distribution shift diagnostics. Check and align descriptor and weight inputs
# to shared validation and deployment populations before diagnostics or
# weighting.

# Require unique nonempty task IDs for an external or attached descriptor
# input.
shift_keys <- function(keys, label) {
  if (!is.character(keys) || !length(keys) || anyNA(keys) ||
      any(!nzchar(keys)) || anyDuplicated(keys)) {
    stop(label, " must have unique nonempty task IDs.")
  }
  keys
}

# Require exact task coverage and translate supplied values into the requested
# task order by name.
shift_keyed_vector <- function(value, keys, label) {
  supplied <- shift_keys(names(value), label)
  if (!setequal(supplied, keys)) {
    stop(label, " must cover exactly the task IDs in its domain.")
  }
  unname(value[match(keys, supplied)])
}

# Report the first mismatching field, with compact values for simple metadata.
shift_descriptor_conflict <- function(name, field, validation, deployment) {
  # Keep error messages short when a descriptor carries a complex definition.
  values <- function(x) {
    if (is.null(x)) {
      return("<absent>")
    }
    if (is.atomic(x) && length(x) <= 5L) {
      return(substr(paste(deparse(x), collapse = " "), 1L, 120L))
    }
    "<structured>"
  }
  stop("Incompatible descriptor definitions for ", name, ": ", field,
       " differs (validation ", values(validation), "; deployment ", values(deployment), ").")
}

# Check shared descriptor definitions and reconcile categorical column
# metadata before comparing their values.
shift_columns <- function(a, b) {
  name <- if (is.null(a$attachment)) paste(a$columns$column, collapse = ", ") else a$attachment
  for (field in union(names(a$columns), names(b$columns))) {
    if (!identical(a$columns[[field]], b$columns[[field]])) {
      shift_descriptor_conflict(name, paste0("columns.", field), a$columns[[field]], b$columns[[field]])
    }
  }
  x <- a$definition_metadata
  y <- b$definition_metadata
  same <- if (is.null(a$attachment) || is.null(b$attachment)) {
    identical(a$definition, b$definition)
  } else {
    identical(descriptor_payload(x), descriptor_payload(y))
  }
  if (!same) {
    fields <- if (is.list(x) && is.list(y)) union(names(x), names(y))
    for (field in fields) {
      if (!identical(x[[field]], y[[field]])) {
        if (field == "settings") {
          for (argument in union(names(x$settings), names(y$settings))) {
            if (!identical(x$settings[[argument]], y$settings[[argument]])) {
              shift_descriptor_conflict(name, paste0("settings.", argument),
                                        x$settings[[argument]], y$settings[[argument]])
            }
          }
        }
        shift_descriptor_conflict(name, field, x[[field]], y[[field]])
      }
    }
    shift_descriptor_conflict(name, "definition", a$definition, b$definition)
  }
  if (!identical(a$columns, b$columns)) {
    shift_descriptor_conflict(name, "column order or attributes", a$columns, b$columns)
  }
  if (!identical(a$preprocessing_rule, b$preprocessing_rule)) {
    shift_descriptor_conflict(name, "preprocessing rules, feature schemas or fixed parameters",
                              a$preprocessing_rule, b$preprocessing_rule)
  }
  columns <- a$columns
  columns$type <- character(nrow(columns))
  categories <- vector("list", nrow(columns))
  names(categories) <- columns$column
  for (i in seq_len(nrow(columns))) {
    field <- columns$column[i]
    x <- a$values[[field]]
    y <- b$values[[field]]
    kind <- feature_kind(x)
    if (!identical(kind, feature_kind(y))) {
      stop("Incompatible descriptor types for ", field, ".")
    }
    columns$type[i] <- kind
    if (kind == "continuous" && (any(is.infinite(x)) || any(is.infinite(y)))) {
      stop("Infinite descriptor values are unsupported for ", field, ".")
    }
    if (kind == "ordinal") {
      if (!identical(levels(x), levels(y))) {
        stop("Ordered descriptors require identical levels in the same order for ", field, ".")
      }
      categories[[i]] <- levels(x)[!is.na(levels(x))]
    }
    if (kind == "nominal") {
      # Gather declared and observed nonmissing category labels for aligning
      # the domains.
      labels <- function(z) c(levels(z), as.character(z[!is.na(z)]))
      categories[[i]] <- sort(unique(c(labels(x), labels(y))), method = "radix")
    }
  }
  list(columns = columns, categories = categories)
}

# Identify finite continuous values and nonmissing categorical labels,
# including explicit NA factor levels.
shift_complete <- function(values) {
  # A factor may encode NA as a level with a nonmissing integer code.
  # Eligibility follows the label, as does category reconciliation.
  stats::complete.cases(lapply(values, function(x) {
    if (is.factor(x)) as.character(x) else x
  }))
}

# Extract the shared preprocessing definition used to produce descriptor
# columns for safe cross-domain comparison.
shift_preprocessing_rule <- function(contexts) {
  if (is.null(contexts)) {
    return(NULL)
  }
  rules <- lapply(contexts, function(context) {
    p <- context$settings
    if (identical(p$source, "training")) {
      p$variables <- p$variables[c("predictor", "type")]
    }
    p
  })
  rules <- unique(lapply(rules, descriptor_payload))
  if (length(rules) != 1L) {
    stop("Descriptor preprocessing rules, feature schemas or fixed parameters vary within a domain.")
  }
  design_fingerprint("shift-preprocessing-rule", rules[[1L]])
}

# Retrieve a named descriptor attachment and verify that it still matches the
# design and task identities.
shift_read_attachment <- function(object, name) {
  result <- object$descriptors[[name]]
  if (is.null(result)) {
    stop("Unknown descriptor attachment: ", name, ".")
  }
  attach_task_descriptors(object, name, result)
  provenance <- result$provenance
  implementation <- provenance$recorded$definition$implementation
  if (identical(implementation$kind, "custom") && is.null(implementation$declared_version)) {
    stop("Comparing custom attachments requires a declared descriptor version.")
  }
  preprocessing <- provenance$recorded$preprocessing
  dependencies <- task_descriptor_dependencies(provenance$recorded$definition)
  # Built-in reference-dependent descriptors describe prediction difficulty.
  # Static predictors and arbitrary custom columns have no such guarantee.
  difficulty <- if (identical(dependencies$kind, "builtin") &&
                    any(c("reference_size", "reference_membership") %in% dependencies$needs)) {
    result$columns$column
  }
  list(attachment = name, difficulty = difficulty, values = result$values, columns = result$columns,
       definition = provenance$verified$descriptor_id,
       definition_metadata = descriptor_definition_inputs(provenance$recorded$definition),
       preprocessing = preprocessing,
       preprocessing_rule = shift_preprocessing_rule(preprocessing),
       provenance = c(provenance$verified,
         list(dependencies = dependencies)))
}

# Validate user-declared keyed values and descriptor metadata without claiming
# they were produced by an internal design.
shift_read_external <- function(object) {
  if (!is.list(object) || !is.data.frame(object$values) || is.null(object$definition)) {
    stop("External inputs require values, columns and a declared definition.")
  }
  tasks <- object$tasks
  if (is.null(tasks)) {
    tasks <- object$values["task_id"]
  }
  if (!is.data.frame(tasks) || anyDuplicated(names(tasks))) {
    stop("External task metadata must be a data frame with unique columns.")
  }
  keys <- shift_keys(tasks$task_id, "External task metadata")
  checked <- check_descriptor_output(object, keys)
  rownames(tasks) <- rownames(checked$values) <- NULL
  definition <- design_fingerprint("shift-external-definition", descriptor_payload(object$definition))
  list(tasks = tasks, mass = object$mass, values = checked$values, columns = checked$columns,
       definition = definition, definition_metadata = object$definition,
       preprocessing = NULL, preprocessing_rule = NULL,
       provenance = list(declared_definition = object$definition,
         task_set_id = design_fingerprint("shift-external-tasks", descriptor_payload(tasks)),
         result_id = design_fingerprint("shift-external-values",
           descriptor_payload(list(definition, checked$columns, checked$values)))))
}

# Resolve shared attachment selections by name and return matching validation
# and deployment inputs.
shift_attachment_pairs <- function(validation, deployment, descriptors) {
  if (is.null(descriptors)) {
    descriptors <- intersect(names(validation$descriptors), names(deployment$descriptors))
  }
  shift_keys(unname(descriptors), "Deployment attachment selection")
  validation_names <- if (is.null(names(descriptors))) descriptors else names(descriptors)
  shift_keys(validation_names, "Validation attachment selection")
  a <- lapply(validation_names, function(name) shift_read_attachment(validation, name))
  b <- lapply(unname(descriptors), function(name) shift_read_attachment(deployment, name))
  list(validation = a, deployment = b,
       selection = data.frame(validation = validation_names, deployment = unname(descriptors)))
}

# Buffered generators fingerprint their base masses in registry order.
# Verify against the original versioned generation payload, without changing
# the design or attaching a new mass field to the existing generators.
shift_generator_mass <- function(object) {
  names_found <- intersect(c("buffered_loo", "buffered_lmo", "cast"), names(object$diagnostics))
  if (!length(names_found)) {
    return(NULL)
  }
  if (length(names_found) != 1L) {
    stop("Ambiguous generator validation base masses.")
  }
  name <- names_found[[1L]]
  tasks <- object$diagnostics[[name]]$tasks
  keys <- shift_keys(tasks$task_id, "Generator validation masses")
  mass <- shift_keyed_vector(stats::setNames(tasks$base_mass, keys),
                             object$tasks$task_id, "Generator validation masses")
  mass <- check_buffer_masses(mass, length(keys), "Generator validation masses")
  record <- object$provenance$recorded[[name]]
  verified <- FALSE
  if (name == "cast") {
    verified <- all(mass == 1) && identical(record$split_fingerprints, object$splits$fingerprint)
  } else {
    obs_id <- object$registry$obs_id
    rows <- match(obs_id, object$tasks$obs_id)
    if (anyNA(rows) || !(identical(record$version, 1L) || identical(record$version, 2L))) {
      stop("Incompatible generator validation base mass provenance.")
    }
    if (record$version == 1L) {
      balanced <- length(rows) == length(mass) && !anyDuplicated(object$tasks$obs_id)
    } else {
      indices <- match(object$tasks$obs_id, obs_id)
      by_repetition <- split(indices, rep(object$splits$repetition_id, object$splits$n_test))
      balanced <- identical(record$repetitions, object$repetitions) &&
        length(by_repetition) == nrow(object$repetitions) && !anyNA(indices) &&
        all(vapply(by_repetition, function(i) identical(sort(i), seq_along(obs_id)), logical(1))) &&
        identical(mass, mass[rows][indices])
    }
    verified <- balanced &&
      identical(record$generation_id, buffer_generation_id(name, object, record, mass[rows]))
  }
  if (!verified) {
    stop("Incompatible generator validation base mass provenance.")
  }
  mass
}

# Normalize attached or external descriptors, task keys and masses once for
# diagnostics and weighting.
prepare_shift_inputs <- function(validation, deployment, descriptors = NULL, base_mass = NULL,
                                 weights = list(), missing = c("error", "complete")) {
  missing <- match.arg(missing)
  object_input <- inherits(validation, "sperrorestdesign")
  if (object_input && inherits(deployment, "sperrorestdeployment")) {
    pair <- shift_attachment_pairs(validation, deployment, descriptors)
    vs <- validation$tasks
    vs$repetition_id <- validation$splits$repetition_id[match(vs$split_id, validation$splits$split_id)]
    ts <- deployment$tasks
    bridge <- verified_realized_input(validation)
    vm <- if (is.null(base_mass)) {
      if (is.null(bridge)) shift_generator_mass(validation) else bridge$base_mass
    }
    tm <- ts$mass
    source <- list(validation = validation$identity, deployment = deployment$identity,
                   selection = pair$selection)
    mass_source <- if (is.null(vm)) "equal_occurrences" else "generator"
    if (!is.null(bridge)) {
      source$realized <- bridge
      if (!is.null(vm)) {
        mass_source <- "original_generator"
      }
    }
  } else if (is.list(validation) && !object_input && is.list(deployment) &&
             !inherits(deployment, "sperrorestdeployment") && is.null(descriptors)) {
    a <- shift_read_external(validation)
    b <- shift_read_external(deployment)
    pair <- list(validation = list(a), deployment = list(b))
    vs <- a$tasks
    ts <- b$tasks
    vm <- if (is.null(base_mass) && !is.null(a$mass)) {
      shift_keyed_vector(a$mass, vs$task_id, "External validation mass")
    } else NULL
    tm <- if (is.null(b$mass)) rep(1, nrow(ts)) else
      shift_keyed_vector(b$mass, ts$task_id, "External target mass")
    source <- list(validation = a$provenance, deployment = b$provenance)
    mass_source <- if (is.null(vm)) "equal_occurrences" else "external"
  } else {
    stop("Supply a validation design and deployment task, or two external descriptor inputs.")
  }

  shift_keys(vs$task_id, "Validation")
  shift_keys(ts$task_id, "Deployment")
  schemas <- Map(shift_columns, pair$validation, pair$deployment)
  columns <- do.call(rbind, lapply(schemas, `[[`, "columns"))
  if (anyDuplicated(columns$column)) {
    stop("Descriptor column-name collision across selected attachments.")
  }
  categories <- unlist(lapply(schemas, `[[`, "categories"), recursive = FALSE)
  # Align each attachment to the common task IDs and combine its descriptor
  # columns without joining by row position.
  collect <- function(parts, keys) {
    values <- lapply(parts, function(x) {
      values <- x$values
      values[match(keys, values$task_id), x$columns$column, drop = FALSE]
    })
    do.call(cbind, values)
  }
  x <- collect(pair$validation, vs$task_id)
  y <- collect(pair$deployment, ts$task_id)
  if (!is.null(base_mass)) {
    vm <- shift_keyed_vector(base_mass, vs$task_id, "Validation base mass")
    mass_source <- "supplied"
  } else if (is.null(vm)) {
    vm <- rep(1, nrow(vs))
  }
  vm <- check_buffer_masses(vm, nrow(vs), "Validation base mass")
  tm <- check_buffer_masses(tm, nrow(ts), "Deployment target mass")
  eligible_x <- shift_complete(x)
  eligible_y <- shift_complete(y)
  if (missing == "error" && (any(!eligible_x & vm > 0) || any(!eligible_y & tm > 0))) {
    stop("Positive validation or deployment mass has missing descriptors. Use missing = 'complete' to report complete-case exclusions.")
  }
  provenance <- list(source = source, validation = lapply(pair$validation, `[[`, "provenance"),
                     deployment = lapply(pair$deployment, `[[`, "provenance"),
                     mass_source = mass_source, missing = missing)
  rules <- lapply(pair$validation, `[[`, "preprocessing_rule")
  if (any(lengths(rules) > 0L)) {
    provenance$preprocessing_rules <- rules
    provenance$descriptor_preprocessing <- list(
      validation = lapply(pair$validation, `[[`, "preprocessing"),
      deployment = lapply(pair$deployment, `[[`, "preprocessing"))
  }
  input <- list(validation = x, deployment = y, validation_tasks = vs, deployment_tasks = ts,
                columns = columns, categories = categories, validation_eligible = eligible_x,
                deployment_eligible = eligible_y, base_mass = vm, target_mass = tm,
                provenance = provenance,
                difficulty_columns = as.character(unlist(lapply(pair$validation, `[[`, "difficulty"))))
  if (!is.list(weights) || is.object(weights)) {
    stop("Supply alignment weights as a named list of task-keyed vectors or task-weight results.")
  }
  if (length(weights)) {
    shift_keys(names(weights), "Alignment solution names")
    if ("base" %in% names(weights)) {
      stop("The alignment solution name 'base' is reserved.")
    }
  }
  solutions <- vapply(weights, inherits, logical(1), "sperrorestweights")
  if (any(solutions)) {
    signature <- weight_input_id(input)
    input$weight_solution_ids <- lapply(weights[solutions], function(w) w$provenance$result_id)
    weights[solutions] <- lapply(weights[solutions], weight_solution_multiplier,
                                 input_id = signature, input = input)
  }
  multipliers <- c(list(base = rep(1, nrow(vs))), lapply(weights, function(w) {
    w <- shift_keyed_vector(w, vs$task_id, "Alignment weights")
    if (!is.numeric(w) || is.object(w) || !is.null(dim(w)) || any(!is.finite(w) | w < 0)) {
      stop("Alignment weights must be finite nonnegative numbers.")
    }
    as.double(w)
  }))
  input$multipliers <- multipliers
  input$final_mass <- lapply(multipliers, function(w) {
    product <- vm * w
    if (any(product == 0 & vm > 0 & w > 0)) {
      stop("Weighted validation mass underflowed. Rescale the supplied masses or multipliers.")
    }
    check_buffer_masses(product, nrow(vs), "Weighted validation mass")
  })
  input
}
