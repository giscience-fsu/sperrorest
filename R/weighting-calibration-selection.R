# Assessment weighting. Screen calibration descriptors by domain discrimination.
# Compare whole terms on one eligible population before constructing any
# calibration constraints. The fitted classifier supplies no assessment masses.


# Resolve candidate names, mandatory difficulty terms and the total size limit
# before fitting. Explicit feature definitions must include mandatory terms.
calibration_selection_settings <- function(input, candidates, method, maximum, required) {
  if (is.null(input$difficulty_columns) && !is.null(input$provenance$source$selection)) {
    stop("Recompute the supplied shift diagnostic before screening calibration descriptors.")
  }
  if (!is.character(required) || !is.null(dim(required)) || anyNA(required) ||
      any(!nzchar(required)) || anyDuplicated(required)) {
    stop("required_descriptors must contain unique descriptor column names.")
  }
  mandatory <- union(input$difficulty_columns, required)
  if (!all(mandatory %in% candidates)) {
    stop("Include mandatory descriptors in the calibration features: ",
         paste(setdiff(mandatory, candidates), collapse = ", "), ".")
  }
  if (is.null(maximum)) {
    if (method == "forward") {
      stop("Forward descriptor selection requires max_descriptors.")
    }
    maximum <- length(candidates)
  }
  if (!(is.double(maximum) || is.integer(maximum)) || is.object(maximum) || !is.null(dim(maximum)) ||
      length(maximum) != 1L || !is.finite(maximum) || maximum < 0 ||
      maximum > .Machine$integer.max || maximum != floor(maximum)) {
    stop("max_descriptors must be a nonnegative integer count.")
  }
  if (maximum < length(mandatory)) {
    stop("max_descriptors cannot be smaller than the number of mandatory descriptors.")
  }
  list(method = method, max_descriptors = as.integer(maximum), candidates = candidates,
       mandatory = candidates[candidates %in% mandatory])
}

# Fit one quasibinomial domain model with a fixed set of eligible rows and
# pre-encoded terms. Keep conditions for inspection and exclude fits whose
# deviance does not support a reliable comparison.
calibration_domain_fit <- function(x, domain, weights, separation) {
  if (separation) {
    return(list(status = "separation", rank = NA_integer_, deviance = NA_real_,
                message = "A term separates domains by range or category support."))
  }
  messages <- character()
  fit <- tryCatch(withCallingHandlers(
    stats::glm.fit(x, domain, weights = weights, family = stats::quasibinomial()),
    warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = identity)
  if (inherits(fit, "error")) {
    return(list(status = "fit_error", rank = NA_integer_, deviance = NA_real_,
                message = conditionMessage(fit)))
  }
  status <- if (!isTRUE(fit$converged) || !is.finite(fit$deviance)) {
    "nonconvergence"
  } else if (isTRUE(fit$boundary) || all((2 * domain - 1) * fit$linear.predictors > 0) ||
             length(messages)) {
    "boundary_or_warning"
  } else {
    "ok"
  }
  list(status = status, rank = fit$rank, deviance = fit$deviance,
       message = paste(unique(messages), collapse = "; "))
}

# Use forward additions from the mandatory model. Normalize each domain to
# half of the total mass and reuse the same positive-mass rows and encoding.
# Penalize mean deviance using distinct validation sites as the reference
# count, so neither repeated tasks nor the number of grid cells sets the penalty.
screen_calibration_descriptors <- function(input, probabilities, selection) {
  columns <- input$columns[match(selection$candidates, input$columns$column), , drop = FALSE]
  n_validation <- length(probabilities$p)
  domain <- rep(c(0L, 1L), c(n_validation, length(probabilities$t)))
  mass <- c(probabilities$p, probabilities$t)
  rows <- which(mass > 0)
  weight <- mass[rows] / 2
  if (any(weight == 0)) {
    stop("Balancing domain masses for descriptor screening would discard positive-mass tasks.")
  }
  ids <- as.character(input$validation_tasks$obs_id[probabilities$p > 0])
  known <- length(ids) == sum(probabilities$p > 0) && !anyNA(ids) && all(nzchar(ids))
  n_reference <- if (known) length(unique(ids)) else NA_integer_
  if (selection$method != "forward" && (is.na(n_reference) || n_reference < 2)) {
    stop("AIC-type and BIC-type screening require at least two known distinct eligible validation observation IDs.")
  }
  # Equivalent to n_reference * mean deviance + a penalty per fitted
  # coefficient. Express both terms per unit mass for numerical stability.
  penalty <- switch(selection$method, forward = 0, aic = 2 / n_reference,
                    bic = log(n_reference) / n_reference)
  data <- ratio_descriptor_data(input, columns)
  encoding <- ratio_encode(data, columns, input$categories, rows, weight)
  x <- ratio_apply_encoding(data, rows, encoding)
  separates <- vapply(seq_len(nrow(columns)), function(i) {
    ratio_axis_separation(data, columns[i, , drop = FALSE], rows, domain)
  }, logical(1))
  names(separates) <- columns$column
  # Compare an intercept plus the named terms. One categorical term can use
  # several columns and adds the corresponding estimable rank to the penalty.
  evaluate <- function(fields, added, step) {
    use <- encoding$schema$descriptor %in% fields
    design <- cbind(intercept = 1, x[, use, drop = FALSE])
    fit <- calibration_domain_fit(design, domain[rows], weight, any(separates[fields]))
    data.frame(step = step, added_descriptor = added, rank = fit$rank,
      encoded_columns = ncol(design), deviance = fit$deviance,
      criterion = if (fit$status == "ok") fit$deviance + penalty * fit$rank else NA_real_,
      status = fit$status, message = fit$message)
  }

  selected <- selection$mandatory
  current <- evaluate(selected, NA_character_, 0L)
  history <- list(current)
  while (is.finite(current$criterion) && length(selected) < selection$max_descriptors) {
    remaining <- setdiff(selection$candidates, selected)
    if (!length(remaining)) {
      break
    }
    trial <- do.call(rbind, lapply(remaining, function(added) {
      evaluate(c(selected, added), added, length(history))
    }))
    history[[length(history) + 1L]] <- trial
    improved <- which(trial$rank > current$rank & trial$criterion < current$criterion - 1e-8)
    if (!length(improved)) {
      break
    }
    current <- trial[improved[which.min(trial$criterion[improved])], , drop = FALSE]
    selected <- c(selected, current$added_descriptor)
  }
  if (!is.finite(history[[1L]]$criterion)) {
    warning("The mandatory domain model could not support descriptor screening (",
            history[[1L]]$status, "). Calibrating on the mandatory descriptors only.",
            call. = FALSE)
  }
  selection$selected <- selected
  selection$omitted <- setdiff(selection$candidates, selected)
  selection$reference_observations <- n_reference
  selection$penalty_per_coefficient <- penalty
  selection$domain_mass <- c(validation = 0.5, deployment = 0.5)
  selection$eligible_tasks <- c(validation = sum(probabilities$p > 0), deployment = sum(probabilities$t > 0))
  list(settings = selection, fits = do.call(rbind, history))
}
