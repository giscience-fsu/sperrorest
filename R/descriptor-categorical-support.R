# Task descriptors. Report empirical comparisons of categorical levels and
# advisory support diagnostics without assigning outcome-model weights.

# Support is measured on positive eligible task mass. Counts based on
# observation IDs stay unknown for external tasks without those IDs.
categorical_level_stats <- function(values, mass, obs, levels) {
  key <- match(as.character(values), levels)
  active <- which(mass > 0 & !is.na(key))
  count <- tabulate(key[active], length(levels))
  total <- numeric(length(levels))
  if (length(active)) {
    sums <- rowsum(mass[active], key[active])
    total[as.integer(rownames(sums))] <- sums[, 1L]
  }
  ids <- rep(0L, length(levels))
  if (is.null(obs)) {
    ids[count > 0L] <- NA_integer_
    distinct <- if (length(active)) NA_integer_ else 0L
  } else {
    known <- !is.na(obs[active]) & nzchar(as.character(obs[active]))
    pairs <- unique(data.frame(level = key[active[known]], id = obs[active[known]]))
    ids <- tabulate(pairs$level, length(levels))
    ids[key[active[!known]]] <- NA_integer_
    distinct <- if (all(known)) length(unique(pairs$id)) else NA_integer_
  }
  list(mass = total, tasks = count, observations = ids, distinct = distinct)
}

# Summarize categorical descriptor overlap on the positive-mass task
# populations, keeping level counts and mass by domain.
categorical_task_support <- function(input, fields = input$columns$column,
                                     validation_mass = input$base_mass) {
  fields <- intersect(fields, input$columns$column[input$columns$type != "continuous"])
  if (!length(fields)) {
    return(NULL)
  }
  v <- replace(validation_mass, !input$validation_eligible, 0)
  d <- replace(input$target_mass, !input$deployment_eligible, 0)
  levels <- summary <- vector("list", length(fields))
  for (i in seq_along(fields)) {
    field <- fields[i]
    classes <- input$categories[[field]]
    a <- categorical_level_stats(input$validation[[field]], v, input$validation_tasks$obs_id, classes)
    b <- categorical_level_stats(input$deployment[[field]], d, input$deployment_tasks$obs_id, classes)
    present <- a$tasks > 0L | b$tasks > 0L
    unsupported <- a$tasks == 0L & b$tasks > 0L
    p <- shift_probability(a$mass)
    q <- shift_probability(b$mass)
    multiplier <- rep(NA_real_, length(classes))
    supported <- which(p > 0)
    multiplier[supported] <- q[supported] / p[supported]
    levels[[i]] <- data.frame(column = rep(field, sum(present)), category = classes[present],
      validation_mass = a$mass[present], deployment_mass = b$mass[present],
      validation_tasks = a$tasks[present], deployment_tasks = b$tasks[present],
      validation_observations = a$observations[present],
      deployment_observations = b$observations[present],
      implied_multiplier = multiplier[present])
    summary[[i]] <- data.frame(column = field, validation_levels = sum(a$tasks > 0L),
      deployment_levels = sum(b$tasks > 0L), validation_observations = a$distinct,
      deployment_observations = b$distinct, unsupported_deployment_levels = sum(unsupported),
      unsupported_deployment_mass = sum(b$mass[unsupported]))
  }
  list(levels = do.call(rbind, levels), summary = do.call(rbind, summary))
}

# Read and validate the advisory screening option; FALSE leaves the advisory
# disabled.
categorical_support_options <- function() {
  config <- getOption("sperrorest.categorical_support", FALSE)
  if (identical(config, FALSE)) {
    return(NULL)
  }
  defaults <- list(min_observations = 3L, max_level_fraction = .25, check_folds = TRUE)
  if (identical(config, TRUE)) {
    return(defaults)
  }
  if (!is.list(config) || (length(config) &&
      (is.null(names(config)) || anyDuplicated(names(config)) ||
       !all(names(config) %in% names(defaults))))) {
    stop("Set sperrorest.categorical_support to TRUE, FALSE or a named threshold list.")
  }
  defaults[names(config)] <- config
  n <- defaults$min_observations
  fraction <- defaults$max_level_fraction
  folds <- defaults$check_folds
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 0 || n != floor(n) ||
      !is.numeric(fraction) || length(fraction) != 1L || is.na(fraction) || fraction <= 0 ||
      !is.logical(folds) || length(folds) != 1L || is.na(folds)) {
    stop("Use a nonnegative integer min_observations, positive max_level_fraction and logical check_folds.")
  }
  defaults
}

# Emit a screening advisory for selected support problems while leaving the
# computed objective and weights intact.
warn_categorical_support <- function(support, config, folds = NULL) {
  if (is.null(config) || is.null(support)) {
    return(invisible(NULL))
  }
  a <- support$summary
  b <- support$levels
  cardinality <- a$column[which(a$validation_levels / a$validation_observations >
    config$max_level_fraction)]
  sparse <- unique(b$column[which(b$validation_observations > 0 &
    b$validation_observations < config$min_observations & b$deployment_mass > 0)])
  # Full absence in an assessment category is already a fitting diagnostic.
  # Advise only about locally one-domain training levels supported globally.
  uneven <- if (isTRUE(config$check_folds) && !is.null(folds)) {
    supported <- b[b$validation_mass > 0 & b$deployment_mass > 0, c("column", "category")]
    gaps <- folds[folds$assessment_tasks > 0 &
      xor(folds$training_validation_tasks > 0, folds$training_deployment_tasks > 0), ]
    unique(merge(gaps, supported, by = c("column", "category"))$column)
  }
  # Format only nonempty groups of flagged descriptor names for the advisory.
  format_fields <- function(fields, label) {
    if (length(fields)) {
      paste0(label, " (", paste(fields, collapse = ", "), ")")
    }
  }
  notes <- c(format_fields(cardinality, "many levels relative to distinct observations"),
    format_fields(sparse, "few distinct observations in deployment-relevant levels"),
    format_fields(uneven, "one-domain support in classifier training partitions"))
  if (length(notes)) {
    warning("Categorical support advisory: ", paste(notes, collapse = "; "), ".",
            call. = FALSE)
  }
  invisible(NULL)
}

# Compare train and held-out category support within each domain-classifier
# fold on the populations that actually enter the fit.
ratio_fold_category_support <- function(task, data, columns, categories, parts) {
  fields <- columns$column[columns$type != "continuous"]
  if (!length(fields)) {
    return(NULL)
  }
  # Build level summaries for selected categorical columns within one
  # classifier partition and domain.
  summarize <- function(part, train, test, inner = NA_integer_) {
    do.call(rbind, lapply(fields, function(field) {
      classes <- categories[[field]]
      # Count occurrences, distinct observations and reference probability by
      # level for the selected rows.
      counts <- function(rows) {
        categorical_level_stats(data[[field]][rows], task$reference_probability[rows],
                                task$obs_id[rows], classes)
      }
      a <- counts(train[task$domain[train] == 0L])
      b <- counts(train[task$domain[train] == 1L])
      held_out <- counts(test)
      present <- a$tasks > 0L | b$tasks > 0L | held_out$tasks > 0L
      data.frame(outer_fold = rep(part$record$fold, sum(present)),
        inner_fold = rep(inner, sum(present)), column = rep(field, sum(present)),
        category = classes[present], training_validation_tasks = a$tasks[present],
        training_deployment_tasks = b$tasks[present],
        training_validation_observations = a$observations[present],
        training_deployment_observations = b$observations[present],
        assessment_tasks = held_out$tasks[present])
    }))
  }
  result <- lapply(parts, function(part) {
    outer <- summarize(part, part$train, part$test)
    inner <- part$details$inner_foldid
    if (is.null(inner)) {
      return(outer)
    }
    fitting_rows <- match(names(inner), task$key)
    rbind(outer, do.call(rbind, lapply(sort(unique(inner)), function(k) {
      summarize(part, fitting_rows[inner != k], fitting_rows[inner == k], k)
    })))
  })
  do.call(rbind, result)
}
