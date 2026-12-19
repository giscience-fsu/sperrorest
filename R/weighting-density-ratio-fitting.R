# Assessment weighting. Make group-preserving cross-fitting partitions and fit
# domain classifiers with the appropriate case weights and preprocessing.

# Construct the combined task table with domain membership, reference
# probability and group-preserving fold assignments.
ratio_tasks <- function(input, p, t, estimation, folds, groups, seed) {
  if (!is.null(groups) && (!is.list(groups) ||
      !length(groups) || is.null(names(groups)) || anyDuplicated(names(groups)) ||
      !all(names(groups) %in% c("validation", "deployment")))) {
    stop("Supply groups as a list named validation and/or deployment.")
  }
  source <- input$provenance$source
  joint <- !is.null(source$validation$dataset_id) &&
    identical(source$validation$dataset_id, source$deployment$locations_id)
  v <- input$validation_tasks
  d <- input$deployment_tasks
  labels <- unlist(shift_evaluation_groups(v, d, groups, joint), use.names = FALSE)
  domain <- rep(c(0L, 1L), c(nrow(v), nrow(d)))
  mass <- c(p, t)
  active <- mass > 0
  fold <- rep(NA_integer_, length(domain))
  if (estimation == "cross_fitted") {
    fold[active] <- shift_partition_groups(labels[active], domain[active], active[active], folds, seed)
    fold[!active] <- fold[which(active)[match(labels[!active], labels[active])]]
  } else {
    fold[active] <- 1L
  }
  fields <- c("task_id", "obs_id", "split_id", "repetition_id")
  # Prepare the shared set of identity columns for one domain, explicitly
  # marking unavailable values.
  select <- function(tasks) {
    for (field in setdiff(fields, names(tasks))) {
      tasks[[field]] <- NA_character_
    }
    tasks[fields]
  }
  task <- rbind(select(v), select(d))
  task$domain <- domain
  task$key <- paste0(ifelse(domain == 0L, "validation:", "deployment:"), task$task_id)
  task$group <- labels
  task$fold <- fold
  task$reference_probability <- mass
  list(task = task, verified_joint_identity = joint, supplied_domains = names(groups))
}

# Combine selected validation and deployment descriptor vectors for fold-local
# encoding.
ratio_descriptor_data <- function(input, columns) {
  # Stack the values for one descriptor while preserving comparison by label
  # for categorical values.
  collect <- function(field) {
    x <- input$validation[[field]]
    y <- input$deployment[[field]]
    if (is.numeric(x) && !is.factor(x)) c(x, y) else c(as.character(x), as.character(y))
  }
  stats::setNames(lapply(columns$column, collect), columns$column)
}

# Learn the predictor encoding from the classifier training rows and record
# the scale and supported levels for later application.
ratio_encode <- function(data, columns, categories, train, weights) {
  schema <- data.frame(encoded = character(), descriptor = character(),
                       type = character(), level = character())
  continuous <- columns$column[columns$type == "continuous"]
  scaling <- NULL
  support <- list()
  if (length(continuous)) {
    x <- do.call(cbind, lapply(data[continuous], `[`, train))
    scaling <- shift_fit_scaling(x, weights)
    support <- lapply(continuous, function(field) range(data[[field]][train]))
    names(support) <- continuous
  }
  for (j in seq_len(nrow(columns))) {
    field <- columns$column[j]
    type <- columns$type[j]
    name <- paste0("f", j)
    if (type == "continuous") {
      if (scaling$active[match(field, scaling$columns)]) {
        schema <- rbind(schema, data.frame(encoded = name, descriptor = field, type = type,
                                           level = NA_character_))
      }
    } else {
      present <- categories[[field]][categories[[field]] %in% data[[field]][train]]
      support[[field]] <- present
      levels <- present[-1L]
      if (length(levels)) {
        encoded <- paste0(name, "_", match(levels, categories[[field]]))
        schema <- rbind(schema, data.frame(encoded = encoded, descriptor = field, type = type,
                                           level = levels))
      }
    }
  }
  list(schema = schema, scaling = scaling, support = support)
}

# Apply the learned numeric and categorical schema in row order to the
# selected classifier data.
ratio_apply_encoding <- function(data, rows, encoding) {
  schema <- encoding$schema
  result <- matrix(0, length(rows), nrow(schema), dimnames = list(NULL, schema$encoded))
  if (!is.null(encoding$scaling)) {
    x <- do.call(cbind, lapply(data[encoding$scaling$columns], `[`, rows))
    z <- shift_apply_scaling(x, encoding$scaling)
    result[, schema$type == "continuous"] <- z
  }
  for (j in which(schema$type != "continuous")) {
    result[, j] <- as.double(data[[schema$descriptor[j]]][rows] == schema$level[j])
  }
  result
}

# Flag held-out rows with category levels absent from the positive-mass
# classifier training rows.
ratio_unseen_levels <- function(data, rows, columns, encoding) {
  fields <- columns$column[columns$type != "continuous"]
  unavailable <- rep(FALSE, length(rows))
  for (field in fields) {
    unavailable <- unavailable | !data[[field]][rows] %in% encoding$support[[field]]
  }
  unavailable
}

# An indicator for a single-domain level or a threshold between disjoint
# axis ranges is a separating direction. The GLM adds diagnostics for
# multivariate separation, without certifying general quasi-separation.
ratio_axis_separation <- function(data, columns, train, domain) {
  v <- train[domain[train] == 0L]
  d <- train[domain[train] == 1L]
  any(vapply(seq_len(nrow(columns)), function(j) {
    x <- data[[columns$column[j]]]
    if (columns$type[j] == "continuous") {
      a <- range(x[v])
      b <- range(x[d])
      return((a[2L] <= b[1L] || b[2L] <= a[1L]) && min(a, b) < max(a, b))
    }
    !setequal(x[v], x[d])
  }, logical(1)))
}

# Prepare one classifier training and evaluation partition, fit on eligible
# training mass, and align predictions to held-out task keys.
ratio_fold_fit <- function(task, data, columns, categories, backend, k, apparent, priors, seed) {
  mass <- task$reference_probability
  positive <- mass > 0
  test <- which(positive & task$fold == k)
  train <- if (apparent) test else which(positive & task$fold != k)
  domain <- task$domain
  available <- c(validation = sum(mass[train[domain[train] == 0L]]),
                 deployment = sum(mass[train[domain[train] == 1L]]))
  probability <- rep(NA_real_, length(test))
  effective <- c(validation = NA_real_, deployment = NA_real_)
  status <- "insufficient_training_mass"
  warnings <- character()
  message <- NA_character_
  fit <- encoding <- NULL
  unseen <- rep(FALSE, length(test))
  fold_seed <- as.integer((as.double(seed) + k - 1) %% (.Machine$integer.max + 1))
  # Recognize recorded logistic warnings that signal numerical separation or
  # extreme fitted probabilities.
  separation_warning <- function() any(grepl("numerically 0 or 1|separat", warnings, ignore.case = TRUE))
  if (all(available > 0)) {
    label <- c("validation", "deployment")[domain[train] + 1L]
    weights <- unname((mass[train] / available[label]) * priors[label])
    status <- "fit_error"
    attempt <- tryCatch(withCallingHandlers(with_design_seed(fold_seed, {
      if (any(weights <= 0)) {
        stop("Positive fitting case weights underflowed during prior normalization.")
      }
      supplied_prior <- ratio_prior(c(validation = sum(weights[domain[train] == 0L]),
                                      deployment = sum(weights[domain[train] == 1L])))
      encoding <- ratio_encode(data, columns, categories, train, weights)
      x_train <- ratio_apply_encoding(data, train, encoding)
      args <- list(x_train, domain[train], weights, supplied_prior,
                   backend$settings, fold_seed, encoding$schema)
      if (identical(backend$provenance$source, "built_in") &&
          identical(backend$provenance$name, "glmnet")) {
        args$groups <- stats::setNames(task$group[train], task$key[train])
      }
      fitted <- do.call(backend$fit, args)
      if (!is.list(fitted) || !all(c("model", "converged", "effective_priors") %in% names(fitted)) ||
          anyDuplicated(names(fitted))) {
        stop("Classifier fit must return uniquely named model, converged and effective_priors fields.")
      }
      for (flag in intersect(c("converged", "separated", "boundary", "rank_deficient"), names(fitted))) {
        value <- fitted[[flag]]
        if (!is.logical(value) || is.object(value) || !is.null(dim(value)) ||
            length(value) != 1L || is.na(value)) {
          stop("Classifier fit flag '", flag, "' must be a nonmissing logical scalar.")
        }
      }
      if (!is.null(fitted$diagnostics)) {
        descriptor_payload(fitted$diagnostics)
      }
      effective <- ratio_prior(fitted$effective_priors)
      fit <- fitted
      builtin <- identical(backend$provenance$source, "built_in")
      logistic_signal <- builtin && backend$provenance$name %in% c("logistic", "gam") &&
        ratio_axis_separation(data, columns, train, domain)
      logistic_warning <- builtin && backend$provenance$name == "logistic" && separation_warning()
      if (isTRUE(fit$separated) || isTRUE(fit$boundary) ||
          logistic_signal || logistic_warning) {
        status <- "separation"
      } else if (!fit$converged) {
        status <- "nonconverged"
      } else {
        status <- "prediction_unavailable"
        unseen <- ratio_unseen_levels(data, test, columns, encoding)
        keys <- task$key[test[!unseen]]
        if (length(keys)) {
          score <- backend$predict(fit$model, ratio_apply_encoding(data, test[!unseen], encoding), keys)
          if (!is.numeric(score) || is.object(score) || !is.null(dim(score)) ||
              length(score) != length(keys) || is.null(names(score)) ||
              anyNA(names(score)) || anyDuplicated(names(score)) || !setequal(names(score), keys) ||
              any(!is.finite(score) | score < 0 | score > 1)) {
            stop("Classifier predict must return finite deployment probabilities in [0,1] with exactly the supplied keys.")
          }
          probability[!unseen] <- score[keys]
        }
        if (!any(unseen)) {
          status <- if (length(warnings)) "flagged" else "ok"
        } else {
          message <- "One or more assessment categories are absent from positive-mass classifier training rows."
        }
      }
    }), warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = identity)
    if (inherits(attempt, "error")) {
      message <- conditionMessage(attempt)
    }
  }
  record <- data.frame(fold = k, status = status, validation_fit_mass = available[["validation"]],
    deployment_fit_mass = available[["deployment"]], validation_prior = effective[["validation"]],
    deployment_prior = effective[["deployment"]], n_train = length(train), n_test = length(test),
    converged = if (is.null(fit)) NA else fit$converged,
    separation_signal = status == "separation" || isTRUE(fit$separated) || separation_warning(),
    rank_deficient = if (is.null(fit)) NA else isTRUE(fit$rank_deficient),
    unseen_categories = sum(unseen), seed = fold_seed, message = message)
  list(train = train, test = test, probability = probability, record = record, warnings = warnings,
       encoding = encoding, details = fit$diagnostics, model = fit$model)
}

# Apply each fold's classifier to its assessment rows and collect aligned
# probabilities and fit conditions.
ratio_cross_fit <- function(task, input, columns, backend, settings) {
  data <- ratio_descriptor_data(input, columns)
  parts <- lapply(sort(unique(task$fold[task$reference_probability > 0])), function(k) {
    part <- ratio_fold_fit(task, data, columns, input$categories, backend, k,
                           settings$estimation == "apparent", settings$priors, settings$seed)
    if (!settings$keep_models) {
      part$model <- NULL
    }
    part
  })
  record <- do.call(rbind, lapply(parts, `[[`, "record"))
  p <- rep(NA_real_, nrow(task))
  for (part in parts) {
    p[part$test] <- part$probability
  }
  list(folds = record, probability = p, warnings = lapply(parts, `[[`, "warnings"),
       categorical_support = ratio_fold_category_support(task, data, columns, input$categories, parts),
       preprocessing = lapply(parts, `[[`, "encoding"), backend = lapply(parts, `[[`, "details"),
       models = if (settings$keep_models) lapply(parts, `[[`, "model"))
}
