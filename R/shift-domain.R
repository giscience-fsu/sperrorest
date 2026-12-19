# Distribution shift diagnostics. Prepare shared domain data and masses for
# diagnostics that compare validation and deployment descriptor distributions.

# Align explicit grouping by task ID or derive evaluation groups for repeated
# tasks before domain classification.
shift_group_labels <- function(tasks, supplied, domain, joint) {
  if (!is.null(supplied)) {
    group <- shift_keyed_vector(supplied, tasks$task_id, "Evaluation groups")
    if (!is.atomic(group) || anyNA(group) || any(!nzchar(as.character(group)))) {
      stop("Evaluation groups must have nonmissing, nonempty labels.")
    }
    return(paste0("supplied:", group))
  }
  identity <- rep(NA_character_, nrow(tasks))
  if (!is.null(tasks$obs_id)) identity <- as.character(tasks$obs_id)
  valid <- !is.na(identity) & nzchar(identity)
  labels <- paste0(domain, ":task:", tasks$task_id)
  prefix <- if (joint) "verified:observation:" else paste0(domain, ":observation:")
  labels[valid] <- paste0(prefix, identity[valid])
  labels
}

# Combine domain-specific group labels and keep linked observations together
# when cross-fitting across domains.
shift_evaluation_groups <- function(validation, deployment, groups, joint) {
  v <- shift_group_labels(validation, groups$validation, "validation", joint)
  d <- shift_group_labels(deployment, groups$deployment, "deployment", joint)
  if (length(groups)) {
    # Extract stable observation IDs and flag missing keys before combining
    # groups across task populations.
    observation <- function(tasks, domain) {
      id <- if (is.null(tasks$obs_id)) rep(NA_character_, nrow(tasks)) else as.character(tasks$obs_id)
      known <- !is.na(id) & nzchar(id)
      id[!known] <- NA_character_
      if (!joint) {
        id[known] <- paste0(domain, ":", id[known])
      }
      id
    }
    ids <- c(observation(validation, "validation"), observation(deployment, "deployment"))
    known <- !is.na(ids)
    labels <- c(v, d)[known]
    if (any(labels != labels[match(ids[known], ids[known])])) {
      stop("Evaluation groups must keep all tasks for a known observation together.")
    }
  }
  list(validation = v, deployment = d)
}

# Assign group labels to folds with a replayable seed so no group spans
# classifier fitting and assessment.
shift_partition_groups <- function(group, domain, positive, folds, seed) {
  labels <- unique(group)
  k <- min(folds, length(labels))
  if (k < 2L) stop("Grouped cross-fitting requires at least two eligible groups.")
  # Balance group types across folds and keep the whole of each group intact.
  in_validation <- labels %in% group[positive & domain == 0L]
  in_deployment <- labels %in% group[positive & domain == 1L]
  strata <- as.integer(in_validation) + 2L * as.integer(in_deployment)
  shuffled <- buffer_permutation(length(labels), seed)
  ordered <- shuffled[order(strata[shuffled], method = "radix")]
  fold <- integer(length(labels))
  fold[ordered] <- rep_len(seq_len(k), length(labels))
  fold[match(group, labels)]
}

# Adapter contract: positive case weights, binary domain indicators, numeric
# training/prediction matrices; report predictions, convergence and flags.
shift_domain_logistic <- function(train, test, domain, weights, control = stats::glm.control()) {
  train <- cbind(intercept = 1, train)
  test <- cbind(intercept = 1, test)
  # With balanced priors, a zero score at the origin identifies the
  # constant half-probability solution of this convex fit. Recognize it
  # within machine roundoff so unrelated fold QR errors do not break ties.
  score <- drop(crossprod(train, weights * (domain - .5)))
  tolerance <- 16 * .Machine$double.eps * colSums(abs(train) * weights)
  if (all(abs(score) <= tolerance)) {
    return(list(probability = rep(.5, nrow(test)), converged = TRUE, boundary = FALSE,
                separated = FALSE, rank_deficient = qr(train * sqrt(weights))$rank < ncol(train)))
  }
  fit <- stats::glm.fit(train, domain, weights = weights,
    family = stats::quasibinomial(), control = control)
  coefficients <- fit$coefficients
  # The QR fit omits aliased columns. Predict using its estimable columns.
  aliased <- is.na(coefficients)
  coefficients[aliased] <- 0
  separated <- all((2 * domain - 1) * fit$linear.predictors > 0)
  list(probability = drop(stats::plogis(test %*% coefficients)), converged = fit$converged,
       separated = separated,
       boundary = fit$boundary, rank_deficient = any(aliased))
}

# Fit a domain classifier on the complement of each held-out group fold and
# return predictions in task order.
shift_fit_domain <- function(x, domain, probability, fold, scales,
                             adapter = shift_domain_logistic) {
  scores <- rep(NA_real_, nrow(x))
  folds <- lapply(sort(unique(fold)), function(k) {
    test <- which(fold == k)
    train <- which(fold != k & probability > 0)
    v <- sum(probability[train][domain[train] == 0L])
    d <- sum(probability[train][domain[train] == 1L])
    warning_text <- character()
    error_text <- NA_character_
    scaling <- NULL
    fit <- NULL
    status <- "insufficient_training_mass"
    if (v > 0 && d > 0) {
      fitting_mass <- probability[train] / ifelse(domain[train] == 0L, 2 * v, 2 * d)
      attempted <- tryCatch(withCallingHandlers({
        scaling <- shift_fit_scaling(x[train, , drop = FALSE], fitting_mass, scales)
        a <- shift_apply_scaling(x[train, , drop = FALSE], scaling)
        b <- shift_apply_scaling(x[test, , drop = FALSE], scaling)
        adapter(a, b, domain[train], fitting_mass)
      }, warning = function(w) {
        warning_text <<- c(warning_text, conditionMessage(w))
        invokeRestart("muffleWarning")
      }), error = identity)
      if (inherits(attempted, "error")) {
        error_text <- conditionMessage(attempted)
        status <- "fit_error"
      } else {
        fit <- attempted
        if (!isTRUE(fit$converged)) {
          status <- "nonconverged"
        } else if (!is.numeric(fit$probability) || length(fit$probability) != length(test) ||
                   any(!is.finite(fit$probability) | fit$probability < 0 | fit$probability > 1)) {
          status <- "prediction_unavailable"
        } else {
          status <- if (length(warning_text) || isTRUE(fit$boundary) ||
                        isTRUE(fit$separated)) "flagged" else "ok"
          scores[test] <<- fit$probability
        }
      }
    }
    record <- data.frame(fold = k, status = status, validation_fit_mass = v,
      deployment_fit_mass = d, n_train = length(train), n_test = length(test),
      converged = if (is.null(fit)) NA else isTRUE(fit$converged),
      separation_signal = isTRUE(fit$separated) || isTRUE(fit$boundary) ||
        any(grepl("numerically 0 or 1|separat", warning_text, ignore.case = TRUE)),
      rank_deficient = if (is.null(fit)) NA else isTRUE(fit$rank_deficient),
      error = error_text)
    list(record = record, warnings = warning_text, scaling = scaling)
  })
  list(scores = scores, folds = do.call(rbind, lapply(folds, `[[`, "record")),
       warnings = lapply(folds, `[[`, "warnings"), scaling = lapply(folds, `[[`, "scaling"))
}

# Evaluate held-out domain scores using the respective probability masses;
# report how much positive mass had valid scores.
shift_domain_scores <- function(score, domain, mass) {
  v <- domain == 0L & mass > 0
  d <- domain == 1L & mass > 0
  valid <- is.finite(score)
  seen <- c(validation = sum(mass[v & valid]), deployment = sum(mass[d & valid]))
  auc <- brier <- NA_real_
  if (any(v) && any(d) && all(valid[v | d])) {
    auc <- shift_ecdf(score[d], mass[d], score[v], mass[v], 1)[["auc"]]
    brier <- (sum(shift_probability(mass[v]) * score[v]^2) +
      sum(shift_probability(mass[d]) * (1 - score[d])^2)) / 2
  }
  total <- c(sum(mass[v]), sum(mass[d]))
  coverage <- seen / ifelse(total > 0, total, NA_real_)
  data.frame(auc_deployment_above_validation = auc,
    discrimination = if (is.na(auc)) NA_real_ else max(auc, 1 - auc),
    brier = brier, validation_scored_fraction = coverage[1L],
    deployment_scored_fraction = coverage[2L], row.names = NULL)
}

# Join task identifiers to eligible descriptor and mass tables before running
# grouped domain-classifier diagnostics.
shift_domain_diagnostic <- function(result, validation, target, scales, strategy, folds, groups, seed) {
  vk <- validation[[1L]]$mass$task_id
  dk <- target$mass$task_id
  vt <- result$tasks$validation
  dt <- result$tasks$deployment
  source <- result$provenance$source
  joint <- !is.null(source$validation$dataset_id) &&
    identical(source$validation$dataset_id, source$deployment$locations_id)
  labels <- shift_evaluation_groups(vt, dt, groups, joint)
  vgroup <- labels$validation[match(vk, vt$task_id)]
  dgroup <- labels$deployment[match(dk, dt$task_id)]
  group <- c(vgroup, dgroup)
  domain <- rep(c(0L, 1L), c(length(vk), length(dk)))
  x <- rbind(validation[[1L]]$values, target$values)
  scores_by <- lapply(validation, function(v) c(v$probability, target$probability))
  names(scores_by) <- vapply(validation, `[[`, character(1), "solution")
  fold <- shift_partition_groups(group, domain, scores_by$base > 0, folds, seed)
  # Populate absent optional identity columns and select the task rows
  # corresponding to the diagnostic mass table.
  take_keys <- function(tasks, keys) {
    fields <- c("task_id", "obs_id", "split_id", "repetition_id")
    for (field in setdiff(fields, names(tasks))) tasks[[field]] <- NA_character_
    tasks[match(keys, tasks$task_id), fields, drop = FALSE]
  }
  partitions <- rbind(take_keys(vt, vk), take_keys(dt, dk))
  partitions$domain <- ifelse(domain == 0L, "validation", "deployment")
  partitions$group <- group
  partitions$fold <- fold
  partitions$base_probability <- scores_by$base
  strategies <- if (strategy == "both") c("fixed", "refit") else strategy
  # The base fit has identical inputs under both strategies, so run it once.
  base_fit <- shift_fit_domain(x, domain, scores_by$base, fold, scales)
  refits <- if ("refit" %in% strategies) lapply(scores_by[names(scores_by) != "base"], function(p) {
    shift_fit_domain(x, domain, p, fold, scales)
  }) else list()
  fit_results <- list(base = base_fit, refits = refits)
  statistics <- do.call(rbind, lapply(strategies, function(method) {
    do.call(rbind, lapply(names(scores_by), function(solution) {
      fit <- if (method == "fixed" || solution == "base") base_fit else refits[[solution]]
      cbind(strategy = method, solution = solution,
            shift_domain_scores(fit$scores, domain, scores_by[[solution]]))
    }))
  }))
  rownames(statistics) <- NULL
  predictions <- lapply(c(list(base = base_fit), refits), function(fit) {
    data.frame(task_id = partitions$task_id, domain = partitions$domain,
               fold = fold, probability_deployment = fit$scores)
  })
  list(statistics = statistics, partitions = partitions,
       grouping = list(verified_joint_identity = joint, supplied_domains = names(groups),
                       realized_folds = length(unique(fold))),
       predictions = predictions, fits = fit_results)
}
