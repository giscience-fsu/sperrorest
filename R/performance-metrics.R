# Performance estimation. Define assessment metrics and weighted calculations
# for point, binary and ranking predictions.

# Built-in metrics share the estimator contract with custom callbacks. The
# type describes the calculation, including statistics with no task-level loss.
performance_metric_specs <- function(metrics) {
  regression <- c(bias = "additive", mae = "additive", mse = "additive",
                  rmse = "moments", r_squared = "moments", pearson = "moments",
                  r2_cor = "moments")
  binary <- c(brier = "additive", log_loss = "additive", auroc = "pairwise",
              misclassification = "additive", sensitivity = "conditional",
              specificity = "conditional", balanced_accuracy = "conditional")
  if (is.character(metrics)) {
    metrics <- as.list(metrics)
  }
  if (!is.list(metrics) || !length(metrics)) {
    stop("Supply built-in metric names or a named list of metric specifications.")
  }
  if (is.null(names(metrics)) && all(vapply(metrics, is.character, logical(1)))) {
    names(metrics) <- unlist(metrics, use.names = FALSE)
  }
  shift_keys(names(metrics), "Metric names")
  lapply(metrics, function(spec) {
    if (is.character(spec) && length(spec) == 1L && spec %in% c(names(regression), names(binary))) {
      return(list(builtin = spec, version = 1L, type = unname(c(regression, binary)[spec]),
                  family = if (spec %in% names(regression)) "regression" else "binary"))
    }
    probabilistic <- probabilistic_metric_spec(spec)
    if (!is.null(probabilistic)) {
      return(probabilistic)
    }
    if (!is.list(spec) || is.object(spec) || is.null(names(spec)) || anyDuplicated(names(spec)) ||
        any(!names(spec) %in% c("evaluate", "eligible", "args", "version", "type", "availability")) ||
        !is.function(spec$evaluate) || (!is.null(spec$eligible) && !is.function(spec$eligible)) ||
        !is.character(spec$version) || length(spec$version) != 1L ||
        is.na(spec$version) || !nzchar(spec$version)) {
      stop("Custom metrics require an evaluate function and a nonempty declared version.")
    }
    args <- if (is.null(spec$args)) list() else spec$args
    prediction_declaration(args, "Custom metric arguments")
    type <- if (is.null(spec$type)) "custom" else spec$type
    if (!is.character(type) || length(type) != 1L || is.na(type) || !nzchar(type)) {
      stop("Supply a single custom metric type.")
    }
    availability <- spec[["availability"]]
    if (!is.null(availability) && (!identical(availability, "returned") || is.null(spec$eligible))) {
      stop("Custom returned-output availability requires an explicit eligibility callback.")
    }
    out <- list(version = spec$version, type = type, args = args, family = "custom",
                evaluate = spec$evaluate, eligible = spec$eligible)
    if (!is.null(availability)) {
      out$availability <- availability
    }
    out
  })
}

# Return an estimate with its availability or numerical diagnostic so
# downstream tables represent undefined results explicitly.
performance_status <- function(estimate = NA_real_, status = "ok", message = NA_character_) {
  list(estimate = estimate, status = status, message = message)
}

# Recognize plain numerical vectors suitable for arithmetic on the response or
# probability scale.
performance_numeric <- function(x) is.numeric(x) && !is.object(x) && is.null(dim(x))

# Resolve the event orientation and applicable probability or class
# predictions for binary scoring.
performance_binary <- function(data, schema, event, threshold, metrics) {
  declared <- schema$event_level
  if (!is.null(declared) && !is.null(event) && !identical(declared, event)) {
    stop("Assessment event conflicts with the declared prediction event.")
  }
  if (is.null(event)) {
    event <- declared
  }
  if (is.null(event)) {
    stop("Binary metrics require an explicit event label.")
  }
  observed <- data$observed
  prediction <- data$prediction
  if (!(is.factor(observed) || is.character(observed) || is.logical(observed) ||
        performance_numeric(observed))) {
    stop("Binary metrics require observed class labels.")
  }
  known <- !is.na(observed)
  if (performance_numeric(observed)) {
    known <- is.finite(observed)
  }
  labels <- as.character(observed)
  levels <- if (is.null(schema$class_levels)) {
    if (is.factor(observed)) levels(observed) else unique(c(event, labels[known]))
  } else schema$class_levels
  if (length(levels) > 2L || !event %in% levels || any(!labels[known] %in% levels)) {
    stop("Observed classes are incompatible with the binary event label.")
  }
  outcome <- rep(NA, length(observed))
  outcome[known] <- labels[known] == event
  probability <- rep(NA_real_, length(prediction))
  classified <- rep(NA, length(prediction))
  if (identical(schema$kind, "class")) {
    if (any(metrics %in% c("brier", "log_loss", "auroc"))) {
      stop("Brier score, logarithmic loss and AUROC require event probabilities.")
    }
    # For non-factor one-class observations the other class may be declared
    # by a prediction. A factor already supplies its label schema.
    labels <- as.character(prediction)
    if (!is.factor(observed) && is.null(schema$class_levels)) {
      levels <- unique(c(levels, labels[!is.na(labels)]))
    }
    if (length(levels) > 2L || any(!labels[!is.na(labels)] %in% levels)) {
      stop("Predicted class labels are incompatible with the observed binary classes.")
    }
    classified <- labels == event
  } else if (!is.null(schema)) {
    if (any(is.finite(prediction) & (prediction < 0 | prediction > 1))) {
      stop("Event probabilities must be in [0, 1] or missing.")
    }
    probability[is.finite(prediction)] <- prediction[is.finite(prediction)]
    classified <- probability >= threshold
  }
  list(outcome = outcome, probability = probability, classified = classified, event = event,
       threshold = threshold)
}

# Work with errors directly where subtraction is representable, so close
# large values and tiny residuals keep their original scale. Halving before
# subtraction handles finite values of opposite sign at the numeric limit.
performance_errors <- function(y, prediction) {
  residual <- prediction - y
  large <- is.infinite(residual)
  if (!any(large)) {
    return(list(value = residual, unit = 1))
  }
  residual[large] <- prediction[large] / 2 - y[large] / 2
  residual[!large] <- residual[!large] / 2
  list(value = residual, unit = 2)
}

# Scale the Euclidean norm by the largest magnitude to avoid squaring extreme
# raw values.
performance_norm <- function(x) {
  scale <- max(abs(x))
  if (scale == 0) 0 else scale * sqrt(sum((x / scale)^2))
}

# The norm and correlation operate on scaled, centered, root-mass-weighted
# deviations. Keep the original observed scale separate for predictive R squared.
performance_center <- function(x, p, root) {
  unit <- max(abs(x))
  if (unit == 0) {
    return(list(value = numeric(length(x)), unit = 1))
  }
  delta <- shift_difference(x, x[which.max(p)], unit)
  list(value = root * (delta - sum(p * delta)), unit = unit)
}

# Calculate weighted regression estimates after normalizing mass, with guarded
# moment calculations for correlations and squared loss.
performance_regression <- function(metric, y, prediction, mass) {
  p <- mass / sum(mass)
  root <- sqrt(mass) / sqrt(sum(mass))
  if (metric %in% c("pearson", "r2_cor")) {
    a <- performance_center(y, p, root)$value
    b <- performance_center(prediction, p, root)$value
    da <- performance_norm(a)
    db <- performance_norm(b)
    if (da == 0 || db == 0) {
      return(performance_status(status = "undefined", message = "Pearson requires nonzero variance in both vectors."))
    }
    correlation <- min(1, max(-1, sum((a / da) * (b / db))))
    return(performance_status(if (metric == "r2_cor") correlation^2 else correlation))
  }

  error <- performance_errors(y, prediction)
  e <- error$value
  if (metric %in% c("bias", "mae")) {
    if (metric == "mae") {
      e <- abs(e)
    }
    estimate <- sum(e * p) * error$unit
  } else {
    rms <- performance_norm(root * e)
    if (metric == "r_squared") {
      a <- performance_center(y, p, root)
      sd <- performance_norm(a$value)
      if (sd == 0) {
        return(performance_status(status = "undefined", message = "Predictive R squared requires nonzero observed variance."))
      }
      # Keep the factor scales separate before squaring the ratio.
      estimate <- if (rms == 0) 1 else
        -expm1(2 * (log(rms) - log(sd) + log(error$unit) - log(a$unit)))
    } else {
      estimate <- rms * error$unit
      if (metric == "mse") {
        estimate <- estimate^2
      }
    }
  }
  if (!is.finite(estimate)) {
    return(performance_status(estimate, "overflow", "Metric is outside the representable numeric range."))
  }
  performance_status(estimate)
}

# Probability-of-superiority interpretation of Hanley and McNeil (1982).
# The weighted negative-class CDF gives mass strictly below and at or below
# each positive score. Use positive masses directly to avoid differencing a
# cumulative sum and losing small positive increments.
performance_auc <- function(y, score, mass) {
  negative <- buffer_distance_cdf(score[!y], mass[!y])
  ranks <- (buffer_cdf_at(negative, score[y], strict = TRUE) +
            buffer_cdf_at(negative, score[y])) / 2
  min(1, max(0, sum(shift_probability(mass[y]) * ranks)))
}

# Evaluate the requested weighted score from event indicators and either
# declared probabilities or thresholded classifications.
performance_binary_metric <- function(metric, data, mass) {
  y <- data$outcome
  score <- data$probability
  classified <- data$classified
  p <- shift_probability(mass)
  if (metric == "brier") {
    return(performance_status(sum(p * (score - y)^2)))
  }
  if (metric == "log_loss") {
    # Correct endpoint forecasts have zero loss. Wrong endpoints have
    # infinite loss at any strictly positive mass, even if p underflows.
    if (any(y & score == 0 | !y & score == 1)) {
      return(performance_status(Inf, "infinite_loss", "A wrong endpoint probability carries positive mass."))
    }
    loss <- numeric(length(y))
    loss[y] <- -log(score[y])
    loss[!y] <- -log1p(-score[!y])
    return(performance_status(sum(p * loss)))
  }
  if (metric == "misclassification") {
    return(performance_status(sum(p[classified != y])))
  }
  needs_positive <- metric != "specificity"
  needs_negative <- metric != "sensitivity"
  if ((needs_positive && !any(y)) || (needs_negative && !any(!y))) {
    return(performance_status(status = "undefined", message = "Required observed class has zero assessment mass."))
  }
  if (metric == "auroc") {
    return(performance_status(performance_auc(y, score, mass)))
  }
  sensitivity <- if (needs_positive) sum(shift_probability(mass[y])[classified[y]])
  specificity <- if (needs_negative) sum(shift_probability(mass[!y])[!classified[!y]])
  estimate <- switch(metric, sensitivity = sensitivity, specificity = specificity,
                     balanced_accuracy = (sensitivity + specificity) / 2)
  performance_status(estimate)
}
