# Performance estimation. Select eligible distributional predictions and pair
# declared probabilities, quantiles and intervals with the correct scoring
# inputs.

# Translate a named distributional metric into the required predictive
# component and probability level.
probabilistic_metric_spec <- function(spec) {
  quantile <- c("pinball", "quantile_coverage")
  interval <- c("interval_coverage", "interval_width", "interval_score")
  gaussian <- c("gaussian_nll", "gaussian_crps", "standardized_residual_mean",
                "standardized_residual_second_moment")
  metric <- if (is.character(spec)) spec else if (is.list(spec)) spec[["metric"]]
  if (!prediction_label(metric) || !metric %in% c(quantile, interval, gaussian)) {
    return(NULL)
  }
  out <- list(builtin = metric, version = 1L, type = "additive", family = "probabilistic")
  if (metric %in% gaussian) {
    if (!is.character(spec)) {
      stop("Select a Gaussian metric by its name.")
    }
    out$component <- "gaussian"
    return(out)
  }
  if (!is.list(spec) || !identical(sort(names(spec)), c("metric", "probability")) ||
      length(spec$probability) != 1L || !prediction_probability(spec$probability)) {
    stop("Quantile and interval metrics require a named specification with a probability in (0, 1).")
  }
  out$component <- if (metric %in% quantile) "quantile" else "interval"
  out$probability <- as.double(spec$probability)
  out
}

# Determine all crossing participants among finite declared quantiles. The
# forward and reverse sweeps also detect crossings across missing quantiles.
probabilistic_crossings <- function(auxiliary, quantiles) {
  values <- as.matrix(auxiliary[quantiles$column])
  finite <- is.finite(values)
  rows <- nrow(values)
  levels <- order(quantiles$probability)
  crossed <- matrix(FALSE, rows, ncol(values), dimnames = dimnames(values))
  upper <- rep(-Inf, rows)
  lower <- rep(Inf, rows)
  for (j in levels) {
    value <- values[, j]
    known <- finite[, j]
    crossed[known, j] <- value[known] < upper[known]
    upper[known] <- pmax(upper[known], value[known])
  }
  for (j in rev(levels)) {
    value <- values[, j]
    known <- finite[, j]
    crossed[known, j] <- crossed[known, j] | value[known] > lower[known]
    lower[known] <- pmin(lower[known], value[known])
  }
  crossed
}

# Collect available distributional metadata and auxiliary fields, checking
# that the batches support a shared scoring definition.
probabilistic_batches <- function(prepared, quantiles_requested) {
  declaration <- Filter(function(x) !is.null(x[["probabilistic"]]), prepared$metadata)
  if (!length(declaration)) {
    return(list())
  }
  tasks <- prepared$tasks
  keys <- names(declaration)
  rows <- split(seq_len(nrow(tasks)), match(tasks$split_id, keys))
  lapply(seq_along(declaration), function(i) {
    index <- rows[[as.character(i)]]
    auxiliary <- if (!is.null(prepared$auxiliary)) prepared$auxiliary[index, , drop = FALSE]
    semantics <- prediction_semantics(tasks$prediction[index], auxiliary, declaration[[i]])
    crossings <- if (quantiles_requested && !is.null(semantics$quantiles)) {
      probabilistic_crossings(auxiliary, semantics$quantiles)
    }
    list(index = index, semantics = semantics, auxiliary = auxiliary, crossings = crossings)
  })
}

# Select the auxiliary columns representing the requested quantile, bounds or
# Gaussian parameters.
probabilistic_component <- function(spec, batch, primary) {
  x <- batch$semantics
  aux <- batch$auxiliary
  if (spec$component == "gaussian") {
    if (!identical(x$family, "gaussian")) {
      return(NULL)
    }
    mu <- if (x$location$column == ".primary") primary else aux[[x$location$column]]
    scale <- aux[[x$scale$column]]
    return(list(first = mu, second = scale, variance = x$scale$parameter == "variance"))
  }
  if (spec$component == "quantile") {
    at <- match(spec$probability, x$quantiles$probability)
    if (is.na(at)) {
      return(NULL)
    }
    column <- x$quantiles$column[at]
    return(list(first = aux[[column]], crossed = batch$crossings[, column]))
  }
  at <- match(spec$probability, x$intervals$coverage)
  if (is.na(at)) {
    return(NULL)
  }
  list(first = aux[[x$intervals$lower[at]]], second = aux[[x$intervals$upper[at]]],
       interval_type = x$intervals$type[at])
}

# Distinguish missing and invalid predictive quantities from rows eligible for
# distributional scoring.
probabilistic_output_status <- function(spec, component) {
  a <- component$first
  b <- component$second
  status <- rep("available", length(a))
  missing <- is.na(a)
  invalid <- !is.finite(a)
  if (!is.null(b)) {
    missing <- missing | is.na(b)
    invalid <- invalid | !is.finite(b)
  }
  status[invalid] <- "nonfinite_auxiliary"
  status[missing] <- "missing_auxiliary"
  valid <- status == "available"
  if (spec$component == "gaussian") {
    status[valid & b < 0] <- "negative_scale"
    if (spec$builtin != "gaussian_crps") {
      status[valid & b == 0] <- "degenerate_scale"
    }
  } else if (spec$component == "quantile") {
    status[valid & component$crossed] <- "crossed_quantile"
  } else {
    status[valid & a > b] <- "reversed_interval"
    if (spec$builtin == "interval_score" && component$interval_type == "nominal") {
      status[status == "available"] <- "not_central"
    }
  }
  status
}

# Prepare distributional scoring inputs on the registered numeric response
# scale and align their availability to tasks.
probabilistic_metric_input <- function(spec, prepared, batches) {
  tasks <- prepared$tasks
  if (any(tasks$recorded) && !performance_numeric(tasks$observed)) {
    stop("Probabilistic metrics require numeric observed responses.")
  }
  n <- nrow(tasks)
  first <- second <- rep(NA_real_, n)
  output_status <- ifelse(tasks$returned, "not_declared", tasks$status)
  units <- types <- character()
  supports <- list()
  for (batch in batches) {
    i <- batch$index
    x <- probabilistic_component(spec, batch, tasks$prediction[i])
    if (is.null(x)) {
      next
    }
    units <- c(units, batch$semantics$unit)
    types <- c(types, x$interval_type)
    supports <- c(supports, list(prediction_payload(batch$semantics$support)))
    status <- probabilistic_output_status(spec, x)
    output_status[i[tasks$returned[i]]] <- status[tasks$returned[i]]
    first[i] <- x$first
    if (!is.null(x$second)) {
      value <- x$second
      if (isTRUE(x$variance)) {
        # Only the assessment view converts variance. Invalid raw values
        # and their reason codes are retained independently.
        value[value < 0] <- NA_real_
        value <- sqrt(value)
      }
      second[i] <- value
    }
  }
  if (length(unique(units)) > 1L || length(unique(supports)) > 1L) {
    stop("Incompatible units or declared prediction support across splits for ", spec$builtin, ".")
  }
  unit <- if (length(units)) units[1L] else NA_character_
  metric_unit <- if (spec$builtin %in% c("interval_coverage", "quantile_coverage",
      "standardized_residual_mean", "standardized_residual_second_moment")) {
    "1"
  } else if (spec$builtin == "gaussian_nll") {
    if (is.na(unit)) "negative log density" else paste("negative log density in", unit)
  } else unit
  available <- output_status %in% c("available", "degenerate_scale")
  eligible <- output_status == "available" & is.finite(tasks$observed)
  reason <- output_status
  reason[output_status == "available" & !is.finite(tasks$observed)] <- "unavailable_observation"
  type <- unique(types)
  info <- list(nominal_probability = if (is.null(spec$probability)) NA_real_ else spec$probability,
               interval_type = if (length(type) > 1L) "mixed" else if (length(type)) type else NA_character_,
               family = if (spec$component == "gaussian") "gaussian" else NA_character_,
               unit = metric_unit)
  list(first = first, second = second, available = available, mask = eligible,
       output_status = reason, status = "ok", message = NA_character_, warnings = character(),
       info = info)
}
