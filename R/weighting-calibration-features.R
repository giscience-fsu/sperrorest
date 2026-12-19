# Assessment weighting. Translate descriptor targets into constraint columns
# and identify when target support is absent from validation tasks.

# Resolve requested moment and bin constraints to typed descriptor columns and
# validate their numerical controls.
calibration_settings <- function(input, features, n_intervals, breaks) {
  columns <- input$columns
  types <- stats::setNames(columns$type, columns$column)
  if (is.null(features)) {
    features <- stats::setNames(ifelse(types == "continuous", "quantile", "category"),
                                names(types))
  }
  if (!is.character(features) || is.object(features)) {
    stop("Calibration features must be a named character vector.")
  }
  fields <- shift_keys(names(features), "Calibration feature names")
  if (!all(fields %in% names(types)) || anyNA(features) ||
      !all(features %in% c("category", "quantile", "moment"))) {
    stop("Select known descriptor columns and one of 'category', 'quantile' or 'moment'.")
  }
  if (any((types[fields] == "continuous") == (features == "category"))) {
    stop("Use 'category' for nominal or ordinal columns and 'quantile' or 'moment' for continuous columns.")
  }
  if (!is.list(breaks) || is.object(breaks) ||
      (length(breaks) && !all(shift_keys(names(breaks), "Calibration break names") %in%
                             fields[features == "quantile"]))) {
    stop("Supply breaks as a named list for quantile calibration columns.")
  }
  for (cuts in breaks) {
    if (!is.numeric(cuts) || is.object(cuts) || !is.null(dim(cuts)) ||
        any(!is.finite(cuts)) || is.unsorted(cuts, strictly = TRUE)) {
      stop("Calibration breaks must be strictly increasing finite numeric cut points.")
    }
  }
  list(features = as.list(features), n_intervals = n_intervals, breaks = breaks)
}

# Derive candidate quantile boundaries from positive deployment mass and
# resolve repeated boundaries before forming bins.
calibration_cuts <- function(values, mass, n) {
  cdf <- buffer_distance_cdf(values, mass)
  probabilities <- seq_len(n - 1L) / n
  endpoints <- cdf$distance[findInterval(probabilities, cdf$cumulative, left.open = TRUE) + 1L]
  unique(endpoints[endpoints < max(cdf$distance)])
}

# Assign observed descriptor values to the common cut intervals, retaining
# missing values as unavailable.
calibration_bins <- function(values, cuts) {
  bin <- rep(NA_integer_, length(values))
  present <- !is.na(values)
  bin[present] <- findInterval(values[present], cuts, left.open = TRUE) + 1L
  bin
}

# Collect normalized task mass by bin or category, including zero totals where
# no tasks are present.
calibration_bin_mass <- function(index, probability, n) {
  positive <- probability > 0
  summed <- rowsum(probability[positive], index[positive], reorder = FALSE)
  result <- numeric(n)
  result[as.integer(rownames(summed))] <- summed[, 1L]
  result
}

# Take a positive-mass weighted mean around an observed anchor to limit
# round-off when values include a large common offset.
calibration_mean <- function(values, probability) {
  positive <- probability > 0
  values <- values[positive]
  probability <- probability[positive]
  anchor <- values[which.max(probability)]
  sum(probability * (values - anchor)) + anchor
}

# Put both domains on the same target-anchored affine coordinate while
# retaining distinctions among nearly equal values.
calibration_moment <- function(x, y, p, t) {
  # Use a common affine coordinate, with the reference anchored in the
  # target. Preserve differences between nearby large values and avoid
  # intermediate subtraction overflow at opposite finite extremes.
  magnitude <- max(abs(c(x[p > 0], y[t > 0])))
  if (magnitude == 0) {
    magnitude <- 1
  }
  anchor <- y[which.max(t)]
  sx <- shift_difference(x[p > 0], anchor, magnitude)
  sy <- shift_difference(y[t > 0], anchor, magnitude)
  span <- max(abs(c(sx, sy)))
  if (span == 0) {
    span <- 1
  }
  tx <- rep(NA_real_, length(x))
  ty <- rep(NA_real_, length(y))
  tx[p > 0] <- sx / span
  ty[t > 0] <- sy / span
  list(x = tx, y = ty, goal = calibration_mean(ty, t),
       metadata = data.frame(level = NA_character_, lower = NA_real_, upper = NA_real_,
                             anchor = anchor, magnitude = magnitude, span = span))
}

# Construct the validation sufficient statistics and deployment targets for
# each requested calibration constraint.
build_calibration_features <- function(input, settings, probabilities) {
  p <- probabilities$p
  t <- probabilities$t
  fields <- names(settings$features)
  result <- lapply(fields, function(field) {
    kind <- settings$features[[field]]
    x <- input$validation[[field]]
    y <- input$deployment[[field]]
    if (kind == "moment") {
      feature <- calibration_moment(x, y, p, t)
    } else {
      cuts <- NULL
      if (kind == "quantile") {
        cuts <- settings$breaks[[field]]
        if (is.null(cuts)) {
          cuts <- calibration_cuts(y, t, settings$n_intervals)
        }
        boundaries <- c(-Inf, cuts, Inf)
        level <- as.character(seq_len(length(cuts) + 1L))
        a <- calibration_bins(x, cuts)
        b <- calibration_bins(y, cuts)
      } else {
        level <- input$categories[[field]]
        boundaries <- rep(NA_real_, length(level) + 1L)
        a <- match(as.character(x), level)
        b <- match(as.character(y), level)
      }
      feature <- list(x = a, y = b, goal = calibration_bin_mass(b, t, length(level)),
        metadata = data.frame(level = level, lower = utils::head(boundaries, -1L),
          upper = boundaries[-1L], anchor = NA_real_, magnitude = NA_real_, span = NA_real_))
    }
    feature$metadata <- cbind(column = field, feature = kind, feature_index = seq_along(feature$goal),
                             feature$metadata)
    feature$kind <- kind
    feature
  })
  stats::setNames(result, fields)
}

# Evaluate one feature as a mean or a vector of bin proportions under a
# supplied probability distribution.
calibration_expectation <- function(feature, probability) {
  if (feature$kind == "moment") {
    calibration_mean(feature$x, probability)
  } else {
    calibration_bin_mass(feature$x, probability, length(feature$goal))
  }
}

# Keep the compact validation-side representation needed for post-estimation
# expectations. Target expectations and transforms are already in residuals.
calibration_validation_basis <- function(features, input) {
  columns <- lapply(names(features), function(field) {
    f <- features[[field]]
    list(x = if (f$kind == "moment") input$validation[[field]] else f$x,
         goal = f$goal)
  })
  list(version = 1L, columns = stats::setNames(columns, names(features)))
}

# Report original and weighted constraint expectations against the same target
# population in interpretable units.
calibration_residuals <- function(features, input, p, q = NULL) {
  do.call(rbind, lapply(names(features), function(field) {
    f <- features[[field]]
    base <- calibration_expectation(f, p)
    achieved <- if (is.null(q)) rep(NA_real_, length(base)) else calibration_expectation(f, q)
    goal <- f$goal
    error <- achieved - goal
    # Return moments in original units and the dimensionless solver residual.
    if (f$kind == "moment") {
      unit <- f$metadata$magnitude
      x <- input$validation[[field]]
      y <- input$deployment[[field]]
      t <- shift_probability(replace(input$target_mass, !input$deployment_eligible, 0))
      # Convert the numerically scaled domain mean back to the original
      # descriptor unit.
      raw_mean <- function(x, p) shift_moments(x[p > 0], p[p > 0], unit)[["mean"]] * unit
      base <- raw_mean(x, p)
      goal <- raw_mean(y, t)
      if (!is.null(q)) {
        achieved <- raw_mean(x, q)
      }
      raw_error <- (error * f$metadata$span) * unit
    } else {
      raw_error <- error
    }
    cbind(f$metadata, target = goal, base = base, achieved = achieved, residual = raw_error,
          absolute_residual = abs(raw_error), solver_residual = error)
  }))
}
