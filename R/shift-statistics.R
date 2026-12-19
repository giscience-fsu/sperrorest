# Distribution shift diagnostics. Compute weighted marginal distributions and
# discrepancies, including Wasserstein distance for numeric descriptors.

# Work in a common numeric range before taking moments to avoid intermediate
# overflow. Differences are formed in original units when representable.
shift_moments <- function(x, probability, scale) {
  if (!length(x)) {
    return(c(mean = NA_real_, sd = NA_real_))
  }
  center <- x[which.max(probability)]
  delta <- shift_difference(x, center, scale)
  offset <- sum(probability * delta)
  avg <- max(min(x / scale), min(max(x / scale), center / scale + offset))
  deviation <- abs(delta - offset)
  largest <- max(deviation)
  sd <- if (largest == 0) 0 else largest * sqrt(sum(probability * (deviation / largest)^2))
  c(mean = avg, sd = sd)
}

# Scale a difference without losing a finite result when subtraction on the
# original scale overflows.
shift_difference <- function(a, b, scale) {
  delta <- a - b
  result <- delta / scale
  overflow <- is.infinite(delta)
  result[overflow] <- (a / scale - b / scale)[overflow]
  result
}

# Normalize mass within one domain and represent an empty positive-mass
# population as undefined.
shift_probability <- function(mass) {
  total <- sum(mass)
  if (total > 0) mass / total else rep(NA_real_, length(mass))
}

# Compare weighted empirical CDFs on their combined support and use step
# intervals for integrated distances.
shift_ecdf <- function(x, mx, y, my, scale) {
  a <- buffer_distance_cdf(x, mx)
  b <- buffer_distance_cdf(y, my)
  comparison <- buffer_cdf_comparison(a, b)
  cuts <- comparison$cuts
  # Scale interval widths only. KS and rank comparisons keep original knots.
  width <- shift_difference(cuts[-1L], cuts[-length(cuts)], scale)
  auc <- sum(diff(c(0, a$cumulative)) *
               (buffer_cdf_at(b, a$distance, strict = TRUE) +
                  buffer_cdf_at(b, a$distance)) / 2)
  auc <- min(1, max(0, auc))
  c(ks = max(comparison$gap), wasserstein = sum(width * comparison$gap[-length(cuts)]),
    auc = auc, discrimination = max(auc, 1 - auc))
}

# Define the fixed base-and-deployment reference scale once for comparisons
# across weighting alternatives.
shift_reference <- function(x, base, y, my, scale) {
  target <- my > 0
  original <- base > 0
  unit <- max(abs(c(x[original], y[target])), 0)
  if (unit == 0) {
    unit <- 1
  }
  b <- shift_moments(y[target], shift_probability(my[target]), unit)
  ref <- shift_moments(x[original], shift_probability(base[original]), unit)
  # Scale before squaring both standard deviations, including tiny values.
  big <- max(ref[["sd"]], b[["sd"]])
  sd_pool <- if (is.na(big) || big == 0) big else
    big * sqrt(((ref[["sd"]] / big)^2 + (b[["sd"]] / big)^2) / 2)
  list(unit = unit, deployment = b, denominator = if (is.null(scale)) sd_pool else scale / unit,
       scale = if (is.null(scale)) sd_pool * unit else scale, supplied = !is.null(scale))
}

# Apply the selected reference denominator and handle degenerate scales
# explicitly.
shift_standardize <- function(value, reference) {
  denominator <- reference$denominator
  if (reference$supplied && (denominator == 0 || is.infinite(denominator))) {
    return((value * reference$unit) / reference$scale)
  }
  if (is.na(denominator) || denominator == 0) {
    return(NA_real_)
  }
  value / denominator
}

# Compute continuous distribution summaries and standardized discrepancies for
# one eligible weighted comparison.
shift_continuous <- function(x, mx, y, my, reference) {
  eligible <- mx > 0
  target <- my > 0
  unit <- reference$unit
  b <- reference$deployment
  a <- shift_moments(x[eligible], shift_probability(mx[eligible]), unit)
  distance <- c(ks = NA_real_, wasserstein = NA_real_, auc = NA_real_, discrimination = NA_real_)
  if (any(eligible) && any(target)) {
    distance <- shift_ecdf(x[eligible], mx[eligible], y[target], my[target], unit)
  }
  mean_delta <- NA_real_
  if (any(eligible) && any(target)) {
    origin <- y[which.max(my)]
    mean_delta <- sum(shift_probability(mx[eligible]) * shift_difference(x[eligible], origin, unit)) -
      sum(shift_probability(my[target]) * shift_difference(y[target], origin, unit))
  }
  smd <- shift_standardize(mean_delta, reference)
  ratio <- if (!is.na(b[["sd"]]) && b[["sd"]] > 0) (a[["sd"]] / b[["sd"]])^2 else NA_real_
  c(validation_mean = a[["mean"]] * unit, deployment_mean = b[["mean"]] * unit,
    validation_variance = (a[["sd"]] * unit)^2, deployment_variance = (b[["sd"]] * unit)^2,
    reference_scale = reference$scale,
    smd = smd, abs_smd = abs(smd), variance_ratio = ratio, ks = distance[["ks"]],
    wasserstein = distance[["wasserstein"]] * unit,
    standardized_wasserstein = shift_standardize(distance[["wasserstein"]], reference),
    auc_validation_above_deployment = distance[["auc"]],
    rank_discrimination = distance[["discrimination"]])
}

# Accumulate normalized category masses in the requested level order,
# including levels absent from a domain.
shift_proportions <- function(x, mass, levels) {
  if (!any(mass > 0)) {
    return(rep(NA_real_, length(levels)))
  }
  position <- match(as.character(x[mass > 0]), levels)
  totals <- rowsum(shift_probability(mass[mass > 0]), position, reorder = FALSE)
  proportion <- numeric(length(levels))
  proportion[as.integer(rownames(totals))] <- totals[, 1L]
  proportion
}

# Compare categorical proportions and, for ordered factors, cumulative
# proportions along the supplied level order.
shift_categories <- function(x, mx, y, my, levels, ordinal) {
  a <- shift_proportions(x, mx, levels)
  b <- shift_proportions(y, my, levels)
  difference <- a - b
  cumulative <- if (ordinal) cumsum(difference) else rep(NA_real_, length(levels))
  defined <- any(mx > 0) && any(my > 0)
  list(summary = c(total_variation = if (defined) sum(abs(difference)) / 2 else NA_real_,
                   ordinal_ks = if (ordinal && defined) max(abs(cumulative)) else NA_real_),
       categories = data.frame(category = levels, validation_proportion = a,
                               deployment_proportion = b, difference = difference,
                               cumulative_difference = cumulative))
}

# Summarize concentration within the eligible mass and aggregate by stable
# observation ID when available.
shift_weight_summary <- function(x, eligible, type, obs_id = NULL) {
  values <- x[eligible]
  observations <- if (!is.null(obs_id)) obs_id[eligible]
  n_observations <- NA_integer_
  concentration <- ess <- observation_ess <- observation_max <- NA_real_
  average_value <- cv <- fraction_zero <- NA_real_
  if (!is.null(observations) && !anyNA(observations) && all(nzchar(observations))) {
    n_observations <- length(unique(observations))
  }
  quantiles <- rep(NA_real_, 5L)
  if (length(values)) {
    largest <- max(values)
    quantiles <- as.numeric(stats::quantile(values, c(0, .25, .5, .75, 1), type = 1))
    fraction_zero <- mean(values == 0)
    average_value <- 0
    if (largest > 0) {
      scaled <- values / largest
      average <- mean(scaled)
      average_value <- average * largest
      cv <- sqrt(mean((scaled - average)^2)) / average
      concentration <- 1 / sum(scaled)
      if (type == "final_mass") {
        p <- shift_probability(values)
        ess <- 1 / sum(p^2)
        if (!is.na(n_observations)) {
          by_observation <- rowsum(p, observations, reorder = FALSE)
          observation_ess <- 1 / sum(by_observation^2)
          observation_max <- max(by_observation)
        }
      }
    }
  }
  data.frame(type = type, n = length(values), min = quantiles[1], q25 = quantiles[2],
             median = quantiles[3], q75 = quantiles[4], max = quantiles[5],
             mean = average_value, cv = cv, fraction_zero = fraction_zero,
             max_share = concentration, kish_ess = ess, n_observations = n_observations,
             observation_kish_ess = observation_ess, observation_max_share = observation_max)
}
