# Assessment weighting. Calculate shrinkage paths, truncation and
# concentration-based regularization on the specified validation population.

# Check a numerical regularization parameter against its allowed bounds before
# changing mass.
weight_regularization_scalar <- function(value, name, lower, upper = Inf, open_lower = FALSE) {
  if (!is.numeric(value) || is.object(value) || !is.null(dim(value)) ||
      length(value) != 1L || !is.finite(value) || value < lower || value > upper ||
      (open_lower && value == lower)) {
    stop("Invalid regularization setting: ", name, ".")
  }
  as.double(value)
}

# Blend normalized estimated mass with normalized base mass and express the
# result as relative multipliers.
regularized_blend <- function(parent, p, lambda) {
  if (lambda == 0) {
    return(parent$multiplier)
  }
  if (lambda == 1) {
    return(as.double(p > 0))
  }
  q <- (1 - lambda) * parent$probability + lambda * p
  w <- numeric(length(p))
  w[p > 0] <- q[p > 0] / p[p > 0]
  # An interior blend has positive probability on every positive base row.
  # Recover an underflowed blend via its equivalent multiplier expression.
  lost <- p > 0 & w == 0
  w[lost] <- (1 - lambda) * parent$multiplier[lost] + lambda
  w
}

# Cap multipliers at a declared bound or base-mass-weighted quantile and
# renormalize assessment mass.
regularized_truncation <- function(parent, p, upper, quantile) {
  w <- parent$multiplier
  active <- p > 0
  if (is.null(upper)) {
    cdf <- buffer_distance_cdf(w, p)
    upper <- if (quantile == 1) max(w[active]) else
      cdf$distance[findInterval(quantile, cdf$cumulative, left.open = TRUE) + 1L]
  }
  affected <- active & w > upper
  clipped <- replace(pmin(w, upper), !active, 0)
  peak <- max(clipped)
  details <- list(threshold = upper, affected_task_ids = parent$task_id[affected],
    affected_base_mass = sum(parent$base_mass[affected]),
    affected_base_probability = sum(p[affected]),
    removed_estimation_mass = sum((w[affected] - clipped[affected]) * parent$base_mass[affected]))
  if (!any(affected)) {
    return(list(status = "success", details = details, multiplier = w))
  }
  if (peak == 0) {
    return(list(status = "infeasible_truncation", details = details,
      message = "Truncation leaves no positive estimation mass."))
  }
  scaled <- clipped / peak
  mean_scaled <- sum(p * scaled)
  multiplier <- scaled / mean_scaled
  if (any(!is.finite(multiplier)) || any(multiplier == 0 & clipped > 0)) {
    return(list(status = "numerical_failure", details = details,
      message = "Positive truncated multipliers cannot be normalized representably."))
  }
  list(status = "success", details = details, multiplier = multiplier)
}

# Calculate inverse squared normalized mass, a concentration measure for the
# represented tasks.
regularized_kish <- function(probability) 1 / sum(probability^2)

# Use a floating-point tolerance when deciding whether the requested effective
# mass concentration has been reached.
regularized_ess_met <- function(actual, minimum) {
  actual >= minimum || (minimum - actual) / minimum <= 64 * .Machine$double.eps
}

# Find the shrinkage amount needed for the requested Kish ESS using the
# quadratic concentration of blended masses.
regularized_ess <- function(parent, p, minimum) {
  q <- parent$probability
  change <- p - q
  curvature <- sum(change^2)
  # Kish's (1992, JOS 8, 183–200) unequal-weighting criterion depends on
  # concentration. Minimizing this quadratic maximizes ESS along the blend.
  vertex <- if (curvature == 0) 0 else min(1, max(0, -sum(q * change) / curvature))
  # Evaluate squared normalized mass at a proposed position on the shrinkage
  # path.
  concentration <- function(lambda) sum(((1 - lambda) * q + lambda * p)^2)
  maximum <- 1 / concentration(vertex)
  initial <- regularized_kish(q)
  feasible <- regularized_ess_met(maximum, minimum)
  lambda <- NA_real_
  if (regularized_ess_met(initial, minimum)) {
    lambda <- 0
  } else if (feasible) {
    # Restrict the root search to the increasing side of the ESS path.
    # Evaluate concentrations as sums of squares to avoid cancellation.
    objective <- function(x) concentration(x) - 1 / minimum
    lambda <- if (objective(vertex) >= 0) vertex else
      stats::uniroot(objective, c(0, vertex), tol = 4 * .Machine$double.eps)$root
  }

  details <- list(requested_minimum_ess = minimum, feasible = feasible, lambda = lambda,
    maximum_attainable_ess = maximum, maximizing_lambda = vertex, parent_ess = initial,
    base_ess = regularized_kish(p), relative_ess_tolerance = 64 * .Machine$double.eps)
  if (!feasible) {
    return(list(status = "infeasible_ess", details = details,
      message = "The requested Kish ESS is unattainable on the shrinkage path."))
  }
  list(status = "success", details = details, multiplier = regularized_blend(parent, p, lambda))
}
