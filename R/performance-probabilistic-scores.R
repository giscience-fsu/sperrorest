# Performance estimation. Compute scores for predictive distributions using
# the declared quantities and response scale.

# Score magnitudes can exceed the numeric range before weighting, even when
# their weighted mean is representable. Work with logs until normalization.
probabilistic_log_difference <- function(a, b) {
  delta <- a - b
  overflow <- is.infinite(delta)
  magnitude <- log(abs(delta))
  magnitude[overflow] <- log(abs(a[overflow] / 2 - b[overflow] / 2)) + log(2)
  magnitude
}

# Combine weighted nonnegative scores in log space and return zero when every
# term is zero.
probabilistic_log_mean <- function(log_value, log_probability, direction = 1) {
  term <- log_probability + log_value
  reference <- max(term)
  if (reference == -Inf) {
    return(0)
  }
  scaled <- sum(direction * exp(term - reference))
  if (scaled == 0) 0 else sign(scaled) * exp(reference + log(abs(scaled)))
}

# Report overflow separately from valid finite probabilistic scores.
probabilistic_numeric_status <- function(estimate) {
  if (is.finite(estimate)) {
    return(performance_status(estimate))
  }
  performance_status(estimate, "overflow", "Probabilistic statistic exceeds the representable numeric range.")
}

# Calculate the retained weighted frequency covered by the requested quantile
# or interval.
probabilistic_empirical_coverage <- function(spec, input, y, rows, mass) {
  if (spec$component == "gaussian") {
    return(NA_real_)
  }
  a <- input$first[rows]
  inside <- if (spec$component == "interval") y >= a & y <= input$second[rows] else y <= a
  sum(mass[inside]) / sum(mass)
}

# Koenker and Bassett (1978) check loss, and Gneiting and Raftery (2007)
# equal-tailed interval score. Width and tail penalties are nonnegative.
probabilistic_quantile_interval_score <- function(spec, y, a, b, mass) {
  metric <- spec$builtin
  total <- sum(mass)
  log_p <- log(mass) - log(total)
  if (metric == "pinball") {
    factor <- ifelse(y >= a, spec$probability, 1 - spec$probability)
    return(probabilistic_log_mean(probabilistic_log_difference(y, a) + log(factor), log_p))
  }
  if (metric == "quantile_coverage") {
    return(sum(mass[y <= a]) / total)
  }
  if (metric == "interval_coverage") {
    return(sum(mass[y >= a & y <= b]) / total)
  }
  width <- probabilistic_log_difference(b, a)
  if (metric == "interval_width") {
    return(probabilistic_log_mean(width, log_p))
  }
  tail <- rep(-Inf, length(y))
  below <- y < a
  above <- y > b
  tail[below] <- probabilistic_log_difference(a[below], y[below])
  tail[above] <- probabilistic_log_difference(y[above], b[above])
  probabilistic_log_mean(c(width, tail + log(2) - log1p(-spec$probability)), rep(log_p, 2L))
}

# Gaussian closed form of Gneiting et al. (2005), split at |z| = 1 so
# the tail formula never multiplies an infinite standardized residual by
# a small scale. At zero scale the score tends to absolute error.
gaussian_log_crps <- function(log_delta, sigma) {
  positive <- sigma > 0
  z <- exp(log_delta[positive] - log(sigma[positive]))
  near <- z <= 1
  sign_prob <- 2 * stats::pnorm(z) - 1
  correction <- 2 * stats::dnorm(z) - 1 / sqrt(pi)
  log_score <- numeric(length(z))
  log_score[near] <- log(sigma[positive][near]) +
    log(z[near] * sign_prob[near] + correction[near])
  log_score[!near] <- log_delta[positive][!near] +
    log(sign_prob[!near] + correction[!near] / z[!near])
  score <- log_delta
  score[positive] <- log_score
  score
}

# Evaluate a Gaussian predictive score from means and predictive standard
# deviations using stabilized arithmetic.
probabilistic_gaussian_score <- function(metric, y, mu, sigma, mass) {
  total <- sum(mass)
  log_p <- log(mass) - log(total)
  log_delta <- probabilistic_log_difference(y, mu)
  if (metric == "gaussian_crps") {
    return(probabilistic_log_mean(gaussian_log_crps(log_delta, sigma), log_p))
  }
  log_z <- log_delta - log(sigma)
  if (metric == "standardized_residual_mean") {
    return(probabilistic_log_mean(log_z, log_p, sign(y - mu)))
  }
  if (metric == "standardized_residual_second_moment") {
    return(probabilistic_log_mean(2 * log_z, log_p))
  }
  0.5 * log(2 * pi) + sum((mass / total) * log(sigma)) +
    probabilistic_log_mean(2 * log_z - log(2), log_p)
}

# Dispatch the preselected predictive component to its scoring formula and
# return its estimate status.
probabilistic_score <- function(spec, input, y, rows, mass) {
  a <- input$first[rows]
  b <- input$second[rows]
  estimate <- if (spec$component == "gaussian") {
    probabilistic_gaussian_score(spec$builtin, y, a, b, mass)
  } else probabilistic_quantile_interval_score(spec, y, a, b, mass)
  probabilistic_numeric_status(estimate)
}
