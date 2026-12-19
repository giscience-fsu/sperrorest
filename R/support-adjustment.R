# Support adjustment. Implement standalone conditional adjustment of summary
# metrics and validate admissibility without clipping estimates.

#' Adjust a pooled validation metric for reference error or change of support
#'
#' Apply the conditional variance adjustments of Brenning and Suesse (2026)
#' to externally reported validation summaries. Each call handles one
#' metric on one validation population.
#'
#' @param metric One of `"correlation"` (Pearson), `"r2_cor"` (squared
#'   Pearson correlation), `"r2_pred"` (predictive skill), `"mse"` or
#'   `"rmse"`.
#' @param estimate Raw finite validation metric. Predictive skill must use
#'   \eqn{1 - \mathrm{MSE}/S^2_{\mathrm{obs}}} on the same population
#'   and with the supplied observed reference variance.
#' @param measurement_error_variance Independent, zero-mean reference-error
#'   variance in squared response units. Supply zero explicitly for a
#'   sensitivity scenario assigning unresolved nugget to true microscale
#'   variation.
#' @param observation_variance Pooled variance of observed reference values,
#'   including measurement error, in squared response units. Required for
#'   correlation, squared correlation, predictive skill, and when specifying
#'   an assessment variance.
#' @param assessment_variance Optional pooled variance of the latent
#'   assessment-support quantity, in squared response units.
#' @param support_difference Optional variance of the latent
#'   reference-support quantity minus the latent assessment-support variance,
#'   in squared response units. Supply at most one of this and
#'   `assessment_variance`. With neither, adjust for measurement error at
#'   the original reference support.
#'
#' @details Reference-error adjustment assumes additive measurement error
#'   uncorrelated with predictions and the latent process. Block adjustment
#'   also assumes the predictions target the assessment block mean and are
#'   uncorrelated with the reference-minus-block discrepancy. These are
#'   pooled scenario calculations. MSE adjustment assumes zero-mean
#'   measurement error and, for block adjustment, a zero-mean discrepancy.
#'   The measurement error must be uncorrelated with the block prediction
#'   error and the discrepancy. Use variances on the scale and for the
#'   population of the validation summary. The variance difference is
#'   distinct from the variance of a reference-to-block discrepancy unless
#'   that discrepancy and the latent block value are uncorrelated.
#'   This interface covers the variance ordering for block smoothing.
#'
#'   The reference-error fraction is the measurement-error variance divided
#'   by the observed variance. The block representativeness factor is the
#'   latent block variance divided by the observed variance. The additional
#'   change-of-support factor after Tier 1 is the block variance divided
#'   by the latent reference variance. Correlation is
#'   divided by the square root of the corresponding latent-to-observed
#'   variance ratio. Squared correlation is divided by the ratio. MSE
#'   subtracts the measurement-error variance and, for block adjustment,
#'   the latent support variance difference. RMSE takes the square root
#'   after adjustment. Predictive skill reconstructs the raw MSE and uses
#'   the adjusted MSE and latent variance in the skill formula. Negative
#'   predictive skill is valid, including for a block, when the adjusted
#'   MSE and denominator are admissible. For dimensionless metrics, variance
#'   inputs may all be expressed relative to the observed variance. Set
#'   `observation_variance = 1` and supply the reference-error fraction, and
#'   the latent-to-observed block variance ratio when applicable.
#'
#'   Each result retains the raw metric, inputs, variance terms and any
#'   calculated endpoint ('candidate'). `adjusted` is 'NA' for zero
#'   required denominators, negative corrected variance or MSE, correlation
#'   outside its feasible range, or non-finite arithmetic. Inspect 'status'
#'   and `reason`. No clipping is applied, including near a boundary.
#'   The corrections address support and measurement error. Distribution
#'   shift, validation leakage, and selection bias require separate controls.
#' @return A list with raw and adjusted metrics, status, reason, and the
#'   correction inputs and derived variance quantities.
#' @seealso [spherical_support_variance()], [estimate_performance()]
#' @references
#' Brenning, A. and Suesse, T. (2026). Support-adjusted validation metrics
#' in environmental prediction: A minimal-information framework \[Preprint\].
#' SSRN. \doi{10.2139/ssrn.7477848}.
#' [Companion implementation](https://github.com/alexanderbrenning/support-adjusted-validation/tree/a258d1ba1e13ff1823304466384e9001c1fda8a7).
#' @examples
#' # Published Zermatt BTS squared correlation and variance scenario
#' support_adjust_performance("r2_cor", 0.451, measurement_error_variance = 0.05,
#'   observation_variance = 4.19, support_difference = 0.762890520325107)
#'
#' # An external MSE with an independent estimate of measurement error
#' support_adjust_performance("mse", 2, measurement_error_variance = 0.3)
#' @export
support_adjust_performance <- function(metric, estimate, measurement_error_variance,
                                       observation_variance = NULL, assessment_variance = NULL,
                                       support_difference = NULL) {
  metrics <- c("correlation", "r2_cor", "r2_pred", "mse", "rmse")
  if (!is.character(metric) || length(metric) != 1L || !metric %in% metrics) {
    stop("Supply one supported metric: correlation, r2_cor, r2_pred, mse or rmse.")
  }
  support_scalar(estimate, "estimate", lower = switch(metric, correlation = -1,
    r2_pred = -Inf, 0), upper = if (metric %in% metrics[1:3]) 1 else Inf)
  support_scalar(measurement_error_variance, "measurement_error_variance")
  measurement_error_variance <- as.double(measurement_error_variance)
  for (name in c("observation_variance", "assessment_variance", "support_difference")) {
    value <- get(name, inherits = FALSE)
    if (!is.null(value)) {
      support_scalar(value, name)
    }
  }
  if (!is.null(assessment_variance) && !is.null(support_difference)) {
    stop("Supply assessment_variance or support_difference, not both.")
  }
  needs_variance <- metric %in% metrics[1:3]
  if (is.null(observation_variance) && (needs_variance || !is.null(assessment_variance))) {
    stop("Supply observation_variance for this adjustment.")
  }

  block <- !is.null(assessment_variance) || !is.null(support_difference)
  reference <- if (!is.null(observation_variance)) {
    observation_variance - measurement_error_variance
  }
  difference <- if (!is.null(assessment_variance)) reference - assessment_variance else {
    if (is.null(support_difference)) 0 else support_difference
  }
  target <- if (!is.null(assessment_variance)) assessment_variance else {
    if (!is.null(reference)) reference - difference
  }
  variance_ratio <- if (!is.null(observation_variance) && observation_variance > 0) {
    target / observation_variance
  } else NA_real_
  q <- if (!is.null(observation_variance) && observation_variance > 0) {
    measurement_error_variance / observation_variance
  } else NA_real_

  result <- support_metric_endpoint(metric, estimate, observation_variance, target,
    variance_ratio, measurement_error_variance, difference)
  c(list(metric = metric, raw = estimate, target = if (block) "assessment_support" else "latent_reference"),
    result, list(variance = list(observed = observation_variance,
      measurement_error = measurement_error_variance, latent_reference = reference,
      latent_assessment = target, support_difference = difference,
      reference_error_fraction = q, latent_to_observed_ratio = variance_ratio)))
}

# Validate an adjustment input against its physical or mathematical range
# before applying the variance formula.
support_scalar <- function(x, label, lower = 0, upper = Inf) {
  if (!performance_numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < lower || x > upper) {
    stop(label, " must be a finite numeric scalar in [", lower, ", ", upper, "].")
  }
}

# Adapted from tier1_measurement_error() and tier2_support_correction()
# by Brenning and Suesse, support-adjusted-validation (GPL-3.0-or-later).
support_metric_endpoint <- function(metric, estimate, observed, target, ratio, error, difference,
                                    mse = NULL) {
  # Return the candidate adjusted quantity and reason separately from the
  # estimate accepted as admissible.
  endpoint <- function(status, reason = NA_character_, candidate = NA_real_) {
    list(adjusted = if (status == "ok") candidate else NA_real_,
         candidate = candidate, status = status, reason = reason)
  }
  # The variance ordering and denominator are separate from metric feasibility.
  if (difference < 0 || (!is.null(target) && target < 0)) {
    return(endpoint("non_informative", "incompatible_support_variances"))
  }
  if (metric %in% c("correlation", "r2_cor", "r2_pred") &&
      (observed == 0 || target == 0)) {
    return(endpoint("undefined", "zero_variance_denominator"))
  }
  if (error == 0 && difference == 0) {
    return(endpoint("ok", candidate = estimate))
  }
  if (metric %in% c("correlation", "r2_cor")) {
    candidate <- if (metric == "correlation") estimate / sqrt(ratio) else estimate / ratio
    if (!is.finite(candidate)) {
      return(endpoint("numerical_failure", "non_finite_correlation_adjustment", candidate))
    }
    if (abs(candidate) > 1) {
      return(endpoint("non_informative", "correlation_outside_range", candidate))
    }
  } else {
    if (is.null(mse)) {
      mse <- switch(metric, mse = estimate, rmse = estimate^2, r2_pred = (1 - estimate) * observed)
    }
    adjusted_mse <- (mse - error) - difference
    if (!is.finite(adjusted_mse)) {
      return(endpoint("numerical_failure", "non_finite_squared_error", adjusted_mse))
    }
    if (adjusted_mse < 0) {
      return(c(endpoint("non_informative", "negative_corrected_mse",
                        if (metric == "mse") adjusted_mse else NA_real_),
               list(adjusted_mse = adjusted_mse)))
    }
    candidate <- switch(metric, mse = adjusted_mse, rmse = sqrt(adjusted_mse),
                        r2_pred = 1 - adjusted_mse / target)
    if (!is.finite(candidate)) {
      return(endpoint("numerical_failure", "non_finite_adjusted_metric", candidate))
    }
  }
  endpoint("ok", candidate = candidate)
}
