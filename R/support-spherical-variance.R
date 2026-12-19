# Support adjustment. Calculate integrated covariance for declared reference
# and target supports under a spherical model.

#' Latent point and square-block variances under spherical covariance
#'
#' Calculate the two latent variances for a point reference and a continuous
#' square assessment block under a stationary isotropic spherical covariance.
#' These quantities can be used in [support_adjust_performance()].
#'
#' @param block_side Positive square side length in Euclidean distance units.
#' @param partial_sill Nonnegative structural variance in squared response units.
#' @param range Positive spherical cutoff range in the same units as `block_side`.
#' @param true_nugget Nonnegative point-scale microscale variance in squared
#'   response units. Measurement error is supplied separately to the assessment.
#' @param method Use numerical covariance integration (`"integrated"`), or
#'   the manuscript's equal-area disk and linear short-lag approximation
#'   (`"linear_disk"`) for sensitivity analysis.
#'
#' @details For lag \eqn{h} below the cutoff \eqn{a}, the structural
#'   correlation is \eqn{1 - 1.5(h/a) + 0.5(h/a)^3}. It is zero at and
#'   beyond the cutoff. The latent point variance is the structural sill plus
#'   true microscale variance. The microscale variance averages out of the
#'   ideal continuous block, so only structural covariance is integrated.
#'   Integrating over pair separations within a square gives its block
#'   variance. This is a marginal variance calculation, distinct from
#'   covariance between a fixed reference location and the block mean.
#'
#'   The default uses nested adaptive quadrature with relative tolerance
#'   of 1e-8. Lag coordinates are scaled and integration limits respect
#'   the compact covariance range. Numerical integration errors are
#'   reported by the quadrature routine. The linear approximation uses
#'   the structural semivariance at the equal-area disk radius
#'   `block_side / sqrt(pi)` with multiplier \eqn{128/(45\pi)}. Its
#'   approximation error depends on the covariance and the range relative
#'   to the block side. Use integration for general range-to-side ratios.
#' @return A list with latent reference and assessment variances, their
#'   difference, the method, and the declared covariance parameters.
#' @seealso [support_adjust_performance()]
#' @references
#' Brenning, A. and Suesse, T. (2026). Support-adjusted validation metrics
#' in environmental prediction: A minimal-information framework \[Preprint\].
#' SSRN. \doi{10.2139/ssrn.7477848}.
#' [Companion implementation](https://github.com/alexanderbrenning/support-adjusted-validation/tree/a258d1ba1e13ff1823304466384e9001c1fda8a7).
#' @examples
#' v <- spherical_support_variance(block_side = 100, partial_sill = 1,
#'   range = 300, true_nugget = 0.1)
#' support_adjust_performance("rmse", 1.2, measurement_error_variance = 0.1,
#'   observation_variance = v$reference_variance + 0.1,
#'   assessment_variance = v$assessment_variance)
#' @export
spherical_support_variance <- function(block_side, partial_sill, range, true_nugget = 0,
                                       method = c("integrated", "linear_disk")) {
  for (name in c("block_side", "partial_sill", "range", "true_nugget")) {
    support_scalar(get(name, inherits = FALSE), name)
  }
  if (block_side == 0 || range == 0) {
    stop("block_side and range must be positive.")
  }
  method <- match.arg(method)
  reference <- as.double(partial_sill) + true_nugget
  if (!is.finite(reference)) {
    stop("The latent reference variance is not finite.")
  }
  if (partial_sill == 0) {
    assessment <- 0
  } else if (method == "linear_disk") {
    # equal_area_disk_linear_terms() in the reference examples.
    radius_ratio <- (block_side / sqrt(pi)) / range
    assessment <- partial_sill * (1 - 128 / (45 * pi) * (1 - spherical_structural_correlation(radius_ratio)))
  } else {
    assessment <- partial_sill * square_spherical_correlation(block_side, range)
  }
  if (!is.finite(assessment) || assessment < 0 || assessment > partial_sill) {
    stop("The computed block variance falls outside the structural variance range.")
  }
  list(reference_variance = reference, assessment_variance = assessment,
       support_difference = reference - assessment, method = method,
       covariance = list(family = "spherical", block_side = block_side,
         partial_sill = partial_sill, range = range, true_nugget = true_nugget))
}

# Adapted from spherical_shape() in the reference core. Factoring the
# polynomial avoids cancellation as lag approaches the range from below.
spherical_structural_correlation <- function(lag_ratio) {
  z <- pmin(lag_ratio, 1)
  (1 - z)^2 * (1 + z / 2)
}

# Adapted from square_block_var() in check_support_integral_approximation.R
# by Brenning and Suesse, support-adjusted-validation (GPL-3.0-or-later).
square_spherical_correlation <- function(side, range) {
  # Two uniform points in a square have independent triangular lag densities.
  # Scale each lag by the smaller of one side and the covariance cutoff.
  extent <- min(side, range)
  fraction <- extent / side
  scale <- extent / range
  # Integrate the transverse part of the spherical covariance over the overlap
  # of the rectangular support and the compact-range region.
  inner <- function(x) {
    upper <- if (scale <= 1 / sqrt(2)) 1 else min(1, sqrt(1 / scale^2 - x^2))
    if (upper <= 0) {
      return(0)
    }
    stats::integrate(function(y) {
      spherical_structural_correlation(scale * sqrt(x^2 + y^2)) *
        (1 - fraction * x) * (1 - fraction * y)
    }, 0, upper, rel.tol = 1e-8, abs.tol = 1e-11)$value
  }
  average <- stats::integrate(Vectorize(inner), 0, 1, rel.tol = 1e-8, abs.tol = 1e-11)$value
  4 * (fraction^2 * average)
}
