# Assessment weighting. Recompute existing assessment weights under explicit
# shrinkage or truncation while retaining the original solution identity and
# provenance.

#' Regularize a fitted task-weight solution
#'
#' @param weights An intact, successful original [weight_uniform()],
#'   [weight_calibration()] or [weight_density_ratio()] result.
#' @param method Use "shrinkage" for a fixed base blend, "truncate" for
#'   upper truncation, or "ess" for minimum-Kish-ESS shrinkage.
#' @param lambda For shrinkage, the share of the eligible base probability
#'   distribution, between zero (parent) and one (base).
#' @param upper For truncation, one finite positive cutoff on the parent's
#'   relative alignment multipliers, before renormalization.
#' @param quantile Alternatively, a quantile in (0, 1] for choosing the
#'   cutoff. Uses the inverse empirical CDF weighted by eligible base masses.
#' @param min_ess For ESS-guided shrinkage, the minimum absolute Kish ESS.
#' @param ess_fraction Alternatively, the minimum as a fraction in (0, 1]
#'   of eligible base-mass Kish ESS.
#' @param diagnostic Optional intact marginal [diagnose_shift()] result for
#'   verifying the input. Supply it when regularizing a calibration result
#'   saved before the validation-side calibration basis was retained.
#' @details Shrinkage blends the normalized parent and base probabilities.
#'   It can change distributional alignment and can decrease Kish ESS with
#'   nonuniform base masses. ESS-guided shrinkage searches the quadratic
#'   concentration path for the smallest feasible blend. An unattainable
#'   minimum returns an unsuccessful result with the path maximum.
#'   The ESS criterion uses Kish's (1992) unequal-weighting concentration
#'   measure, without an adjustment for spatial dependence. The path search
#'   and cutoff options are post-estimation methods in sperrorest.
#'
#'   Truncation caps the parent's relative multipliers and renormalizes them
#'   to eligible base-mass-weighted mean one. The final normalized maximum
#'   can exceed the initial cutoff. The operation changes assessment masses
#'   and leaves the original classifier probabilities and ratios intact.
#'
#'   Regularization retains eligible task keys and zero-base-mass restrictions.
#'   Its calibration residuals describe the new probabilities. Achieving
#'   a regularization objective does not establish exact calibration.
#'   A named list of alternatives derived from the same original can be
#'   supplied to [diagnose_shift()]. Derive each alternative directly from
#'   an original solution.
#' @return A new `sperrorestweights` object with parent provenance, realized
#'   settings, updated weights and summaries, and calibration residuals if
#'   applicable. If successful, it can be reused in [diagnose_shift()].
#'   The ESS criterion remains task-level. For reported observation-level
#'   concentration, see [diagnose_shift()].
#' @examples
#' external <- function(id, cover, mass) {
#'   list(values = data.frame(task_id = id, cover = cover),
#'        columns = data.frame(column = "cover", definition = "Land cover",
#'                             unit = NA_character_, missing = "NA"),
#'        definition = "Illustrative land cover", mass = setNames(mass, id))
#' }
#' v <- external(c("v1", "v2"), c("forest", "grass"), c(3, 1))
#' d <- external(c("d1", "d2"), c("forest", "grass"), c(1, 1))
#' calibrated <- weight_calibration(v, d)
#' shrunk <- regularize_weights(calibrated, lambda = 0.25)
#' shrunk$residuals
#' diagnose_shift(v, d, weights = list(calibrated = calibrated, shrunk = shrunk))$marginal
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Kish, L. (1992). Weighting for unequal P_i. Journal of Official
#' Statistics, 8(2), 183–200. [Journal archive](https://www.scb.se/dokumentation/statistiska-metoder/JOS-archive/).
#' @seealso [weight_calibration()], [weight_density_ratio()],
#'   [diagnose_shift()], [plot_weights()]
#' @export
regularize_weights <- function(weights, method = c("shrinkage", "truncate", "ess"),
                               lambda = NULL, upper = NULL, quantile = NULL,
                               min_ess = NULL, ess_fraction = NULL, diagnostic = NULL) {
  reference <- if (!is.null(diagnostic)) {
    weight_intake(diagnostic, NULL, NULL, NULL, NULL)
  }
  input_id <- if (!is.null(reference)) weight_input_id(reference)
  input <- verify_weight_solution(weights, input_id, input = reference)
  if (!weights$method %in% c("uniform", "calibration", "density_ratio") ||
      !is.null(weights$provenance$parent_result_id)) {
    stop("Regularization requires an original weight solution.")
  }
  method <- match.arg(method)
  supplied <- list(lambda = lambda, upper = upper, quantile = quantile,
                   min_ess = min_ess, ess_fraction = ess_fraction)
  chosen <- switch(method, shrinkage = "lambda", truncate = c("upper", "quantile"),
                   ess = c("min_ess", "ess_fraction"))
  settings <- Filter(Negate(is.null), supplied)
  if (length(settings) != 1L || !names(settings) %in% chosen) {
    stop("Supply exactly one parameter for ", method, ": ", paste(chosen, collapse = " or "), ".")
  }

  p <- shift_probability(replace(input$base_mass, !input$validation_eligible, 0))
  parent <- weights$weights
  adjustment <- switch(method,
    shrinkage = {
      lambda <- weight_regularization_scalar(lambda, "lambda", 0, 1)
      list(status = "success", details = list(lambda = lambda),
           multiplier = regularized_blend(parent, p, lambda))
    },
    truncate = {
      if (is.null(upper)) {
        quantile <- weight_regularization_scalar(quantile, "quantile", 0, 1, open_lower = TRUE)
      } else {
        upper <- weight_regularization_scalar(upper, "upper", 0, open_lower = TRUE)
      }
      regularized_truncation(parent, p, upper, quantile)
    },
    ess = {
      minimum <- if (is.null(min_ess)) {
        weight_regularization_scalar(ess_fraction, "ess_fraction", 0, 1, open_lower = TRUE) *
          regularized_kish(p)
      } else {
        weight_regularization_scalar(min_ess, "min_ess", 1)
      }
      regularized_ess(parent, p, minimum)
    })
  basis <- if (identical(weights$method, "calibration")) {
    regularization_calibration_basis(weights, reference)
  }
  regularization_result(weights, input, method, lapply(settings, as.double), adjustment, basis)
}

# Recover or reconstruct the original calibration features so new masses can
# be assessed against the same targets.
regularization_calibration_basis <- function(parent, reference) {
  basis <- parent$details$calibration_basis
  if (is.null(basis) && !is.null(reference)) {
    features <- build_calibration_features(reference, parent$settings, weight_probabilities(reference))
    feature_id <- design_fingerprint("calibration-features", descriptor_payload(features))
    if (!identical(feature_id, parent$provenance$feature_id)) {
      stop("Calibration features do not match the saved parent.")
    }
    basis <- calibration_validation_basis(features, reference)
  }
  if (!identical(basis$version, 1L)) {
    stop("This calibration result requires a matching diagnostic to reconstruct its feature basis.")
  }
  basis
}

# Recalculate residual imbalance under regularization on the original feature
# and population definitions.
regularization_calibration_residuals <- function(residuals, basis, probability) {
  for (field in names(basis$columns)) {
    f <- basis$columns[[field]]
    rows <- which(residuals$column == field)
    if (residuals$feature[rows[1L]] == "moment") {
      unit <- residuals$magnitude[rows]
      span <- residuals$span[rows]
      keep <- probability > 0
      x <- f$x[keep]
      q <- probability[keep]
      coordinate <- shift_difference(x, residuals$anchor[rows], unit) / span
      error <- calibration_mean(coordinate, q) - f$goal
      attained <- shift_moments(x, q, unit)[["mean"]] * unit
      raw_error <- (error * span) * unit
    } else {
      attained <- calibration_bin_mass(f$x, probability, length(f$goal))
      error <- raw_error <- attained - f$goal
    }
    residuals$achieved[rows] <- attained
    residuals$residual[rows] <- raw_error
    residuals$absolute_residual[rows] <- abs(raw_error)
    residuals$solver_residual[rows] <- error
  }
  residuals
}

# Build the new weight result with an explicit reference to the parent
# solution and applied method.
regularization_result <- function(parent, input, method, settings, adjustment, basis) {
  provenance <- parent$provenance
  provenance$parent_result_id <- provenance$result_id
  settings <- c(list(method = method, version = 1L), settings)
  success <- identical(adjustment$status, "success")
  fit <- list(status = adjustment$status, message = if (success) "Regularization completed."
              else adjustment$message)
  result <- new_task_weights(input, "regularized", settings, fit, adjustment$multiplier,
                             features = parent$features, provenance = provenance)
  details <- adjustment$details
  success <- identical(result$status, "success")
  details$achieved_ess <- if (success) regularized_kish(result$weights$probability) else NA_real_
  details$final_max_multiplier <- if (success) max(result$weights$multiplier) else NA_real_
  if (success && method == "ess" &&
      !regularized_ess_met(details$achieved_ess, details$requested_minimum_ess)) {
    fit <- list(status = "numerical_failure",
                message = "Reconstructed masses do not meet the requested Kish ESS.")
    result <- new_task_weights(input, "regularized", settings, fit, features = parent$features,
                               provenance = provenance)
    success <- FALSE
    details$achieved_ess <- details$final_max_multiplier <- NA_real_
  }
  if (success && !is.null(basis)) {
    result$residuals <- regularization_calibration_residuals(parent$residuals, basis,
                                                             result$weights$probability)
    result$fit$max_calibration_residual <- max(abs(c(0, result$residuals$solver_residual)))
    result$fit$within_parent_calibration_tolerance <-
      result$fit$max_calibration_residual <= parent$settings$tolerance
  }
  result$details <- list(regularization = details,
    parent = list(method = parent$method, settings = parent$settings, fit = parent$fit,
                  residuals = parent$residuals))
  if (identical(parent$method, "density_ratio")) {
    result$details$parent_density_ratio <- parent$details
  }
  result$provenance$result_id <- weight_result_id(result)
  result
}
