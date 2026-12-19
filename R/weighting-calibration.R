# Assessment weighting. Provide uniform and calibration weights using selected
# descriptor constraints and assessment mass. Keep outcomes out of the
# weighting calculation.

#' Reference weights for prediction tasks
#'
#' @param validation A [validation_design()] with compatible named attachments,
#'   an external keyed descriptor table as in [diagnose_shift()], or an existing
#'   marginal diagnostic result. With a diagnostic, omit deployment and reuse
#'   its descriptor selection, base masses and missingness policy.
#' @param deployment A [deployment_task()] or matching external input.
#' @param descriptors Optional attachment selection as in [diagnose_shift()].
#' @param base_mass Optional validation base mass vector named by task ID.
#' @param missing "error" rejects missing descriptors with positive mass.
#'   "complete" uses common complete cases and reports excluded mass.
#' @details Relative multipliers are one on eligible tasks and zero elsewhere.
#'   Final estimation mass is base mass times the relative multiplier.
#'   Multipliers have a base-mass-weighted mean of one among eligible tasks.
#'   Nonuniform base masses remain nonuniform. The deployment target retains
#'   its original masses and is normalized separately among eligible tasks.
#'   Each repeated task occurrence retains its own key.
#'
#'   Use successful results directly as named alternatives, for example
#'   `diagnose_shift(validation, deployment, weights = list(reference = result))`,
#'   with the same input settings. Weighting uses task descriptors and masses.
#'   The resulting masses are for performance estimation.
#' @return A `sperrorestweights` list with status, keyed validation weights
#'   (original base mass, multiplier, final mass, normalized probability and
#'   eligibility), keyed target masses and probabilities, normalization totals,
#'   retained-mass and weight summaries, settings, fit diagnostics and provenance.
#'   See [diagnose_shift()] for task and observation concentration measures.
#'   Unsuccessful results have unavailable multipliers and estimation masses.
#' @examples
#' external <- function(id, size, mass) {
#'   list(values = data.frame(task_id = id, size = size),
#'        columns = data.frame(column = "size", definition = "Training size",
#'                             unit = "count", missing = "NA"),
#'        definition = "Illustrative training sizes", mass = setNames(mass, id))
#' }
#' v <- external(c("v1", "v2"), c(10, 20), c(3, 1))
#' d <- external(c("d1", "d2"), c(10, 20), c(1, 1))
#' weight_uniform(v, d)$weights
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [diagnose_shift()], [weight_calibration()],
#'   [weight_density_ratio()], [regularize_weights()]
#' @export
weight_uniform <- function(validation, deployment = NULL, descriptors = NULL,
                           base_mass = NULL, missing = c("error", "complete")) {
  policy <- if (missing(missing)) NULL else match.arg(missing)
  input <- weight_intake(validation, deployment, descriptors, base_mass, policy)
  probabilities <- weight_probabilities(input)
  fit <- if (probabilities$representable) {
    calibration_fit_status("success", "Eligible base masses are unchanged.")
  } else {
    weight_mass_failure(probabilities)
  }
  new_task_weights(input, "uniform", list(), fit, as.double(input$validation_eligible))
}

#' Entropy calibration weights for prediction tasks
#'
#' @inheritParams weight_uniform
#' @param features Named character vector selecting descriptor columns and
#'   calibration feature types. Use "category" for nominal and ordinal
#'   descriptors, and "quantile" or "moment" for continuous descriptors.
#'   NULL uses all selected columns, with categories and quantile intervals.
#' @param n_intervals Requested number of target quantile intervals.
#' @param breaks Optional named list of strictly increasing finite interior
#'   cut points overriding the quantiles for individual columns.
#' @param tolerance Positive absolute tolerance for calibration equations.
#'   Indicator residuals use probability units. Moment residuals use the
#'   internal affine coordinates recorded in the results.
#' @param max_iterations Maximum number of full sweeps through the constraints.
#'   Zero checks the starting distribution after any required support reduction.
#' @param descriptor_selection Optional forward screening of calibration
#'   descriptors by quasibinomial domain classification. The default "none"
#'   uses all supplied features. "forward" adds terms by weighted deviance
#'   improvement. "aic" and "bic" use AIC-type and BIC-type penalties.
#' @param max_descriptors Maximum total number of descriptors, including
#'   mandatory terms. Required for "forward" and optional for "aic" or "bic".
#' @param required_descriptors Additional descriptor column names that must
#'   be retained when screening. Declare difficulty descriptors from custom
#'   attachments or external tables here. Built-in descriptors that depend on
#'   training membership or training size are mandatory automatically.
#' @details Minimizes relative entropy of the validation probability masses
#'   from the base probabilities, subject to matching deployment feature
#'   expectations. Brenning and Suesse (2026) adapt survey calibration
#'   (Deville and Särndal, 1992) to deployment-oriented assessment. The
#'   sperrorest solver uses iterative proportional fitting for indicator
#'   margins (Deming and Stephan, 1940; Fienberg, 1970) and one-dimensional exponential
#'   tilts for moments, as entropy projections (Csiszár, 1975). Exact
#'   calibration means convergence within tolerance.
#'   Exact categorical constraints can concentrate mass on rare levels or
#'   make the joint problem infeasible. Inspect the positive-mass level and
#'   observation counts in [diagnose_shift()]. Its optional support advisories
#'   apply to selected calibration features.
#'
#'   Categories use one indicator per level, including ordered levels.
#'   Quantiles are the smallest values for which the positive-mass target
#'   empirical CDF reaches the requested probabilities. Repeated boundaries
#'   and boundaries at the target maximum are removed. Intervals are open
#'   on the left and closed on the right, and outer intervals include all
#'   finite values beyond the interior cuts. Each interval uses its actual
#'   target mass. Moment coordinates subtract a target anchor, then divide
#'   by a common magnitude and a common span on positive-mass cases.
#'
#'   Zero target cells and individually forced boundary moments can assign
#'   exactly zero calibrated mass. No positive mass can be added to a
#'   zero-base-mass row. A failed support check or unconverged solver returns
#'   a status and diagnostics without usable weights. Marginal overlap alone
#'   cannot establish joint feasibility. Reported unsupported target mass
#'   counts eligible target probability in any unavailable indicator cell
#'   once per task. The result also reports original and retained target mass.
#'
#'   Screening starts with mandatory descriptors and adds whole terms,
#'   including all estimable contrasts of each categorical descriptor. If
#'   features is supplied, it defines the candidates and must include all
#'   mandatory descriptors. All candidate fits use the same positive-mass
#'   complete cases, predictor encoding and domain masses. Each domain's
#'   weights sum to one half. Neither predictions nor outcomes enter the fit.
#'   The AIC-type and BIC-type comparisons use the weighted binomial deviance
#'   plus respectively 2 * rank / n or log(n) * rank / n, where rank includes
#'   the intercept and n is the distinct number of eligible positive-mass
#'   validation observations. These are screening criteria for a balanced
#'   domain comparison, with no likelihood or independent-sample interpretation.
#'   Both require known validation observation IDs. Screening stops when no
#'   addition increases rank and improves the criterion by more than 1e-8.
#'   Failed fits are unavailable for comparison and recorded in the results.
#'   If the mandatory model fails, calibration proceeds with those terms only.
#'   If no terms remain, eligible base masses are used unchanged. Omitted
#'   descriptors still count for eligibility and can be checked for residual
#'   imbalance with the same diagnostic inputs. Domain discrimination does
#'   not measure a descriptor's relevance to prediction loss.
#' @return A `sperrorestweights` result as in [weight_uniform()], with a
#'   calibration feature map and a residual table showing target, base and
#'   achieved expectations, absolute and signed residuals, and solver-scale
#'   residuals. Residuals from a failed fit describe its last evaluated iterate
#'   when available. They do not form a weight solution. When screening is
#'   enabled, settings$descriptor_selection records the candidate, mandatory,
#'   selected and omitted columns and the criterion settings.
#'   details$descriptor_selection_fits records the candidate fit diagnostics.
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
#' calibrated$residuals
#' diagnose_shift(v, d, weights = list(calibrated = calibrated))$marginal
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Deville, J.-C. and Särndal, C.-E. (1992). Calibration estimators in
#' survey sampling. Journal of the American Statistical Association,
#' 87(418), 376–382. \doi{10.1080/01621459.1992.10475217}
#'
#' Deming, W. E. and Stephan, F. F. (1940). On a least squares adjustment of
#' a sampled frequency table when the expected marginal totals are known.
#' Annals of Mathematical Statistics, 11(4), 427–444.
#' \doi{10.1214/aoms/1177731829}
#'
#' Fienberg, S. E. (1970). An iterative procedure for estimation in
#' contingency tables. Annals of Mathematical Statistics, 41(3), 907–917.
#' \doi{10.1214/aoms/1177696968}
#'
#' Csiszár, I. (1975). I-divergence geometry of probability distributions
#' and minimization problems. Annals of Probability, 3(1), 146–158.
#' \doi{10.1214/aop/1176996454}
#' @seealso [weight_uniform()], [weight_density_ratio()],
#'   [regularize_weights()], [diagnose_shift()]
#' @export
weight_calibration <- function(validation, deployment = NULL, descriptors = NULL,
                               base_mass = NULL, missing = c("error", "complete"),
                               features = NULL, n_intervals = 5L, breaks = list(),
                               tolerance = 1e-8, max_iterations = 1000L,
                               descriptor_selection = c("none", "forward", "aic", "bic"),
                               max_descriptors = NULL, required_descriptors = character()) {
  # Validate a finite integer solver limit or iteration count against the
  # specified minimum.
  check_count <- function(x, minimum, name) {
    if (!is.numeric(x) || is.object(x) || !is.null(dim(x)) || length(x) != 1L ||
        !is.finite(x) || x < minimum || x > .Machine$integer.max || x != floor(x)) {
      stop(name, " must be a whole number >= ", minimum, ".")
    }
    as.integer(x)
  }
  n_intervals <- check_count(n_intervals, 1L, "n_intervals")
  max_iterations <- check_count(max_iterations, 0L, "max_iterations")
  if (!is.numeric(tolerance) || is.object(tolerance) || !is.null(dim(tolerance)) ||
      length(tolerance) != 1L || !is.finite(tolerance) || tolerance <= 0 || tolerance >= 1) {
    stop("tolerance must be a finite number between zero and one.")
  }
  policy <- if (missing(missing)) NULL else match.arg(missing)
  input <- weight_intake(validation, deployment, descriptors, base_mass, policy)
  settings <- calibration_settings(input, features, n_intervals, breaks)
  mode <- match.arg(descriptor_selection)
  probabilities <- weight_probabilities(input)
  screening_fits <- NULL
  if (mode == "none") {
    if (!is.null(max_descriptors) || length(required_descriptors)) {
      stop("Set descriptor_selection to use max_descriptors or required_descriptors.")
    }
  } else {
    selection <- calibration_selection_settings(input, names(settings$features), mode,
                                                max_descriptors, required_descriptors)
    if (probabilities$representable) {
      screened <- screen_calibration_descriptors(input, probabilities, selection)
      selection <- screened$settings
      screening_fits <- screened$fits
      settings$features <- settings$features[selection$selected]
      settings$breaks <- settings$breaks[intersect(names(settings$breaks), selection$selected)]
    }
    settings$descriptor_selection <- selection
  }
  settings$tolerance <- as.double(tolerance)
  settings$max_iterations <- max_iterations
  settings$solver <- if ("moment" %in% unlist(settings$features, use.names = FALSE)) {
    "coordinate_tilting"
  } else {
    "raking"
  }
  support_options <- categorical_support_options()
  if (!is.null(support_options)) {
    warn_categorical_support(categorical_task_support(input, names(settings$features)), support_options)
  }
  if (!probabilities$representable) {
    return(new_task_weights(input, "calibration", settings, weight_mass_failure(probabilities)))
  }

  features <- build_calibration_features(input, settings, probabilities)
  p <- probabilities$p
  solved <- solve_calibration(features, p, probabilities$t, tolerance, max_iterations)
  fit <- solved$fit
  fit$forced_zero_task_ids <- input$validation_tasks$task_id[solved$forced_zero]
  q <- solved$probability
  multiplier <- NULL
  if (identical(fit$status, "success")) {
    multiplier <- numeric(length(p))
    multiplier[p > 0] <- q[p > 0] / p[p > 0]
    if (any(multiplier == 0 & q > 0)) {
      fit$status <- "numerical_failure"
      fit$message <- "Relative calibration multipliers underflowed."
    } else {
      mass <- input$base_mass * multiplier
      if (all(is.finite(mass)) && is.finite(sum(mass)) && sum(mass) > 0) {
        q <- shift_probability(mass)
      }
    }
  }
  residuals <- calibration_residuals(features, input, p, q)
  if (identical(fit$status, "success")) {
    fit$max_residual <- max(abs(c(0, residuals$solver_residual)))
    if (fit$max_residual > tolerance) {
      fit$status <- "numerical_failure"
      fit$message <- "Returned masses exceed the calibration tolerance after normalization."
    }
  }
  feature_id <- design_fingerprint("calibration-features", descriptor_payload(features))
  details <- if (identical(fit$status, "success")) {
    list(calibration_basis = calibration_validation_basis(features, input))
  }
  if (!is.null(screening_fits)) {
    details$descriptor_selection_fits <- screening_fits
  }
  new_task_weights(input, "calibration", settings, fit, multiplier,
                   do.call(rbind, lapply(features, `[[`, "metadata")), residuals, feature_id,
                   details = details)
}

# Report insufficient eligible mass for either domain before trying to
# estimate calibration weights.
weight_mass_failure <- function(probabilities) {
  if (!probabilities$valid) {
    return(calibration_fit_status("undefined_mass",
      "Each domain needs positive eligible mass for a weight solution."))
  }
  calibration_fit_status("numerical_failure",
    "Positive eligible mass underflowed during normalization. The input mass ratio is too large.")
}
