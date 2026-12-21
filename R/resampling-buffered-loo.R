# Spatial validation designs. Build fixed and target-buffered leave-one-out
# designs with distance constraints and stable held-out identities.

#' Build a compact fixed-buffer leave-one-out design
#'
#' @inheritParams validation_design
#' @param crs Known CRS of the data-frame coordinates, accepted by sf. Omit
#'   for native spatial objects with a known CRS.
#' @param buffer_m A finite nonnegative radius in metres, either scalar or
#'   one value per input observation in registry order.
#' @param min_train Minimum number of retained training observations.
#' @param coincident At radius zero, "observation" removes only the held-out
#'   observation. "location" also removes all other observations at computed
#'   distance zero. Positive buffers remove every observation at or inside
#'   the radius under either policy.
#' @details Use a known CRS. Projected grid distances are converted to metres.
#'   Geographic distances are spherical great-circle distances. The observed
#'   point itself is always held out. Impossible training sizes are errors.
#'   The constructor consumes the registry directly, so it avoids creating
#'   explicit membership lists before building the compact design.
#' @return A validation design using compact schema-2 membership with
#'   generation diagnostics in diagnostics$buffered_loo. The existing
#'   nearest-neighbour descriptor is attached as buffered_loo_nn.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = c(0, 5, 15, 30), y = 0)
#'   a <- buffered_loo_design(d, coords = c("x", "y"), crs = 3857, buffer_m = 5)
#'   a$diagnostics$buffered_loo$tasks
#' }
#' @references
#' Brenning, A. (2012). Spatial cross-validation and bootstrap for the
#' assessment of prediction rules in remote sensing: The R package sperrorest.
#' 2012 IEEE International Geoscience and Remote Sensing Symposium, 5372–5375.
#' \doi{10.1109/IGARSS.2012.6352393}
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [validation_design()], [target_buffered_loo_design()],
#'   [buffered_lmo_design()]
#' @param repetition Positive integer count of complete repetitions, not a
#'   vector of repetition identifiers. Each observation is held out once per
#'   repetition. The default `1L` preserves the original design.
#' @details Fixed-radius and unbuffered LOO repeat the same training
#'   contexts under fixed settings. This can be useful for examining
#'   stochastic learners. Repetition adds task occurrences and fits, while
#'   the number of distinct field observations stays fixed.
#' @export
buffered_loo_design <- function(data, coords = NULL, id = NULL, crs = NULL,
                                buffer_m = 0, min_train = 1L,
                                coincident = c("observation", "location"),
                                predictors = character(), repetition = 1L) {
  registry <- observation_registry(data, coords, id, crs)
  require_spatial_geometry(registry, "Buffered leave-one-out")
  check_task_predictors(predictors, registry, registry)
  n <- length(registry$obs_id)
  repetition <- buffer_repetition_count(repetition, n)
  min_train <- check_buffer_min_train(min_train, n)
  coincident <- match.arg(coincident)
  radii <- check_buffer_radii(buffer_m, n)
  planned <- scan_buffered_loo(registry, min_train, coincident, radii = radii)
  settings <- list(method = "fixed", min_train = min_train, coincident = coincident,
                   buffer_m = radii)
  if (repetition > 1L) {
    planned <- combine_buffer_scans(rep(list(planned), repetition))
    settings$repetition <- repetition
  }
  finish_buffered_loo(registry, predictors, planned, settings, rep(1, n))
}

#' Build a compact target-informed buffered leave-one-out design
#'
#' @inheritParams buffered_loo_design
#' @param min_train Minimum retained training size. Supply an integer count,
#'   or a fraction strictly between zero and one (default 0.80). A fraction
#'   is rounded up and capped at the ordinary LOO capacity of n - 1.
#' @param repetition Positive integer count of target-buffered repetitions.
#' @param include_unbuffered Append one complete ordinary zero-buffer LOO
#'   repetition (default TRUE). Only the test observation is excluded in
#'   that repetition, even if other observations share its coordinates.
#' @param target A deployment task with a compatible reference registry, or a
#'   data frame of externally supplied distance_m and mass. External distances
#'   must describe first-neighbour distances in metres under a comparable convention.
#' @param seed Nonnegative integer seed for the assignment order. The
#'   caller's RNG state is restored after assignment.
#' @param base_mass Optional finite nonnegative validation mass per observation,
#'   in registry order, with positive finite total. Defaults to equal masses.
#' @param target_descriptor Name of an attached first-neighbour descriptor on
#'   a deployment target. By default uses the first compatible attachment or
#'   computes the built-in descriptor. Distances use the specified deployment
#'   training contexts without identity exclusion.
#' @param target_provenance A non-NULL declaration for an external target
#'   distribution, with its source and reference conventions.
#' @param allow_reorder Permit a verified deployment reference registry
#'   reordering using supplied stable observation IDs.
#' @param comparison_buffer_m Optional fixed radius in metres for comparison.
#'   The comparison is marked unavailable if any split violates min_train.
#' @param distance_transform Objective scale. The default `"identity"`
#'   compares absolute differences in metres. `"log1p"` compares
#'   `log1p(d / distance_scale_m)` for a physical distance `d` in metres.
#' @param distance_scale_m Positive finite scalar in metres setting the
#'   transition between nearly linear and logarithmic matching.
#' @details Shuffle validation observations reproducibly and assign each a
#'   weighted deployment quantile at the midpoint of its base-mass interval.
#'   A zero-mass observation uses the interval boundary and still has a fold.
#'   Select the closest attainable first-neighbour distance. Equal differences
#'   favour the smaller distance and retain more training observations. Whole
#'   distance ties are retained or excluded together. Positive-mass undefined
#'   target distances are errors. Zero-mass rows are retained for inspection.
#'
#'   At zero lag, observation-wise design permits retaining other colocated
#'   observations. Target-informed selection can also exclude that zero
#'   group by an inclusive threshold. The output shows whether each threshold
#'   is inclusive. It reports exact, out-of-range and between-step assignments
#'   and the weighted Wasserstein mismatch in metres before and after generation.
#'
#'   A log objective emphasizes shorter distances relative to longer ones,
#'   which can be useful when distances span orders of magnitude. It changes
#'   the scoring of feasible candidates. Candidate geometry, assigned target
#'   distances and guard radii remain in metres. The comparison table retains
#'   `wasserstein_m` and also reports `wasserstein_transformed` on the selected
#'   scale with `transformed_unit` equal to `"1"` for dimensionless log
#'   mismatch and `"m"` for identity. These are distributional comparisons.
#'   They differ from the objective used to choose each split. The new
#'   settings enter generation provenance, so generation fingerprints can
#'   differ from version 4.0.0 even for identical splits.
#'   This quantile-to-attainable-distance assignment is a sperrorest design.
#'   CAST's [NNDM][nndm_design()] uses the algorithm of Milà et al. (2022).
#'   Alignment is approximate and can be worse than ordinary LOO. Weights here
#'   describe target and validation distributions for generation.
#'
#'   For repeated generation, equal observation base masses are required.
#'   Each repetition visits one subinterval of every coarse target-quantile
#'   stratum. Together the repetitions visit equally spaced midpoint quantiles,
#'   with a separate seeded observation shuffle per repetition. The assigned
#'   target distance, guard radius and realized nearest-training distance
#'   can differ. The realized contexts can repeat, and cost increases with
#'   the number of repetitions.
#'
#'   With n observations and r target-buffered repetitions the design has
#'   n * (r + 1) tasks and model fits per learner by default, or n * r with
#'   include_unbuffered = FALSE. Each observation's base mass is used in each
#'   repetition. Ordinary tasks have zero assigned radius and no assigned
#'   target quantile or distance. They add short-distance training contexts,
#'   which can improve support for weighting even if the unweighted distance
#'   distribution moves away from deployment. A higher training-size floor
#'   preserves more training information and can limit attainable distances.
#'   With small samples or coincident observations, check the realized split
#'   sizes and distance comparisons in the generation diagnostics.
#' @return A compact validation design as in [buffered_loo_design()], with
#'   target distribution, assignment, feasibility and mismatch diagnostics.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = c(0, 5, 15, 30), y = 0)
#'   p <- deployment_task(d, data.frame(x = c(28, 45), y = 0),
#'     coords = c("x", "y"), crs = 3857, mass = c(1, 2))
#'   a <- target_buffered_loo_design(d, p, coords = c("x", "y"), crs = 3857,
#'     distance_transform = "log1p", distance_scale_m = 1000)
#'   a$diagnostics$buffered_loo$comparison
#'
#'   # Matching chooses splits. Log-spaced calibration breaks define bins
#'   # for assessment weights after the splits have been chosen.
#'   p <- attach_task_descriptors(p, "distance",
#'     characterize_tasks(p, descriptor_neighbours))
#'   shift <- diagnose_shift(a, p, descriptors = c(buffered_loo_nn = "distance"))
#'   weights <- weight_calibration(shift,
#'     breaks = list(nn_1_m = exp(seq(log(5), log(12), length.out = 3))))
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Vallender, S. S. (1974). Calculation of the Wasserstein distance between
#' probability distributions on the line. Theory of Probability and Its
#' Applications, 18(4), 784–786. \doi{10.1137/1118101}
#' @seealso [buffered_loo_design()], [target_buffered_lmo_design()],
#'   [nndm_design()]
#' @export
target_buffered_loo_design <- function(data, target, coords = NULL, id = NULL,
                                       crs = NULL, min_train = 0.80,
                                       coincident = c("observation", "location"),
                                       seed = 1L, base_mass = NULL,
                                       target_descriptor = NULL, target_provenance = NULL,
                                       allow_reorder = FALSE, comparison_buffer_m = NULL,
                                       predictors = character(), repetition = 1L,
                                       include_unbuffered = TRUE,
                                       distance_transform = c("identity", "log1p"),
                                       distance_scale_m = 1000) {
  distance_transform <- match.arg(distance_transform)
  distance_scale_m <- buffer_distance_scale(distance_scale_m)
  metric <- buffer_distance_metric(distance_transform, distance_scale_m)
  registry <- observation_registry(data, coords, id, crs)
  require_spatial_geometry(registry, "Buffered leave-one-out")
  check_task_predictors(predictors, registry, registry)
  n <- length(registry$obs_id)
  repetition <- buffer_repetition_count(repetition, n)
  min_train <- check_target_buffer_min_train(min_train, n)
  if (!identical(include_unbuffered, TRUE) && !identical(include_unbuffered, FALSE)) {
    stop("include_unbuffered must be TRUE or FALSE.")
  }
  if (include_unbuffered) {
    buffer_repetition_count(as.double(repetition) + 1, n)
  }
  coincident <- match.arg(coincident)
  if (is.null(base_mass)) {
    base_mass <- rep(1, n)
  }
  base_mass <- check_buffer_masses(base_mass, n, "Validation base masses")
  if (!identical(allow_reorder, TRUE) && !identical(allow_reorder, FALSE)) {
    stop("allow_reorder must be TRUE or FALSE.")
  }
  comparison <- NULL
  if (!is.null(comparison_buffer_m)) {
    comparison <- check_buffer_radii(comparison_buffer_m, 1L)
  }
  distribution <- buffer_target_distribution(target, registry, target_descriptor,
                                             target_provenance, allow_reorder)
  if (include_unbuffered && !is.finite(sum(base_mass) * (as.double(repetition) + 1))) {
    stop("Repeated validation base masses must have a finite total.")
  }
  settings <- list(method = "quantile_closest", min_train = min_train, coincident = coincident,
                   seed = as.integer(seed), comparison_buffer_m = comparison,
                   assignment = "Mersenne-Twister shuffle, weighted midpoint quantile")
  settings$distance_transform <- distance_transform
  settings$distance_scale_m <- distance_scale_m
  if (repetition == 1L) {
    assignments <- list(buffered_loo_desired(distribution$rows, base_mass, seed))
  } else {
    settings$repetition <- repetition
    settings$assignment <- "Mersenne-Twister shuffle, pooled stratified midpoint quantiles (v1)"
    settings$assignment_seeds <- buffer_repetition_seeds(seed, repetition, 2L)
    assignments <- buffer_repeated_assignments(distribution$rows, base_mass, settings$assignment_seeds)
  }
  scans <- lapply(assignments, function(assigned) {
    # Use the same assignment and attainable-distance search in every
    # target-buffered repetition, regardless of the added ordinary folds.
    scan <- scan_buffered_loo(registry, min_train, coincident, desired = assigned$distance_m,
                              comparison = comparison, metric = metric)
    scan$tasks$target_quantile <- assigned$quantile
    scan
  })
  if (include_unbuffered) {
    settings$repetition <- repetition + 1L
    settings$target_buffered_repetitions <- repetition
    settings$include_unbuffered <- TRUE
    settings$unbuffered_repetition <- settings$repetition
    scans <- append_unbuffered_loo(scans, registry, min_train)
  }
  finish_buffered_loo(registry, predictors, combine_buffer_scans(scans),
                      settings, base_mass, distribution)
}

# Require a whole-number lower bound on retained training size that still
# leaves room for at least one held-out observation.
check_buffer_min_train <- function(value, n) {
  if (!(is.double(value) || is.integer(value)) || is.object(value) || !is.null(dim(value)) ||
      length(value) != 1L || !is.finite(value) || value != floor(value) ||
      value < 1L || value >= n) {
    stop("min_train must be a positive integer smaller than the number of observations.")
  }
  as.integer(value)
}

# Resolve target-design fractions while preserving the explicit integer rule.
# Even a very small sample must leave room for one held-out observation.
check_target_buffer_min_train <- function(value, n) {
  if ((is.double(value) || is.integer(value)) && !is.object(value) && is.null(dim(value)) &&
      length(value) == 1L && is.finite(value) && value > 0 && value < 1) {
    count <- n * value
    # Avoid rounding exact decimal products up again because of one ULP.
    rounded <- ceiling(count - 2 * .Machine$double.eps * max(1, count))
    value <- min(n - 1L, max(1L, rounded))
  }
  check_buffer_min_train(value, n)
}

# Accept one nonnegative finite radius in metres for all splits, or a vector
# aligned with the supplied split count.
check_buffer_radii <- function(value, n) {
  if (!(is.double(value) || is.integer(value)) || is.object(value) || !is.null(dim(value)) ||
      !length(value) %in% c(1L, n) || any(!is.finite(value) | value < 0)) {
    stop("Supply finite nonnegative buffer radii in metres, scalar or one per observation.")
  }
  rep_len(as.double(value), n)
}
