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
#' @param matching Distance matching strategy. The default `"distribution"`
#'   minimizes pooled empirical Wasserstein-1 discrepancy. Use
#'   `"quantile_closest"` to reproduce the previous seeded selection.
#' @param matching_control Named distribution-matching settings. See Details.
#'   The default is an empty list.
#' @details Independent target-quantile assignments can inflate realized
#'   distances because buffering can only increase the nearest-training
#'   distance. Distribution matching instead chooses attainable distances
#'   jointly across repetitions, including any fixed ordinary LOO tasks.
#'   It matches the marginal distance distribution. Environmental and other
#'   task differences can still warrant target-oriented weighting.
#'
#'   With equally weighted positive-mass tasks and within the assignment limit,
#'   the assignment is globally optimal on the selected scale, up to numerical
#'   precision. Each candidate distance is scored by its integrated absolute
#'   difference from the weighted empirical deployment quantile function over
#'   one equal-probability rank interval. A compiled linear assignment solver
#'   assigns all rank intervals jointly. At a candidate-level cost tie, the
#'   larger training set wins. Total training size is not optimized across
#'   equivalent assignments.
#'
#'   For unequal positive masses or larger assignment problems, coordinate
#'   descent starts at the unbuffered design and changes one split at a time
#'   to improve the pooled objective. It can revisit and shrink guards.
#'   Ties favour a larger training set without worsening the objective.
#'   Zero-mass singleton tasks stay unbuffered.
#'
#'   With `matching_control`, choose `candidate_mode = "auto"` (default),
#'   `"exhaustive"` or `"budgeted"`. Equal-mass singleton assignment
#'   retains dense costs for up to `assignment_rows` positive tasks
#'   (default and maximum 2,000, zero forces coordinate search). Otherwise,
#'   automatic mode scores every guard at each active split if the largest
#'   split table fits `candidate_entries` and one full sweep fits
#'   `coordinate_work`. Only one split needs workspace at a time.
#'   If either limit binds, automatic mode shortens candidate lists to fit.
#'   Budgeted mode requests coordinate search with at most `candidate_budget`
#'   vectors per visit (default 128, minimum three). Both endpoints and the
#'   incumbent are retained. The default `strategy = "rank"` spaces guards by
#'   feasible rank. Use `strategy = "hybrid"` to also consider transformed
#'   distances, deployment quantiles, gaps and local refinement. The extra
#'   geometry work can cost more than scoring all guards.
#'   All strategies score against the entire supplied deployment population.
#'
#'   `candidate_entries` limits the active split's candidate table (default
#'   ten million task distances). Geometry, assignment matrices and output
#'   memberships have separate memory costs. Increase the limit or reduce
#'   the split size or budget if a single split needs more space.
#'   `coordinate_work` (default 200 million) counts guard vectors scored
#'   across visits. The planner reserves whole sweeps and requires enough
#'   work for one pass. Search stops after `sweeps` passes (default eight),
#'   when the remaining work cannot cover another pass, or when stationary.
#'   A stationary shortlist can miss improvements outside it. Even exhaustive
#'   coordinate search can stop at a local optimum.
#'
#'   Inspect `diagnostics$buffered_loo$optimization` for `search`,
#'   `selection_reason` (assignment eligibility, explicit mode, a binding
#'   limit or room for a full sweep), `strategy` (none if all guards scored),
#'   `status` (optimal assignment, coordinate or shortlist stationarity,
#'   work limit or sweep limit),
#'   `subsampled`, `potential_candidates` (one pass including fixed tasks),
#'   `evaluated_candidates` (scored vectors across visits), `completed_sweeps`
#'   and `global_optimum`. Only linear assignment certifies a global optimum.

#'
#'   A log objective emphasizes shorter distances relative to longer ones
#'   when distances span orders of magnitude. Radii, realized distances and
#'   feasibility constraints still use metres. The comparison table gives
#'   `wasserstein_m` and `wasserstein_transformed`, with `transformed_unit`
#'   equal to `"1"` for dimensionless log mismatch or `"m"` for identity.
#'   The optimization record gives the baseline, final objective and a
#'   mismatch lower bound on both scales. This bound integrates the excess
#'   of the deployment CDF over the unbuffered CDF. It can be unattainable
#'   because training-size floors and discrete guard radii further constrain
#'   the design. The additional `envelope_m` and `envelope_transformed` bounds
#'   also integrate the excess of the maximum-distance validation CDF over
#'   the deployment CDF. The gap above either bound need not measure
#'   optimization error.
#'
#'   Explicit `"quantile_closest"` uses seeded, shuffled weighted midpoint
#'   quantiles and selects each closest attainable distance independently.
#'   This legacy method requires equal base masses for repetitions and can
#'   worsen mismatch. Individual assigned-distance and feasibility fields are
#'   unavailable under distribution matching. The assignment seed has no
#'   effect on the new strategy. Settings enter generation provenance.
#'
#'   With n observations and r target-buffered repetitions the design has
#'   n * (r + 1) tasks and fits per learner by default, or n * r with
#'   `include_unbuffered = FALSE`. Each observation's base mass is reused in
#'   every repetition. An inclusive zero guard can exclude coincident sites
#'   from a buffered split. The appended ordinary repetition always retains
#'   other coincident observations. Higher minimum training sizes preserve
#'   training information and can limit attainable distances.
#' @return A compact validation design as in [buffered_loo_design()], with
#'   target distribution, attainable distances and optimization diagnostics.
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
                                       distance_scale_m = 1000,
                                       matching = c("distribution", "quantile_closest"),
                                       matching_control = list()) {
  limits <- buffer_matching_limits(matching_control)
  matching <- match.arg(matching)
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
  if (!is.finite(sum(base_mass) * (as.double(repetition) + include_unbuffered))) {
    stop("Repeated validation base masses must have a finite total.")
  }
  settings <- list(method = "quantile_closest", min_train = min_train, coincident = coincident,
                   seed = as.integer(seed), comparison_buffer_m = comparison,
                   assignment = "Mersenne-Twister shuffle, weighted midpoint quantile")
  settings$distance_transform <- distance_transform
  settings$distance_scale_m <- distance_scale_m
  if (matching == "distribution") {
    with_design_seed(seed, NULL)
    settings <- buffer_distribution_settings(settings, repetition, limits)
    if (include_unbuffered) {
      settings$repetition <- repetition + 1L
      settings$target_buffered_repetitions <- repetition
      settings$include_unbuffered <- TRUE
      settings$unbuffered_repetition <- settings$repetition
    }
    planned <- plan_distribution_loo(registry, min_train, coincident, base_mass, repetition,
      distribution$rows, metric, comparison, include_unbuffered, limits)
    return(finish_buffered_loo(registry, predictors, planned, settings, base_mass, distribution))
  }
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
