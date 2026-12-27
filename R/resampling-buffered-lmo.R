# Spatial validation designs. Build fixed and target-buffered leave-many-out
# designs using explicit or replayable groups. Each group shares one training
# set.

#' Build a compact fixed-buffer leave-many-out design
#'
#' @inheritParams buffered_loo_design
#' @param groups A list of nonempty validation groups, given as integer row
#'   positions or character observation IDs. Character IDs require an explicit
#'   id column. Groups must partition the registry. List order, labels and
#'   within-group order are preserved. Omit to generate random groups.
#'   Repeated designs reuse supplied groups. Automatically generated groups
#'   use separate, replayable seeds per repetition.
#' @param group_size Maximum random group size. The final group can be smaller.
#'   Defaults to five, capped at the number of observations minus min_train,
#'   when neither groups nor n_groups is supplied.
#' @param n_groups Number of random groups. Their sizes differ by at most one.
#' @param group_seed Nonnegative integer seed for random group construction.
#' @param buffer_m A finite nonnegative radius in metres, either scalar or one
#'   per split in group order within a repetition. Reuse these radii across
#'   repetitions.
#' @details A split excludes its whole validation group and takes the union of
#'   buffer neighbourhoods. All tasks in that split use the same retained
#'   training sample, in registry order. At zero radius, observation-wise
#'   exclusion removes only group members. Location-wise exclusion also
#'   removes their coincident observations. Positive thresholds are inclusive.
#'   Random grouping uses only registry positions. Spatially structured groups
#'   may produce different exclusions and larger unbuffered prediction distances.
#'   Singleton groups generated without an explicit list use registry order.
#'   The group-by-reference workspace is limited to two million distance
#'   entries per split. Supply smaller groups if the limit is reached.
#' @return A compact schema-2 validation design with diagnostics in
#'   diagnostics$buffered_lmo and the attached rank-one descriptor buffered_lmo_nn.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = seq(0, 70, by = 10), y = 0)
#'   single <- buffered_lmo_design(d, c("x", "y"), crs = 3857, group_size = 1)
#'   paired <- buffered_lmo_design(d, c("x", "y"), crs = 3857, group_size = 2)
#'   c(single$diagnostics$buffered_lmo$n_fits, paired$diagnostics$buffered_lmo$n_fits)
#'   paired$diagnostics$buffered_lmo$splits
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
#' @seealso [buffered_loo_design()], [target_buffered_lmo_design()],
#'   [validation_design()]
#' @export
buffered_lmo_design <- function(data, coords = NULL, id = NULL, crs = NULL,
                                groups = NULL, group_size = NULL, n_groups = NULL,
                                group_seed = 2L, buffer_m = 0, min_train = 1L,
                                coincident = c("observation", "location"),
                                predictors = character(), repetition = 1L) {
  registry <- observation_registry(data, coords, id, crs)
  require_spatial_geometry(registry, "Buffered leave-many-out")
  check_task_predictors(predictors, registry, registry)
  n <- length(registry$obs_id)
  repetition <- buffer_repetition_count(repetition, n)
  min_train <- check_buffer_min_train(min_train, n)
  coincident <- match.arg(coincident)
  grouping <- lmo_repetition_groups(registry, groups, group_size, n_groups, group_seed,
                                   min_train, repetition)
  radii <- check_buffer_radii(buffer_m, length(grouping$groups[[1L]]))
  scans <- lapply(grouping$groups, function(group) {
    scan_buffered_lmo(registry, group, min_train, coincident, radii = radii)
  })
  planned <- combine_buffer_scans(scans)
  settings <- list(method = "fixed", min_train = min_train, coincident = coincident,
                   buffer_m = radii)
  if (repetition > 1L) {
    settings$repetition <- repetition
  }
  finish_buffered_lmo(registry, predictors, grouping, planned, settings, rep(1, n))
}

#' Build a compact target-informed buffered leave-many-out design
#'
#' @inheritParams buffered_lmo_design
#' @inheritParams target_buffered_loo_design
#' @param min_train Minimum retained training size, as an integer count or a
#'   fraction strictly between zero and one (default 0.70). A fraction is
#'   rounded up and capped at n - 1. Groups larger than the permitted test
#'   size are infeasible. A higher minimum retains more training information
#'   and can limit attainable distances. Use the generation diagnostics to
#'   inspect actual training sizes and distance mismatch.
#' @param repetition Positive integer count of complete target-buffered LMO
#'   repetitions. Each observation is held out once per repetition.
#' @param comparison_loo Compare with target-buffered LOO under the same
#'   strategy, scale, masses, coincidence rule and minimum training size.
#'   The comparison omits the appended ordinary LOO repetition. For
#'   `"quantile_closest"`, the two designs share their assigned distances.
#' @details Each group shares one training set. By default, evaluate changes
#'   to each feasible common radius by their effect on the pooled, mass-weighted
#'   Wasserstein distance across all groups and repetitions. The search starts
#'   unbuffered and can increase or decrease previously selected radii.
#'   Automatic coordinate search examines every guard when the largest
#'   active split fits in memory and one sweep fits the work limit. Otherwise,
#'   `matching_control` uses `strategy = "rank"` for evenly spaced guard ranks
#'   or `strategy = "hybrid"` for refinement using attainable group distances
#'   and deployment mass. Both use the complete deployment distribution.
#'   The objective uses the actual task masses. Inspect
#'   `diagnostics$buffered_lmo$optimization` for the selection reason, strategy
#'   and stopping status. Stationarity refers only to the guards examined.
#'   It cannot worsen mismatch on the selected scale beyond numerical precision,
#'   but is generally heuristic. Singleton groups use the same assignment as
#'   [target_buffered_loo_design()] when the populations are equivalent.
#'   See that help page for limits, scale, tie handling and the lower bound.
#'
#'   Use `matching = "quantile_closest"` to reproduce the legacy design that
#'   minimizes weighted absolute error to individually assigned distances within
#'   each group. That strategy requires equal base masses for repetitions.
#'   In the default strategy, `desired_m`, `target_quantile`, `feasibility`,
#'   and the legacy per-group `objective_m` and `objective_transformed` are
#'   unavailable. The pooled objective appears in `diagnostics$buffered_lmo$optimization`.
#'
#'   Group and assignment seeds are separate. Randomization restores the
#'   caller's saved RNG state. Group generation remains unchanged and is
#'   distinct from CAST's [kNNDM][knndm_design()] (Linnenbrink et al., 2024).
#'   Training contexts can repeat. Each split remains a separate fit.
#' @return A compact validation design as in [buffered_lmo_design()], with
#'   shared guard radii, attainable distances and optimization diagnostics.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = seq(0, 70, by = 10), y = 0)
#'   target <- data.frame(distance_m = c(10, 20), mass = c(1, 3))
#'   for (size in c(1, 2, 4)) {
#'     design <- target_buffered_lmo_design(d, target, c("x", "y"), crs = 3857,
#'       group_size = size, min_train = 4L, target_provenance = "Illustrative distribution")
#'     print(design$diagnostics$buffered_lmo$comparison)
#'     print(design$diagnostics$buffered_lmo$splits$n_train)
#'   }
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Vallender, S. S. (1974). Calculation of the Wasserstein distance between
#' probability distributions on the line. Theory of Probability and Its
#' Applications, 18(4), 784–786. \doi{10.1137/1118101}
#' @seealso [buffered_lmo_design()], [target_buffered_loo_design()],
#'   [knndm_design()]
#' @export
target_buffered_lmo_design <- function(data, target, coords = NULL, id = NULL, crs = NULL,
                                       groups = NULL, group_size = NULL, n_groups = NULL,
                                       group_seed = 2L, min_train = 0.70,
                                       coincident = c("observation", "location"),
                                       seed = 1L, base_mass = NULL,
                                       target_descriptor = NULL, target_provenance = NULL,
                                       allow_reorder = FALSE, comparison_buffer_m = NULL,
                                       comparison_loo = FALSE, predictors = character(),
                                       repetition = 1L,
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
  require_spatial_geometry(registry, "Buffered leave-many-out")
  check_task_predictors(predictors, registry, registry)
  n <- length(registry$obs_id)
  repetition <- buffer_repetition_count(repetition, n)
  min_train <- check_target_buffer_min_train(min_train, n)
  coincident <- match.arg(coincident)
  grouping <- lmo_repetition_groups(registry, groups, group_size, n_groups, group_seed,
                                   min_train, repetition)
  if (is.null(base_mass)) {
    base_mass <- rep(1, n)
  }
  base_mass <- check_buffer_masses(base_mass, n, "Validation base masses")
  if (!identical(allow_reorder, TRUE) && !identical(allow_reorder, FALSE)) {
    stop("allow_reorder must be TRUE or FALSE.")
  }
  if (!identical(comparison_loo, TRUE) && !identical(comparison_loo, FALSE)) {
    stop("comparison_loo must be TRUE or FALSE.")
  }
  if (!is.null(comparison_buffer_m)) {
    comparison_buffer_m <- check_buffer_radii(comparison_buffer_m, 1L)
  }
  distribution <- buffer_target_distribution(target, registry, target_descriptor,
                                             target_provenance, allow_reorder)
  settings <- list(method = "minimum_group_absolute_deviation", min_train = min_train,
    coincident = coincident, seed = as.integer(seed), comparison_buffer_m = comparison_buffer_m,
    comparison_loo = comparison_loo,
    assignment = "Mersenne-Twister shuffle, weighted midpoint quantile")
  settings$distance_transform <- distance_transform
  settings$distance_scale_m <- distance_scale_m
  if (matching == "distribution") {
    with_design_seed(seed, NULL)
    if (!is.finite(sum(base_mass) * as.double(repetition))) {
      stop("Repeated validation base masses must have a finite total.")
    }
    settings <- buffer_distribution_settings(settings, repetition, limits)
    plan <- plan_distribution_buffers(registry, grouping$groups, min_train, coincident,
      base_mass, distribution$rows, metric, comparison_buffer_m, limits = limits)
    if (comparison_loo) {
      loo <- plan_distribution_loo(registry, min_train, coincident, base_mass,
        repetition, distribution$rows, metric, comparison = NULL, include_unbuffered = FALSE, limits = limits)
      n <- length(base_mass)
      for (i in seq_along(plan$scans)) {
        rows <- (i - 1L) * n + unlist(grouping$groups[[i]], use.names = FALSE)
        plan$scans[[i]]$tasks$comparison_loo_m <- loo$tasks$realized_m[rows]
      }
    }
    planned <- combine_buffer_scans(plan$scans)
    planned$optimization <- plan$optimization
    return(finish_buffered_lmo(registry, predictors, grouping, planned, settings, base_mass, distribution))
  }
  if (repetition == 1L) {
    assignments <- list(buffered_loo_desired(distribution$rows, base_mass, seed))
  } else {
    settings$repetition <- repetition
    settings$assignment <- "Mersenne-Twister shuffle, pooled stratified midpoint quantiles (v1)"
    settings$assignment_seeds <- buffer_repetition_seeds(seed, repetition, 2L)
    assignments <- buffer_repeated_assignments(distribution$rows, base_mass, settings$assignment_seeds)
  }
  planned <- combine_buffer_scans(Map(function(group, assigned) {
    scan <- scan_buffered_lmo(registry, group, min_train, coincident,
      assigned = assigned, mass = base_mass, comparison = comparison_buffer_m, metric = metric)
    if (comparison_loo) {
      loo <- scan_buffered_loo(registry, min_train, coincident, desired = assigned$distance_m,
                               keep_partitions = FALSE, metric = metric)
      scan$tasks$comparison_loo_m <- loo$tasks$realized_m[unlist(group, use.names = FALSE)]
    }
    scan
  }, grouping$groups, assignments))
  finish_buffered_lmo(registry, predictors, grouping, planned, settings, base_mass, distribution)
}

# Reuse explicit groups or derive independent replayable groupings for each
# repetition; retain the seeds used for automatic grouping.
lmo_repetition_groups <- function(registry, groups, group_size, n_groups, seed,
                                  min_train, repetition) {
  if (!is.null(groups) || repetition == 1L) {
    grouping <- lmo_validation_groups(registry, groups, group_size, n_groups, seed, min_train)
    return(list(groups = rep(list(grouping$groups), repetition), settings = grouping$settings))
  }
  seeds <- buffer_repetition_seeds(seed, repetition, 1L)
  grouping <- lapply(seeds, function(seed) {
    lmo_validation_groups(registry, NULL, group_size, n_groups, seed, min_train)
  })
  settings <- grouping[[1L]]$settings
  settings$seed <- as.integer(seed)
  settings$repetition_seeds <- seeds
  list(groups = lapply(grouping, `[[`, "groups"), settings = settings)
}

# Form a complete partition of registry positions into held-out groups and
# check that each complement can meet the training-size floor.
lmo_validation_groups <- function(registry, groups, group_size, n_groups, seed, min_train) {
  n <- length(registry$obs_id)
  if (sum(!vapply(list(groups, group_size, n_groups), is.null, logical(1))) > 1L) {
    stop("Supply only one of groups, group_size and n_groups.")
  }
  if (!is.null(groups)) {
    if (!is.list(groups) || is.data.frame(groups) || !length(groups)) {
      stop("groups must be a nonempty list of validation groups.")
    }
    groups <- lapply(groups, function(group) {
      if (is.character(group)) {
        if (!is.null(registry$id_scope)) {
          stop("Character groups require supplied observation IDs.")
        }
        group <- match(group, registry$obs_id)
      }
      if (!length(group)) {
        stop("Validation groups cannot be empty.")
      }
      check_positions(group, n)
      unname(as.integer(group))
    })
    settings <- list(method = "explicit")
  } else {
    if (is.null(n_groups) && is.null(group_size)) {
      group_size <- min(5L, n - min_train)
    }
    count <- if (is.null(n_groups)) group_size else n_groups
    if (!is.numeric(count) || is.object(count) || !is.null(dim(count)) ||
        length(count) != 1L || !is.finite(count) || count != floor(count) ||
        count < 1L || (!is.null(n_groups) && count > n)) {
      stop("group_size and n_groups require positive integers, with n_groups at most n.")
    }
    if (is.null(n_groups)) {
      group_size <- min(group_size, n)
      labels <- rep(seq_len(ceiling(n / group_size)), each = group_size, length.out = n)
    } else {
      sizes <- rep(n %/% n_groups, n_groups)
      sizes[seq_len(n %% n_groups)] <- sizes[seq_len(n %% n_groups)] + 1L
      labels <- rep(seq_len(n_groups), sizes)
    }
    shuffled <- buffer_permutation(n, seed)
    if (length(unique(labels)) == n) {
      shuffled <- seq_len(n)
    }
    groups <- split(shuffled, labels)
    settings <- list(method = "random", seed = as.integer(seed),
                     group_size = group_size, n_groups = n_groups)
  }
  if (!identical(sort(unlist(groups, use.names = FALSE)), seq_len(n))) {
    stop("Validation groups must contain every observation exactly once.")
  }
  if (is.null(names(groups))) {
    names(groups) <- as.character(seq_along(groups))
  }
  if (anyNA(names(groups)) || any(!nzchar(names(groups))) || anyDuplicated(names(groups))) {
    stop("Validation group labels must be unique and nonempty.")
  }
  list(groups = groups, settings = settings)
}
