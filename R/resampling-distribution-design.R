# Generate feasible guard candidates, optimize them jointly and construct only
# the selected compact memberships. Singleton groups cover the target-buffered
# LOO case, including the fixed ordinary LOO tasks when requested.

# Record the algorithm and deterministic limits. The legacy assignment seed
# is validated separately and has no influence on distribution matching.
buffer_distribution_settings <- function(settings, repetition) {
  settings$matching <- "distribution"
  settings$method <- "minimum_pooled_wasserstein"
  settings$optimizer_version <- "pooled-wasserstein-v1"
  settings$optimization_limits <- buffer_matching_limits()
  settings$seed <- settings$assignment <- NULL
  if (repetition > 1L) {
    settings$repetition <- repetition
  }
  settings
}

# Reconstruct one repetition from the selected thresholds. A selected
# inclusive zero guard can remove coincident sites under the observation
# policy, unlike a fixed ordinary LOO split.
buffer_realize_distribution <- function(registry, groups, min_train, coincident,
                                         comparison, candidates, selected) {
  radii <- vapply(seq_along(groups), function(i) candidates[[i]]$radius[selected[i]], numeric(1))
  scan <- scan_buffered_lmo(registry, groups, min_train, coincident, radii,
    comparison = comparison, inclusive_zero = selected > 1L)
  realized <- unlist(Map(function(a, j) a$distance[, j], candidates, selected), use.names = FALSE)
  if (!identical(unname(scan$tasks$realized_m), realized)) {
    stop("Reconstructed target-buffered membership does not attain the selected distances.")
  }
  scan$tasks$unbuffered_m <- unlist(lapply(candidates, function(a) a$distance[, 1L]))
  scan$tasks$minimum_attainable_m <- scan$tasks$unbuffered_m
  scan$tasks$maximum_attainable_m <- unlist(lapply(candidates, function(a) {
    a$distance[, ncol(a$distance)]
  }))
  scan$tasks$desired_m <- scan$tasks$target_quantile <- NA_real_
  scan$tasks$desired_attainable <- NA
  scan$tasks$feasibility <- NA_character_
  scan$splits$candidate_count <- vapply(candidates, function(a) length(a$radius), integer(1))
  scan$splits$objective_m <- scan$splits$objective_transformed <- NA_real_
  scan
}

# Optimize across all requested repetitions in one population. Fixed tasks
# have a single candidate determined by the ordinary observation policy.
plan_distribution_buffers <- function(registry, groups, min_train, coincident, mass,
                                       target, metric, comparison = NULL, ordinary = NULL) {
  limits <- buffer_matching_limits()
  sizes <- lengths(unlist(groups, recursive = FALSE))
  n <- length(registry$obs_id)
  if (sum(as.double(sizes) * (n - sizes - min_train + 1)) + length(ordinary$tasks$realized_m) > limits$candidate_entries) {
    stop("Distribution matching exceeds the ten-million-entry candidate workspace. ",
         "Use fewer repetitions or a higher min_train, or explicitly select quantile_closest.")
  }
  start <- proc.time()[["elapsed"]]
  spec <- spatial_distance_spec(registry$crs, registry$crs)
  context <- distance_context(registry, registry, spec)

  # Enumerate feasible guard thresholds without retaining any training sets.
  enumerate <- function(folds) {
    lapply(seq_along(folds), function(i) {
      scan_lmo_split(context, registry, folds[[i]], names(folds)[i], min_train,
                     coincident, candidates_only = TRUE)
    })
  }
  candidates <- lapply(groups, enumerate)
  distance <- lapply(unlist(candidates, recursive = FALSE), `[[`, "distance")
  masses <- lapply(unlist(groups, recursive = FALSE), function(test) mass[test])
  # Within each repetition, visit groups by their smallest stable observation
  # ID so equivalent orderings of supplied groups do not drive the optimizer.
  id_rank <- order(order(registry$obs_id, method = "radix"))
  split_order <- unlist(lapply(groups, function(g) {
    order(vapply(g, function(test) min(id_rank[test]), integer(1)))
  }), use.names = FALSE) + rep(cumsum(c(0L, utils::head(lengths(groups), -1L))), lengths(groups))
  if (!is.null(ordinary)) {
    fixed <- lapply(ordinary$tasks$realized_m, function(d) matrix(d, 1L, 1L))
    split_order <- c(split_order, length(distance) + order(id_rank))
    distance <- c(distance, fixed)
    masses <- c(masses, as.list(mass))
  }
  optimization <- buffer_select_distribution(distance[split_order], masses[split_order],
                                             target, metric, limits)
  chosen <- optimization$index[order(split_order)][seq_len(sum(lengths(groups)))]
  selected <- split(chosen, rep(seq_along(groups), lengths(groups)))
  optimization$index <- NULL
  optimization$elapsed_seconds <- proc.time()[["elapsed"]] - start
  optimization$classification <- if (optimization$global_optimum) "exact" else "heuristic"
  optimization$converged <- optimization$status %in% c("optimal", "coordinate_stationary")
  # Restore the original repetition, split and test ordering for all outputs.
  scans <- Map(function(g, a, j) {
    buffer_realize_distribution(registry, g, min_train, coincident, comparison, a, j)
  }, groups, candidates, selected)
  list(scans = scans, optimization = optimization)
}

# Translate singleton split diagnostics to the public LOO layout, then append
# the already computed fixed ordinary repetition to its original position.
plan_distribution_loo <- function(registry, min_train, coincident, mass, repetition,
                                  target, metric, comparison, include_unbuffered) {
  groups <- as.list(seq_along(mass))
  names(groups) <- as.character(seq_along(mass))
  ordinary <- if (include_unbuffered) {
    scan_buffered_loo(registry, min_train, "observation", radii = rep(0, length(mass)))
  }
  plan <- plan_distribution_buffers(registry, rep(list(groups), repetition),
    min_train, coincident, mass, target, metric, comparison, ordinary)
  scans <- lapply(plan$scans, function(scan) {
    tasks <- cbind(scan$tasks, scan$splits[setdiff(names(scan$splits), c("objective_m", "objective_transformed"))])
    tasks$ordinary_m <- tasks$unbuffered_m
    tasks$ordinary_n_train <- tasks$unbuffered_n_train
    tasks$attainable_levels <- tasks$candidate_count
    tasks[c("unbuffered_m", "unbuffered_n_train", "candidate_count", "desired_attainable")] <- NULL
    scan$tasks <- tasks
    scan$splits <- NULL
    scan
  })
  if (!is.null(ordinary)) {
    tasks <- scans[[1L]]$tasks
    tasks[names(ordinary$tasks)] <- ordinary$tasks
    tasks$ordinary_m <- tasks$realized_m
    tasks$ordinary_n_train <- tasks$n_train
    tasks$minimum_attainable_m <- tasks$maximum_attainable_m <- tasks$realized_m
    tasks$attainable_levels <- 1L
    ordinary$tasks <- tasks
    scans <- c(scans, list(ordinary))
  }
  planned <- combine_buffer_scans(scans)
  planned$optimization <- plan$optimization
  planned
}
