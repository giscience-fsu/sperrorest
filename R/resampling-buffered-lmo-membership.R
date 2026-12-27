# Spatial validation designs. Validate group membership and apply the union of
# guarded exclusions in a held-out group subject to the training-size floor.

# Each reference is removed when the common threshold reaches its minimum
# lag to any test point. Ordered by that lag, all candidates retain suffixes.
# Suffix minima give each test point's realized distances for every candidate.
lmo_threshold_candidates <- function(distance, lag, min_train) {
  ordered <- order(lag, method = "radix")
  sorted <- lag[ordered]
  removed <- c(0L, which(!duplicated(sorted, fromLast = TRUE)))
  removed <- removed[removed <= length(lag) - min_train]
  realized <- matrix(0, nrow(distance), length(removed))
  for (i in seq_len(nrow(distance))) {
    suffix_min <- rev(cummin(rev(distance[i, ordered])))
    realized[i, ] <- suffix_min[removed + 1L]
  }
  list(realized = realized, ordered = ordered, removed = removed,
       radius = c(0, sorted[removed[-1L]]))
}

# Choose a common threshold by the legacy sum of assigned distance errors.
lmo_search_thresholds <- function(distance, lag, desired, mass, min_train, metric = identity) {
  candidates <- lmo_threshold_candidates(distance, lag, min_train)
  realized <- candidates$realized
  removed <- candidates$removed
  # Normalize before multiplying so the objective stays on the matching scale.
  # An entirely zero-mass group chooses the first (largest training) candidate.
  score <- rep(0, length(removed))
  if (any(mass > 0)) {
    score <- colSums(abs(metric(realized) - metric(desired)) * (mass / sum(mass)))
  }
  best <- which.min(score)
  selected <- realized[, best]
  minimum <- realized[, 1L]
  maximum <- realized[, length(removed)]
  attainable <- rowSums(realized == desired) > 0
  feasibility <- rep("unattainable_step", length(desired))
  feasibility[attainable] <- "group_compromise"
  feasibility[desired < minimum] <- "below_minimum"
  feasibility[desired > maximum] <- "above_maximum"
  feasibility[selected == desired] <- "exact"
  list(removed = candidates$ordered[seq_len(removed[best])], realized = selected,
       threshold = candidates$radius[best],
       minimum = minimum, maximum = maximum, attainable = attainable,
       feasibility = feasibility, unbuffered = minimum, candidates = length(removed),
       objective_m = if (any(mass > 0)) sum(abs(selected - desired) * (mass / sum(mass))) else NA_real_,
       objective_transformed = if (any(mass > 0)) score[best] else NA_real_)
}

# Remove the held-out group and apply guarded exclusions jointly to its
# remaining reference observations; compute realized distances only from
# retained training points.
scan_lmo_split <- function(context, registry, test, label, min_train, coincident,
                           radius = NULL, desired = NULL, mass = NULL, comparison = NULL, metric = identity,
                           candidates_only = FALSE, inclusive_zero = FALSE) {
  reference <- seq_along(registry$obs_id)[-test]
  if (length(reference) < min_train) {
    stop("Unbuffered validation group ", label, " violates min_train.")
  }
  if (length(test) * as.double(length(reference)) > 2e6) {
    stop("Validation group ", label, " exceeds the two-million-distance workspace. Supply smaller groups.")
  }
  distance <- matrix(0, length(test), length(reference))
  lag <- rep(Inf, length(reference))
  for (i in seq_along(test)) {
    d <- buffer_pair_metres(context, test[i], reference, registry$obs_id[test[i]])
    distance[i, ] <- d
    lag <- pmin(lag, d)
  }
  excluded <- test
  if (coincident == "location") {
    keep <- lag > 0
    excluded <- c(excluded, reference[!keep])
    reference <- reference[keep]
    distance <- distance[, keep, drop = FALSE]
    lag <- lag[keep]
  }
  unbuffered_n <- length(reference)
  if (unbuffered_n < min_train) {
    stop("Unbuffered validation group ", label, " violates min_train after location exclusion.")
  }
  if (identical(candidates_only, "path")) {
    return(buffer_guard_path(distance, lag, min_train))
  }
  if (candidates_only) {
    candidates <- lmo_threshold_candidates(distance, lag, min_train)
    return(list(distance = candidates$realized, radius = candidates$radius))
  }
  tasks <- data.frame(obs_id = registry$obs_id[test], stringsAsFactors = FALSE)
  # Reduce the distance matrix of held-out rows against the retained columns
  # to one nearest-training distance per held-out point.
  nearest <- function(keep) {
    apply(distance[, keep, drop = FALSE], 1L, min)
  }
  inclusive <- coincident == "location"
  split <- list(unbuffered_n_train = unbuffered_n)
  if (is.null(desired)) {
    inclusive <- inclusive || radius > 0 || inclusive_zero
    removed <- if (inclusive) which(lag <= radius) else integer()
    if (unbuffered_n - length(removed) < min_train) {
      stop("Fixed buffer in validation group ", label, " violates min_train.")
    }
    tasks$realized_m <- nearest(lag > radius | !inclusive)
  } else {
    fit <- lmo_search_thresholds(distance, lag, desired, mass, min_train, metric)
    removed <- fit$removed
    radius <- fit$threshold
    inclusive <- inclusive || length(removed) > 0L
    tasks$realized_m <- fit$realized
    tasks$unbuffered_m <- fit$unbuffered
    tasks$desired_m <- desired
    tasks$minimum_attainable_m <- fit$minimum
    tasks$maximum_attainable_m <- fit$maximum
    tasks$desired_attainable <- fit$attainable
    tasks$feasibility <- fit$feasibility
    split$candidate_count <- fit$candidates
    split$objective_m <- fit$objective_m
    split$objective_transformed <- fit$objective_transformed
  }
  if (!is.null(comparison)) {
    keep <- lag > comparison | (comparison == 0 && coincident == "observation")
    split$comparison_n_train <- sum(keep)
    tasks$comparison_m <- if (split$comparison_n_train >= min_train) nearest(keep) else NA_real_
  }
  split$nominal_buffer_m <- radius
  split$threshold_inclusive <- inclusive
  split$n_train <- unbuffered_n - length(removed)
  list(fold = list(train = exclusion_membership(sort(c(excluded, reference[removed]))), test = test),
       tasks = tasks, split = as.data.frame(split))
}

# Share the metric coordinate representation across groups and retain both
# task-level distances and split-level guard information.
scan_buffered_lmo <- function(registry, groups, min_train, coincident, radii = NULL,
                              assigned = NULL, mass = NULL, comparison = NULL, metric = identity,
                              inclusive_zero = rep(FALSE, length(groups))) {
  spec <- spatial_distance_spec(registry$crs, registry$crs)
  context <- distance_context(registry, registry, spec)
  folds <- task_info <- split_info <- vector("list", length(groups))
  for (i in seq_along(groups)) {
    test <- groups[[i]]
    fit <- scan_lmo_split(context, registry, test, names(groups)[i], min_train, coincident,
                          radii[i], assigned$distance_m[test], mass[test], comparison, metric,
                          inclusive_zero = inclusive_zero[i])
    folds[[i]] <- fit$fold
    task_info[[i]] <- fit$tasks
    split_info[[i]] <- fit$split
  }
  names(folds) <- names(groups)
  tasks <- do.call(rbind, task_info)
  if (!is.null(assigned)) {
    tasks$target_quantile <- assigned$quantile[unlist(groups, use.names = FALSE)]
  }
  list(partitions = compact_partition_plan(list(`1` = folds)), tasks = tasks,
       splits = do.call(rbind, split_info), distance = buffer_distance_convention(spec))
}

# Attach the scanned memberships, requested and realized distances, and base
# masses to the keyed LMO design.
finish_buffered_lmo <- function(registry, predictors, grouping, planned, settings,
                                mass, target = NULL) {
  object <- new_validation_design(registry, planned$partitions)
  object$predictors <- predictors
  tasks <- cbind(object$tasks[c("task_id", "split_id")], planned$tasks)
  tasks$base_mass <- mass[match(tasks$obs_id, registry$obs_id)]
  splits <- cbind(object$splits[c("split_id", "label", "n_test")], planned$splits)
  if (!is.null(settings$repetition)) {
    splits$repetition_id <- object$splits$repetition_id
    tasks$repetition_id <- rep(splits$repetition_id, splits$n_test)
  }
  stats <- list(tasks = tasks, splits = splits, n_fits = nrow(splits),
                grouping = grouping$settings, settings = settings, distance = planned$distance)
  if (!is.null(target)) {
    distances <- list(unbuffered_lmo = tasks$unbuffered_m, target_informed_lmo = tasks$realized_m)
    fits <- rep(stats$n_fits, 2L)
    if (!is.null(settings$comparison_buffer_m)) {
      distances$fixed_buffer_lmo <- tasks$comparison_m
      fits <- c(fits, stats$n_fits)
    }
    if (!is.null(tasks$comparison_loo_m)) {
      distances$target_informed_loo <- tasks$comparison_loo_m
      fits <- c(fits, nrow(tasks))
    }
    feasible <- vapply(distances, function(d) all(is.finite(d)), logical(1))
    w1 <- rep(NA_real_, length(distances))
    w1[feasible] <- vapply(distances[feasible], buffer_wasserstein, numeric(1),
                           mass = tasks$base_mass, target = target$rows)
    stats$comparison <- data.frame(design = names(distances), n_fits = fits,
                                   wasserstein_m = w1, feasible = unname(feasible))
    metric <- buffer_distance_metric(settings$distance_transform, settings$distance_scale_m)
    transformed <- w1
    if (settings$distance_transform != "identity") {
      transformed[feasible] <- vapply(distances[feasible], buffer_wasserstein, numeric(1),
        mass = tasks$base_mass, target = target$rows, metric = metric)
    }
    stats$comparison$wasserstein_transformed <- transformed
    stats$comparison$transformed_unit <- if (settings$distance_transform == "identity") "m" else "1"
    stats$improved_over_unbuffered <- w1[2] < w1[1]
    stats$optimization <- buffer_matching_diagnostics(settings, planned, tasks$unbuffered_m,
      tasks$realized_m, tasks$base_mass, target$rows, metric)
    stats$target <- target$rows
    stats$target_provenance <- target$provenance
  }
  object$diagnostics$buffered_lmo <- stats
  object$provenance$recorded$buffered_lmo <- buffer_generation_record(
    object, tasks, settings, planned$distance, target$provenance, "buffered_lmo", mass,
    grouping = grouping$settings)
  object$descriptors$buffered_lmo_nn <- buffered_nn_result(object, tasks$realized_m,
                                                         "buffered_lmo_scan")
  object
}
