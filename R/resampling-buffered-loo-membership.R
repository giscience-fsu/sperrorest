# Spatial validation designs. Select retained training positions and record
# guard radii for each held-out observation. Keep assigned exclusions distinct
# from realized nearest-training distances.

# Return positions at or inside the guard circle, including the test point; at
# radius zero the observation policy can retain other coincident sites.
fixed_buffer_exclusions <- function(distance, index, radius, coincident) {
  if (radius == 0 && coincident == "observation") {
    return(index)
  }
  which(distance <= radius | seq_along(distance) == index)
}

# In distance order, each eligible nearest distance is the start of a tied
# group. Retaining that group's first occurrence leaves n - start + 1 rows.
attainable_buffer <- function(distance, eligible, desired, min_train, metric = identity) {
  ordered <- eligible[order(distance[eligible], method = "radix")]
  lags <- distance[ordered]
  last <- length(lags) - min_train + 1L
  steps <- which(!duplicated(lags[seq_len(last)]))
  attainable <- lags[steps]
  chosen <- which.min(abs(metric(attainable) - metric(desired)))
  start <- steps[chosen]
  realized <- attainable[chosen]
  removed <- ordered[seq_len(start - 1L)]
  feasibility <- if (desired < attainable[1L]) {
    "below_minimum"
  } else if (desired > attainable[length(attainable)]) {
    "above_maximum"
  } else if (desired == realized) {
    "exact"
  } else {
    "between_steps"
  }
  list(removed = removed, realized = realized,
       threshold = if (length(removed)) lags[start - 1L] else 0,
       minimum = attainable[1L], maximum = attainable[length(attainable)],
       steps = length(steps), feasibility = feasibility)
}

# Compute one exclusion set per held-out position using a shared distance
# representation; store the compact complement and realized neighbour
# distance.
scan_buffered_loo <- function(registry, min_train, coincident, radii = NULL,
                              desired = NULL, comparison = NULL, keep_partitions = TRUE,
                              metric = identity) {
  spec <- spatial_distance_spec(registry$crs, registry$crs)
  distance_view <- distance_context(registry, registry, spec)
  rows <- seq_along(registry$obs_id)
  n <- length(rows)
  guided <- !is.null(desired)
  folds <- if (keep_partitions) vector("list", n) else NULL
  info <- data.frame(obs_id = registry$obs_id, nominal_buffer_m = rep(NA_real_, n),
                     threshold_inclusive = rep(FALSE, n), realized_m = rep(NA_real_, n),
                     n_train = integer(n), stringsAsFactors = FALSE)
  if (guided) {
    info$desired_m <- desired
    info$minimum_attainable_m <- info$maximum_attainable_m <- rep(NA_real_, n)
    info$attainable_levels <- integer(n)
    info$feasibility <- character(n)
    info$ordinary_m <- rep(NA_real_, n)
    info$ordinary_n_train <- integer(n)
  }
  if (!is.null(comparison)) {
    info$comparison_m <- rep(NA_real_, n)
    info$comparison_n_train <- integer(n)
  }

  for (i in rows) {
    distance <- buffer_pair_metres(distance_view, i, rows, registry$obs_id[i])
    if (guided) {
      baseline <- fixed_buffer_exclusions(distance, i, 0, coincident)
      eligible <- rows[-baseline]
      if (length(eligible) < min_train) {
        stop("No feasible buffer meets min_train at observation ", registry$obs_id[i], ".")
      }
      selected <- attainable_buffer(distance, eligible, desired[i], min_train, metric)
      excluded <- sort(c(baseline, selected$removed))
      info$nominal_buffer_m[i] <- selected$threshold
      info$threshold_inclusive[i] <- coincident == "location" || length(selected$removed) > 0L
      info$realized_m[i] <- selected$realized
      info$minimum_attainable_m[i] <- selected$minimum
      info$maximum_attainable_m[i] <- selected$maximum
      info$attainable_levels[i] <- selected$steps
      info$feasibility[i] <- selected$feasibility
      info$ordinary_m[i] <- selected$minimum
      info$ordinary_n_train[i] <- length(eligible)
    } else {
      radius <- radii[i]
      excluded <- fixed_buffer_exclusions(distance, i, radius, coincident)
      if (n - length(excluded) < min_train) {
        stop("Fixed buffer violates min_train at observation ", registry$obs_id[i], ".")
      }
      info$nominal_buffer_m[i] <- radius
      info$threshold_inclusive[i] <- radius > 0 || coincident == "location"
      info$realized_m[i] <- min(distance[-excluded])
    }
    if (!is.null(comparison)) {
      compared <- fixed_buffer_exclusions(distance, i, comparison, coincident)
      info$comparison_n_train[i] <- n - length(compared)
      if (info$comparison_n_train[i] >= min_train) {
        info$comparison_m[i] <- min(distance[-compared])
      }
    }
    info$n_train[i] <- n - length(excluded)
    if (keep_partitions) {
      folds[[i]] <- list(train = exclusion_membership(excluded), test = i)
    }
  }

  partitions <- NULL
  if (keep_partitions) {
    names(folds) <- as.character(rows)
    partitions <- compact_partition_plan(list(`1` = folds))
  }
  list(partitions = partitions, tasks = info,
       distance = buffer_distance_convention(spec))
}

# Return finite nonnegative pair distances in metres and identify the affected
# held-out observation if the spatial backend returns invalid values.
buffer_pair_metres <- function(context, i, rows, obs_id) {
  distance <- pair_metres(context, i, rows)
  if (any(!is.finite(distance) | distance < 0)) {
    stop("Nonfinite or invalid spatial distance at observation ", obs_id, ".")
  }
  distance
}

# Record the great-circle radius or planar linear-unit conversion used when
# assigning guards and measuring realized distances.
buffer_distance_convention <- function(spec) {
  convention <- if (spec$geographic) {
    list(method = "spherical great-circle", earth_radius_m = earth_radius_metres)
  } else {
    list(method = "grid Euclidean", metres_per_coordinate_unit = spec$metres_per_unit)
  }
  c(list(unit = "m"), convention)
}

# Append ordinary observation-wise LOO in registry order. Carry over the
# fixed comparison evaluated under the requested target-buffered coincidence
# policy. Assignment and feasibility fields apply only to buffered rows.
append_unbuffered_loo <- function(scans, registry, min_train) {
  first <- scans[[1L]]$tasks
  ordinary <- scan_buffered_loo(registry, min_train, "observation",
                                radii = rep(0, nrow(first)))
  tasks <- first
  tasks[names(ordinary$tasks)] <- ordinary$tasks
  tasks$ordinary_m <- tasks$realized_m
  tasks$ordinary_n_train <- tasks$n_train
  tasks$target_quantile <- tasks$desired_m <- NA_real_
  tasks$minimum_attainable_m <- tasks$maximum_attainable_m <- NA_real_
  tasks$attainable_levels <- NA_integer_
  tasks$feasibility <- NA_character_
  ordinary$tasks <- tasks
  c(scans, list(ordinary))
}

# Attach task-aligned scan diagnostics and base masses to the compact LOO plan
# and record how the design was generated.
finish_buffered_loo <- function(registry, predictors, planned, settings, mass, target = NULL) {
  object <- new_validation_design(registry, planned$partitions)
  object$predictors <- predictors
  tasks <- cbind(object$tasks["task_id"], planned$tasks)
  tasks$base_mass <- rep_len(mass, nrow(tasks))
  if (!is.null(settings$repetition)) {
    tasks$split_id <- object$tasks$split_id
    tasks$repetition_id <- object$splits$repetition_id
  }
  stats <- list(tasks = tasks, settings = settings, distance = planned$distance)
  if (!is.null(target)) {
    reference <- target$rows
    before <- buffer_wasserstein(tasks$ordinary_m, tasks$base_mass, reference)
    after <- buffer_wasserstein(tasks$realized_m, tasks$base_mass, reference)
    comparisons <- data.frame(design = c("ordinary_loo", "target_informed"),
                              wasserstein_m = c(before, after), feasible = TRUE,
                              stringsAsFactors = FALSE)
    if (!is.null(settings$unbuffered_repetition)) {
      # Both the ordinary-only baseline and the buffered-only component are
      # relevant when interpreting the pooled design's distance discrepancy.
      ordinary <- tasks$repetition_id == object$repetitions$repetition_id[settings$unbuffered_repetition]
      before <- buffer_wasserstein(tasks$realized_m[ordinary], tasks$base_mass[ordinary], reference)
      buffered <- buffer_wasserstein(tasks$realized_m[!ordinary], tasks$base_mass[!ordinary], reference)
      comparisons <- data.frame(design = c("ordinary_loo", "target_informed",
                                          "target_informed_with_unbuffered"),
        wasserstein_m = c(before, buffered, after), feasible = TRUE, stringsAsFactors = FALSE)
    }
    if (!is.null(settings$comparison_buffer_m)) {
      feasible <- all(is.finite(tasks$comparison_m))
      mismatch <- if (feasible) buffer_wasserstein(tasks$comparison_m, tasks$base_mass, reference) else NA_real_
      comparisons <- rbind(comparisons, data.frame(design = "fixed_buffer",
        wasserstein_m = mismatch, feasible = feasible, stringsAsFactors = FALSE))
    }
    stats$target <- reference
    stats$target_provenance <- target$provenance
    # Reuse the same empirical populations and masses as the metre-scale table.
    metric <- buffer_distance_metric(settings$distance_transform, settings$distance_scale_m)
    distances <- list(tasks$ordinary_m, tasks$realized_m)
    masses <- rep(list(tasks$base_mass), 2L)
    if (!is.null(settings$unbuffered_repetition)) {
      distances <- list(tasks$realized_m[ordinary], tasks$realized_m[!ordinary], tasks$realized_m)
      masses <- list(tasks$base_mass[ordinary], tasks$base_mass[!ordinary], tasks$base_mass)
    }
    if (!is.null(settings$comparison_buffer_m)) {
      distances <- c(distances, list(tasks$comparison_m))
      masses <- c(masses, list(tasks$base_mass))
    }
    comparisons$wasserstein_transformed <- comparisons$wasserstein_m
    if (settings$distance_transform != "identity") {
      for (i in which(comparisons$feasible)) {
        comparisons$wasserstein_transformed[i] <-
          buffer_wasserstein(distances[[i]], masses[[i]], reference, metric)
      }
    }
    comparisons$transformed_unit <- if (settings$distance_transform == "identity") "m" else "1"
    stats$optimization <- buffer_matching_diagnostics(settings, planned, tasks$ordinary_m,
      tasks$realized_m, tasks$base_mass, reference, metric)
    stats$comparison <- comparisons
    stats$improved_over_ordinary <- after < before
  }
  object$diagnostics$buffered_loo <- stats
  object$provenance$recorded$buffered_loo <- buffer_generation_record(
    object, tasks, settings, planned$distance, target$provenance, "buffered_loo", mass)
  # The scan already computed the standard first-neighbour value for each
  # planned fold. Record it with the existing descriptor attachment contract.
  object$descriptors$buffered_loo_nn <- buffered_nn_result(object, tasks$realized_m,
                                                         "buffered_loo_scan")
  object
}

# Package previously calculated nearest-training distances as a descriptor
# attachment for the planned task population.
buffered_nn_result <- function(object, distance, origin) {
  source <- list(task_set_id = object$identity$design_id, dataset_id = object$identity$dataset_id,
                 locations_id = object$identity$dataset_id, membership_kind = "planned",
                 reference_ids = object$splits$fingerprint)
  values <- data.frame(task_id = object$tasks$task_id, nn_1_m = distance,
                       stringsAsFactors = FALSE)
  columns <- neighbour_distance_columns("nn_1_m", 1L)
  definition <- list(implementation = descriptor_implementation(descriptor_neighbours, NULL),
                     settings = list(), predictors = character(), reference = NULL)
  verified <- list(source = source,
                   descriptor_id = design_fingerprint("descriptor", descriptor_payload(definition)),
                   support_id = design_fingerprint("descriptor-support", descriptor_payload(NULL)))
  verified$result_id <- descriptor_result_id(verified, values, columns)
  provenance <- list(verified = verified, declared = list(function_version = NULL, reference = NULL),
                     recorded = list(function_label = "descriptor_neighbours", definition = definition,
                                     support_scenario = NULL, origin = origin))
  structure(list(values = values, columns = columns, provenance = provenance),
            class = "sperrorest_characterization")
}
