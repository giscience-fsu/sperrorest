# Spatial validation designs. Generate balanced held-out repetitions and
# assign stratified target distances without altering the established
# one-repetition path.

# Keep repeated partitions and their target-distance assignments aligned.
# Repetitions add training contexts for existing observations. Assigned
# target distances in metres are inputs to the separate guard optimization.

# Validate the repetition count and reject occurrence totals that cannot be
# represented by the design's integer indexing.
buffer_repetition_count <- function(repetition, n) {
  if (!is.numeric(repetition) || is.object(repetition) || !is.null(dim(repetition)) ||
      length(repetition) != 1L || !is.finite(repetition) ||
      repetition < 1L || repetition != floor(repetition) ||
      repetition > .Machine$integer.max / n) {
    stop("repetition must be a positive integer count with at most ",
         .Machine$integer.max, " held-out tasks.")
  }
  as.integer(repetition)
}

# Separate draws for grouping and target assignment, even if the two
# master seeds are equal. Draw these only for the repeated design.
buffer_repetition_seeds <- function(seed, repetition, stream) {
  with_design_seed(seed, {
    offsets <- matrix(sample.int(.Machine$integer.max, 2 * repetition),
                      nrow = 2L)
    offsets[stream, ]
  })
}

# Distribute equally weighted observations across pooled midpoint quantiles so
# repetitions collectively cover the target distribution more finely.
buffer_repeated_assignments <- function(target, mass, seeds) {
  if (any(mass != mass[1L])) {
    stop("Repeated target-buffered designs require equal validation base masses.")
  }
  if (!is.finite(sum(mass) * length(seeds))) {
    stop("Repeated validation base masses must have a finite total.")
  }
  n <- length(mass)
  repetition <- length(seeds)
  cdf <- buffer_distance_cdf(target$distance_m, target$mass)
  # One midpoint per coarse stratum and repetition. Pooling repetitions
  # yields the full midpoint grid before the permutation assigns it to cases.
  lapply(seq_along(seeds), function(r) {
    probabilities <- ((seq_len(n) - 1) * repetition + r - 0.5) / (n * as.double(repetition))
    assigned <- buffer_permutation(n, seeds[r])
    index <- pmin(length(cdf$distance), findInterval(probabilities, cdf$cumulative,
                                                     left.open = TRUE) + 1L)
    quantile <- distance <- numeric(n)
    quantile[assigned] <- probabilities
    distance[assigned] <- cdf$distance[index]
    list(distance_m = distance, quantile = quantile)
  })
}

# Combine one partition list per repetition with diagnostics in the same
# occurrence order while preserving single-repetition representation.
combine_buffer_scans <- function(scans) {
  if (length(scans) == 1L) {
    return(scans[[1L]])
  }
  parts <- lapply(scans, function(scan) scan$partitions[[1L]])
  names(parts) <- as.character(seq_along(parts))
  list(partitions = compact_partition_plan(parts),
       tasks = do.call(rbind, lapply(scans, `[[`, "tasks")),
       splits = do.call(rbind, lapply(scans, `[[`, "splits")),
       distance = scans[[1L]]$distance)
}

# Store grouping, settings and assignment information using the historical
# layout for a single repetition and the extended layout otherwise.
buffer_generation_record <- function(object, tasks, settings, distance, target,
                                     kind, mass, grouping = NULL) {
  version <- if (is.null(settings$repetition)) 1L else 2L
  record <- c(list(version = version), if (!is.null(grouping)) list(grouping = grouping),
              list(settings = settings, distance = distance, target = target))
  if (version == 2L) {
    record$repetitions <- object$repetitions
    if (!is.null(tasks$target_quantile) && !identical(settings$matching, "distribution")) {
      record$assignments <- tasks[c("task_id", "obs_id", "repetition_id", "target_quantile", "desired_m")]
    }
  }
  record$generation_id <- buffer_generation_id(kind, object, record, mass)
  record
}

# Hash the realized design and relevant generation settings, including group
# construction for LMO and the version-specific assignment metadata.
buffer_generation_id <- function(kind, object, record, mass) {
  payload <- list(object$identity$design_id)
  if (kind == "buffered_lmo") {
    payload <- c(payload, list(descriptor_payload(record$grouping)))
  }
  payload <- c(payload, list(descriptor_payload(record$settings), mass,
                             record$target$distribution_id))
  if (identical(record$version, 2L)) {
    payload <- c(payload, list(descriptor_payload(record$repetitions),
                               descriptor_payload(record$assignments)))
  }
  domain <- if (kind == "buffered_lmo") "buffered-lmo-generation" else "buffered-loo-generation"
  design_fingerprint(domain, payload)
}
