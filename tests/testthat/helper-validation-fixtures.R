# Assemble synthetic job returns through the production collector.
assemble_validation_run <- function(plan, jobs) {
  collector <- new_validation_collector(plan)
  for (job in jobs) {
    status <- accept_validation_job(collector, job)
    if (!identical(status, "accepted")) {
      stop("Duplicate or contradictory completed validation jobs.")
    }
  }
  finish_validation_run(collector)
}

# Select or repeat rows when making registry fixtures for distance and transport probes.
subset_registry <- function(registry, index) {
  check_positions(index, length(registry$obs_id))
  native <- registry_native(registry)
  if (inherits(native, "SpatVector")) {
    registry$native <- terra::wrap(native[index, ])
  } else {
    registry$native <- native[index, , drop = FALSE]
  }
  registry$obs_id <- registry$obs_id[index]
  registry$attributes <- registry$attributes[index, , drop = FALSE]
  registry["xy"] <- list(geometry_rows(registry$xy, index))
  registry
}

# Planar reference fixtures for the compact schema, independent of buffered designers.
compact_loo_partitions <- function(registry, buffer = 0) {
  if (!is.numeric(buffer) || length(buffer) != 1L || !is.finite(buffer) || buffer < 0) {
    stop("Supply a finite nonnegative planar buffer.")
  }
  xy <- registry$xy
  rows <- seq_len(nrow(xy))
  if (!length(rows)) {
    stop("LOO requires observations.")
  }
  if (buffer == 0) {
    # Group exact coincident coordinates without scanning all pairs.
    ordered <- order(xy[, 1L], xy[, 2L], rows)
    first <- ordered[-length(ordered)]
    second <- ordered[-1L]
    group <- integer(length(rows))
    group[ordered] <- cumsum(c(TRUE, xy[first, 1L] != xy[second, 1L] |
                                xy[first, 2L] != xy[second, 2L]))
    coordinates <- split(rows, group)
    exclusions <- function(i) coordinates[[group[i]]]
  } else {
    exclusions <- function(i) {
      distance <- planar_pair_distance(xy[, 1L], xy[, 2L], xy[i, 1L], xy[i, 2L])
      which(distance <= buffer)
    }
  }
  folds <- lapply(rows, function(i) list(train = exclusion_membership(exclusions(i)), test = i))
  names(folds) <- as.character(rows)
  compact_partition_plan(list(`1` = folds))
}
