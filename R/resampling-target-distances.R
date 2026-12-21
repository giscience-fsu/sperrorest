# Spatial validation designs. Compute deployment distance distributions and
# assign desired distances for target-informed resampling.

# Require one finite nonnegative input mass per distance with a positive
# finite total before constructing the target distribution.
check_buffer_masses <- function(mass, size, label) {
  if (!(is.integer(mass) || is.double(mass)) || is.object(mass) || !is.null(dim(mass)) ||
      length(mass) != size || any(!is.finite(mass) | mass < 0) ||
      !is.finite(sum(mass)) || sum(mass) <= 0) {
    stop(label, " must be finite nonnegative masses with positive finite total.")
  }
  as.double(mass)
}

# Only built-in first-neighbour results with the intended exclusion policy
# qualify. The normal attachment verifier checks keys, settings and values.
is_deployment_nn <- function(result) {
  if (!inherits(result, "sperrorest_characterization")) {
    return(FALSE)
  }
  definition <- result$provenance$recorded$definition
  impl <- definition$implementation
  ranks <- definition$settings$ranks
  exclude <- definition$settings$exclude_self
  identical(impl, list(kind = "builtin", function_id = "neighbours", version = 1L)) &&
    all(names(definition$settings) %in% c("ranks", "exclude_self")) &&
    (is.null(ranks) || 1L %in% ranks) &&
    (is.null(exclude) || identical(exclude, FALSE)) &&
    is.null(definition$reference) &&
    "nn_1_m" %in% names(result$values) &&
    identical(result$columns$unit[match("nn_1_m", result$columns$column)], "m")
}

# Normalize a declared distance table or a deployment task to desired
# nearest-training distances and their population masses.
buffer_target_distribution <- function(target, registry, target_descriptor,
                                       target_provenance, allow_reorder) {
  if (inherits(target, "sperrorestdeployment")) {
    if (!is.null(target_provenance)) {
      stop("Deployment targets use the provenance from the deployment task object.")
    }
    compatibility <- registry_compatibility(registry, target$registry, allow_reorder)
    if (is.null(target_descriptor)) {
      candidates <- names(target$descriptors)[vapply(target$descriptors, is_deployment_nn, logical(1))]
      if (length(candidates)) {
        target_descriptor <- candidates[1L]
      }
    }
    if (is.null(target_descriptor)) {
      result <- characterize_tasks(target, descriptor_neighbours)
      origin <- "computed"
    } else {
      if (!is.character(target_descriptor) || length(target_descriptor) != 1L ||
          is.na(target_descriptor) || !target_descriptor %in% names(target$descriptors) ||
          !is_deployment_nn(target$descriptors[[target_descriptor]])) {
        stop("target_descriptor must name a compatible attached first-neighbour result in metres.")
      }
      result <- target$descriptors[[target_descriptor]]
      attach_task_descriptors(target, target_descriptor, result)
      origin <- "attached"
    }
    tasks <- target$tasks
    rows <- data.frame(task_id = tasks$task_id, context_id = tasks$context_id,
                       distance_m = result$values$nn_1_m, mass = tasks$mass,
                       stringsAsFactors = FALSE)
    provenance <- list(source = "deployment", origin = origin, collection = target_descriptor,
                       deployment = target$identity, reference_ids = target$context_ids,
                       descriptor = result$provenance$verified, registry_match = compatibility$match)
  } else {
    if (!is.data.frame(target) || !all(c("distance_m", "mass") %in% names(target)) ||
        anyDuplicated(names(target)) || is.null(target_provenance) ||
        !is.null(target_descriptor)) {
      stop("Supply a deployment task or an external distance_m/mass data frame with target_provenance.")
    }
    rows <- as.data.frame(target[c("distance_m", "mass")])
    rownames(rows) <- NULL
    provenance <- list(source = "external", declared = target_provenance)
  }
  rows$mass <- check_buffer_masses(rows$mass, nrow(rows), "Target masses")
  distance <- rows$distance_m
  if (!(is.double(distance) || is.integer(distance)) || is.object(distance) ||
      !is.null(dim(distance))) {
    stop("Target distance_m must be a plain numeric vector in metres.")
  }
  if (any(is.finite(distance) & distance < 0)) {
    stop("Target distances cannot be negative.")
  }
  defined <- is.finite(distance)
  if (any(!defined & rows$mass > 0)) {
    stop("Undefined target distances carry positive mass. Supply a justified complete target distribution.")
  }
  provenance$missingness <- "Zero-mass rows retained for inspection and excluded from the CDF"
  provenance$unit <- "m"
  reference <- if (provenance$source == "external") provenance$declared else provenance$deployment$target_id
  provenance$distribution_id <- design_fingerprint(
    "buffered-loo-target", descriptor_payload(list(rows, provenance$source, reference))
  )
  list(rows = rows, provenance = provenance)
}

# Sort positive-mass distances and accumulate their probabilities; ties retain
# their aggregate jump in the empirical CDF.
buffer_distance_cdf <- function(distance, mass) {
  i <- order(distance[mass > 0])
  sorted <- distance[mass > 0][i]
  cumulative <- cumsum(mass[mass > 0][i])
  list(distance = sorted, cumulative = cumulative / cumulative[length(cumulative)])
}

# Evaluate the weighted CDF at arbitrary cuts, optionally excluding distances
# exactly equal to a cut.
buffer_cdf_at <- function(cdf, points, strict = FALSE) {
  c(0, cdf$cumulative)[findInterval(points, cdf$distance, left.open = strict) + 1L]
}

# Use the union of both supports so their step functions are constant between
# cuts and the absolute difference can be integrated exactly.
buffer_cdf_comparison <- function(a, b) {
  cuts <- sort(unique(c(a$distance, b$distance)))
  list(cuts = cuts, gap = abs(buffer_cdf_at(a, cuts) - buffer_cdf_at(b, cuts)))
}

# Use a temporary seed to shuffle which observation receives each distance
# stratum without changing the caller's RNG state.
buffer_permutation <- function(size, seed) {
  with_design_seed(seed, order(stats::runif(size)))
}

# Run a design-generation expression under a checked integer seed and restore
# the caller's RNG state on exit.
with_design_seed <- function(seed, expr) {
  if (!(is.integer(seed) || is.double(seed)) || is.object(seed) || !is.null(dim(seed)) || length(seed) != 1L ||
      is.na(seed) || seed < 0 || seed > .Machine$integer.max || seed != floor(seed)) {
    stop("Supply a nonnegative integer seed.")
  }
  # Use a fixed uniform generator, independent of the caller's sampling kind.
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  })
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
           sample.kind = "Rejection")
  force(expr)
}

# Permute observations and assign target distances from weighted CDF midpoint
# quantiles, returning assignments in observation order.
buffered_loo_desired <- function(target, mass, seed) {
  assigned <- buffer_permutation(length(mass), seed)
  ordered_mass <- mass[assigned]
  probability <- (cumsum(ordered_mass) - ordered_mass / 2) / sum(ordered_mass)
  cdf <- buffer_distance_cdf(target$distance_m, target$mass)
  index <- pmin(length(cdf$distance), findInterval(probability, cdf$cumulative,
                                                   left.open = TRUE) + 1L)
  desired <- quantile <- numeric(length(mass))
  desired[assigned] <- cdf$distance[index]
  quantile[assigned] <- probability
  list(distance_m = desired, quantile = quantile)
}

# Validate the scale even when linear distance matching is requested.
buffer_distance_scale <- function(scale) {
  if (!is.numeric(scale) || is.object(scale) || !is.null(dim(scale)) ||
      length(scale) != 1L || !is.finite(scale) || scale <= 0) {
    stop("distance_scale_m must be a finite positive scalar.")
  }
  as.double(scale)
}

# Map physical distances onto the scale used to score candidate memberships.
# For finite distances whose ratio overflows, the log correction is negligible.
buffer_distance_metric <- function(transform, scale) {
  if (transform == "identity") {
    return(identity)
  }
  function(distance) {
    ratio <- distance / scale
    transformed <- log1p(ratio)
    overflow <- is.infinite(ratio) & is.finite(distance)
    transformed[overflow] <- log(distance[overflow]) - log(scale)
    transformed
  }
}

# Integrate the absolute gap between weighted CDFs on the selected scale.
buffer_wasserstein <- function(distance, mass, target, metric = identity) {
  a <- buffer_distance_cdf(metric(distance), mass)
  b <- buffer_distance_cdf(metric(target$distance_m), target$mass)
  comparison <- buffer_cdf_comparison(a, b)
  sum(diff(comparison$cuts) * comparison$gap[-length(comparison$cuts)])
}
