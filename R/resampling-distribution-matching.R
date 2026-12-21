# Optimize pooled nearest-training distance distributions for target-buffered
# resampling. Inputs contain attainable distances by split, without memberships.
# All objective calculations use the selected distance scale.

# Return the exact integral of the empirical quantile function from zero to u.
# Sorting and the probability breaks are shared across assignment rows.
buffer_quantile_integral <- function(target) {
  breaks <- c(0, target$cumulative)
  values <- c(target$distance, utils::tail(target$distance, 1L))
  area <- c(0, cumsum(diff(breaks) * target$distance))
  function(u) {
    j <- findInterval(u, breaks, all.inside = TRUE)
    area[j] + (u - breaks[j]) * values[j]
  }
}

# For each rank interval, integrate absolute deviation at the two attainable
# distances bracketing its median. Ties use the smaller, less buffered choice.
buffer_rank_costs <- function(distance, rank, median, target, integral) {
  below <- findInterval(median, distance)
  left <- pmax(1L, below)
  right <- pmin(length(distance), below + 1L)
  a <- utils::head(rank, -1L)
  b <- utils::tail(rank, -1L)
  total <- integral(b) - integral(a)
  # Split the quantile integral where target values cross the candidate.
  cost <- function(x) {
    v <- pmin(b, pmax(a, buffer_cdf_at(target, x)))
    pmax(0, total - x * (b - a) + 2 * (x * (v - a) - (integral(v) - integral(a))))
  }
  l <- cost(distance[left])
  r <- cost(distance[right])
  list(cost = pmin(l, r), index = ifelse(r < l, right, left))
}

# Solve one equal-mass task per assignment row. Row-specific offsets improve
# conditioning without altering the optimal permutation.
buffer_exact_assignment <- function(candidates, target) {
  n <- length(candidates)
  rank <- (0:n) / n
  middle <- (seq_len(n) - 0.5) / n
  median <- target$distance[findInterval(middle, target$cumulative) + 1L]
  integral <- buffer_quantile_integral(target)
  costs <- matrix(0, n, n)
  indices <- matrix(0L, n, n)
  for (i in seq_len(n)) {
    row <- buffer_rank_costs(candidates[[i]][1L, ], rank, median, target, integral)
    costs[i, ] <- row$cost - min(row$cost)
    indices[i, ] <- row$index
  }
  assignment <- clue::solve_LSAP(costs)
  indices[cbind(seq_len(n), as.integer(assignment))]
}

# Integrate the absolute CDF difference with the other splits held fixed.
# Within each candidate column, order the group's positive-mass distances.
# Each such distance adds a step to the validation CDF. Summing the changes in
# the integral at those step locations gives scores up to a common constant.
buffer_group_costs <- function(candidates, mass, other, other_mass, target) {
  keep <- mass > 0
  candidates <- candidates[keep, , drop = FALSE]
  mass <- mass[keep]
  cuts <- sort(unique(c(other[other_mass > 0], target$distance, range(candidates))))
  view <- buffer_distance_cdf(other, other_mass)
  gap <- if (length(view$distance)) {
    buffer_cdf_at(view, cuts) * sum(other_mass) - buffer_cdf_at(target, cuts)
  } else {
    -buffer_cdf_at(target, cuts)
  }
  count <- nrow(candidates)
  if (count > 1L) {
    # Carry within-group masses along when candidate distances change order.
    order_by_candidate <- vapply(seq_len(ncol(candidates)), function(i) {
      order(candidates[, i], method = "radix")
    }, integer(count))
    at <- cbind(as.vector(order_by_candidate), rep(seq_len(ncol(candidates)), each = count))
    points <- matrix(candidates[at], nrow = count)
    weights <- matrix(mass[order_by_candidate], nrow = count)
    after <- weights
    for (i in 2:count) {
      after[i, ] <- after[i - 1L, ] + weights[i, ]
    }
    # The final step is the same probability for every candidate.
    after[count, ] <- sum(mass)
    before <- rbind(0, utils::head(after, -1L))
  } else {
    points <- candidates
    after <- matrix(mass, 1L, ncol(candidates))
    before <- matrix(0, 1L, ncol(candidates))
  }
  pos <- findInterval(as.vector(points), cuts)
  width <- as.vector(points) - cuts[pos]
  shifts <- sort(unique(c(before, after)))
  score <- matrix(0, count, ncol(candidates))
  for (p in shifts) {
    selected <- which(before == p | after == p)
    height <- abs(gap + p)
    area <- c(0, cumsum(diff(cuts) * utils::head(height, -1L)))
    change <- area[pos[selected]] + width[selected] * height[pos[selected]]
    score[selected] <- score[selected] +
      change * ((before[selected] == p) - (after[selected] == p))
  }
  colSums(score)
}

# Fixed limits keep default generation bounded even when users pool many
# repetitions. The work budget charges an upper bound on the number of CDF
# support entries integrated for each coordinate, before evaluating it.
buffer_matching_limits <- function() {
  list(assignment_rows = 2000L, candidate_entries = 1e7,
       sweeps = 8L, coordinate_work = 2e8, tolerance = 64 * .Machine$double.eps)
}

# Visit splits in a canonical order within each repetition. Strict improvement
# permits changing a threshold in either direction. A tolerance-level tie can
# only move toward a larger training set without increasing the score.
buffer_coordinate_descent <- function(candidates, masses, target, limits) {
  mass <- unlist(masses, use.names = FALSE)
  mass <- mass / sum(mass)
  sizes <- lengths(masses)
  rows <- split(seq_along(mass), rep(seq_along(sizes), sizes))
  current <- unlist(lapply(candidates, function(x) x[, 1L]), use.names = FALSE)
  selected <- rep(1L, length(rows))
  work <- 0
  status <- "sweep_limit"
  for (iteration in seq_len(limits$sweeps)) {
    changed <- FALSE
    for (i in seq_along(rows)) {
      x <- candidates[[i]]
      at <- rows[[i]]
      positive <- mass[at] > 0
      if (ncol(x) < 2L || !any(positive)) {
        next
      }
      k <- sum(positive)
      # With unequal masses there can be different cumulative masses across
      # candidates. Bound their number by both subsets and candidate entries.
      levels <- if (all(mass[at][positive] == mass[at][positive][1L])) {
        k + 1
      } else {
        min(2^k, 2 + as.double(k) * ncol(x))
      }
      work <- work + levels * (length(mass) + length(target$distance) + 2)
      if (work > limits$coordinate_work) {
        return(list(index = selected, iterations = iteration, status = "work_limit"))
      }
      score <- buffer_group_costs(x, mass[at], current[-at], mass[-at], target)
      old <- selected[i]
      best <- which.min(score)
      # Prefer the largest training set among numerically tied improvements,
      # without allowing an increase from the current objective.
      tied <- which(score <= score[best] + limits$tolerance & score <= score[old])
      best <- tied[1L]
      if (score[best] < score[old] - limits$tolerance ||
          (best < old && score[best] <= score[old])) {
        selected[i] <- best
        current[at] <- x[, best]
        changed <- TRUE
      }
    }
    if (!changed) {
      status <- "coordinate_stationary"
      break
    }
  }
  list(index = selected, iterations = iteration, status = status)
}

# Select one candidate per split. Candidate columns are in decreasing training
# size. Ignore zero-mass rows for the assignment and deduplicate equivalent
# positive-mass distance vectors in coordinate descent.
buffer_select_distribution <- function(distance, masses, target, metric, limits) {
  scaled <- lapply(distance, metric)
  positive <- target$mass > 0
  target_distance <- metric(target$distance_m[positive])
  scale <- max(1e-300, target_distance, vapply(scaled, max, numeric(1)))
  scaled <- lapply(scaled, function(x) x / scale)
  target_cdf <- buffer_distance_cdf(target_distance / scale, target$mass[positive])
  singleton <- all(lengths(masses) == 1L)
  weights <- unlist(masses, use.names = FALSE)
  eligible <- if (singleton) which(weights > 0) else integer()
  exact <- singleton && length(eligible) <= limits$assignment_rows &&
    length(unique(weights[eligible])) == 1L
  if (exact) {
    selected <- rep(1L, length(distance))
    # Transformed candidates can coincide to floating-point precision.
    distinct <- lapply(scaled[eligible], function(x) which(!duplicated(x[1L, ])))
    rows <- Map(function(x, j) x[, j, drop = FALSE], scaled[eligible], distinct)
    solution <- buffer_exact_assignment(rows, target_cdf)
    selected[eligible] <- vapply(seq_along(solution), function(i) {
      distinct[[i]][solution[i]]
    }, integer(1))
    return(list(index = selected, method = "linear_assignment", global_optimum = TRUE,
                iterations = 1L, status = "optimal", tolerance = limits$tolerance * scale))
  }
  columns <- Map(function(x, m) {
    if (any(m > 0)) which(!duplicated(x[m > 0, , drop = FALSE], MARGIN = 2L)) else 1L
  }, scaled, masses)
  unique_distances <- Map(function(x, j) x[, j, drop = FALSE], scaled, columns)
  solved <- buffer_coordinate_descent(unique_distances, masses, target_cdf, limits)
  solved$index <- vapply(seq_along(columns), function(i) columns[[i]][solved$index[i]], integer(1))
  c(solved, list(method = "coordinate_descent", global_optimum = FALSE,
                 tolerance = limits$tolerance * scale))
}

# Add the irreducible mismatch from insufficient short-distance mass. The
# unbuffered CDF bounds all admissible buffered CDFs from above.
buffer_mismatch_bound <- function(distance, mass, target, metric = identity) {
  a <- buffer_distance_cdf(metric(distance), mass)
  b <- buffer_distance_cdf(metric(target$distance_m), target$mass)
  cuts <- sort(unique(c(a$distance, b$distance)))
  gap <- pmax(0, buffer_cdf_at(b, cuts) - buffer_cdf_at(a, cuts))
  sum(diff(cuts) * utils::head(gap, -1L))
}

# Describe the actual pooled objective using reconstructed memberships.
# Report elapsed time separately from the fingerprinted generation settings.
buffer_matching_diagnostics <- function(settings, planned, baseline, realized, mass, target, metric) {
  before <- buffer_wasserstein(baseline, mass, target, metric)
  after <- buffer_wasserstein(realized, mass, target, metric)
  bound_m <- buffer_mismatch_bound(baseline, mass, target)
  metre <- buffer_wasserstein(realized, mass, target)
  bound <- buffer_mismatch_bound(baseline, mass, target, metric)
  optimization <- planned$optimization
  tolerance <- max(optimization$tolerance, 64 * .Machine$double.eps * max(before, after, bound))
  if (bound_m > metre + 64 * .Machine$double.eps * max(bound_m, metre) ||
      bound > after + tolerance || (!is.null(optimization) && after > before + tolerance)) {
    stop("Reconstructed target-buffered distances violate the distribution matching objective.")
  }
  if (is.null(optimization)) {
    optimization <- list(method = "seeded_quantile_closest", classification = "legacy",
                         global_optimum = FALSE, status = "quantile_matching_complete")
  }
  c(list(matching = if (!identical(settings$matching, "distribution")) "quantile_closest" else "distribution",
         baseline = before, final = after,
         lower_bound_m = bound_m,
         lower_bound_transformed = bound,
         unit = if (settings$distance_transform == "identity") "m" else "1",
         tolerance = tolerance),
    optimization[setdiff(names(optimization), c("index", "tolerance"))])
}
