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

# Index empirical deployment mass once. Interpolate the integral J between
# support points, extrapolating at unit slope after the last jump. The
# constant interpolant for the inverse uses binary search even on R 4.1.
buffer_target_primitive <- function(target) {
  take <- !duplicated(target$distance, fromLast = TRUE)
  x <- target$distance[take]
  probability <- target$cumulative[take]
  last <- x[length(x)]
  # Remove rounded-away jumps from the inverse to keep probability knots unique.
  positive <- !duplicated(c(0, probability))[-1L]
  inverse <- stats::approxfun(c(0, probability[positive]), c(x[1L], x[positive]),
    method = "constant", f = 1, rule = 2, ties = "ordered")
  area <- c(0, cumsum(diff(x) * utils::head(probability, -1L)))
  interpolate <- if (length(x) > 1L) {
    stats::approxfun(x, area, rule = 2, ties = "ordered")
  }
  # Return the integral of the CDF on [0, point].
  integral <- function(point) {
    if (is.null(interpolate)) {
      return(pmax(0, point - last))
    }
    interpolate(point) + pmax(0, point - last)
  }
  # The sign of p - F changes only once, at the generalized inverse.
  absolute <- function(point, p, area_at_point = integral(point)) {
    p <- pmax(0, pmin(1, p))
    crossing <- inverse(p)
    z <- pmin(point, crossing)
    area_at_point - p * point + 2 * (p * z - integral(z))
  }
  list(quantile = inverse, cdf = buffer_step_lookup(x, probability),
       absolute = absolute)
}

# Cache the sorted support in a constant interpolator. This avoids checking
# the whole deployment vector for sortedness on each coordinate visit.
buffer_step_lookup <- function(x, probability) {
  if (length(x) == 1L) {
    return(function(point) as.numeric(point >= x))
  }
  stats::approxfun(x, probability, method = "constant", yleft = 0, yright = 1,
                    ties = "ordered")
}

# Evaluate all common guards of a split up to one shared additive constant.
# Sort each column with its own masses because the test sites can change order.
# For the other tasks, H_p at each jump corrects the integral to its left.
buffer_group_costs <- function(candidates, mass, other, other_mass, target) {
  if (is.null(target$absolute)) {
    target <- buffer_target_primitive(target)
  }
  keep <- mass > 0
  if (!any(keep)) {
    return(numeric(ncol(candidates)))
  }
  candidates <- candidates[keep, , drop = FALSE]
  mass <- mass[keep]
  k <- length(mass)
  n <- ncol(candidates)
  if (k > 1L) {
    ordered <- order(rep(seq_len(n), each = k), as.vector(candidates), method = "radix")
    weights <- matrix(mass[(ordered - 1L) %% k + 1L], k)
    candidates <- matrix(candidates[ordered], k)
    for (i in 2:k) {
      weights[i, ] <- weights[i - 1L, ] + weights[i, ]
    }
    weights[k, ] <- sum(mass)
    before <- rbind(0, weights[-k, , drop = FALSE])
  } else {
    weights <- matrix(mass, 1L, n)
    before <- matrix(0, 1L, n)
  }
  active <- which(other_mass > 0)
  sorted <- active[order(other[active], method = "radix")]
  cuts <- other[sorted]
  level <- c(0, cumsum(other_mass[sorted]))
  points <- as.vector(candidates)
  position <- findInterval(points, cuts) + 1L
  score <- numeric(length(points))
  # A shift is a possible mass prefix within this group. At each cut, the
  # difference of consecutive H values joins adjacent primitives continuously.
  for (shift in unique(c(before, weights))) {
    idx <- which(before == shift | weights == shift)
    if (!length(idx)) {
      next
    }
    p <- level + shift
    correction <- c(0, cumsum(target$absolute(cuts, utils::head(p, -1L)) -
                              target$absolute(cuts, p[-1L])))
    j <- position[idx]
    value <- correction[j] + target$absolute(points[idx], p[j])
    score[idx] <- score[idx] + value * ((before[idx] == shift) - (weights[idx] == shift))
  }
  colSums(matrix(score, k))
}

# Validate public controls independently of the size of the implicit search.
# The assignment matrix has its own quadratic row limit.
buffer_matching_limits <- function(control = list()) {
  defaults <- list(candidate_mode = "auto", strategy = "rank", candidate_entries = 1e7, candidate_budget = 128L,
                   assignment_rows = 2000L, sweeps = 8L, coordinate_work = 2e8)
  if (!is.list(control) || is.object(control) || anyDuplicated(names(control)) ||
      (length(control) && (is.null(names(control)) || !all(names(control) %in% names(defaults))))) {
    stop("matching_control must be a named list of distinct supported settings.")
  }
  defaults[names(control)] <- control
  mode <- defaults$candidate_mode
  if (!is.character(mode) || length(mode) != 1L || !mode %in% c("auto", "exhaustive", "budgeted")) {
    stop("candidate_mode must be auto, exhaustive or budgeted.")
  }
  strategy <- defaults$strategy
  if (!is.character(strategy) || length(strategy) != 1L || !strategy %in% c("rank", "hybrid")) {
    stop("strategy must be rank or hybrid.")
  }
  for (key in setdiff(names(defaults), c("candidate_mode", "strategy"))) {
    x <- defaults[[key]]
    minimum <- if (key == "candidate_budget") 3 else if (key == "assignment_rows") 0 else 1
    maximum <- if (key == "assignment_rows") 2000 else .Machine$integer.max
    if (!is.numeric(x) || is.object(x) || !is.null(dim(x)) || length(x) != 1L ||
        !is.finite(x) || x < minimum || x > maximum || x != floor(x)) {
      stop(key, " must be a whole number between ", minimum, " and ", maximum, ".")
    }
    defaults[[key]] <- as.integer(x)
  }
  defaults$tolerance <- 64 * .Machine$double.eps
  defaults
}

# Work in complete canonical sweeps. Bound the effort for each split by the
# number of candidate vectors inspected, including refinement probes.
buffer_stream_descent <- function(population, masses, target, limits) {
  weights <- unlist(masses, use.names = FALSE)
  weights <- weights / sum(weights)
  sizes <- lengths(masses)
  rows <- split(seq_along(weights), rep(seq_along(sizes), sizes))
  current <- population$minimum
  selected <- rep(1L, length(rows))
  evaluated <- 0
  sampled <- FALSE
  status <- "sweep_limit"
  visits <- population$visits
  active <- which(visits > 0L)
  radii <- numeric(length(visits))
  chosen <- population$first
  sweep_cost <- sum(as.double(visits))
  if (sweep_cost > limits$coordinate_work) {
    stop("Insufficient coordinate_work for one complete sweep. Increase coordinate_work ",
         "or use budgeted matching with a smaller candidate_budget.")
  }
  completed <- 0L
  for (iteration in seq_len(limits$sweeps)) {
    if (evaluated + sweep_cost > limits$coordinate_work) {
      status <- "work_limit"
      break
    }
    changed <- FALSE
    for (i in active) {
      path <- population$generate(i)
      old <- selected[i]
      ranks <- if (visits[i] < population$count[i]) {
        sampled <- TRUE
        buffer_shortlist(path, old, visits[i], population$metric, target, limits$strategy)
      } else {
        seq_len(population$count[i])
      }
      at <- rows[[i]]
      distances <- buffer_guard_values(path, ranks)
      values <- population$metric(distances)
      evaluated <- evaluated + length(ranks)
      score <- buffer_group_costs(values, weights[at], current[-at], weights[-at], target)
      incumbent <- score[match(old, ranks)]
      tied <- which(score <= min(score) + limits$tolerance & score <= incumbent)
      best <- tied[1L]
      if (score[best] < incumbent - limits$tolerance ||
          (ranks[best] < old && score[best] <= incumbent)) {
        selected[i] <- ranks[best]
        current[at] <- values[, best]
        # Keep just the winning column in metres to avoid re-sorting the
        # geometry after descent or inverting the transformed objective.
        chosen[at] <- distances[, best]
        radii[i] <- path$radius[selected[i]]
        changed <- TRUE
      }
    }
    completed <- iteration
    if (!changed) {
      status <- if (sampled) "shortlist_stationary" else "coordinate_stationary"
      break
    }
  }
  list(index = selected, chosen = chosen, radii = radii, iterations = completed, completed_sweeps = completed,
       status = status, evaluated_candidates = evaluated, subsampled = sampled,
       method = "coordinate_descent", global_optimum = FALSE,
       search = if (sampled) "budgeted_coordinate" else "exhaustive_coordinate")
}

# Exact assignment needs just the dense cost matrix and the best rank
# indices for each row. Candidate geometry is discarded after each row.
buffer_stream_assignment <- function(population, eligible, target) {
  n <- length(eligible)
  rank <- (0:n) / n
  middle <- (seq_len(n) - .5) / n
  median <- target$distance[findInterval(middle, target$cumulative) + 1L]
  integral <- buffer_quantile_integral(target)
  cost <- matrix(0, n, n)
  choices <- vector("list", n)
  for (j in seq_len(n)) {
    i <- eligible[j]
    path <- population$generate(i)
    values <- population$metric(buffer_guard_values(path, seq_len(population$count[i])))
    distinct <- which(!duplicated(as.vector(values)))
    row <- buffer_rank_costs(values[distinct], rank, median, target, integral)
    cost[j, ] <- row$cost - min(row$cost)
    choices[[j]] <- distinct[row$index]
  }
  assignment <- as.integer(clue::solve_LSAP(cost))
  selected <- rep(1L, length(population$count))
  selected[eligible] <- vapply(seq_along(assignment), function(j) {
    choices[[j]][assignment[j]]
  }, integer(1))
  list(index = selected, method = "linear_assignment", global_optimum = TRUE,
       iterations = 1L, completed_sweeps = 0L, status = "optimal", subsampled = FALSE,
       search = "global_assignment", evaluated_candidates = sum(as.double(population$count[eligible])))
}

# A geometry pass supplies the starting distances and the scale. Only the
# active split needs space for candidate vectors, including any guard probes.
buffer_select_distribution <- function(generate, masses, target, metric, limits) {
  sizes <- lengths(masses)
  minimum <- upper <- numeric(sum(sizes))
  count <- integer(length(sizes))
  offset <- 0L
  maximum <- 0
  for (i in seq_along(sizes)) {
    path <- generate(i)
    count[i] <- length(path$radius)
    ends <- buffer_guard_values(path, unique(c(1L, count[i])))
    minimum[offset + seq_len(sizes[i])] <- ends[, 1L]
    upper[offset + seq_len(sizes[i])] <- ends[, ncol(ends)]
    maximum <- max(maximum, ends)
    offset <- offset + sizes[i]
  }
  positive <- target$mass > 0
  y <- metric(target$distance_m[positive])
  scale <- max(1e-300, y, metric(maximum))
  # Scale costs consistently across all coordinates and assignment rows.
  normalize <- function(x) metric(x) / scale
  deployment <- buffer_distance_cdf(y / scale, target$mass[positive])
  weights <- unlist(masses, use.names = FALSE)
  eligible <- which(weights > 0)
  singleton <- all(sizes == 1L)
  mode <- limits$candidate_mode
  # Fixed guards and zero-mass groups require no coordinate scoring. The
  # assignment solver has a separate row cap and consumes no sweep budget.
  visits <- count
  visits[count == 1L | !vapply(masses, function(w) any(w > 0), logical(1))] <- 0L
  capacity <- floor(limits$candidate_entries / sizes)
  fits <- all(visits <= capacity)
  exact <- singleton && length(eligible) <= limits$assignment_rows &&
    length(unique(weights[eligible])) == 1L && mode != "budgeted" && fits
  reason <- if (exact) {
    "assignment_eligible"
  } else if (mode != "auto") {
    "explicit_mode"
  } else if (!fits) {
    "split_workspace"
  } else if (sum(as.double(visits)) > limits$coordinate_work) {
    "coordinate_work"
  } else {
    "full_sweep_fits"
  }
  budgeted <- mode == "budgeted" || reason %in% c("split_workspace", "coordinate_work")
  if (budgeted) {
    required <- pmin(visits, 3L)
    if (any(required > capacity)) {
      stop("Increase candidate_entries to hold both endpoints and the incumbent per active split.")
    }
    visits <- pmin(visits, limits$candidate_budget, capacity)
    # Share scarce work evenly across active splits in automatic mode.
    # An explicit budget remains a user choice, including the sweep check.
    if (mode == "auto" && sum(as.double(visits)) > limits$coordinate_work) {
      per_split <- floor(limits$coordinate_work / sum(visits > 0L))
      visits <- pmin(visits, pmax(required, per_split))
    }
  }
  needed <- if (exact) count else pmax(1L, visits)
  if (any(as.double(sizes) * needed > limits$candidate_entries)) {
    stop("One split exceeds candidate_entries. Increase the split workspace or use auto mode.")
  }
  population <- list(generate = generate, minimum = normalize(minimum), count = count,
                     first = minimum, visits = visits, metric = normalize)
  solution <- if (exact) {
    buffer_stream_assignment(population, eligible, deployment)
  } else {
    buffer_stream_descent(population, masses, buffer_target_primitive(deployment), limits)
  }
  solution$selection_reason <- reason
  solution$strategy <- if (solution$subsampled) limits$strategy else "none"
  # Endpoints are needed for diagnostics even when no guard changes.
  solution$first <- minimum
  solution$last <- upper
  solution$counts <- count
  solution$potential_candidates <- sum(as.double(count))
  solution$potential_entries <- sum(as.double(sizes) * count)
  solution$peak_candidate_entries <- max(as.double(sizes) * needed)
  solution$tolerance <- limits$tolerance * scale
  solution
}

# Add the irreducible mismatch from insufficient short-distance mass. The
# unbuffered CDF bounds all admissible buffered CDFs from above.
buffer_mismatch_bound <- function(distance, mass, target, metric = identity, invert = FALSE) {
  a <- buffer_distance_cdf(metric(distance), mass)
  b <- buffer_distance_cdf(metric(target$distance_m), target$mass)
  cuts <- sort(unique(c(a$distance, b$distance)))
  gap <- buffer_cdf_at(b, cuts) - buffer_cdf_at(a, cuts)
  gap <- pmax(0, if (invert) -gap else gap)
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
  if (!is.null(optimization)) {
    optimization$envelope_m <- bound_m + buffer_mismatch_bound(planned$tasks$maximum_attainable_m, mass, target, invert = TRUE)
    optimization$envelope_transformed <- bound + buffer_mismatch_bound(
      planned$tasks$maximum_attainable_m, mass, target, metric, invert = TRUE)
  }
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
         baseline = before, final = after, baseline_m = buffer_wasserstein(baseline, mass, target), final_m = metre,
         lower_bound_m = bound_m,
         lower_bound_transformed = bound,
         unit = if (settings$distance_transform == "identity") "m" else "1",
         tolerance = tolerance),
    optimization[setdiff(names(optimization), c("index", "tolerance"))])
}
