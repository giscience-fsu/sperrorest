# Stream feasible guards from the same spatial lags used to reconstruct
# compact buffered memberships. A rank counts complete exclusions of tied
# distance blocks. Rank one always denotes the policy-specific baseline.

# Keep the closest permissible training set at each tied threshold. The
# unbuffered observation policy admits a separate inclusive zero guard.
buffer_guard_path <- function(distance, lag, min_train) {
  ordered <- order(lag, method = "radix")
  sorted <- lag[ordered]
  removed <- c(0L, which(!duplicated(sorted, fromLast = TRUE)))
  removed <- removed[removed <= length(lag) - min_train]
  list(distance = distance, ordered = ordered, removed = removed,
       radius = c(0, sorted[removed[-1L]]), size = nrow(distance))
}

# Each column is one common guard. Accumulate minima over the disjoint
# retained segments between requested ranks, never a full vector per guard.
buffer_guard_values <- function(path, ranks) {
  starts <- path$removed[ranks] + 1L
  if (path$size == 1L) {
    return(matrix(path$distance[path$ordered[starts]], 1L))
  }
  if (length(ranks) == 1L) {
    keep <- path$ordered[starts:length(path$ordered)]
    return(matrix(apply(path$distance[, keep, drop = FALSE], 1L, min), ncol = 1L))
  }
  # Reverse the retained columns. A segment minimum followed by a cumulative
  # minimum yields suffix minima at the requested ranks only.
  suffix <- rev(path$ordered[starts[1L]:length(path$ordered)])
  ends <- rev(length(path$ordered) - starts + 1L)
  segment <- rep.int(seq_along(ends), diff(c(0L, ends)))
  result <- matrix(0, path$size, length(ranks))
  for (i in seq_len(path$size)) {
    values <- path$distance[i, suffix]
    if (length(ends) == length(values)) {
      result[i, ] <- rev(cummin(values))
    } else {
      # The last value in each reversed segment is its accumulated minimum.
      minima <- tapply(values, segment, min)
      result[i, ] <- rev(cummin(as.numeric(minima)))
    }
  }
  result
}

# Interleave representatives from several ordered sets, retaining endpoints
# and the incumbent first. Earlier guards retain more training observations.
buffer_interleave <- function(sets, count, incumbent, budget) {
  width <- max(lengths(sets))
  grid <- vapply(sets, function(x) x[seq_len(width)], integer(width))
  indices <- unique(c(1L, count, incumbent, as.vector(t(grid))))
  sort(utils::head(indices[!is.na(indices)], budget))
}

# Select candidate ranks directly. For grouped guards, lag is only a proxy.
# A second pass uses actual per-task attainable jumps, including large gaps
# and intervals with high deployment mass, to refine the initial mesh.
buffer_shortlist <- function(path, incumbent, budget, metric, target, strategy) {
  count <- length(path$radius)
  if (count <= budget) {
    return(seq_len(count))
  }
  rank_grid <- unique(as.integer(round(seq(1, count, length.out = budget))))
  if (strategy == "rank") {
    # The grid already spans both endpoints. Reserve the incumbent's slot
    # by dropping the last interior rank only when the grid misses it.
    if (!incumbent %in% rank_grid) {
      rank_grid[budget - 1L] <- incumbent
      rank_grid <- sort.int(rank_grid, method = "radix")
    }
    return(rank_grid)
  }
  width <- max(2L, floor(budget / 5))
  anchor <- target$quantile(seq(0, 1, length.out = width))
  proxy <- metric(if (path$size == 1L) path$distance[path$ordered[path$removed + 1L]] else path$radius)
  # Bracket both deployment quantiles and uniformly spaced transformed lags.
  bracket <- function(x) {
    at <- findInterval(x, proxy)
    as.integer(pmax(1L, pmin(count, as.vector(rbind(at, at + 1L)))))
  }
  regular <- bracket(seq(proxy[1L], proxy[count], length.out = width))
  gaps <- order(diff(proxy), decreasing = TRUE, method = "radix")
  coarse <- buffer_interleave(list(rank_grid, regular, bracket(anchor), gaps, gaps + 1L),
                             count, incumbent, max(3L, floor(budget * .65)))
  if (length(coarse) >= budget) {
    return(coarse)
  }
  # For each task, identify gaps in the attainable vectors rather than just
  # in the common threshold. Refine both large jumps and CDF-heavy intervals.
  probes <- metric(buffer_guard_values(path, coarse))
  left <- utils::head(coarse, -1L)
  right <- utils::tail(coarse, -1L)
  jump <- probability <- numeric(length(left))
  for (i in seq_len(path$size)) {
    jump <- pmax(jump, diff(probes[i, ]))
    probability <- pmax(probability, diff(target$cdf(probes[i, ])))
  }
  middle <- as.integer(floor((left + right) / 2))
  open <- which(right - left > 1L)
  gap_rank <- middle[open[order(jump[open], decreasing = TRUE)]]
  mass_rank <- middle[open[order(probability[open], decreasing = TRUE)]]
  extra <- buffer_interleave(list(mass_rank, gap_rank, rank_grid), count, incumbent,
                             budget - length(coarse) + 3L)
  sort(utils::head(unique(c(coarse, extra, rank_grid)), budget))
}
