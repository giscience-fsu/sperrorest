# Task descriptors. Summarize local prediction geometry through neighbour
# distances, density and angular coverage in the task reference sample.

#' Describe local reference sampling density
#'
#' @inheritParams descriptor_neighbours
#' @param radii Distinct positive radii in metres, in requested order.
#'   Geographic radii must be at most half the Earth's circumference under
#'   the spherical distance convention.
#' @details A reference occurrence is counted when its distance is less than
#'   or equal to the radius. Repeated draws and distinct coincident observations
#'   count separately. Identity exclusion, if enabled, removes every occurrence
#'   with the query ID. Empty neighbourhoods have count and density zero.
#'
#'   Density is count divided by nominal area in square metres. This is a
#'   disc for projected grid distances and a spherical cap on a sphere with
#'   radius 6,371,010 m for geographic distances. No edge correction is applied.
#' @return Keyed count and density columns for each radius. The column suffix
#'   gives its position in radii. Column definitions record the corresponding
#'   radius and the units are count and count per square metre.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = c(0, 3, 6), y = c(0, 4, 8))
#'   target <- deployment_task(d, d[1, ], coords = c("x", "y"), crs = 3857,
#'     training = 2:3)
#'   characterize_tasks(target, descriptor_local_density, list(radii = c(5, 10)))$values
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [characterize_tasks()], [descriptor_neighbours()],
#'   [descriptor_angular_coverage()]
#' @export
descriptor_local_density <- function(batch, reference_model = NULL, radii,
                                     exclude_self = FALSE) {
  if (!is.numeric(radii) || is.object(radii) || !is.null(dim(radii)) ||
      !length(radii) || any(!is.finite(radii) | radii <= 0) || anyDuplicated(radii)) {
    stop("Supply distinct, finite positive radii in metres.")
  }
  query <- batch$prediction
  reference <- batch$reference
  eligible_at <- eligible_references(query, reference, exclude_self)
  context <- distance_context(query, reference, batch$distance_spec)
  if (context$geographic) {
    if (any(radii > pi * earth_radius_metres)) {
      stop("A geographic radius cannot exceed half the spherical circumference.")
    }
    area <- 4 * pi * (earth_radius_metres * sin(radii / (2 * earth_radius_metres)))^2
  } else {
    area <- pi * radii^2
  }
  if (any(!is.finite(area) | area <= 0)) {
    stop("Radii must yield finite positive neighbourhood areas.")
  }

  radius_order <- order(radii)
  sorted_radii <- radii[radius_order]
  counts <- matrix(0L, nrow = length(query$obs_id), ncol = length(radii))
  for (i in seq_along(query$obs_id)) {
    distance <- pair_metres(context, i, eligible_at(i))
    # Bin each distance at the first radius that includes it, then accumulate.
    # The last bin is beyond the largest radius and is dropped.
    bins <- findInterval(distance, sorted_radii, left.open = TRUE) + 1L
    counts[i, radius_order] <- cumsum(tabulate(bins, nbins = length(radii)))
  }

  density <- sweep(counts, 2, area, "/")
  if (any(!is.finite(density))) {
    stop("The sampling density exceeds the representable range.")
  }
  labels <- seq_along(radii)
  colnames(counts) <- paste0("count_r", labels)
  colnames(density) <- paste0("density_r", labels, "_m2")
  values <- data.frame(task_id = batch$tasks$task_id, counts, density,
                       stringsAsFactors = FALSE)
  radii_text <- sprintf("%.17g m", radii)
  columns <- descriptor_columns(c(colnames(counts), colnames(density)),
    c(paste("Reference occurrences within", radii_text),
      paste("Reference occurrences per nominal square metre within", radii_text)),
    rep(c("count", "count/m^2"), each = length(radii)), "Zero for an empty neighbourhood")
  list(values = values, columns = columns)
}

#' Describe angular coverage of reference neighbours
#'
#' @inheritParams descriptor_neighbours
#' @param k Distinct positive neighbour counts, in requested order.
#' @details The first k eligible reference occurrences are selected by distance.
#'   Ties follow reference order and repeated occurrences are retained.
#'   Bearings are clockwise from grid north in projected coordinates or
#'   spherical initial bearings from true north in geographic coordinates.
#'   Coincident points have undefined bearings. Geographic antipodes and
#'   queries at the poles also have undefined bearings. Both statistics are
#'   NA for a count that includes an undefined bearing or has fewer than k
#'   neighbours. Undefined bearings are not replaced with more distant points.
#'
#'   The maximum gap includes the wraparound from the last direction to the
#'   first. Mean resultant length is the magnitude of the mean unit vector,
#'   from zero for balanced directions to one for identical directions.
#'   A single valid direction has gap 360 degrees and resultant length one.
#' @return Keyed maximum angle gap in degrees and dimensionless mean
#'   resultant length columns for each requested neighbour count.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = c(0, 1, -1), y = 0)
#'   target <- deployment_task(d, d[1, ], coords = c("x", "y"), crs = 3857,
#'     training = 2:3)
#'   characterize_tasks(target, descriptor_angular_coverage, list(k = 1:2))$values
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Mardia, K. V. and Jupp, P. E. (1999). Directional Statistics. Wiley.
#' \doi{10.1002/9780470316979}
#' @seealso [characterize_tasks()], [descriptor_neighbours()],
#'   [descriptor_local_density()]
#' @export
descriptor_angular_coverage <- function(batch, reference_model = NULL, k,
                                        exclude_self = FALSE) {
  if (!is.numeric(k) || is.object(k) || !is.null(dim(k)) || !length(k) ||
      any(!is.finite(k) | k < 1 | k != floor(k) | k > .Machine$integer.max) ||
      anyDuplicated(k)) {
    stop("Supply distinct positive integer neighbour counts.")
  }
  query <- batch$prediction
  reference <- batch$reference
  eligible_at <- eligible_references(query, reference, exclude_self)
  context <- distance_context(query, reference, batch$distance_spec)
  if (context$geographic) {
    query_xy <- as.matrix(context$query) * pi / 180
    reference_xy <- as.matrix(context$reference) * pi / 180
  } else {
    query_xy <- context$query
    reference_xy <- context$reference
  }

  gap <- resultant <- matrix(NA_real_, nrow = length(query$obs_id), ncol = length(k))
  max_k <- max(k)
  for (i in seq_along(query$obs_id)) {
    eligible <- eligible_at(i)
    requested <- which(k <= length(eligible))
    if (!length(requested)) {
      next
    }
    distance <- pair_metres(context, i, eligible)
    nearest <- eligible[order(distance, eligible)[seq_len(min(max_k, length(eligible)))]]
    bearings <- neighbour_bearings(query_xy[i, ], reference_xy[nearest, , drop = FALSE],
                                  context$geographic)
    sin_sum <- cumsum(sin(bearings))
    cos_sum <- cumsum(cos(bearings))
    for (j in requested) {
      count <- k[j]
      if (!is.na(sin_sum[count])) {
        directions <- sort(bearings[seq_len(count)])
        gap[i, j] <- max(diff(c(directions, directions[1] + 2 * pi))) * 180 / pi
        resultant[i, j] <- min(1, sqrt(sin_sum[count]^2 + cos_sum[count]^2) / count)
      }
    }
  }

  labels <- as.integer(k)
  colnames(gap) <- paste0("max_gap_k", labels, "_deg")
  colnames(resultant) <- paste0("resultant_k", labels)
  values <- data.frame(task_id = batch$tasks$task_id, gap, resultant,
                       stringsAsFactors = FALSE)
  columns <- descriptor_columns(c(colnames(gap), colnames(resultant)),
    c(paste("Maximum circular gap among the first", labels, "reference directions"),
      paste("Mean resultant length of the first", labels, "reference directions")),
    rep(c("degree", "1"), each = length(k)), "NA for insufficient neighbours or undefined bearings")
  list(values = values, columns = columns)
}

# Calculate directions to retained neighbours, accounting for coordinate
# conventions and degenerate geographic directions.
neighbour_bearings <- function(query, reference, geographic) {
  dx <- reference[, 1] - query[1]
  dy <- reference[, 2] - query[2]
  if (geographic) {
    latitude <- reference[, 2]
    tol <- 8 * .Machine$double.eps
    if (abs(cos(query[2])) <= tol) {
      return(rep(NA_real_, nrow(reference)))
    }
    east <- sin(dx) * cos(latitude)
    north <- cos(query[2]) * sin(latitude) - sin(query[2]) * cos(latitude) * cos(dx)
    undefined <- abs(east) <= tol & abs(north) <= tol
  } else {
    east <- dx
    north <- dy
    undefined <- dx == 0 & dy == 0
  }
  bearing <- atan2(east, north) %% (2 * pi)
  bearing[undefined] <- NA_real_
  bearing
}
