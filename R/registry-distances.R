# Observation data and spatial distances. Check CRS compatibility and compute
# metric distances between registry positions. Neighbour queries retain
# occurrence order to break ties and support repeated training draws. The
# planar primitive returns distances in the input coordinate units.

# Spherical radius shared by distances and the nominal neighbourhood area.
earth_radius_metres <- 6371010

# Check CRS and units once per characterization where the inputs share a CRS
# pair. The distance context only prepares the coordinates of the active batch.
spatial_distance_spec <- function(crs, reference_crs) {
  loadNamespace("sf")
  if (is.null(crs) || is.na(crs) || is.null(reference_crs) || is.na(reference_crs)) {
    stop("Distance calculations require a known CRS on both views.")
  }
  if (!(crs == reference_crs)) {
    stop("Incompatible CRS. Transform inputs explicitly before calculating distances.")
  }
  if (isTRUE(crs$IsGeographic)) {
    return(list(crs = crs, geographic = TRUE))
  }
  if (!startsWith(crs$wkt, "PROJCRS[")) {
    stop("Expected a horizontal projected or geographic CRS.")
  }
  metres_per_unit <- as.numeric(units::set_units(crs$ud_unit, "m", mode = "standard"))
  list(geographic = FALSE, metres_per_unit = metres_per_unit)
}

# Prepare paired coordinate views and a common metric specification for
# distance calculations, using spherical points only for geographic input.
distance_context <- function(query, reference, spec = NULL) {
  require_spatial_geometry(query, "Spatial distances")
  require_spatial_geometry(reference, "Spatial distances")
  if (is.null(spec)) {
    spec <- spatial_distance_spec(query$crs, reference$crs)
  }
  if (spec$geographic) {
    # Convert the registry XY view to spherical longitude and latitude through
    # CRS84, retaining a valid empty point vector for empty inputs.
    to_sphere <- function(xy) {
      if (!nrow(xy)) {
        return(s2::s2_lnglat(numeric(), numeric()))
      }
      points <- sf::st_as_sf(as.data.frame(xy), coords = c("x", "y"), crs = spec$crs)
      lonlat <- sf::st_coordinates(sf::st_transform(points, "OGC:CRS84"))
      if (nrow(lonlat) != nrow(xy) || any(!is.finite(lonlat)) ||
          any(abs(lonlat[, 2]) > 90)) {
        stop("Invalid geographic coordinates.")
      }
      s2::s2_lnglat(lonlat[, 1], lonlat[, 2])
    }
    spec$query <- to_sphere(query$xy)
    spec$reference <- to_sphere(reference$xy)
  } else {
    spec$query <- query$xy
    spec$reference <- reference$xy
  }
  spec
}

# Inputs are ordered pairs, or one query point with several reference points.
pair_metres <- function(context, i, j) {
  if (!length(i) || !length(j)) {
    return(numeric())
  }
  if (context$geographic) {
    return(s2::s2_distance(context$query[i], context$reference[j], radius = earth_radius_metres))
  }
  planar_pair_distance(context$query[i, 1], context$query[i, 2],
                       context$reference[j, 1], context$reference[j, 2]) *
    context$metres_per_unit
}

# Select reference occurrences eligible for neighbour search, using shared
# identity to exclude self when requested.
eligible_references <- function(query, reference, exclude_self) {
  if (!is.logical(exclude_self) || length(exclude_self) != 1L || is.na(exclude_self)) {
    stop("exclude_self must be TRUE or FALSE.")
  }
  if (exclude_self && !identical(query$id_scope, reference$id_scope)) {
    stop("Identity exclusion requires shared supplied IDs or views of the same registry.")
  }
  candidates <- seq_along(reference$obs_id)
  function(i) {
    if (exclude_self) {
      return(candidates[reference$obs_id != query$obs_id[i]])
    }
    candidates
  }
}

# Each requested rank counts reference occurrences. Equal distances resolve in
# reference-view order. An unavailable rank retains its row with missing values.
registry_neighbours <- function(query, reference, ranks = 1L, exclude_self = FALSE,
                                spec = NULL) {
  if (!is.numeric(ranks) || !length(ranks) || !is.null(dim(ranks)) ||
      any(!is.finite(ranks)) || any(ranks < 1 | ranks != floor(ranks)) ||
      anyDuplicated(ranks)) {
    stop("Supply distinct positive integer ranks.")
  }
  eligible_references_at <- eligible_references(query, reference, exclude_self)
  context <- distance_context(query, reference, spec)
  query_pos <- rep(seq_along(query$obs_id), each = length(ranks))
  result <- data.frame(query_pos = query_pos, query_id = query$obs_id[query_pos],
                       rank = rep(ranks, times = length(query$obs_id)),
                       stringsAsFactors = FALSE)
  # Fill local vectors so the loop does not copy data-frame columns per query.
  reference_pos <- rep(NA_integer_, length(query_pos))
  distance_m <- rep(NA_real_, length(query_pos))
  for (i in seq_along(query$obs_id)) {
    eligible <- eligible_references_at(i)
    distance <- pair_metres(context, i, eligible)
    selected <- order(distance, eligible)[ranks]
    rows <- (i - 1) * length(ranks) + seq_along(ranks)
    reference_pos[rows] <- eligible[selected]
    distance_m[rows] <- distance[selected]
  }
  result$reference_pos <- reference_pos
  result$reference_id <- reference$obs_id[reference_pos]
  result$distance_m <- distance_m
  result
}

# Elementwise planar distances in the input coordinate units. Callers supply
# aligned pairs, or one point against a vector of candidates. Pair order and
# multiplicity are preserved so each caller can apply its own selection rule.
planar_pair_distance <- function(x, y, reference_x, reference_y) {
  sqrt((x - reference_x)^2 + (y - reference_y)^2)
}
