# Observation data and spatial distances. Construct identity-preserving views
# of ordinary and spatial observations. Native objects retain their geometry,
# while attribute and coordinate views serve model inputs and spatial
# descriptors.

# All views share row positions. IDs are unique at ingestion. A subset can have
# repeated IDs, e.g. a bootstrap training sample. Native input retains its fields.
observation_registry <- function(data, coords = NULL, id = NULL, crs = NULL) {
  is_spatial <- inherits(data, c("sf", "SpatVector", "SpatialPointsDataFrame"))
  native <- data
  xy <- NULL
  if (is_spatial) {
    if (!is.null(coords) || !is.null(crs)) {
      stop("Spatial inputs supply coordinates and CRS through their geometry.")
    }
    if (inherits(data, "SpatVector")) {
      if (terra::geomtype(data) != "points") {
        stop("Expected point geometry.")
      }
      native <- terra::wrap(data)
    }
    geometry <- sf::st_geometry(sf::st_as_sf(data))
    if (!inherits(geometry, "sfc_POINT") || any(sf::st_is_empty(geometry))) {
      stop("Expected one nonempty POINT per observation.")
    }
    xy <- sf::st_coordinates(geometry)
    crs <- sf::st_crs(geometry)
    if (inherits(data, "sf")) {
      attributes <- sf::st_drop_geometry(data)
      # sf permits additional, inactive geometry columns.
      attributes <- attributes[!vapply(attributes, inherits, logical(1), "sfc")]
    } else if (inherits(data, "SpatVector")) {
      # terra returns a 0-by-0 frame for points with no attribute fields.
      if (ncol(data) == 0L) {
        attributes <- data.frame(row.names = seq_len(nrow(data)))
      } else {
        attributes <- as.data.frame(data)
      }
    } else {
      attributes <- data@data
    }
  } else {
    if (!is.data.frame(data)) {
      stop("Expected a data.frame, sf POINT, SpatVector points or SpatialPointsDataFrame.")
    }
    attributes <- as.data.frame(data)
    if (is.null(coords)) {
      if (!is.null(crs)) {
        stop("Supply coordinate columns with crs, or omit both for nonspatial data.")
      }
    } else {
      if (!is.character(coords) || length(coords) != 2L || anyDuplicated(coords) ||
          !all(coords %in% names(data))) {
        stop("Specify two distinct coordinate column names.")
      }
      # Accept an ordinary numeric coordinate column and reject classed or
      # matrix-valued attributes.
      numeric_coordinate <- function(x) {
        is.numeric(x) && !is.object(x) && is.null(dim(x))
      }
      if (!all(vapply(attributes[coords], numeric_coordinate, logical(1)))) {
        stop("Supply plain numeric coordinates expressed in the declared CRS units.")
      }
      xy <- as.matrix(attributes[coords])
      attributes <- attributes[!names(attributes) %in% coords]
      if (!is.null(crs)) {
        crs <- sf::st_crs(crs)
        if (is.na(crs)) {
          stop("Unrecognised CRS.")
        }
      }
    }
  }
  if (!is.null(xy) && (!is.numeric(xy) || ncol(xy) != 2L || nrow(xy) != nrow(data) ||
      any(!is.finite(xy)))) {
    stop("Expected two finite XY coordinates per observation.")
  }
  if (anyDuplicated(names(data))) {
    stop("Attribute and coordinate names must be unique.")
  }
  if (!is.null(xy)) {
    storage.mode(xy) <- "double"
    xy <- unname(xy)
    colnames(xy) <- c("x", "y")
  }
  attributes <- as.data.frame(attributes)
  id_scope <- NULL
  if (is.null(id)) {
    obs_id <- as.character(seq_len(nrow(data)))
    # Independent registries may both have a local row 1. This scope token
    # survives subsetting and serialization. No file is created.
    id_scope <- tempfile("sperrorest-registry-")
  } else {
    if (!is.character(id) || length(id) != 1L || !id %in% names(attributes)) {
      stop("Supply the name of an observation ID attribute.")
    }
    key <- attributes[[id]]
    if (!(is.character(key) || is.factor(key) || is.numeric(key)) ||
        !is.null(dim(key)) || anyNA(key) ||
        (is.numeric(key) && any(!is.finite(key)))) {
      stop("Observation IDs must be finite numbers or nonmissing labels.")
    }
    obs_id <- as.character(key)
    if (any(!nzchar(obs_id)) || anyDuplicated(obs_id)) {
      stop("Observation IDs must be nonempty and unique.")
    }
    attributes[[id]] <- NULL
  }
  list(obs_id = obs_id, id_scope = id_scope, attributes = attributes,
       xy = xy, crs = crs, native = native, coord_names = coords)
}

# Subset coordinates in occurrence order, preserving the explicit absence of
# geometry for nonspatial registries.
geometry_rows <- function(xy, index) {
  if (is.null(xy)) {
    return(NULL)
  }
  xy[index, , drop = FALSE]
}

# Fail before invoking a spatial operation on a nonspatial registry and direct
# callers to supply coordinates or native point geometry.
require_spatial_geometry <- function(registry, operation) {
  if (is.null(registry$xy)) {
    stop(operation, " requires spatial coordinates. Supply coords or native point geometry.",
         call. = FALSE)
  }
}

# Recover the original native object; unpack terra vectors and make their
# methods available on worker processes.
registry_native <- function(registry) {
  if (inherits(registry$native, "PackedSpatVector")) {
    return(terra::unwrap(registry$native))
  }
  # Native methods may not yet be registered after crossing a worker boundary.
  if (inherits(registry$native, "SpatialPointsDataFrame")) {
    loadNamespace("sp")
  }
  if (inherits(registry$native, "sf")) {
    loadNamespace("sf")
  }
  registry$native
}

# Validate finite, whole, one-based row positions without sorting or
# discarding repeated draws.
check_positions <- function(index, size) {
  if (!is.numeric(index) || !is.null(dim(index)) || any(!is.finite(index)) ||
      any(index != floor(index) | index < 1 | index > size)) {
    stop("Expected finite integer positions within the view.")
  }
}
