# Design, task populations and membership. Record the origin of the partition,
# compact storage, generation settings and scientific design identity.
# Preserve earlier fingerprint representations for replay.

# Hash only explicitly constructed payloads. Version 2 XDR serializes these
# primitive vectors and lists without host endianness or a native pointer.
design_fingerprint <- function(domain, payload) {
  bytes <- serialize(list("sperrorest", 1L, domain, payload), NULL, version = 2L)
  # The 14-byte XDR v2 header contains the writer R version. The payload
  # already carries our schema version and domain.
  digest::digest(bytes, algo = "sha256", serialize = FALSE, skip = 14L)
}

# Convert text to UTF-8 before hashing and reject byte-only encodings whose
# characters are not defined.
canonical_text <- function(x) {
  x <- as.character(x)
  if (any(Encoding(x) == "bytes")) {
    stop("Byte-encoded labels and attributes cannot be fingerprinted.")
  }
  enc2utf8(x)
}

# Represent supported registry column types in reproducible typed form,
# retaining information such as factor levels and date classes.
canonical_attribute <- function(x, index, name) {
  attrs <- names(attributes(x))
  if (is.factor(x) && all(attrs %in% c("class", "levels", "names")) &&
      (identical(class(x), "factor") || identical(class(x), c("ordered", "factor")))) {
    return(list("factor", is.ordered(x), canonical_text(levels(x)),
                as.integer(x)[index]))
  }
  if (identical(class(x), "Date") && all(attrs %in% c("class", "names"))) {
    return(list("Date", canonical_attribute(as.double(x), index, name)))
  }
  if (identical(class(x), c("POSIXct", "POSIXt")) &&
      all(attrs %in% c("class", "tzone", "names"))) {
    return(list("POSIXct", canonical_text(attr(x, "tzone", exact = TRUE)),
                canonical_attribute(as.double(x), index, name)))
  }
  if (!all(attrs %in% "names") ||
      !typeof(x) %in% c("logical", "integer", "double", "character", "raw")) {
    stop("Unsupported attribute for dataset fingerprint: ", name, ".", call. = FALSE)
  }
  values <- unname(x[index])
  if (is.character(values)) {
    values <- canonical_text(values)
  }
  if (is.double(values)) {
    # Give all NaNs the same encoding, while preserving NA versus NaN.
    values[is.nan(values)] <- NaN
  }
  list(typeof(values), values)
}

# Assemble normalized IDs, typed columns and geometry for dataset identity,
# rejecting ambiguous keys and malformed registry contents.
registry_dataset_payload <- function(registry, index = seq_along(registry$obs_id)) {
  ids <- registry$obs_id
  attrs <- registry$attributes
  xy <- registry$xy
  if (!is.character(ids) || !length(ids) || anyNA(ids) || any(!nzchar(ids)) ||
      anyDuplicated(canonical_text(ids))) {
    stop("A design registry requires unique, nonempty observation IDs.")
  }
  if (!is.data.frame(attrs) || nrow(attrs) != length(ids) ||
      anyNA(names(attrs)) || any(!nzchar(names(attrs))) ||
      anyDuplicated(canonical_text(names(attrs)))) {
    stop("Registry attributes must align with observation IDs.")
  }
  if (!is.null(xy) && (!is.matrix(xy) || !is.numeric(xy) ||
      !identical(dim(xy), c(length(ids), 2L)) || any(!is.finite(xy)))) {
    stop("Registry attributes and finite XY coordinates must align with observation IDs.")
  }
  crs <- registry$crs
  if (is.null(xy) && (!is.null(crs) || !is.null(registry$coord_names) ||
                       inherits(registry$native, c("sf", "SpatialPointsDataFrame", "PackedSpatVector")))) {
    stop("A coordinate-free registry cannot declare a CRS or native point geometry.")
  }
  if (!is.null(crs) && !inherits(crs, "crs")) {
    stop("Expected an sf CRS or an unknown CRS.")
  }
  wkt <- if (is.null(crs)) NA_character_ else crs[["wkt"]]
  list(id_kind = if (is.null(registry$id_scope)) "supplied" else "generated",
       ids = canonical_text(ids[index]),
       xy = if (is.null(xy)) NULL else as.double(xy[index, , drop = FALSE]),
       crs_wkt = canonical_text(wkt),
       attribute_names = canonical_text(names(attrs)),
       attributes = lapply(seq_along(attrs), function(j) {
         canonical_attribute(attrs[[j]], index, names(attrs)[j])
       }))
}

# Hash the canonical registry data, including its row ordering, using the
# design fingerprint format.
dataset_fingerprint <- function(registry) {
  design_fingerprint("dataset", registry_dataset_payload(registry))
}

# Verify two registry datasets and, when permitted, produce an explicit
# position mapping by stable observation ID.
registry_compatibility <- function(original, candidate, allow_reorder = FALSE) {
  if (!identical(allow_reorder, TRUE) && !identical(allow_reorder, FALSE)) {
    stop("allow_reorder must be TRUE or FALSE.")
  }
  left <- registry_dataset_payload(original)
  right <- registry_dataset_payload(candidate)
  exact <- identical(left, right, num.eq = FALSE)
  original_positions <- seq_along(left$ids)
  if (exact) {
    return(list(match = "exact", original_to_candidate = original_positions))
  }
  if (!identical(left$id_kind, right$id_kind)) {
    stop("Incompatible observation ID policies.")
  }
  positions <- original_positions
  if (!identical(left$ids, right$ids)) {
    if (!allow_reorder || left$id_kind != "supplied") {
      stop("Observation order differs. Remapping requires explicit permission and supplied IDs.")
    }
    positions <- match(left$ids, right$ids)
    if (length(left$ids) != length(right$ids) || anyNA(positions)) {
      stop("Incompatible observation ID sets.")
    }
    right <- registry_dataset_payload(candidate, positions)
  }
  if (!identical(left$crs_wkt, right$crs_wkt)) {
    if (is.na(left$crs_wkt) || is.na(right$crs_wkt) ||
        !isTRUE(sf::st_crs(left$crs_wkt) == sf::st_crs(right$crs_wkt))) {
      stop("Incompatible dataset CRS.")
    }
    right$crs_wkt <- left$crs_wkt
  }
  if (!identical(left$xy, right$xy, num.eq = FALSE)) {
    stop("Incompatible dataset coordinates.")
  }
  if (!identical(left$attribute_names, right$attribute_names) ||
      !identical(left$attributes, right$attributes, num.eq = FALSE)) {
    stop("Incompatible dataset attributes, types or levels.")
  }
  list(match = if (identical(positions, original_positions)) "compatible" else "remapped",
       original_to_candidate = positions)
}
