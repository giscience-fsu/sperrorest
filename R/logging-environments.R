# Execution logging and environment records. Capture and deduplicate
# computational environments across processes, keeping runtime details
# separate from scientific identity.

# Capture the selected runtime once per shared execution or import context.
# Paths and process metadata are useful for diagnosis but are outside the ID.
validation_environment_id <- function(content) {
  design_fingerprint("validation-computational-environment", prediction_payload(content))
}

# Represent the failure of optional platform introspection as an unknown
# value.
environment_probe <- function(expr) {
  tryCatch(force(expr), error = function(e) NA_character_)
}

# Record an available package version, build and installation metadata for the
# execution environment.
validation_package_environment <- function(package) {
  path <- if (isNamespaceLoaded(package)) {
    getNamespaceInfo(asNamespace(package), "path")
  } else {
    find.package(package, quiet = TRUE)
  }
  fields <- c("Version", "Built", "RemoteType", "RemoteSha", "GithubSHA1")
  cells <- stats::setNames(rep(NA_character_, length(fields)), fields)
  if (length(path) && file.exists(file.path(path, "DESCRIPTION"))) {
    values <- environment_probe(read.dcf(file.path(path, "DESCRIPTION"), fields = fields))
    if (is.matrix(values) && nrow(values)) {
      cells[] <- values[1L, fields]
    }
  }
  # Only keep revision hashes, never repository URLs or remote credentials.
  revision <- cells[c("RemoteSha", "GithubSHA1")]
  revision <- revision[!is.na(revision) & grepl("^[0-9a-fA-F]{7,64}$", revision)]
  version <- if (isNamespaceLoaded(package)) as.character(getNamespaceVersion(package)) else cells[["Version"]]
  source <- identical(package, "sperrorest") && length(path) &&
    file.exists(file.path(path, "R", "run_validation.R"))
  list(path = if (length(path)) normalizePath(path[1L], winslash = "/", mustWork = FALSE) else NA_character_,
       content = list(version = version, built = cells[["Built"]],
         installation = if (source) "source_checkout" else if (!is.na(cells[["Built"]])) "installed" else NA_character_,
         remote_type = cells[["RemoteType"]],
         revision = if (length(revision)) revision[[1L]] else NA_character_))
}

# Select spatial libraries relevant to the registry's native data
# representation.
validation_spatial_packages <- function(registry) {
  native <- registry$native
  if (inherits(native, "PackedSpatVector")) {
    return(c("terra", "sf", "s2"))
  }
  if (inherits(native, "sf")) {
    return(c("sf", "s2"))
  }
  if (inherits(native, "SpatialPointsDataFrame")) {
    return(c("sp", "sf", "s2"))
  }
  if (!is.null(registry$crs)) {
    return(c("sf", "s2"))
  }
  character()
}

# Capture the package, platform and spatial library information needed to
# describe a parent or worker process.
validation_environment <- function(packages, spatial = character(), declarations = list(), role) {
  began <- proc.time()[["elapsed"]]
  keys <- sort(unique(c("sperrorest", "stats", packages, spatial)), method = "radix")
  versions <- stats::setNames(lapply(keys, validation_package_environment), keys)
  blas <- unname(extSoftVersion()["BLAS"])
  lapack <- environment_probe(La_library())
  # Extract an available library directory name for diagnostics without
  # requiring that a path was recorded.
  library_name <- function(path) {
    if (length(path) && !is.na(path[1L]) && nzchar(path[1L])) basename(path[1L]) else NA_character_
  }
  spatial_versions <- list(status = if (length(spatial)) "applicable" else "not_applicable")
  if ("sf" %in% spatial) {
    spatial_versions$sf <- if (isNamespaceLoaded("sf")) environment_probe(sf::sf_extSoftVersion()) else NA_character_
    spatial_versions$s2_enabled <- if (isNamespaceLoaded("sf")) environment_probe(sf::sf_use_s2()) else NA
  }
  if ("terra" %in% spatial) {
    spatial_versions$terra <- if (isNamespaceLoaded("terra")) environment_probe(terra::gdal(lib = "all")) else NA_character_
  }
  runtime <- list(R = as.character(getRversion()), platform = R.version$platform,
    architecture = R.version$arch, OS = Sys.info()[c("sysname", "release", "version")],
    locale = Sys.getlocale(), timezone = Sys.getenv("TZ", unset = NA_character_),
    timezone_abbreviation = format(Sys.time(), "%Z"), native_encoding = l10n_info())
  content <- list(version = 1L, runtime = runtime, packages = lapply(versions, "[[", "content"),
    numerical = list(blas = library_name(blas), lapack = library_name(lapack),
      lapack_version = environment_probe(La_version()),
      threads = Sys.getenv(c("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS",
                            "VECLIB_MAXIMUM_THREADS", "BLIS_NUM_THREADS"), unset = NA_character_)),
    spatial = spatial_versions, declarations = declarations)
  list(id = validation_environment_id(content), content = content,
    process = list(id = tempfile("sperrorest-process-"), role = role, pid = Sys.getpid(),
      paths = list(packages = vapply(versions, "[[", character(1), "path"), blas = blas, lapack = lapack),
      capture_s = proc.time()[["elapsed"]] - began))
}
