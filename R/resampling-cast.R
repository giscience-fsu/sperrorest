# Spatial validation designs. Adapt CAST nearest-neighbour distance matching
# to validation plans while recording the options that produced the folds.

#' Build validation designs using CAST nearest-neighbour distance matching
#'
#' @inheritParams buffered_loo_design
#' @param target A [deployment_task()] with equally weighted, explicit
#'   prediction locations and one reference context containing every
#'   observation exactly once. Target masses must all be positive.
#' @param cast_args Named list of scalar backend settings. For NNDM use
#'   `phi` and `min_train` (a training fraction). For kNNDM use `k`,
#'   `maxp`, `clustering`, `linkf` and `algorithm`. A numeric NNDM
#'   `phi` uses projected coordinate units or metres for geographic data.
#' @param seed Nonnegative integer seed for CAST. The RNG kinds and saved
#'   .Random.seed are restored. R's internal Box-Muller cache is outside
#'   that representable state.
#' @param allow_reorder Permit a verified remapping of the target reference
#'   registry using supplied observation IDs.
#' @param allow_fallback For kNNDM, accept a returned random assignment or
#'   unverified optimization status. The results report the backend status.
#' @details These adapters call the optional CAST package directly with
#'   explicit geographic-space sf POINT views. Use a known, equivalent CRS
#'   for both views. Sample target locations before constructing the
#'   deployment task. CAST's internal sampling and feature-space modes
#'   are outside this interface. CAST uses sf's current S2 setting with
#'   geographic coordinates. Geographic kNNDM requires hierarchical
#'   clustering. Sperrorest evaluates the returned design in metres using
#'   projected grid distances or its spherical distance backend. Its
#'   mismatch statistic can differ from CAST's internal objective.
#'
#'   NNDM uses one split per test observation and may omit additional
#'   observations from training. kNNDM groups test observations and may
#'   return random CV. CAST's default kNNDM maxp = 0.5 limits the largest
#'   nominal held-out fold fraction, rather than specifying the minimum
#'   retained training fraction. Even with k = 10, one fold can leave only
#'   about half the observations for training. Substantially smaller training
#'   sets can affect estimated performance if the deployed model uses the
#'   full training set. Inspect actual memberships and training sizes.
#'   Training and test orders follow CAST's result.
#' @return A schema-2 validation design with the keyed `cast_nn` descriptor
#'   and generation diagnostics in `diagnostics$cast`.
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Milà, C., Mateu, J., Pebesma, E., and Meyer, H. (2022).
#' Nearest neighbour distance matching leave-one-out cross-validation for
#' map validation. Methods in Ecology and Evolution, 13(6), 1304–1316.
#' \doi{10.1111/2041-210X.13851}
#'
#' Linnenbrink, J., Milà, C., Ludwig, M., and Meyer, H. (2024).
#' kNNDM CV: k-fold nearest-neighbour distance matching cross-validation for
#' map accuracy estimation. Geoscientific Model Development, 17(15), 5897–5912.
#' \doi{10.5194/gmd-17-5897-2024}
#'
#' Software implementation: CAST. \doi{10.32614/CRAN.package.CAST}
#' See `citation("CAST")` for the installed version.
#' @seealso [validation_design()], [deployment_task()],
#'   [target_buffered_loo_design()], [target_buffered_lmo_design()]
#' @examples
#' if (requireNamespace("CAST", quietly = TRUE)) {
#'   d <- expand.grid(x = seq(0, 30, 10), y = seq(0, 30, 10))
#'   p <- data.frame(x = c(5, 15, 25), y = 5)
#'   target <- deployment_task(d, p, c("x", "y"), crs = 3857)
#'   nndm <- nndm_design(d, target, c("x", "y"), crs = 3857)
#'   knndm <- knndm_design(d, target, c("x", "y"), crs = 3857, cast_args = list(k = 3))
#'   nndm$diagnostics$cast$wasserstein_m
#'   knndm$diagnostics$cast$status
#' }
#' @export
nndm_design <- function(data, target, coords = NULL, id = NULL, crs = NULL,
                        cast_args = list(), seed = 1L, allow_reorder = FALSE,
                        predictors = character()) {
  build_cast_design("nndm", data, target, coords, id, crs, cast_args, seed,
                    allow_reorder, predictors, allow_fallback = TRUE)
}

# Generate spatial folds by matching nearest-neighbour distances with the CAST
# kNNDM backend.
#' @rdname nndm_design
#' @export
knndm_design <- function(data, target, coords = NULL, id = NULL, crs = NULL,
                         cast_args = list(), seed = 1L, allow_reorder = FALSE,
                         predictors = character(), allow_fallback = TRUE) {
  build_cast_design("knndm", data, target, coords, id, crs, cast_args, seed,
                    allow_reorder, predictors, allow_fallback)
}

# Check availability without attaching CAST to the caller's search path.
cast_namespace_available <- function() requireNamespace("CAST", quietly = TRUE)

# Resolve the CAST algorithm and its distance-space argument. Some versions
# retain space as a deprecated alias, so prefer an explicit dist_space formal.
load_cast_backend <- function(method) {
  if (!cast_namespace_available()) {
    stop("The optional package CAST (1.0.3 or later) is required for ", method, "_design().")
  }
  version <- utils::packageVersion("CAST")
  if (version < "1.0.3" || !method %in% getNamespaceExports("CAST")) {
    stop("Installed CAST ", version, " does not provide the required ", method, " interface.")
  }
  fun <- getExportedValue("CAST", method)
  arguments <- names(formals(fun))
  space_argument <- intersect(c("dist_space", "space"), arguments)
  if (!all(c("tpoints", "predpoints") %in% arguments) || !length(space_argument)) {
    stop("Incompatible ", method, " interface in CAST ", version, ".")
  }
  list(fun = fun, version = as.character(version), space_argument = space_argument[[1L]])
}

# Reject unsupported CAST options and record the effective selection against
# the chosen backend's declared defaults.
cast_backend_settings <- function(method, fun, args) {
  supported <- switch(method, nndm = c("phi", "min_train"),
    knndm = c("k", "maxp", "clustering", "linkf", "algorithm"))
  defaults <- as.list(formals(fun))
  if (!is.list(args) || is.data.frame(args) ||
      (length(args) && (is.null(names(args)) || anyDuplicated(names(args)) ||
                        !all(names(args) %in% supported)))) {
    stop("cast_args for ", method, " may contain only: ", paste(supported, collapse = ", "), ".")
  }
  # Identify plain, finite scalar option values suitable for recording as
  # backend settings.
  scalar <- function(x) {
    (is.character(x) || is.numeric(x)) && !is.object(x) && is.null(dim(x)) &&
      length(x) == 1L && !is.na(x) && (!is.numeric(x) || is.finite(x))
  }
  if (!all(vapply(args, scalar, logical(1)))) {
    stop("cast_args values must be finite scalar numbers or character strings.")
  }
  if (!all(names(args) %in% names(defaults))) {
    stop("The installed CAST backend does not support one or more requested settings.")
  }
  active <- intersect(supported, names(defaults))
  effective <- lapply(defaults[active], function(x) {
    if (scalar(x)) x else paste(deparse(x), collapse = " ")
  })
  effective[names(args)] <- args
  c(list(space = "geographical"), effective)
}

# Extract the declared deployment population and check that its reference
# population and geometry agree with the validation registry.
cast_target_distribution <- function(registry, target, allow_reorder) {
  if (!inherits(target, "sperrorestdeployment")) {
    stop("Supply a deployment_task() as target.")
  }
  training <- target$membership$train
  if (length(training) != 1L ||
      !identical(sort(training[[1L]]), seq_along(target$registry$obs_id))) {
    stop("CAST requires one deployment training context containing every reference observation once.")
  }
  mass <- target$tasks$mass
  if (!length(mass) || any(!is.finite(mass) | mass <= 0) || any(mass != mass[1L])) {
    stop("CAST requires equal positive target masses. Supply an explicit equally weighted target sample.")
  }
  buffer_target_distribution(target, registry, NULL, NULL, allow_reorder)
}

# Build the sf point input for CAST from the registry's coordinate view and
# the checked CRS.
cast_points <- function(registry, crs) {
  sf::st_as_sf(as.data.frame(registry$xy), coords = c("x", "y"), crs = crs)
}

# Distinguish a backend fallback to random CV from a returned
# distance-matching partition.
cast_status <- function(method, version, result, conditions) {
  grouping <- result[["q"]]
  random <- identical(grouping, "random CV") ||
    any(grepl("random CV assignment is returned", conditions, ignore.case = TRUE))
  if (random) {
    return("random_cv_fallback")
  }
  # These CAST releases use a positive numeric q for the selected grouping.
  # CAST 1.1.2 also reports the distance space used to obtain that grouping.
  known_knndm <- version == "1.0.3" ||
    (version == "1.1.2" && identical(result[["dist_space"]], "geographical"))
  if (method == "knndm" && known_knndm && is.numeric(grouping) &&
      length(grouping) == 1L && is.finite(grouping) && grouping > 0) {
    return("optimized")
  }
  if (method == "nndm" && version == "1.0.3") {
    return("backend_returned")
  }
  "optimization_unverified"
}

# Coordinate CAST input preparation, backend execution, membership checks and
# assembly of a native validation design.
build_cast_design <- function(method, data, target, coords, id, crs, cast_args, seed,
                              allow_reorder, predictors, allow_fallback) {
  registry <- observation_registry(data, coords, id, crs)
  require_spatial_geometry(registry, "CAST distance matching")
  backend <- load_cast_backend(method)
  effective <- cast_backend_settings(method, backend$fun, cast_args)
  if (!identical(allow_fallback, TRUE) && !identical(allow_fallback, FALSE)) {
    stop("allow_fallback must be TRUE or FALSE.")
  }
  check_task_predictors(predictors, registry, registry)
  if (!inherits(target, "sperrorestdeployment")) {
    stop("Supply a deployment_task() as target.")
  }
  spec <- spatial_distance_spec(registry$crs, target$locations$crs)
  n <- length(registry$obs_id)
  if (n < 2L) {
    stop("CAST distance matching requires at least two observations.")
  }
  if (method == "knndm") {
    k <- effective$k
    if (!is.numeric(k) || length(k) != 1L || !is.finite(k) ||
        k != floor(k) || k < 2L || k > n - 2L) {
      stop("CAST kNNDM requires an integer k between 2 and the number of observations minus 2.")
    }
    if (spec$geographic && identical(effective$clustering, "kmeans")) {
      stop("Geographic kNNDM requires hierarchical clustering. Project coordinates to use kmeans.")
    }
  }
  distribution <- cast_target_distribution(registry, target, allow_reorder)
  crs <- sf::st_crs(registry$crs[["wkt"]])
  points <- list(tpoints = cast_points(registry, crs),
                 predpoints = cast_points(target$locations, crs))
  points[[backend$space_argument]] <- "geographical"
  conditions <- list(messages = character(), warnings = character())
  result <- with_design_seed(seed, withCallingHandlers(
    do.call(backend$fun, c(points, cast_args)),
    message = function(cnd) conditions$messages <<- c(conditions$messages, trimws(conditionMessage(cnd))),
    warning = function(cnd) conditions$warnings <<- c(conditions$warnings, conditionMessage(cnd))
  ))
  status <- cast_status(method, backend$version, result, unlist(conditions, use.names = FALSE))
  if (method == "knndm" && !allow_fallback && status != "optimized") {
    stop("CAST kNNDM did not return verified optimization (", status, ").")
  }
  membership <- cast_partitions(result, n)
  # Retain only the backend's small scalar diagnostics and realized membership.
  backend_distance <- if (spec$geographic) {
    list(method = "sf::st_distance on geographic coordinates", sf_use_s2 = sf::sf_use_s2())
  } else {
    list(method = if (method == "nndm") "sf::st_distance on projected coordinates"
                  else "Euclidean coordinate distances; FNN for nearest neighbours",
         metres_per_coordinate_unit = spec$metres_per_unit)
  }
  settings <- list(package = "CAST", version = backend$version, method = method,
    requested = cast_args, effective = effective, seed = as.integer(seed),
    rng = c("Mersenne-Twister", "Inversion", "Rejection"), allow_fallback = allow_fallback,
    allow_reorder = allow_reorder,
    target_sampling = "Explicit prediction rows, each used once with equal positive mass",
    backend_distance = backend_distance, status = status,
    conditions = conditions, backend_diagnostics = result[intersect(c("phi", "W", "q", "method"), names(result))])
  finish_cast_design(registry, predictors, membership, distribution, spec, settings)
}
