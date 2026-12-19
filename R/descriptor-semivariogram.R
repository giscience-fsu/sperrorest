# Task descriptors. Derive task descriptors from a declared reference
# semivariogram and metric distances, with explicit model parameters.

#' Describe mean reference semivariance to spatial neighbours
#'
#' @inheritParams descriptor_neighbours
#' @param reference_model Optional function of a numeric vector of lags in
#'   metres, returning a numeric vector of the same length. Values must be
#'   finite, nonnegative and zero at zero lag. When using
#'   [characterize_tasks()], supply a reference_provenance declaration.
#' @param k Distinct positive neighbour counts, in requested order.
#' @param scale Positive exponential scale in metres. The practical range
#'   for 95 percent of the partial sill is approximately three times scale.
#' @param partial_sill Nonnegative structured variance.
#' @param nugget Nonnegative nugget variance. At zero lag the semivariance
#'   is zero, including distinct observations at coincident locations.
#'   The limit at positive lags approaching zero is the nugget.
#' @param normalize Divide by total sill to return dimensionless values.
#' @param total_sill Positive finite total sill for normalizing a custom
#'   reference model. The built-in total sill is partial_sill plus nugget.
#' @param unit Label for unnormalized semivariance units.
#' @details Use either built-in exponential parameters or a custom reference
#'   function. At positive lag h the exponential model is nugget plus
#'   partial_sill times (1 - exp(-h / scale)). Spatial neighbourhoods use
#'   projected grid distances converted to metres or spherical great-circle
#'   distances. Ties follow reference order and repeated occurrences are
#'   counted. An unavailable neighbour count returns NA.
#'
#'   Supply a fixed reference model appropriate to the validation setting.
#'   Avoid using held-out responses to estimate it. A monotonic transformation
#'   of first-nearest-neighbour distance adds no rank information. This
#'   descriptor summarizes a reference semivariogram and does not estimate
#'   kriging variance or calibrate prediction error. The semivariogram
#'   follows geostatistical convention (Matheron, 1963). The aggregation
#'   over neighbours is a task description implemented in sperrorest.
#' @return Keyed means of reference semivariances for each requested count,
#'   with column metadata.
#' @examples
#' if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
#'   d <- data.frame(x = c(0, 3, 6), y = c(0, 4, 8))
#'   target <- deployment_task(d, d[1, ], coords = c("x", "y"), crs = 3857,
#'     training = 2:3)
#'   characterize_tasks(target, descriptor_semivariogram,
#'     list(k = 1:2, scale = 5, partial_sill = 2, nugget = 1))$values
#' }
#' @references
#' Matheron, G. (1963). Principles of geostatistics. Economic Geology, 58(8),
#' 1246–1266. \doi{10.2113/gsecongeo.58.8.1246}
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [characterize_tasks()], [descriptor_neighbours()],
#'   [descriptor_feature_distance()]
#' @export
descriptor_semivariogram <- function(batch, reference_model = NULL, k = 1L,
                                     scale = NULL, partial_sill = NULL, nugget = 0,
                                     normalize = FALSE, total_sill = NULL,
                                     exclude_self = FALSE, unit = "response^2") {
  model <- batch$semivariogram
  if (is.null(model)) {
    model <- prepare_semivariogram(reference_model, k, scale, partial_sill, nugget,
                                   normalize, total_sill, exclude_self, unit)
  }
  query <- batch$prediction
  reference <- batch$reference
  eligible_at <- eligible_references(query, reference, model$settings$exclude_self)
  context <- distance_context(query, reference, batch$distance_spec)
  k <- model$settings$k
  largest <- max(k)
  result <- matrix(NA_real_, nrow = length(query$obs_id), ncol = length(k))
  for (i in seq_along(query$obs_id)) {
    eligible <- eligible_at(i)
    available <- which(k <= length(eligible))
    if (length(available)) {
      lag <- pair_metres(context, i, eligible)
      selected <- order(lag, eligible)[seq_len(min(largest, length(eligible)))]
      gamma <- evaluate_reference_semivariance(lag[selected], model)
      result[i, available] <- vapply(k[available], function(n) {
        mean(gamma[seq_len(n)])
      }, numeric(1))
    }
  }
  colnames(result) <- paste0("semivariance_k", k)
  values <- data.frame(task_id = batch$tasks$task_id, result, stringsAsFactors = FALSE)
  definition <- paste(if (model$settings$normalize) "Normalized mean" else "Mean",
                      "reference semivariance to the first", k, "spatial neighbours")
  columns <- descriptor_columns(colnames(result), definition, model$settings$output_unit,
                                "NA for insufficient eligible neighbours")
  list(values = values, columns = columns)
}

# Validate lag-based model settings and prepare the reference semivariogram
# used in characterization.
prepare_semivariogram <- function(reference_model = NULL, k = 1L, scale = NULL,
                                  partial_sill = NULL, nugget = 0, normalize = FALSE,
                                  total_sill = NULL, exclude_self = FALSE,
                                  unit = "response^2") {
  # Accept only plain, finite numerical scalars for semivariogram parameters.
  scalar <- function(x) {
    (is.double(x) || is.integer(x)) && !is.object(x) && length(x) == 1L && is.null(dim(x)) && is.finite(x)
  }
  if (!is.numeric(k) || is.object(k) || !is.null(dim(k)) || !length(k) ||
      any(!is.finite(k) | k < 1 | k != floor(k) | k > .Machine$integer.max) ||
      anyDuplicated(k)) {
    stop("Supply distinct positive integer neighbour counts.")
  }
  if (!identical(normalize, TRUE) && !identical(normalize, FALSE)) {
    stop("normalize must be TRUE or FALSE.")
  }
  if (!is.character(unit) || length(unit) != 1L || is.na(unit) || !nzchar(unit)) {
    stop("Supply one nonempty semivariance unit label.")
  }
  if (is.null(reference_model)) {
    if (!scalar(scale) || scale <= 0 || !scalar(partial_sill) || partial_sill < 0 ||
        !scalar(nugget) || nugget < 0 || !is.null(total_sill)) {
      stop("Supply a positive finite scale and finite nonnegative partial_sill and nugget.")
    }
    total_sill <- partial_sill + nugget
    if (!is.finite(total_sill)) {
      stop("Total sill must be finite.")
    }
    kind <- "exponential_v1"
  } else {
    if (!is.function(reference_model) || !is.null(scale) || !is.null(partial_sill) ||
        !scalar(nugget) || nugget != 0) {
      stop("Supply a reference function without built-in exponential parameters.")
    }
    kind <- "declared_function"
  }
  if (normalize && (!scalar(total_sill) || total_sill <= 0)) {
    stop("Normalization requires a positive finite total sill.")
  }
  if (kind == "declared_function" && !is.null(total_sill) &&
      (!scalar(total_sill) || total_sill <= 0)) {
    stop("A supplied total_sill must be positive and finite.")
  }
  settings <- list(kind = kind, k = as.integer(k), scale = scale, partial_sill = partial_sill,
                   nugget = if (is.null(reference_model)) nugget else NULL,
                   total_sill = total_sill, normalize = normalize, exclude_self = exclude_self,
                   unit = unit, output_unit = if (normalize) "1" else unit)
  list(fun = reference_model, settings = settings)
}

# Evaluate the exponential semivariogram at nonnegative lags using expm1 for
# short distances and exactly zero at zero lag.
exponential_semivariance <- function(lag, scale, partial_sill, nugget) {
  result <- nugget - partial_sill * expm1(-lag / scale)
  result[lag == 0] <- 0
  result
}

# Check lag distances and evaluate the specified semivariogram using only its
# declared reference parameters.
evaluate_reference_semivariance <- function(lag, model) {
  if (any(!is.finite(lag) | lag < 0)) {
    stop("Semivariogram lags must be finite and nonnegative.")
  }
  s <- model$settings
  if (is.null(model$fun)) {
    gamma <- exponential_semivariance(lag, s$scale, s$partial_sill, s$nugget)
  } else {
    gamma <- model$fun(lag)
  }
  if (!(is.double(gamma) || is.integer(gamma)) || is.object(gamma) || !is.null(dim(gamma)) ||
      length(gamma) != length(lag) || any(!is.finite(gamma) | gamma < 0) ||
      any(gamma[lag == 0] != 0)) {
    stop("Reference semivariogram must return one finite nonnegative value per lag and zero at zero lag.")
  }
  if (s$normalize) {
    gamma <- gamma / s$total_sill
    if (any(!is.finite(gamma))) {
      stop("Normalized semivariance exceeds the representable range.")
    }
  }
  gamma
}
