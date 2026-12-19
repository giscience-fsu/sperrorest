# Task descriptors. Apply a shared predictor-space distance definition to task
# locations and their training reference sets.

#' Describe nearest-neighbour dissimilarity in predictor space
#'
#' @inheritParams descriptor_neighbours
#' @param columns Predictor names declared for both views. Coordinates are
#'   never added automatically.
#' @param method Use "euclidean" for standardized Euclidean distance or
#'   "gower" for equal-variable-weight Gower dissimilarity.
#' @param scales Optional named list of positive finite scales, with one
#'   entry for every selected continuous predictor. For Euclidean distance,
#'   supply standard deviations. For Gower, supply range widths. The default
#'   estimates scales using only the ordered reference training occurrences.
#' @details Standardized Euclidean distance is the square root of the sum
#'   of squared differences divided by squared sample standard deviations.
#'   Missing values in any retained feature make that pair undefined.
#'   Centering cancels in pairwise differences.
#'
#'   Gower averages the comparable variable contributions for each pair.
#'   Continuous differences are divided by the range and capped at one.
#'   Nominal values contribute zero for matching labels and one otherwise,
#'   including novel labels. Ordinal values use the distance between their
#'   declared ranks divided by the number of levels minus one. Ordered
#'   factors must declare identical levels in both views. Unused levels
#'   still define the scale. Pairs with no comparable features are undefined.
#'   The ordinal encoding, range cap and context-specific preprocessing are
#'   choices of this descriptor, which uses Gower's (1971) coefficient as
#'   its starting point.
#'
#'   Training scales include repeated reference draws and omit missing
#'   values. Continuous features without a positive fitted scale are
#'   omitted. External scales keep those features eligible. Nominal
#'   variables remain eligible even if all observed labels are identical.
#'   Ordinal variables with only one declared level are omitted.
#'   Positive and negative infinity are invalid continuous values.
#'
#'   Identity exclusion removes every reference occurrence of the query ID
#'   from neighbour selection after fitting the reference scales. Repeated
#'   eligible occurrences count separately. Ties follow reference order.
#'   Identical feature vectors can have zero dissimilarity regardless of
#'   location. Undefined pairs are omitted and unavailable ranks return NA.
#'   Shift comparisons require compatible predictor definitions and
#'   preprocessing rules. Realized training-specific scales can differ by
#'   context. If using fixed external scales, those scales must agree.
#' @return Keyed dimensionless numeric columns in requested rank order,
#'   column definitions, and the preprocessing used for this batch.
#' @examples
#' d <- data.frame(x = 1:4, y = 0, height = c(2, 4, 6, 8))
#' design <- validation_design(d, coords = c("x", "y"), predictors = "height",
#'   partitions = list(A = list(train = 3:4, test = 1:2)))
#' target <- deployment_task(d, d[1:2, ], coords = c("x", "y"),
#'   predictors = "height", training = 3:4)
#' settings <- list(columns = "height", ranks = 1:2, scales = list(height = 2))
#' v <- characterize_tasks(design, descriptor_feature_distance, settings)
#' p <- characterize_tasks(target, descriptor_feature_distance, settings)
#' stopifnot(identical(v$values[-1], p$values[-1]))
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Gower, J. C. (1971). A general coefficient of similarity and some of its
#' properties. Biometrics, 27(4), 857–871. \doi{10.2307/2528823}
#' @seealso [characterize_tasks()], [descriptor_predictors()],
#'   [descriptor_neighbours()]
#' @export
descriptor_feature_distance <- function(batch, reference_model = NULL, columns,
                                        method = c("euclidean", "gower"), ranks = 1L,
                                        scales = NULL, exclude_self = FALSE) {
  method <- match.arg(method)
  if (!is.numeric(ranks) || is.object(ranks) || !is.null(dim(ranks)) ||
      !length(ranks) || any(!is.finite(ranks) | ranks < 1 | ranks != floor(ranks) |
                            ranks > .Machine$integer.max) || anyDuplicated(ranks)) {
    stop("Supply distinct positive integer ranks.")
  }
  query <- batch$prediction
  reference <- batch$reference
  eligible_at <- eligible_references(query, reference, exclude_self)
  space <- prepare_feature_space(query$attributes, reference$attributes, columns, method, scales)
  dissimilarity <- if (method == "euclidean") standardized_euclidean_pairs else gower_pairs
  result <- matrix(NA_real_, nrow = length(query$obs_id), ncol = length(ranks))
  for (i in seq_along(query$obs_id)) {
    candidates <- eligible_at(i)
    distances <- dissimilarity(space$features, i, candidates)
    result[i, ] <- distances[order(distances, candidates, na.last = NA)[ranks]]
  }
  prefix <- if (method == "euclidean") "seuclidean" else "gower"
  colnames(result) <- paste0(prefix, "_nn_", as.integer(ranks))
  values <- data.frame(task_id = batch$tasks$task_id, result, stringsAsFactors = FALSE)
  metadata <- descriptor_columns(colnames(result), paste(prefix, "dissimilarity at rank", ranks),
                               "1", "NA when too few defined eligible pairs are available")
  list(values = values, columns = metadata, preprocessing = space$preprocessing)
}
