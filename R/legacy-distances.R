# Compatibility functions. Calculate the distances used by the legacy
# summaries and attach them to legacy resampling objects.

#' @title Calculate mean nearest-neighbour distance between point datasets
#'
#' @description `dataset_distance` calculates Euclidean nearest-neighbour
#'   distances between two point datasets and summarizes these distances using
#'   some function, by default the mean.
#'
#' @param d1 a `data.frame` with (at least) columns with names given by `x_name`
#'   and `y_name`; these contain the x and y coordinates, respectively.
#' @param d2 see `d1`  - second set of points
#' @param x_name name of column in `d1` and `d2` containing the x coordinates of
#'   points.
#' @param y_name same for y coordinates
#' @param fun function to be applied to the vector of nearest-neighbor
#' distances of `d1` from `d2`.
#' @param method type of distance metric to be used; only `'euclidean'` is
#'   currently supported.
#' @param ... additional arguments to `fun`.
#'
#' @return depends on `fun`; typically (e.g., `mean`) a numeric vector
#' of length 1
#'
#' @details Nearest-neighbour distances are calculated for each point in `d1`,
#'   resulting in a vector of length `nrow(d1)`, and `fun` is applied to this
#'   vector.
#'
#' @examples
#' df <- data.frame(x = rnorm(100), y = rnorm(100))
#' dataset_distance(df, df) # == 0
#' @name dataset_distance
#' @aliases dataset_distance
#' @seealso [add.distance]
#' @export
dataset_distance <- function(d1,
                             d2,
                             x_name = "x",
                             y_name = "y",
                             fun = mean,
                             method = "euclidean",
                             ...) {
  method <- tolower(method)
  if (method != "euclidean") {
    if (method == "euclidian") { # nocov start # nolint
      warning("correct spelling is 'Euclidean', not 'Euclidian'")
      method <- "euclidean"
    }
    else {
      warning("only Euclidean distance is currently implemented\n")
    } # nocov end
  }
  di <- rep(NA, nrow(d1))
  for (i in seq_len(nrow(d1))) {
    di[i] <- min(planar_pair_distance(
      d2[, x_name], d2[, y_name], d1[i, x_name], d1[i, y_name]
    ))
  }
  if (!is.null(fun)) {
    di <- fun(di, ...)
  }
  di
}


#' @title Add distance summaries to legacy resampling objects
#'
#' @name add.distance
#'
#' @inheritParams partition_cv
#'
#' @param object [resampling] or [represampling] object.
#' @param mode Use `future.apply::future_lapply()` for parallelized
#'   execution if `mode = "future"`, and `lapply` for sequential
#'   execution otherwise (`mode = "sequential"`)
#' @param ... Additional arguments to [dataset_distance] and
#'   [add.distance.resampling], respectively.
#'
#' @return A [resampling] or [represampling] object containing an additional.
#'   `$distance` component in each [resampling] object. The `distance` component
#'   is a single numeric value indicating, for each `train` / `test` pair, the
#'   (by default, mean) nearest-neighbour distance between the two sets.
#'
#' @details Nearest-neighbour distances are calculated for each sample in the
#'   test set. These `nrow(???$test)` nearest-neighbour distances are then
#'   averaged. Aggregation methods other than `mean` can be chosen using the
#'   `fun` argument, which will be passed on to [dataset_distance].
#'
#' @seealso [dataset_distance] [represampling]
#' [resampling]
#'
#' @examples
#' # Muenchow et al. (2012), see ?ecuador
#' nsp.parti <- partition_cv(ecuador)
#' sp.parti <- partition_kmeans(ecuador)
#' nsp.parti <- add.distance(nsp.parti, data = ecuador)
#' sp.parti <- add.distance(sp.parti, data = ecuador)
#' # non-spatial partioning: very small test-training distance:
#' nsp.parti[[1]][[1]]$distance
#' # spatial partitioning: more substantial distance, depending on number of
#' # folds etc.
#' sp.parti[[1]][[1]]$distance
#' @export
add.distance <- function(object, ...) UseMethod("add.distance") # nolint


# Attach legacy test-to-training distance summaries to each fold, using the
# supplied coordinate columns and distance options.
#' @rdname add.distance
#' @name add.distance.resampling
#' @method add.distance resampling
#' @export
add.distance.resampling <- function(object, data, coords = c("x", "y"), ...) { # nolint
  for (j in seq_along(object)) {
    test_dist <- dataset_distance(data[object[[j]]$test, coords],
      data[object[[j]]$train, coords],
      x_name = coords[1], y_name = coords[2], ...
    )
    object[[j]]$distance <- test_dist
  }
  object
}

# Apply the legacy fold-distance calculation to every repetition, optionally
# in parallel; restore the repeated-resampling class.
#' @rdname add.distance
#' @name add.distance.represampling
#' @method add.distance represampling
#' @export
add.distance.represampling <- function(object,
                                       data, coords = c("x", "y"),
                                       mode = "future", ...) { # nolint
  if (mode == "future") {
    object <- future.apply::future_lapply(object,
                                          add.distance.resampling,
                                          data = data, coords = coords,
                                          ...) # nolint
  } else {
    object <- lapply(object, add.distance.resampling,
                     data = data, coords = coords, ...)
  }
  class(object) <- "represampling"
  object
}
