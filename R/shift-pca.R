# Distribution shift diagnostics. Build a common PCA projection for
# multivariate shift diagnostics so the domains are evaluated on identical
# axes.

# Compute axes on the declared weighted reference population and retain a
# common projection for validation and deployment.
shift_common_pca <- function(series, reference, probability, scaling) {
  keep <- probability > 0
  z <- shift_apply_scaling(reference[keep, , drop = FALSE], scaling)
  axes <- character()
  loading <- matrix(0, length(scaling$columns), 0L,
                    dimnames = list(scaling$columns, NULL))
  variance <- numeric()
  if (ncol(z)) {
    covariance <- crossprod(z * sqrt(shift_probability(probability[keep])))
    if (any(!is.finite(covariance))) {
      stop("PCA covariance exceeds the representable range.")
    }
    fit <- eigen(covariance, symmetric = TRUE)
    variance <- pmax(fit$values, 0)
    tolerance <- max(dim(z)) * .Machine$double.eps * max(variance)
    selected <- utils::head(which(variance > tolerance), 2L)
    axes <- paste0("PC", seq_along(selected))[seq_along(selected)]
    vectors <- fit$vectors[, selected, drop = FALSE]
    for (j in seq_len(ncol(vectors))) {
      pivot <- which.max(abs(vectors[, j]))
      vectors[, j] <- vectors[, j] * sign(vectors[pivot, j])
    }
    loading <- matrix(0, length(scaling$columns), length(axes),
                      dimnames = list(scaling$columns, axes))
    loading[scaling$active, ] <- vectors
  }
  representative <- Filter(function(s) is.na(s$solution) || s$solution == "base", series)
  coordinates <- do.call(rbind, lapply(representative, function(s) {
    value <- data.frame(task_id = s$mass$task_id)
    if (length(axes)) {
      scores <- shift_apply_scaling(s$values, scaling) %*% loading[scaling$active, , drop = FALSE]
      value[axes] <- as.data.frame(scores)
    }
    shift_label_rows(value, s)
  }))
  rownames(coordinates) <- NULL
  list(coordinates = coordinates, loadings = loading, variance = variance,
       explained_fraction = if (sum(variance) > 0) variance / sum(variance) else numeric(),
       status = c("constant", "one_axis", "two_axes")[length(axes) + 1L],
       series = lapply(series, function(s) s[setdiff(names(s), c("values", "probability"))]))
}

#' Plot a common shift PCA embedding
#'
#' @param result A result from [diagnose_shift_multivariate()] computed with
#'   method "pca" and at least two nondegenerate axes.
#' @inheritParams plot_shift
#' @param bandwidth Positive Gaussian bandwidth in PCA coordinate units.
#'   Supply one common value or one per axis, in PC1 and PC2 order.
#' @details Uses the same fixed component coordinates for all designs and
#'   weight solutions. The plot displays weighted two-dimensional product
#'   densities on a common grid and colour scale.
#' @return An ordinary ggplot object with plotting data and a shift_plot
#'   attribute containing embedding provenance and density settings.
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   d <- list(values = data.frame(task_id = letters[1:4], x = c(0, 0, 1, 1),
#'                                y = c(0, 1, 0, 1)),
#'     columns = data.frame(column = c("x", "y"), definition = c("X", "Y"),
#'                          unit = "1", missing = "NA"),
#'     definition = "Illustrative coordinates")
#'   r <- diagnose_shift_multivariate(diagnose_shift(d, d), c("x", "y"), "pca")
#'   plot_shift_pca(r)
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Pearson, K. (1901). On lines and planes of closest fit to systems of
#' points in space. Philosophical Magazine, 2(11), 559–572.
#' \doi{10.1080/14786440109462720}
#' @seealso [diagnose_shift_multivariate()], [plot_shift_bivariate()]
#' @export
plot_shift_pca <- function(result, solutions = NULL, bandwidth = NULL, grid_size = 40L) {
  shift_plot_require()
  pca <- result$pca
  if (is.null(pca) || ncol(pca$loadings) != 2L) {
    stop("Plotting requires a common PCA result with two nondegenerate axes.")
  }
  if (!is.null(solutions)) {
    shift_keys(solutions, "Selected solutions")
    available <- lapply(split(pca$series, vapply(pca$series, function(s) {
      if (is.na(s$design)) "" else s$design
    }, character(1))), function(parts) vapply(parts, `[[`, character(1), "solution"))
    if (!all(vapply(available[names(available) != ""], function(x) all(solutions %in% x), logical(1)))) {
      stop("Select solutions present in every design.")
    }
  }
  axes <- colnames(pca$loadings)
  coordinates <- pca$coordinates
  series <- lapply(Filter(function(s) is.na(s$solution) || is.null(solutions) ||
    s$solution %in% solutions, pca$series), function(s) {
    design_rows <- coordinates$domain == s$domain
    if (s$domain == "validation") {
      design_rows <- design_rows & (coordinates$design %in% s$design)
    }
    subset <- coordinates[design_rows, , drop = FALSE]
    s$values <- subset[match(s$mass$task_id, subset$task_id), axes, drop = FALSE]
    s
  })
  labels <- paste0(axes, " (", round(100 * pca$explained_fraction[1:2], 1), "%)")
  base <- Filter(function(s) identical(s$solution, "base"), pca$series)
  counts <- vapply(base, function(s) length(shift_plot_probability_rows(s)), integer(1))
  raster <- shift_density_raster(series, axes, labels, bandwidth, grid_size, counts)
  attr(raster$plot, "shift_plot") <- list(provenance = result$provenance, solutions = solutions,
    grids = raster$grids, normalization = "Eligible probabilities from diagnose_shift")
  raster$plot
}
