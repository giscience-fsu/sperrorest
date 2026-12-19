# Plots. Prepare comparative balance and weight graphics using the same domain
# and descriptor metadata as the diagnostics.

#' Plot marginal balance statistics
#'
#' @inheritParams plot_shift
#' @param statistic A stored marginal comparison. Choices are absolute
#'   standardized mean difference, standardized Wasserstein distance,
#'   KS distance or total variation.
#' @param reference Optional finite nonnegative vertical reference marks.
#' @details Standardized comparisons require identical stored scales for the
#'   selected descriptors across designs. Use explicit common scales in
#'   [diagnose_shift()] when needed. Nonfinite statistics remain in the plot
#'   data and are counted in the caption.
#' @inherit plot_shift return
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   make <- function(x) list(values = data.frame(task_id = letters[seq_along(x)], x = x),
#'     columns = data.frame(column = "x", definition = "Coordinate", unit = "m", missing = "NA"),
#'     definition = "Illustrative coordinates")
#'   plot_balance(diagnose_shift(make(c(1, 2)), make(c(1, 3))), "x")
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [diagnose_shift()], [plot_shift()],
#'   [plot_weights()]
#' @export
plot_balance <- function(results, descriptors,
                         statistic = c("abs_smd", "standardized_wasserstein", "ks", "total_variation"),
                         solutions = NULL, reference = NULL) {
  shift_plot_require()
  statistic <- match.arg(statistic)
  shift_keys(descriptors, "Selected descriptors")
  results <- shift_plot_inputs(results, descriptors, solutions,
                              statistic %in% c("abs_smd", "standardized_wasserstein"))
  types <- results[[1L]]$columns$type[match(descriptors, results[[1L]]$columns$column)]
  if ((statistic == "total_variation" && any(types == "continuous")) ||
      (statistic != "total_variation" && any(types != "continuous"))) {
    stop("Use total_variation for categorical or ordinal descriptors and the other statistics for continuous descriptors.")
  }
  if (!is.null(reference) && (!is.numeric(reference) || any(!is.finite(reference) | reference < 0))) {
    stop("Reference marks must be finite nonnegative values.")
  }
  rows <- lapply(names(results), function(design) {
    table <- results[[design]]$marginal
    rows <- table$column %in% descriptors
    if (!is.null(solutions)) rows <- rows & table$solution %in% solutions
    data.frame(design = design, solution = table$solution[rows],
               column = table$column[rows], value = table[[statistic]][rows])
  })
  data <- do.call(rbind, rows)
  data$column <- factor(data$column, levels = rev(descriptors))
  data$series <- shift_design_labels(data$design, data$solution)
  nonfinite <- sum(!is.finite(data$value))
  caption <- if (nonfinite > 0) paste(nonfinite, "undefined or nonfinite comparisons") else NULL
  labels <- c(abs_smd = "Absolute standardized mean difference",
              standardized_wasserstein = "Standardized Wasserstein distance",
              ks = "Kolmogorov-Smirnov distance", total_variation = "Total variation")
  data$display_value <- replace(data$value, !is.finite(data$value), NA_real_)
  plot <- ggplot2::ggplot(data, ggplot2::aes(.data$display_value, .data$column,
                                           colour = .data$series)) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = .5), na.rm = TRUE) +
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::scale_colour_manual(values = shift_plot_style(data$series)$colour,
                                  labels = shift_plot_legend) +
    ggplot2::labs(x = labels[[statistic]], y = NULL, colour = "Design / solution", caption = caption)
  if (length(reference)) {
    plot <- plot + ggplot2::geom_vline(xintercept = reference, linetype = "dashed")
  }
  shift_plot_metadata(plot, results, list(type = "balance", descriptors = descriptors,
    solutions = solutions, statistic = statistic, reference = reference))
}

#' Plot weighted bivariate prediction-task distributions
#'
#' @inheritParams plot_shift
#' @param bandwidth Positive Gaussian bandwidths in the two descriptor
#'   units. The default uses the same deployment scale and base counts as
#'   [plot_shift()], with exponent -1/6 for two dimensions.
#' @param grid_size Number of grid points per axis. The default is 64.
#' @details Select exactly two continuous columns. The product Gaussian
#'   estimate uses paired task values and stored eligible probabilities.
#'   All panels share a rectangular grid and one density colour scale.
#'   With a supplied bandwidth, a constant dimension or a single positive
#'   task can be displayed as a smoothed point mass. This is a descriptive
#'   display. The estimate has no boundary correction.
#' @inherit plot_shift return
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   input <- list(values = data.frame(task_id = letters[1:3], x = 1:3, y = c(2, 1, 4)),
#'     columns = data.frame(column = c("x", "y"), definition = c("X", "Y"),
#'                          unit = "m", missing = "NA"),
#'     definition = "Illustrative coordinates")
#'   plot_shift_bivariate(diagnose_shift(input, input), c("x", "y"))
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Rosenblatt, M. (1956). Remarks on some nonparametric estimates of a
#' density function. Annals of Mathematical Statistics, 27(3), 832–837.
#' \doi{10.1214/aoms/1177728190}
#' @seealso [diagnose_shift()], [plot_shift()],
#'   [plot_shift_pca()]
#' @export
plot_shift_bivariate <- function(results, descriptors, solutions = NULL,
                                 bandwidth = NULL, grid_size = 64L) {
  shift_plot_require()
  shift_keys(descriptors, "Selected descriptors")
  results <- shift_plot_inputs(results, descriptors, solutions)
  columns <- results[[1L]]$columns
  info <- columns[match(descriptors, columns$column), ]
  if (length(descriptors) != 2L || !all(info$type == "continuous")) {
    stop("Select exactly two continuous descriptors.")
  }
  series <- shift_plot_series(results, descriptors, solutions)
  labels <- ifelse(is.na(info$unit) | info$unit == "1", descriptors,
                   paste0(descriptors, " (", info$unit, ")"))
  raster <- shift_density_raster(series, descriptors, labels, bandwidth, grid_size,
                                 shift_plot_base_counts(results), results)
  shift_plot_metadata(raster$plot, results, list(type = "bivariate", descriptors = descriptors,
    solutions = solutions, grids = raster$grids, normalization = "Eligible probabilities from diagnose_shift"))
}

# Evaluate bivariate density on shared raster grids and preserve per-series
# eligibility counts for the display.
shift_density_raster <- function(series, descriptors, labels, bandwidth, grid_size,
                                 base_counts = NULL, base_results = NULL) {
  count <- vapply(series, function(x) length(shift_plot_probability_rows(x)), integer(1))
  grids <- shift_plot_grids(series, descriptors, bandwidth, grid_size, maximum = 128L,
                           dimension = 2L, base_counts = base_counts, base_results = base_results)
  gx <- grids[[1L]]
  gy <- grids[[2L]]
  rows <- lapply(series[count > 0L], function(x) {
    i <- shift_plot_probability_rows(x)
    data <- expand.grid(x = gx$grid, y = gy$grid)
    data$density <- shift_density_2d(x$values[[1L]][i], x$values[[2L]][i],
      x$mass$probability[i], gx$grid, gy$grid, gx$bandwidth, gy$bandwidth)
    shift_label_rows(data, x)
  })
  data <- do.call(rbind, rows)
  data$series <- factor(data$series, levels = vapply(series, `[[`, character(1), "label"))
  caption <- if (any(count < 2L)) paste(sum(count == 0L), "undefined panels;",
    sum(count == 1L), "panels smooth a single task") else NULL
  plot <- ggplot2::ggplot(data, ggplot2::aes(.data$x, .data$y, fill = .data$density)) +
    ggplot2::geom_raster() + ggplot2::facet_wrap(~series) +
    ggplot2::scale_fill_viridis_c() +
    ggplot2::labs(x = labels[1L], y = labels[2L], fill = "Density", caption = caption)
  list(plot = plot, grids = grids)
}

#' Plot alignment-weight or final-mass distributions
#'
#' @inheritParams plot_shift
#' @param type Plot relative "multiplier" or "final_mass" values.
#' @param log_scale Use a log10 horizontal scale. Zeros remain in the
#'   cumulative denominator and are counted separately in the plot metadata.
#' @param distribution Choose an ECDF or density display. A log-scale density
#'   is estimated on log10 positive weights; zero counts are shown separately.
#'   Constant weights are displayed as point masses.
#' @details Both displays give each complete-case validation task occurrence one
#'   count. The metadata include the existing diagnostic summaries, including
#'   Kish ESS for final eligible mass and retained-mass summaries.
#' @inherit plot_shift return
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   input <- list(values = data.frame(task_id = letters[1:3], x = 1:3),
#'     columns = data.frame(column = "x", definition = "Coordinate", unit = "m", missing = "NA"),
#'     definition = "Illustrative coordinates")
#'   result <- diagnose_shift(input, input, weights = list(illustrative = c(a = 0, b = 1, c = 2)))
#'   plot_weights(result, log_scale = TRUE)
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Kish, L. (1992). Weighting for unequal P_i. Journal of Official
#' Statistics, 8(2), 183–200. [Journal archive](https://www.scb.se/dokumentation/statistiska-metoder/JOS-archive/).
#' @seealso [diagnose_shift()], [plot_balance()],
#'   [regularize_weights()]
#' @export
plot_weights <- function(results, type = c("multiplier", "final_mass"),
                         solutions = NULL, log_scale = FALSE,
                         distribution = c("ecdf", "density")) {
  shift_plot_require()
  type <- match.arg(type)
  distribution <- match.arg(distribution)
  if (!identical(log_scale, TRUE) && !identical(log_scale, FALSE)) {
    stop("log_scale must be TRUE or FALSE.")
  }
  results <- shift_plot_inputs(results, solutions = solutions)
  data <- empty <- list()
  if (distribution == "density") return(shift_weight_density(results, type, solutions, log_scale))
  for (design in names(results)) {
    mass <- results[[design]]$masses$validation
    use <- if (is.null(solutions)) unique(mass$solution) else solutions
    for (solution in use) {
      rows <- mass$solution == solution & mass$eligible
      variable <- if (type == "multiplier") "multiplier" else "mass"
      x <- sort(mass[[variable]][rows])
      zero <- sum(x == 0)
      empty[[length(empty) + 1L]] <- data.frame(design = design, solution = solution,
        n = length(x), zero = zero, fraction_zero = if (length(x)) zero / length(x) else NA_real_)
      positions <- if (log_scale) which(x > 0) else seq_along(x)
      if (length(positions)) {
        data[[length(data) + 1L]] <- data.frame(design = design, solution = solution,
          x = x[c(positions[1L], positions)],
          probability = c(positions[1L] - 1L, positions) / length(x))
      }
    }
  }
  empty <- do.call(rbind, empty)
  if (!length(data)) {
    stop("No eligible weight values on the requested scale; see weight_summary.")
  }
  data <- do.call(rbind, data)
  data$series <- shift_design_labels(data$design, data$solution)
  absent <- sum(if (log_scale) empty$n == empty$zero else empty$n == 0L)
  caption <- if (log_scale || absent > 0L) {
    paste(if (log_scale) paste(sum(empty$zero), "zeros in the ECDF denominator.") else "",
          if (absent > 0L) paste(absent, "solutions without a curve.") else "")
  } else NULL
  plot <- ggplot2::ggplot(data, ggplot2::aes(.data$x, .data$probability, colour = .data$series)) +
    ggplot2::geom_step(ggplot2::aes(linetype = .data$series)) +
    ggplot2::scale_colour_manual(values = shift_plot_style(data$series)$colour,
                                  labels = shift_plot_legend) +
    ggplot2::scale_linetype_manual(values = shift_plot_style(data$series)$linetype,
                                   labels = shift_plot_legend) +
    ggplot2::labs(x = if (type == "multiplier")
      "Relative alignment multiplier" else "Final validation mass",
      y = "Cumulative task fraction", colour = "Solution", linetype = "Solution", caption = caption)
  if (log_scale) plot <- plot + ggplot2::scale_x_log10()
  shift_plot_metadata(plot, results, list(type = type, solutions = solutions, log_scale = log_scale,
    zero_counts = empty, normalization = "Count of eligible task occurrences"))
}


# Build weight-density and point summaries for relative multipliers or
# normalized mass across named alternatives.
shift_weight_density <- function(results, type, solutions, log_scale) {
  variable <- if (type == "multiplier") "multiplier" else "mass"
  curves <- points <- counts <- list()
  samples <- list()
  for (design in names(results)) {
    mass <- results[[design]]$masses$validation
    use <- if (is.null(solutions)) unique(mass$solution) else solutions
    for (solution in use) {
      x <- mass[[variable]][mass$solution == solution & mass$eligible]
      counts[[length(counts) + 1L]] <- data.frame(design = design, solution = solution,
        n = length(x), zero = sum(x == 0), fraction_zero = if (length(x)) mean(x == 0) else NA_real_)
      x <- x[is.finite(x) & (!log_scale | x > 0)]
      if (log_scale) x <- log10(x)
      samples[[length(samples) + 1L]] <- list(design = design, solution = solution, x = x)
    }
  }
  counts <- do.call(rbind, counts)
  # A single common bandwidth for comparison, estimated from nonconstant groups.
  bandwidths <- vapply(samples, function(z) {
    if (length(unique(z$x)) < 2L) NA_real_ else stats::bw.nrd0(z$x)
  }, numeric(1))
  h <- stats::median(bandwidths[is.finite(bandwidths) & bandwidths > 0])
  pooled <- unlist(lapply(samples, `[[`, "x"), use.names = FALSE)
  for (z in samples) {
    x <- z$x
    if (!length(x)) next
    label <- if (length(results) == 1L) z$solution else paste(z$design, z$solution, sep = " / ")
    if (label == "base") label <- "Unweighted validation"
    if (length(unique(x)) == 1L) {
      points[[length(points) + 1L]] <- data.frame(x = x[1L], series = label)
    } else {
      limits <- range(pooled) + c(-4, 4) * h
      d <- stats::density(x, bw = h, from = limits[1L], to = limits[2L], n = 512)
      curves[[length(curves) + 1L]] <- data.frame(x = d$x, density = d$y, series = label)
    }
  }
  curves <- if (length(curves)) do.call(rbind, curves) else
    data.frame(x = numeric(), density = numeric(), series = character())
  points <- if (length(points)) do.call(rbind, points) else data.frame(x = numeric(), series = character())
  style <- shift_plot_style(c(curves$series, points$series))
  zero_note <- if (log_scale) {
    paste(sum(counts$zero), "zero weights excluded from the positive-weight densities.",
          "See zero_counts for counts by solution.")
  }
  missing_note <- if (!length(pooled)) "No eligible weights on the displayed scale."
  line <- list(mapping = ggplot2::aes(linetype = .data$series))
  width <- if (utils::packageVersion("ggplot2") >= "3.4.0") "linewidth" else "size"
  line[[width]] <- .875
  plot <- ggplot2::ggplot(curves, ggplot2::aes(.data$x, .data$density, colour = .data$series)) +
    do.call(ggplot2::geom_line, line) +
    ggplot2::geom_vline(data = points, ggplot2::aes(xintercept = .data$x, colour = .data$series),
                       linetype = "dotted") +
    ggplot2::scale_colour_manual(values = style$colour, labels = shift_plot_legend) +
    ggplot2::scale_linetype_manual(values = style$linetype, guide = "none") +
    ggplot2::labs(x = paste0(if (log_scale) "log10 " else "", if (type == "multiplier")
      "relative alignment multiplier" else "final validation mass"), y = "Density",
      colour = "Solution", caption = paste(c(zero_note, missing_note,
        if (nrow(points)) "Dotted vertical lines denote constant weights."), collapse = " "))
  shift_plot_metadata(plot, results, list(type = type, distribution = "density",
    solutions = solutions, log_scale = log_scale, bandwidth = h, zero_counts = counts,
    normalization = "Equal count per eligible task occurrence on displayed scale"))
}
