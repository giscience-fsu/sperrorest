# Plots. Provide public diagnostic plots for validation and deployment
# descriptor alignment and weight concentration.

utils::globalVariables(".data")

#' Plot marginal prediction-task distributions
#'
#' @param results A [diagnose_shift()] result or a named list of compatible
#'   results against the same deployment target.
#' @param descriptors Character vector of descriptor columns to display.
#' @param type Use weighted "ecdf" or Gaussian "density" for continuous
#'   descriptors, or "proportion" for categorical or ordinal descriptors.
#' @param solutions Character vector of validation solutions. NULL includes
#'   every solution in each result.
#' @param bandwidth Positive Gaussian bandwidth in each descriptor's units.
#'   Supply one value or a vector in descriptor order. By default uses one
#'   0.9 times the robust deployment scale times n^(-1/5), where n is the
#'   smallest positive task count over base designs and deployment (at least
#'   two). The robust scale is the smaller of the probability-weighted
#'   standard deviation and IQR / 1.349, or the standard deviation for
#'   zero IQR. A constant reference uses one thirtieth of the range across
#'   base designs and deployment. An entirely constant descriptor requires
#'   an explicit bandwidth.
#' @param grid_size Number of grid points per density axis.
#' @param by_design Repeat the deployment reference in a row of panels for
#'   each validation design, with common scales within each descriptor.
#' @param labels Optional named descriptor labels for panel titles.
#' @details Use the eligible probabilities stored by [diagnose_shift()].
#'   Density comparisons share grid bounds and bandwidths within each
#'   descriptor. The grid extends four bandwidths beyond the pooled data.
#'   Gaussian smoothing has no boundary correction. Supply a bandwidth
#'   explicitly when the pooled values are constant. Missing and zero-mass
#'   rows follow the recorded eligibility and probabilities. Entirely
#'   undefined distributions are listed in the caption.
#' @return An ordinary ggplot object. Its data contain design, solution and
#'   domain labels. The shift_plot attribute contains diagnostic IDs,
#'   settings, mass summaries and weight summaries.
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   input <- function(x) list(values = data.frame(task_id = letters[seq_along(x)], x = x),
#'     columns = data.frame(column = "x", definition = "Coordinate", unit = "m", missing = "NA"),
#'     definition = "Illustrative coordinates")
#'   result <- diagnose_shift(input(c(1, 2, 4)), input(c(2, 3, 5)))
#'   plot_shift(result, "x")
#' }
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Rosenblatt, M. (1956). Remarks on some nonparametric estimates of a
#' density function. Annals of Mathematical Statistics, 27(3), 832–837.
#' \doi{10.1214/aoms/1177728190}
#' @seealso [diagnose_shift()], [plot_balance()],
#'   [plot_shift_bivariate()], [plot_weights()]
#' @export
plot_shift <- function(results, descriptors, type = c("ecdf", "density", "proportion"),
                       solutions = NULL, bandwidth = NULL, grid_size = 256L,
                       by_design = FALSE, labels = NULL) {
  shift_plot_require()
  type <- match.arg(type)
  shift_keys(descriptors, "Selected descriptors")
  results <- shift_plot_inputs(results, descriptors, solutions)
  first <- results[[1L]]
  info <- first$columns[match(descriptors, first$columns$column), ]
  continuous <- info$type == "continuous"
  if ((type == "proportion" && any(continuous)) || (type != "proportion" && !all(continuous))) {
    stop("Use proportions for categorical descriptors and ECDF or density for continuous descriptors.")
  }
  series <- shift_plot_series(results, descriptors, solutions)
  defined <- vapply(series, function(x) length(shift_plot_probability_rows(x)) > 0L, logical(1))
  caption <- if (!all(defined)) paste("Undefined:", paste(vapply(series[!defined], `[[`,
    character(1), "label"), collapse = ", ")) else NULL
  if (!any(defined)) {
    stop("No selected distribution has eligible positive mass.")
  }
  grids <- if (type == "density") shift_plot_grids(series, descriptors, bandwidth, grid_size,
    base_counts = shift_plot_base_counts(results), base_results = results) else NULL
  prepared <- lapply(descriptors, function(field) {
    knots <- NULL
    if (type == "ecdf") {
      knots <- sort(unique(unlist(lapply(series[defined], function(x) {
        x$values[[field]][shift_plot_probability_rows(x)]
      }), use.names = FALSE)))
    }
    rows <- lapply(series[defined], function(x) {
      position <- shift_plot_probability_rows(x)
      if (type == "proportion") {
        result <- if (x$domain == "deployment") first else results[[x$design]]
        categories <- result$categories
        solution <- if (x$domain == "deployment") unique(categories$solution)[1L] else x$solution
        selected <- categories[categories$column == field & categories$solution == solution, ]
        value <- if (x$domain == "deployment") selected$deployment_proportion
                 else selected$validation_proportion
        data <- data.frame(category = selected$category, value = value)
      } else if (type == "ecdf") {
        y <- shift_plot_weighted_cdf(x$values[[field]][position], x$mass$probability[position], knots)
        data <- data.frame(x = c(knots[1L], knots), value = c(0, y))
      } else {
        grid <- grids[[field]]
        y <- shift_density_1d(x$values[[field]][position], x$mass$probability[position],
                             grid$grid, grid$bandwidth)
        data <- data.frame(x = grid$grid, value = y)
      }
      data$column <- rep(field, nrow(data))
      shift_label_rows(data, x)
    })
    do.call(rbind, rows)
  })
  data <- do.call(rbind, prepared)
  panel <- ifelse(is.na(info$unit) | info$unit == "1", descriptors,
                  paste0(descriptors, " (", info$unit, ")"))
  if (!is.null(labels)) {
    if (!is.character(labels) || !all(descriptors %in% names(labels)) ||
        anyDuplicated(names(labels)) || anyNA(labels[descriptors]) ||
        any(!nzchar(labels[descriptors])) || anyDuplicated(labels[descriptors])) {
      stop("Supply unique named labels for all selected descriptors.")
    }
    panel <- unname(labels[descriptors])
  }
  if (!is.logical(by_design) || length(by_design) != 1L || is.na(by_design)) {
    stop("by_design must be TRUE or FALSE.")
  }
  data$panel <- factor(data$column, levels = descriptors, labels = panel)
  limits <- NULL
  if (by_design) {
    if (type == "proportion") stop("by_design is available for continuous descriptors.")
    reference <- data[data$domain == "deployment", , drop = FALSE]
    data <- rbind(data[data$domain == "validation", , drop = FALSE],
      do.call(rbind, lapply(names(results), function(name) transform(reference, design = name))))
    data$panel <- factor(paste(data$design, data$panel, sep = "\n"),
      levels = as.vector(outer(panel, names(results),
                               function(label, design) paste(design, label, sep = "\n"))))
    limits <- do.call(rbind, lapply(split(data, data$column), function(d) {
      data.frame(panel = rep(unique(d$panel), each = 2L),
        x = rep(range(d$x), times = length(unique(d$panel))),
        value = rep(c(0, max(d$value)), times = length(unique(d$panel))))
    }))
  }
  if (type == "proportion") {
    labels <- unlist(lapply(descriptors, function(field) first$levels[[field]]), use.names = FALSE)
    keys <- rep(seq_along(descriptors), lengths(first$levels[descriptors]))
    ids <- paste(keys, labels)
    data$category_key <- factor(paste(match(data$column, descriptors), data$category), levels = ids)
    plot <- ggplot2::ggplot(data, ggplot2::aes(.data$category_key, .data$value, fill = .data$series)) +
      ggplot2::geom_col(position = "dodge") +
      ggplot2::scale_x_discrete(labels = stats::setNames(labels, ids)) +
      ggplot2::labs(x = NULL, y = "Proportion", fill = "Distribution")
  } else {
    data$display_series <- ifelse(data$domain == "deployment", "Deployment",
      if (by_design || length(results) == 1L) {
        ifelse(data$solution == "base", "Unweighted validation", data$solution)
      } else data$series)
    if (any(data$domain == "validation" & data$display_series == "Deployment")) {
      ind <- data$domain == "validation" & data$display_series == "Deployment"
      data$display_series[ind] <- "Validation / Deployment"
    }
    style <- shift_plot_style(data$display_series)
    plot <- ggplot2::ggplot(data, ggplot2::aes(.data$x, .data$value,
      colour = .data$display_series, linetype = .data$display_series))
    # Separate layers ensure that the deployment reference is drawn last.
    layer <- if (type == "ecdf") ggplot2::geom_step else ggplot2::geom_line
    plot <- plot + layer(data = data[data$domain == "validation", , drop = FALSE]) +
      layer(data = data[data$domain == "deployment", , drop = FALSE]) +
      ggplot2::scale_colour_manual(values = style$colour) +
      ggplot2::scale_linetype_manual(values = style$linetype)
    if (utils::packageVersion("ggplot2") >= "3.4.0") {
      plot <- plot + ggplot2::aes(linewidth = .data$display_series) +
        ggplot2::scale_linewidth_manual(values = style$linewidth, guide = "none")
    }
    if (!is.null(limits)) {
      plot <- plot + ggplot2::geom_blank(data = limits, ggplot2::aes(.data$x, .data$value),
                                         inherit.aes = FALSE)
    }
    plot <- plot + ggplot2::labs(x = NULL, y = if (type == "ecdf") "Cumulative probability"
                                else "Density", colour = "Distribution", linetype = "Distribution")
  }
  facet_scales <- if (type == "density") "free" else "free_x"
  plot <- plot + ggplot2::facet_wrap(~panel, scales = facet_scales,
    ncol = if (by_design) length(descriptors) else NULL) + ggplot2::labs(caption = caption)
  shift_plot_metadata(plot, results, list(type = type, descriptors = descriptors, solutions = solutions,
    grids = grids, normalization = "Eligible probabilities from diagnose_shift"))
}
