# Plots. Prepare marginal diagnostic data including weighted distribution
# curves and comparable display scales.

# Normalize a diagnostic result or named collection of results for comparable
# panels.
shift_plot_inputs <- function(results, descriptors = NULL, solutions = NULL,
                              standardized = FALSE) {
  # Recognize the versioned structure and diagnostic identifier expected by
  # these plotting helpers.
  is_result <- function(x) is.list(x) && identical(x$provenance$version, 1L) &&
    is.character(x$provenance$diagnostic_id)
  if (is_result(results)) {
    results <- list(Validation = results)
  }
  if (!is.list(results) || !length(results) ||
      !all(vapply(results, is_result, logical(1)))) {
    stop("Supply a diagnose_shift() result or a named list of results.")
  }
  shift_keys(names(results), "Design names")
  first <- results[[1L]]
  if (!is.null(descriptors)) {
    shift_keys(descriptors, "Selected descriptors")
  }
  if (!is.null(solutions)) {
    shift_keys(solutions, "Selected solutions")
  }
  # Check the whole selected intake because complete cases can depend on
  # columns that are not displayed in a particular comparison.
  target_fields <- c("task_id", "eligible", "mass", "probability")
  for (result in results) {
    if (!identical(result$provenance$source$deployment, first$provenance$source$deployment) ||
        !identical(result$provenance$deployment, first$provenance$deployment) ||
        !identical(result$values$deployment, first$values$deployment) ||
        !identical(result$masses$deployment[target_fields], first$masses$deployment[target_fields])) {
      stop("Comparisons require the same deployment target, descriptors and eligible masses.")
    }
    if (!identical(result$columns, first$columns) || !identical(result$levels, first$levels) ||
        !identical(result$provenance$missing, first$provenance$missing) ||
        !identical(result$provenance$preprocessing_rules, first$provenance$preprocessing_rules)) {
      stop("Comparisons require matching descriptor metadata, category schemas and missingness policies.")
    }
    if (!all(descriptors %in% result$columns$column)) {
      stop("Select descriptors present in every result.")
    }
    if (!all(solutions %in% result$masses$validation$solution)) {
      stop("Select solutions present in every result.")
    }
    if (standardized &&
        !identical(result$provenance$reference_scales[descriptors],
                   first$provenance$reference_scales[descriptors])) {
      stop("Standardized comparisons require identical reference scales. Supply common scales to diagnose_shift().")
    }
  }
  results
}

# Select domain and solution rows and assemble the descriptor, eligibility and
# mass data required per plot series.
shift_plot_series <- function(results, descriptors, solutions) {
  series <- list()
  for (design in names(results)) {
    result <- results[[design]]
    mass <- result$masses$validation
    use <- if (is.null(solutions)) unique(mass$solution) else solutions
    for (solution in use) {
      rows <- mass[mass$solution == solution, , drop = FALSE]
      values <- result$values$validation
      series[[length(series) + 1L]] <- list(design = design, solution = solution,
        domain = "validation", label = paste(design, solution, sep = " / "), mass = rows,
        values = values[match(rows$task_id, values$task_id), descriptors, drop = FALSE])
    }
  }
  first <- results[[1L]]
  rows <- first$masses$deployment
  values <- first$values$deployment
  series[[length(series) + 1L]] <- list(design = NA_character_, solution = NA_character_,
    domain = "deployment", label = "Deployment", mass = rows,
    values = values[match(rows$task_id, values$task_id), descriptors, drop = FALSE])
  labels <- make.unique(vapply(series, `[[`, character(1), "label"))
  for (i in seq_along(series)) {
    series[[i]]$label <- labels[i]
  }
  series
}

# Attach the existing comparison identifiers to every row of a computed
# plotting series.
shift_label_rows <- function(data, series) {
  n <- nrow(data)
  data$design <- rep(series$design, n)
  data$solution <- rep(series$solution, n)
  data$domain <- rep(series$domain, n)
  data$series <- rep(series$label, n)
  data
}

# Create unique display labels for modelled design-and-weighting combinations
# without merging different solutions.
shift_design_labels <- function(design, solution) {
  key <- paste(nchar(design), design, solution, sep = ":")
  labels <- make.unique(paste(design, solution, sep = " / ")[!duplicated(key)])
  labels[match(key, unique(key))]
}

# Select the eligible rows with finite positive normalized probability used to
# draw a distribution.
shift_plot_probability_rows <- function(series) {
  which(series$mass$eligible & is.finite(series$mass$probability) & series$mass$probability > 0)
}

# Evaluate the step function of the selected descriptor values using the
# already normalized series probabilities.
shift_plot_weighted_cdf <- function(x, probability, knots) {
  ordered <- order(x)
  # Use the same normalized task probabilities as the diagnostic.
  cdf <- list(distance = x[ordered], cumulative = cumsum(probability[ordered]))
  cdf$cumulative[length(ordered)] <- 1
  buffer_cdf_at(cdf, knots)
}

# Count eligible positive-mass base validation tasks within each design.
shift_plot_base_counts <- function(results) {
  vapply(results, function(result) {
    mass <- result$masses$validation
    sum(mass$solution == "base" & mass$eligible & mass$probability > 0)
  }, integer(1))
}

# Validate plotting resolution and construct comparison grids spanning the
# configured data and bandwidths.
shift_plot_grids <- function(series, descriptors, bandwidth, grid_size, maximum = 1024L,
                             dimension = 1L, base_counts = NULL, base_results = NULL) {
  if (!is.numeric(grid_size) || length(grid_size) != 1L || !is.finite(grid_size) ||
      grid_size != floor(grid_size) || grid_size < 16 || grid_size > maximum) {
    stop("grid_size must be an integer between 16 and ", maximum, ".")
  }
  if (!is.null(bandwidth) && (!is.numeric(bandwidth) ||
      !(length(bandwidth) %in% c(1L, length(descriptors))) ||
      any(!is.finite(bandwidth) | bandwidth <= 0))) {
    stop("Supply a positive finite bandwidth, scalar or one per descriptor.")
  }
  grids <- lapply(seq_along(descriptors), function(i) {
    field <- descriptors[i]
    support <- unlist(lapply(series, function(x) x$values[[field]][shift_plot_probability_rows(x)]),
                      use.names = FALSE)
    if (!length(support)) {
      stop("No eligible positive probability for ", field, ".")
    }
    bounds <- range(support)
    h <- if (is.null(bandwidth)) {
      reference <- series[[length(series)]]
      pos <- shift_plot_probability_rows(reference)
      x <- reference$values[[field]][pos]
      p <- reference$mass$probability[pos]
      magnitude <- max(abs(x), 1)
      spread <- if (length(x)) {
        sd <- shift_moments(x, p, magnitude)[["sd"]]
        sorted <- order(x)
        cumulative <- cumsum(p[sorted])
        q <- x[sorted][findInterval(c(.25, .75), cumulative, left.open = TRUE) + 1L]
        iqr <- shift_difference(q[2L], q[1L], magnitude)
        if (iqr > 0) min(sd, iqr / 1.349) else sd
      } else 0
      counts <- c(base_counts, length(pos))
      n <- if (any(counts > 0)) max(2, min(counts[counts > 0])) else 2
      candidate <- .9 * spread * n^(-1 / (4 + dimension)) * magnitude
      if (candidate == 0) {
        reference_bounds <- bounds
        if (!is.null(base_results)) {
          bases <- shift_plot_series(base_results, field, "base")
          reference_bounds <- range(unlist(lapply(bases, function(s) {
            s$values[[field]][shift_plot_probability_rows(s)]
          })))
        }
        scale <- max(abs(reference_bounds), 1)
        candidate <- shift_difference(reference_bounds[2L], reference_bounds[1L], scale) / 30 * scale
      }
      if (candidate > 0) {
        candidate <- max(candidate, max(abs(bounds)) * .Machine$double.eps * grid_size / 4)
      }
      candidate
    } else rep_len(bandwidth, length(descriptors))[i]
    if (h == 0) {
      stop("Supply an explicit bandwidth for constant descriptor ", field, ".")
    }
    limits <- bounds + c(-4, 4) * h
    if (!is.finite(diff(limits))) {
      stop("Density grid is outside the representable range for ", field, ".")
    }
    grid <- seq(limits[1L], limits[2L], length.out = grid_size)
    if (anyDuplicated(grid)) {
      stop("Density grid has repeated coordinates. Increase bandwidth for ", field, ".")
    }
    list(grid = grid, bandwidth = h)
  })
  stats::setNames(grids, descriptors)
}

# Evaluate a Gaussian kernel mixture on a shared grid using normalized task
# probabilities.
shift_density_1d <- function(x, probability, grid, bandwidth) {
  density <- vapply(grid, function(at) sum(probability * stats::dnorm(at, x, bandwidth)), numeric(1))
  if (any(!is.finite(density))) {
    stop("Density is outside the representable range.")
  }
  density
}

# Compute the product-kernel density on a shared grid in bounded row blocks,
# retaining every task with positive mass.
shift_density_2d <- function(x, y, probability, gx, gy, hx, hy) {
  # Bound the two temporary task-by-grid kernel matrices without thinning.
  block <- 8192L
  density <- matrix(0, length(gx), length(gy))
  for (start in seq.int(1L, length(x), by = block)) {
    i <- seq.int(start, min(start + block - 1L, length(x)))
    kx <- outer(x[i], gx, function(value, at) stats::dnorm(at, value, hx))
    ky <- outer(y[i], gy, function(value, at) stats::dnorm(at, value, hy))
    density <- density + crossprod(kx, ky * probability[i])
  }
  if (any(!is.finite(density))) {
    stop("Bivariate density is outside the representable range.")
  }
  as.vector(density)
}

# Attach the diagnostic identities and selected display settings for later
# inspection of a plot.
shift_plot_metadata <- function(plot, results, settings) {
  attr(plot, "shift_plot") <- list(settings = settings,
    diagnostics = lapply(results, function(x) x$provenance$diagnostic_id),
    reference_scales = lapply(results, function(x) x$provenance$reference_scales),
    mass_summary = lapply(results, `[[`, "mass_summary"),
    weight_summary = lapply(results, `[[`, "weight_summary"))
  plot
}

# Check the optional graphics dependency and tell the user which package
# plotting requires.
shift_plot_require <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Install the optional package ggplot2 to plot shift diagnostics.")
  }
}


# Stable semantic colours; arbitrary comparison labels retain distinct colours.
shift_plot_style <- function(labels) {
  labels <- unique(as.character(labels))
  colour <- stats::setNames(grDevices::hcl.colors(length(labels), "Dark 3"), labels)
  line <- stats::setNames(rep("solid", length(labels)), labels)
  width <- stats::setNames(rep(.7, length(labels)), labels)
  lower <- tolower(sub("^.* / ", "", labels))
  deployment <- labels == "Deployment"
  base <- lower %in% c("base", "unweighted validation", "before weighting")
  calibration <- grepl("\\bcalibration\\b", lower)
  ratio <- grepl("\\bdensity[- ]ratio\\b", lower)
  colour[deployment] <- "#1655C4"
  if (sum(base) == 1L) {
    colour[base] <- "#CF4141"
  }
  distinct <- !(duplicated(lower) | duplicated(lower, fromLast = TRUE))
  colour[calibration & distinct] <- "#26947E"
  colour[ratio & distinct] <- "#8652AD"
  colour[grepl("\\blogistic\\b", lower) & distinct] <- "#D48B24"
  colour[grepl("\\bridge\\b", lower) & distinct] <- "#8652AD"
  colour[grepl("\\belastic[ -]net\\b", lower) & distinct] <- "#AD69A0"
  line[deployment] <- "dashed"
  line[grepl("shrink", lower)] <- "dotted"
  line[grepl("truncat", lower)] <- "dotdash"
  width[deployment] <- 1.15
  width[base] <- .95
  list(colour = colour, linetype = line, linewidth = width)
}

# Translate internal solution labels into readable series labels for the plot
# legend.
shift_plot_legend <- function(labels) {
  labels <- sub("^Validation / ", "", labels)
  labels[labels == "base"] <- "Unweighted validation"
  sub(" / base$", " / Unweighted", labels)
}
