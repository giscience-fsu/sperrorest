# Distribution shift diagnostics. Compare joint distributions using binned
# summaries, distances and domain-classifier diagnostics independently of
# outcome-model fitting.

#' Diagnose multivariate distribution shift
#'
#' @inheritParams plot_shift
#' @param methods One or more of "energy", "classifier" and "pca".
#' @param scales Optional positive finite numeric scales named for every
#'   selected descriptor. Otherwise use weighted pooled population standard
#'   deviations for energy and PCA, and training-fold scales for classification.
#' @param classifier Use "fixed" for base-trained scores evaluated under each
#'   alternative, "refit" for fit-by-solution, or "both".
#' @param folds Requested number of grouped classifier folds (at least two).
#'   The realized number is capped by the number of eligible groups.
#' @param groups For a single result, optional list with validation and/or
#'   deployment group vectors named by all task IDs in that domain. Equal
#'   supplied group labels across domains specify joint groups. Tasks for
#'   the same known observation must stay in one evaluation group.
#' @param seed Nonnegative integer seed for classifier fold assignment.
#' @param block_size Maximum number of points on each axis of an energy
#'   distance block, an integer from 1 to 1024.
#' @details Uses two or more continuous descriptor columns and the common
#'   complete-case eligibility recorded by [diagnose_shift()]. The reference
#'   distribution for scaling and PCA gives half its mass to deployment and
#'   divides the other half equally across validation-base designs. Deployment
#'   contributes once. Constant reference dimensions are omitted.
#'
#'   Energy reports the empirical plug-in functional
#'   `2 E[d(X,Y)] - E[d(X,X')] - E[d(Y,Y')]`, including diagonal terms,
#'   using Euclidean distance after common scaling. The result is on the
#'   distance scale. Computation is exact up to floating-point rounding.
#'
#'   The domain classifier uses balanced domain priors and weighted logistic
#'   regression. Each observation's repeated task occurrences share a fold
#'   by default within their domain. Domains share groups automatically only
#'   when the validation observation and deployment location fingerprints
#'   match exactly. Supply joint groups when other known physical identities
#'   or spatial groups should stay together. The classifier estimates its
#'   centering and any data-derived scaling from training folds only.
#'   AUROC gives half credit to ties and orients higher scores toward
#'   deployment. Brier scores use balanced domain mass. Positive evaluation
#'   mass without predictions makes the corresponding score undefined.
#'   The diagnostics describe the represented empirical distributions.
#' @return Energy, classifier and/or PCA results with scaling, task keys,
#'   diagnostic provenance and, for classification, realized partitions,
#'   held-out predictions and fold-level conditions.
#' @examples
#' make <- function(x, y) list(values = data.frame(task_id = letters[1:4], x, y),
#'   columns = data.frame(column = c("x", "y"), definition = c("X", "Y"),
#'                        unit = "1", missing = "NA"),
#'   definition = "Dependence fixture")
#' a <- make(c(-1, -1, 1, 1), c(-1, -1, 1, 1))
#' b <- make(c(-1, -1, 1, 1), c(1, 1, -1, -1))
#' r <- diagnose_shift(a, b)
#' diagnose_shift_multivariate(r, c("x", "y"), c("energy", "pca"))$energy
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Székely, G. J. and Rizzo, M. L. (2013). Energy statistics: A class of
#' statistics based on distances. Journal of Statistical Planning and
#' Inference, 143(8), 1249–1272. \doi{10.1016/j.jspi.2013.03.018}
#'
#' Hanley, J. A. and McNeil, B. J. (1982). The meaning and use of the area
#' under a receiver operating characteristic (ROC) curve. Radiology, 143(1),
#' 29–36. \doi{10.1148/radiology.143.1.7063747}
#'
#' Brier, G. W. (1950). Verification of forecasts expressed in terms of
#' probability. Monthly Weather Review, 78(1), 1–3.
#' \doi{10.1175/1520-0493(1950)078<0001:VOFEIT>2.0.CO;2}
#'
#' Pearson, K. (1901). On lines and planes of closest fit to systems of
#' points in space. Philosophical Magazine, 2(11), 559–572.
#' \doi{10.1080/14786440109462720}
#' @seealso [diagnose_shift()], [plot_shift_pca()],
#'   [weight_density_ratio()]
#' @export
diagnose_shift_multivariate <- function(results, descriptors, methods = "energy",
                                        scales = NULL, classifier = c("fixed", "refit", "both"),
                                        folds = 5L, groups = NULL, seed = 1L, block_size = 256L) {
  shift_keys(descriptors, "Selected descriptors")
  results <- shift_plot_inputs(results, descriptors)
  methods <- unique(match.arg(methods, c("energy", "classifier", "pca"), several.ok = TRUE))
  classifier <- match.arg(classifier)
  columns <- results[[1L]]$columns
  if (length(descriptors) < 2L || !all(columns$type[match(descriptors, columns$column)] == "continuous")) {
    stop("Select at least two continuous descriptor columns.")
  }
  if (!is.null(scales)) {
    if (!is.numeric(scales) || is.object(scales) || !is.null(dim(scales)) ||
        any(!is.finite(scales) | scales <= 0)) {
      stop("Scales must be positive finite numbers named by descriptor.")
    }
    scales <- shift_keyed_vector(scales, descriptors, "Multivariate scales")
    names(scales) <- descriptors
  }
  if ("energy" %in% methods) {
    shift_integer(block_size, 1L, 1024L, "block_size")
  }
  if ("classifier" %in% methods) {
    shift_integer(folds, 2L, .Machine$integer.max, "folds")
    if (!is.null(groups) && (length(results) != 1L || !is.list(groups) ||
        is.null(names(groups)) || anyDuplicated(names(groups)) ||
        !all(names(groups) %in% c("validation", "deployment")))) {
      stop("Supply groups as a validation/deployment list for a single diagnostic result.")
    }
  }

  series <- lapply(shift_plot_series(results, descriptors, NULL), function(s) {
    eligible <- s$mass$eligible
    s$values <- as.matrix(s$values[eligible, , drop = FALSE])
    s$mass <- s$mass[eligible, , drop = FALSE]
    s$probability <- replace(s$mass$probability, !is.finite(s$mass$probability), 0)
    s
  })
  is_target <- vapply(series, function(s) s$domain == "deployment", logical(1))
  target <- series[[which(is_target)]]
  validation <- split(series[!is_target], factor(vapply(series[!is_target], `[[`,
    character(1), "design"), levels = names(results)))
  base <- lapply(validation, function(parts) parts[[which(vapply(parts, function(s)
    s$solution == "base", logical(1)))]])
  out <- list()
  transform <- NULL
  if (any(c("energy", "pca") %in% methods)) {
    reference <- c(unname(base), list(target))
    reference_mass <- c(lapply(base, function(s) s$probability / (2 * length(base))),
                        list(target$probability / 2))
    if (any(vapply(reference_mass, sum, numeric(1)) <= 0)) {
      stop("Common energy/PCA scaling requires positive eligible base and deployment mass in every design.")
    }
    ref_x <- do.call(rbind, lapply(reference, `[[`, "values"))
    ref_p <- unlist(reference_mass, use.names = FALSE)
    transform <- shift_fit_scaling(ref_x, ref_p, scales)
    if ("energy" %in% methods) {
      y <- shift_apply_scaling(target$values, transform, target$probability > 0)
      within_target <- shift_expected_distance(y, target$probability, y, target$probability, block_size)
      out$energy <- do.call(rbind, lapply(validation, function(parts) {
        do.call(rbind, lapply(parts, function(s) {
          x <- shift_apply_scaling(s$values, transform, s$probability > 0)
          shift_energy_row(s, x, y, target$probability, within_target, block_size)
        }))
      }))
      rownames(out$energy) <- NULL
    }
    if ("pca" %in% methods) {
      out$pca <- shift_common_pca(series, ref_x, ref_p, transform)
    }
  }
  if ("classifier" %in% methods) {
    out$classifier <- stats::setNames(lapply(names(results), function(name) {
      shift_domain_diagnostic(results[[name]], validation[[name]], target, scales, classifier,
                              folds, groups, seed)
    }), names(results))
  }
  out$provenance <- list(version = 1L, descriptors = descriptors, methods = methods,
    diagnostics = lapply(results, function(x) x$provenance$diagnostic_id),
    supplied_scales = scales, common_scaling = transform,
    energy_block_size = if ("energy" %in% methods) as.integer(block_size),
    reference = if (!is.null(transform)) c(stats::setNames(rep(1 / (2 * length(base)), length(base)),
      paste0("validation:", names(base))), deployment = 1 / 2),
    classifier = if ("classifier" %in% methods) list(strategy = classifier,
      adapter = "weighted logistic v1", folds = as.integer(folds), seed = as.integer(seed),
      grouping = groups, prior = c(validation = .5, deployment = .5)))
  if ("classifier" %in% methods) {
    out$provenance$partitions <- lapply(out$classifier, function(x) {
      design_fingerprint("shift-classifier-partition", descriptor_payload(x$partitions))
    })
  }
  if ("pca" %in% methods) {
    out$provenance$pca_id <- design_fingerprint("shift-common-pca", list(
      dimnames(out$pca$loadings), as.double(out$pca$loadings), out$pca$variance))
  }
  out$provenance$diagnostic_id <- design_fingerprint("shift-multivariate",
    descriptor_payload(out$provenance))
  out
}

# Validate bounded integer settings for multivariate binning or grouped
# evaluation.
shift_integer <- function(x, low, high, label) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x != floor(x) ||
      x < low || x > high) {
    stop(label, " must be an integer between ", low, " and ", high, ".")
  }
}

# Calculate the common centering and scaling from positive-mass reference
# rows, recording usable nonconstant columns.
shift_fit_scaling <- function(x, mass, scales = NULL) {
  pos <- mass > 0
  x <- x[pos, , drop = FALSE]
  p <- shift_probability(mass[pos])
  unit <- apply(abs(x), 2L, max)
  unit[unit == 0] <- 1
  origin <- x[which.max(p), ]
  delta <- vapply(seq_len(ncol(x)), function(j) {
    shift_difference(x[, j], origin[j], unit[j])
  }, numeric(nrow(x)))
  dim(delta) <- dim(x)
  offset <- colSums(delta * p)
  active <- apply(delta, 2L, function(z) any(z != z[1L]))
  sd <- if (is.null(scales)) vapply(seq_len(ncol(x)), function(j) {
    shift_moments(x[, j], p, unit[j])[["sd"]]
  }, numeric(1)) else scales / unit
  if (is.null(scales) && any(active & (!is.finite(sd) | sd <= 0))) {
    stop("Data-derived multivariate scale is outside the representable range.")
  }
  list(columns = colnames(x), unit = unname(unit), origin = unname(origin),
       offset = unname(offset), scaled_sd = unname(sd), active = active,
       supplied = scales)
}

# Project numeric descriptor rows onto the selected common scales so both task
# domains use the same transformation.
shift_apply_scaling <- function(x, scaling, required = rep(TRUE, nrow(x))) {
  selected <- which(scaling$active)
  z <- matrix(0, nrow(x), length(selected), dimnames = list(NULL, scaling$columns[selected]))
  for (out in seq_along(selected)) {
    j <- selected[out]
    if (is.null(scaling$supplied)) {
      z[required, out] <- (shift_difference(x[required, j], scaling$origin[j], scaling$unit[j]) -
        scaling$offset[j]) / scaling$scaled_sd[j]
    } else {
      scale <- scaling$supplied[j]
      offset <- scaling$offset[j] * scaling$unit[j]
      z[required, out] <- shift_difference(x[required, j], scaling$origin[j], scale) -
        offset / scale
    }
  }
  if (any(!is.finite(z))) {
    stop("Multivariate transformed values are outside the representable range.")
  }
  z
}

# Empirical product-mass expectation, including within-domain diagonal pairs.
shift_expected_distance <- function(x, px, y, py, block) {
  ix <- which(px > 0)
  iy <- which(py > 0)
  if (!length(ix) || !length(iy)) return(NA_real_)
  if (!ncol(x)) return(0)
  xs <- split(ix, (seq_along(ix) - 1L) %/% block)
  ys <- split(iy, (seq_along(iy) - 1L) %/% block)
  total <- 0
  for (i in xs) {
    for (j in ys) {
      distance <- matrix(0, length(i), length(j))
      for (k in seq_len(ncol(x))) {
        delta <- abs(outer(x[i, k], y[j, k], "-"))
        if (any(!is.finite(delta))) stop("A multivariate distance exceeds numeric range.")
        big <- pmax(distance, delta)
        small <- pmin(distance, delta)
        nz <- big > 0
        distance[nz] <- big[nz] * sqrt(1 + (small[nz] / big[nz])^2)
      }
      total <- total + sum(distance * (px[i] %o% py[j]))
    }
  }
  if (!is.finite(total)) stop("Expected multivariate distance exceeds numeric range.")
  total
}

# Weight the three empirical distance expectations of Székely and Rizzo
# (2013, doi:10.1016/j.jspi.2013.03.018) using the common probability scale.
shift_energy_row <- function(s, x, y, py, within_target, block) {
  cross <- shift_expected_distance(x, s$probability, y, py, block)
  within <- shift_expected_distance(x, s$probability, x, s$probability, block)
  # Subtract at the scale of the expectations before adding them.
  energy <- (cross - within) + (cross - within_target)
  if (!is.na(energy) && energy < 0) {
    tolerance <- 1e-12 * max(cross, within, within_target)
    if (energy < -tolerance) stop("Negative energy exceeds the numerical tolerance.")
    energy <- 0
  }
  data.frame(design = s$design, solution = s$solution, energy = energy,
    cross = cross, within_validation = within, within_deployment = within_target)
}
