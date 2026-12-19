# Task descriptors. Compute dissimilarities in predictor space with explicit
# preprocessing and variable types so task populations can be compared on the
# same scale.

# Classify predictor columns as ordinal, nominal or continuous so pairwise
# comparisons use the appropriate dissimilarity.
feature_kind <- function(x) {
  if (is.ordered(x)) {
    return("ordinal")
  }
  if ((is.double(x) || is.integer(x)) && !is.object(x) && is.null(dim(x))) {
    return("continuous")
  }
  if (is.factor(x) || is.character(x) || is.logical(x)) {
    return("nominal")
  }
  stop("Features must be plain numeric, nominal or ordered factors.")
}

# Check that selected predictors are unique and available in both data
# populations before comparing them.
check_feature_columns <- function(columns, available) {
  if (!is.character(columns) || !length(columns) || anyNA(columns) ||
      anyDuplicated(columns) || !all(columns %in% available)) {
    stop("Select unique predictor columns declared and available in both views.")
  }
}

# Construct aligned query and reference features with shared types and scales
# for pairwise comparisons.
prepare_feature_space <- function(query, reference, columns, method, scales) {
  check_feature_columns(columns, intersect(names(query), names(reference)))
  kind <- vapply(reference[columns], feature_kind, character(1))
  query_kind <- vapply(query[columns], feature_kind, character(1))
  if (!identical(kind, query_kind)) {
    stop("Feature types must agree between prediction and reference views.")
  }
  if (method == "euclidean" && any(kind != "continuous")) {
    stop("Standardized Euclidean distance requires continuous predictors.")
  }
  if (!is.null(scales)) {
    if (!is.list(scales) || is.object(scales) || anyDuplicated(names(scales)) ||
        !setequal(names(scales), columns[kind == "continuous"]) ||
        !all(vapply(scales, function(s) {
          is.numeric(s) && !is.object(s) && length(s) == 1L &&
            is.null(dim(s)) && is.finite(s) && s > 0
        }, logical(1)))) {
      stop("Scales must be a named list of positive finite values for every continuous predictor.")
    }
  }

  prepared <- lapply(columns, function(name) {
    a <- query[[name]]
    b <- reference[[name]]
    type <- kind[[name]]
    scale <- NA_real_
    levels <- character()
    if (type == "continuous") {
      if (any(is.infinite(a)) || any(is.infinite(b))) {
        stop("Continuous predictor values cannot be infinite.")
      }
      a <- as.double(a)
      b <- as.double(b)
      observed <- b[!is.na(b)]
      if (!is.null(scales)) {
        scale <- as.double(scales[[name]])
      } else if (length(observed) >= 2L) {
        scale <- if (method == "euclidean") stats::sd(observed) else diff(range(observed))
        if (!is.finite(scale)) {
          stop("Training scaling is outside the representable range.")
        }
      }
      active <- !is.na(scale) && scale > 0
    } else if (type == "ordinal") {
      levels <- levels(b)
      if (!identical(levels(a), levels)) {
        stop("Ordered predictors require the same declared levels in the same order.")
      }
      scale <- length(levels) - 1
      active <- scale > 0
      a <- as.integer(a)
      b <- as.integer(b)
    } else {
      active <- TRUE
      a <- as.character(a)
      b <- as.character(b)
    }
    list(query = a, reference = b, type = type, scale = scale, active = active,
         levels = levels)
  })
  active <- vapply(prepared, function(x) x$active, logical(1))
  metadata <- data.frame(predictor = columns, type = unname(kind),
                         scale = vapply(prepared, function(x) x$scale, numeric(1)),
                         active = active, stringsAsFactors = FALSE)
  ordinal_levels <- lapply(prepared[kind == "ordinal"], function(x) x$levels)
  names(ordinal_levels) <- columns[kind == "ordinal"]
  list(features = prepared[active],
       preprocessing = list(source = if (is.null(scales)) "training" else "external",
                            variables = metadata, ordinal_levels = ordinal_levels))
}

# Evaluate the requested query against one candidate vector. The descriptor
# ranks only defined pairs and never materializes a full dissimilarity matrix.
standardized_euclidean_pairs <- function(features, query, candidates) {
  if (!length(features)) {
    return(rep(NA_real_, length(candidates)))
  }
  distance <- numeric(length(candidates))
  for (feature in features) {
    a <- feature$query[query]
    b <- feature$reference[candidates]
    difference <- a - b
    delta <- abs(difference / feature$scale)
    overflow <- is.infinite(difference)
    delta[overflow] <- abs(a / feature$scale - b[overflow] / feature$scale)
    # Scaled hypotenuse update avoids squaring large or very small differences.
    big <- pmax(distance, delta)
    small <- pmin(distance, delta)
    keep <- is.finite(big) & big > 0
    big[keep] <- big[keep] * sqrt(1 + (small[keep] / big[keep])^2)
    distance <- big
  }
  distance[!is.finite(distance)] <- NA_real_
  distance
}

# Accumulate per-predictor dissimilarities using only comparable values for
# each query-reference pair.
gower_pairs <- function(features, query, candidates) {
  total <- numeric(length(candidates))
  count <- integer(length(candidates))
  for (feature in features) {
    a <- feature$query[query]
    b <- feature$reference[candidates]
    comparable <- !is.na(a) & !is.na(b)
    if (feature$type == "nominal") {
      component <- as.double(a != b)
    } else {
      component <- pmin(1, abs(a - b) / feature$scale)
    }
    total[comparable] <- total[comparable] + component[comparable]
    count <- count + comparable
  }
  distance <- rep(NA_real_, length(candidates))
  available <- count > 0L
  distance[available] <- total[available] / count[available]
  distance
}
