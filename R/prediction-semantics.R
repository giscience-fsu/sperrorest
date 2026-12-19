# Retained predictions. Validate prediction types and align auxiliary
# probabilities, quantiles and intervals with their primary prediction rows.

# Recognize a nonempty single character label for declarations such as class,
# event or prediction field names.
prediction_label <- function(x) {
  is.character(x) && is.null(dim(x)) && length(x) == 1L && !is.na(x) && nzchar(x)
}

# Recognize finite probability levels strictly inside the unit interval for
# quantile or interval declarations.
prediction_probability <- function(x) {
  is.numeric(x) && !is.object(x) && is.null(dim(x)) &&
    all(is.finite(x) & x > 0 & x < 1)
}

# Reject unknown keys in a structured declaration so misspellings cannot
# change the intended scoring schema.
check_probabilistic_fields <- function(x, fields, label) {
  prediction_declaration(x, label)
  if (any(!names(x) %in% fields)) {
    stop("Unknown field in ", label, ".")
  }
}

# Check the fields and probability-level keys of a quantile or interval
# declaration.
check_probabilistic_table <- function(x, level, fields) {
  if (!identical(class(x), "data.frame") || !setequal(names(x), c(level, fields)) ||
      anyDuplicated(names(x)) || !nrow(x) || !prediction_probability(x[[level]]) ||
      anyDuplicated(x[[level]]) ||
      !all(vapply(x[fields], function(a) is.character(a) && is.null(dim(a)) &&
        all(!is.na(a) & nzchar(a)), logical(1)))) {
    stop("Probabilistic ", level, " declarations require a table of unique levels in (0, 1) and named columns.")
  }
}

# Check declarations separately from values. An invalid row is still a valid
# raw record and may retain a usable point prediction or other auxiliaries.
prediction_semantics <- function(prediction, auxiliary, metadata) {
  x <- metadata[["probabilistic"]]
  if (is.null(x)) {
    return(NULL)
  }
  check_probabilistic_fields(x, c("version", "location", "scale", "family", "quantiles",
                                  "intervals", "unit", "support"), "probabilistic metadata")
  if (!performance_numeric(x$version) || !identical(as.double(x$version), 1)) {
    stop("Probabilistic metadata requires version = 1L.")
  }
  if (!is.null(x$family) && !identical(x$family, "gaussian")) {
    stop("The supported predictive distribution family is 'gaussian'.")
  }
  if (!is.null(x$support)) {
    prediction_declaration(x$support, "Declared prediction support")
  }

  loc <- x$location
  if (!is.null(loc)) {
    check_probabilistic_fields(loc, c("column", "parameter"), "predictive location")
    if (!prediction_label(loc$column) || !prediction_label(loc$parameter)) {
      stop("Declare a predictive location column and parameter.")
    }
    if (loc$column == ".primary" &&
        (".primary" %in% names(auxiliary) || !performance_numeric(prediction) ||
         identical(metadata$kind, "probability"))) {
      stop("The '.primary' location must refer unambiguously to a numeric point prediction.")
    }
  }
  scale <- x$scale
  if (!is.null(scale)) {
    check_probabilistic_fields(scale, c("column", "parameter"), "prediction scale")
    if (!prediction_label(scale$column) || !prediction_label(scale$parameter) ||
        !scale$parameter %in% c("sd", "variance")) {
      stop("Declare a scale column with parameter 'sd' or 'variance'.")
    }
  }
  if (identical(x$family, "gaussian") &&
      (!identical(loc$parameter, "mean") || is.null(scale))) {
    stop("A Gaussian declaration requires a predictive mean and a predictive scale.")
  }

  q <- x$quantiles
  if (!is.null(q)) {
    check_probabilistic_table(q, "probability", "column")
    if (anyDuplicated(q$column)) {
      stop("Each quantile column must declare one probability.")
    }
  }
  intervals <- x$intervals
  if (!is.null(intervals)) {
    check_probabilistic_table(intervals, "coverage", c("lower", "upper", "type"))
    if (any(!intervals$type %in% c("central", "nominal")) ||
        any(intervals$lower == intervals$upper)) {
      stop("Intervals require distinct bounds and type 'central' or 'nominal'.")
    }
    # Reuse of the same column at the same quantile level is meaningful,
    # even when one probability was obtained by subtracting a coverage.
    central <- intervals$type == "central"
    alpha <- (1 - intervals$coverage[central]) / 2
    columns <- c(q$column, intervals$lower[central], intervals$upper[central])
    levels <- c(q$probability, alpha, 1 - alpha)
    if (any(vapply(split(levels, columns), function(p) {
      max(p) - min(p) > 4 * .Machine$double.eps
    }, logical(1)))) {
      stop("A column cannot describe incompatible quantile probabilities.")
    }
  }
  response <- unique(c(setdiff(loc$column, ".primary"), q$column,
                       intervals$lower, intervals$upper))
  if (!is.null(scale) && scale$column %in% response) {
    stop("A scale column cannot also represent a location, quantile or interval bound.")
  }
  columns <- unique(c(response, scale$column))
  for (column in columns) {
    if (!column %in% names(auxiliary) || !performance_numeric(auxiliary[[column]])) {
      stop("Probabilistic declarations require existing numeric auxiliary columns: ", column, ".")
    }
  }
  response_units <- c(x$unit, unlist(lapply(response, function(column) {
    prediction_field_unit(metadata, column)
  }), use.names = FALSE))
  scale_unit <- prediction_field_unit(metadata, scale$column)
  if (identical(scale$parameter, "sd")) {
    response_units <- c(response_units, scale_unit)
  }
  units <- unique(response_units)
  if ((!is.null(x$unit) && !prediction_label(x$unit)) || length(units) > 1L) {
    stop("Incompatible declared response units for probabilistic predictions.")
  }
  if (identical(scale$parameter, "variance") && !is.null(scale_unit)) {
    if (!length(units)) {
      if (identical(scale_unit, "1")) {
        units <- "1"
      } else if (endsWith(scale_unit, "^2")) {
        units <- substr(scale_unit, 1L, nchar(scale_unit) - 2L)
        if (startsWith(units, "(") && endsWith(units, ")")) {
          units <- substr(units, 2L, nchar(units) - 1L)
        }
      }
    }
    if (!prediction_label(units) ||
        !scale_unit %in% c(paste0(units, "^2"), paste0("(", units, ")^2"),
                           if (units == "1") "1")) {
      stop("The declared variance unit must be the squared response unit.")
    }
  }
  # Report effective response units without altering the raw declaration.
  x$unit <- if (length(units)) units else NA_character_
  x
}

# Resolve and validate the declared unit of a selected auxiliary prediction
# column.
prediction_field_unit <- function(metadata, column) {
  if (is.null(column)) {
    return(NULL)
  }
  unit <- metadata$auxiliary[[column]]$unit
  if (!is.null(unit) && !prediction_label(unit)) {
    stop("A declared probabilistic column unit must be one nonempty string.")
  }
  unit
}
