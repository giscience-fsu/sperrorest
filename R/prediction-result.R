# Retained predictions. Construct structured predictions with explicit
# semantics for point, probability and distributional outputs.

#' Declare a structured prediction-function result
#'
#' @param prediction A numeric, logical, character or factor vector with one
#'   value per prediction occurrence. Factor levels and vector names are kept.
#' @param auxiliary Optional data frame with one row per prediction occurrence
#'   in the same order. Supply unique, nonempty column names.
#' @param metadata Optional named list of declarations. Set `kind` to
#'   `"probability"` for binary event probabilities and declare the
#'   `event_level` and two `class_levels` in their intended order.
#'   The default interprets numeric predictions as numeric values.
#'   Use `response_scale = "original"` to declare predictions on the
#'   scale of the recorded assessment response. An absent scale has this
#'   meaning for existing record-producing callbacks. A distinct nonempty
#'   scale label can describe raw predictions and is insufficient for
#'   assessment against that recorded response.
#'   Optional `primary_unit` (one label) and `primary_support` (a named list)
#'   describe the primary prediction separately from its fitting scale and
#'   probabilistic outputs. Declared units and support must agree across
#'   collected splits, including whether they were declared. A declared
#'   probabilistic location using `".primary"` also supplies its unit
#'   and support to this check.
#'   `auxiliary` may be a named list of column declarations, for example
#'   `list(sd = list(meaning = "predictive standard deviation", unit = "m"))`.
#'   `task_id` may contain explicit occurrence keys for keyed record adapters.
#'   `probabilistic` may contain versioned predictive semantics as described
#'   below. Arbitrary auxiliary columns can coexist with declared outputs.
#' @details Positional output follows the order of the rows supplied to the
#'   prediction function. Explicit keys are checked against the supplied
#'   occurrences when constructing keyed records. Vector names are preserved
#'   and do not imply occurrence keys. Matrices and lists require the caller
#'   to designate a primary vector explicitly.
#'
#'   Auxiliary names alone carry no statistical interpretation. Predictive
#'   uncertainty describes individual predictions. Uncertainty of a
#'   performance estimate concerns a separate estimation procedure.
#'   The structured result is used for validation records and by
#'   the prediction method for [fit_model()].
#'   The current legacy [sperrorest()] execution path retains its existing
#'   prediction-function conventions.
#'
#'   Keeping predictions separate from assessment weights supports later
#'   reuse in deployment-oriented estimation (Brenning and Suesse, 2026).
#' @section Probabilistic declarations:
#' Set `metadata$probabilistic` to a named list with `version = 1L`.
#' The optional fields are:
#'
#' - `location`: a list with `column` and `parameter`. Use a numeric
#'   auxiliary column or the reserved value `".primary"` to designate the
#'   primary numeric point prediction. Set `parameter = "mean"` for a predictive
#'   mean.
#' - `scale`: a list with a numeric auxiliary `column` and `parameter` of
#'   `"sd"` or `"variance"`.
#' - `family`: use `"gaussian"` only when declaring a Gaussian predictive
#'   distribution. This requires a named predictive mean and scale.
#' - `quantiles`: a data frame of `probability` and `column`. Use distinct
#'   probabilities and distinct numeric columns.
#' - `intervals`: a data frame of `coverage`, `lower`, `upper` and `type`.
#'   `lower` and `upper` name distinct numeric auxiliary columns. Each
#'   coverage must be unique. Use `"central"` for equal-tailed intervals
#'   and `"nominal"` when only nominal coverage is declared. Probabilities
#'   and coverage levels must lie strictly between zero and one.
#' - `unit`: an optional response-unit label. Declared units on referenced
#'   response-scale columns must agree. For variance, use the squared unit
#'   (for example `"m^2"` for `"m"`) if declaring a column unit.
#' - `support`: an optional named list declaring prediction support, such
#'   as `list(type = "point")`.
#'
#' Predictive spread describes the declared prediction and may omit sources
#' of uncertainty. A scale alone gives no family declaration. Parameter
#' standard errors and confidence intervals describe estimation uncertainty
#' and require separate semantics. Prediction and observations need compatible
#' support for the resulting scores to be interpretable. Declared units
#' and support are labels and are never converted or adjusted automatically.
#'
#' Declaration errors are rejected. Raw negative scales, crossing quantiles,
#' reversed intervals and missing or nonfinite values are preserved.
#' [estimate_performance()] checks values for each metric, which allows
#' point estimates and unrelated valid auxiliary fields to remain usable.
#' @return An object of class `sperrorestprediction` containing the primary
#'   prediction, any auxiliary table and declared metadata.
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#' @seealso [sperrorest()], [validation_design()], [estimate_performance()]
#' @examples
#' prediction_result(c(4, 7), auxiliary = data.frame(sd = c(1, 2)),
#'   metadata = list(auxiliary = list(sd = list(
#'     meaning = "predictive standard deviation", unit = "m"))))
#' prediction_result(c(0.1, 0.8), metadata = list(kind = "probability",
#'   event_level = "case", class_levels = c("well", "case")))
#' prediction_result(c(4, 7), auxiliary = data.frame(sigma = c(1, 2)),
#'   metadata = list(probabilistic = list(version = 1L, family = "gaussian",
#'     location = list(column = ".primary", parameter = "mean"),
#'     scale = list(column = "sigma", parameter = "sd"), unit = "m")))
#' @export
prediction_result <- function(prediction, auxiliary = NULL, metadata = NULL) {
  plain <- !is.object(prediction) && typeof(prediction) %in% c("double", "integer", "character", "logical")
  if (!is.null(dim(prediction)) || !(plain || is.factor(prediction))) {
    stop("Supply a primary prediction vector. Matrices and lists require explicit conversion.")
  }
  canonical_attribute(prediction, integer(), "prediction")
  n <- length(prediction)
  if (!is.null(auxiliary)) {
    if (!is.data.frame(auxiliary) || nrow(auxiliary) != n) {
      stop("Auxiliary output must be a data frame with one row per prediction.")
    }
    auxiliary <- as.data.frame(auxiliary)
    if (ncol(auxiliary)) {
      shift_keys(names(auxiliary), "Auxiliary column names")
    }
    prediction_payload(auxiliary)
  }
  if (!is.null(metadata)) {
    prediction_declaration(metadata, "Prediction metadata")
    if (!is.null(metadata$task_id)) {
      prediction_keys(metadata$task_id, n)
    }
    if (!is.null(metadata$auxiliary)) {
      prediction_declaration(metadata$auxiliary, "Auxiliary metadata")
      if (!all(names(metadata$auxiliary) %in% names(auxiliary)) ||
          !all(vapply(metadata$auxiliary, is.list, logical(1)))) {
        stop("Auxiliary declarations must be lists named by auxiliary columns.")
      }
      for (column in metadata$auxiliary) {
        prediction_declaration(column, "Auxiliary column declaration")
      }
    }
  }
  prediction_kind(prediction, metadata)
  semantics <- prediction_semantics(prediction, auxiliary, metadata)
  prediction_response_context(metadata, semantics)
  structure(list(prediction = prediction, auxiliary = auxiliary, metadata = metadata),
            class = "sperrorestprediction")
}

# Require an unambiguous named serializable list before storing prediction
# assumptions or metadata.
prediction_declaration <- function(x, label) {
  if (!is.list(x) || is.object(x)) {
    stop(label, " must be a named list of serializable declarations.")
  }
  if (length(x)) {
    shift_keys(names(x), label)
  }
  descriptor_payload(x)
  invisible(TRUE)
}

# Require one unique character task identifier per retained row when keyed
# output is supplied.
prediction_keys <- function(keys, n) {
  if (length(keys) != n || !is.character(keys) || is.object(keys) || !is.null(dim(keys))) {
    stop("Prediction task IDs must identify exactly one row per supplied occurrence.")
  }
  if (n) {
    shift_keys(keys, "Prediction task IDs")
  }
  invisible(TRUE)
}

# Resolve point, class or probability semantics from the declared metadata and
# accepted primary value types.
prediction_kind <- function(x, metadata) {
  kind <- metadata$kind
  labels <- is.factor(x) || is.character(x) || is.logical(x)
  if (is.null(kind)) {
    kind <- if (labels) "class" else "numeric"
  }
  if (identical(kind, "probability")) {
    levels <- metadata$class_levels
    event <- metadata$event_level
    if (!is.numeric(x) || any(!is.na(x) & (!is.finite(x) | x < 0 | x > 1)) ||
        !is.character(levels) || length(levels) != 2L ||
        !is.character(event) || length(event) != 1L || !event %in% levels) {
      stop("Binary probabilities require values in [0, 1], two class levels and an explicit event level.")
    }
    shift_keys(levels, "Probability class levels")
  } else if ((!identical(kind, "numeric") || labels) &&
             (!identical(kind, "class") || !labels)) {
    stop("Prediction kind is incompatible with the primary prediction vector.")
  } else if (!is.null(metadata$event_level) || !is.null(metadata$class_levels)) {
    stop("Explicit event and class levels are declarations for probability output.")
  }
  kind
}

# This is a comparison view only. Older records preserve absent declarations
# and their fingerprints. No label establishes conversion or support equivalence.
prediction_response_context <- function(metadata, semantics = NULL) {
  scale <- metadata[["response_scale"]]
  unit <- metadata[["primary_unit"]]
  if (!is.null(scale) && !prediction_label(scale)) {
    stop("Prediction response_scale must be a nonempty label.")
  }
  if (!is.null(unit) && !prediction_label(unit)) {
    stop("Primary prediction unit must be a nonempty label.")
  }
  support <- metadata[["primary_support"]]
  if (!is.null(support)) {
    prediction_declaration(support, "Declared primary prediction support")
  }
  if (identical(semantics$location$column, ".primary")) {
    if (!is.na(semantics$unit)) {
      if (!is.null(unit) && !identical(unit, semantics$unit)) {
        stop("The primary unit disagrees with the declared predictive location unit.")
      }
      unit <- semantics$unit
    }
    if (!is.null(semantics$support)) {
      if (!is.null(support) && !identical(prediction_payload(support), prediction_payload(semantics$support))) {
        stop("The primary support disagrees with the declared predictive location support.")
      }
      support <- semantics$support
    }
  }
  list(scale = if (is.null(scale)) "original" else scale, unit = unit,
       support = prediction_payload(support))
}

# Canonical attributes used by task descriptors omit vector names. Prediction
# names are intentional payload, while incidental data-frame row names are not.
prediction_payload <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (identical(class(x), "data.frame")) {
    return(list("data.frame", nrow(x), canonical_text(names(x)),
                unname(lapply(x, prediction_payload))))
  }
  if (is.list(x) && all(names(attributes(x)) %in% "names")) {
    return(list("list", canonical_text(names(x)), unname(lapply(x, prediction_payload))))
  }
  list(canonical_text(names(x)), canonical_attribute(x, seq_along(x), "prediction record"))
}

# Align returned predictions to intended keys and represent unavailable rows
# consistently across primary and auxiliary outputs.
normalize_prediction <- function(output, keys, metadata = NULL) {
  prediction_keys(keys, length(keys))
  if (inherits(output, "sperrorestprediction")) {
    if (!is.null(metadata)) {
      stop("Declare metadata on the structured result itself.")
    }
    result <- prediction_result(output$prediction, output$auxiliary, output$metadata)
  } else {
    result <- prediction_result(output, metadata = metadata)
  }
  if (length(result$prediction) != length(keys)) {
    stop("Prediction length must match the supplied prediction occurrences.")
  }
  supplied <- result$metadata$task_id
  if (!is.null(supplied)) {
    positions <- match(keys, supplied)
    if (anyNA(positions)) {
      stop("Prediction task IDs do not match the supplied occurrence keys.")
    }
    result$prediction <- result$prediction[positions]
    if (!is.null(result$auxiliary)) {
      result$auxiliary <- result$auxiliary[positions, , drop = FALSE]
    }
    result$metadata["task_id"] <- NULL
    if (!length(result$metadata)) {
      result$metadata <- NULL
    }
  }
  result
}
