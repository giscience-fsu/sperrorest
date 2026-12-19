# Retained predictions. Encode and expand ordered realized memberships and
# retain compatibility with older prediction record versions.

# Record slots are positions in a split's planned occurrence vector. The
# exclusion class also serves design membership, but its base here is the
# occurrence count, not the registry. A bootstrap draw keeps its own slot.
prediction_membership <- function(value, n, parent = NULL, compact = FALSE) {
  if (is.null(value)) {
    return(NULL)
  }
  if (is_exclusion_membership(value)) {
    excluded <- unclass(value)
    if (!compact || !is.integer(excluded) || !is.null(attributes(excluded)) ||
        !identical(class(value), "sperrorest_exclusion") ||
        !length(excluded) || length(excluded) >= n ||
        anyNA(excluded) || is.unsorted(excluded, strictly = TRUE) ||
        excluded[1L] < 1L || excluded[length(excluded)] > n) {
      stop("Invalid compact occurrence exclusions.")
    }
  } else if (!identical(value, "planned")) {
    check_positions(value, n)
    if (anyDuplicated(value)) {
      stop("Membership cannot repeat a planned occurrence key.")
    }
    value <- as.integer(value)
  }
  if (!prediction_membership_contains(parent, value, n)) {
    stop("Membership must use occurrences from its preceding stage.")
  }
  value
}

# Count supplied or effective draws using planned size directly for an
# unchanged membership.
prediction_membership_size <- function(slots, n) {
  if (identical(slots, "planned")) n else training_size(slots, n)
}

# Recover ordered trial slots from the planned, explicit or exclusion
# representation.
prediction_membership_positions <- function(slots, n) {
  if (identical(slots, "planned")) seq_len(n) else training_positions(slots, n)
}

# Check that downstream recorded slots are contained in an earlier stage's
# membership when that membership is known.
prediction_membership_contains <- function(parent, child, n) {
  if (is.null(parent) || identical(parent, "planned") || identical(parent, child)) {
    return(TRUE)
  }
  if (identical(child, "planned")) {
    return(prediction_membership_size(parent, n) == n)
  }
  if (is_exclusion_membership(child)) {
    if (is_exclusion_membership(parent)) {
      return(all(unclass(parent) %in% unclass(child)))
    }
    return(sum(!parent %in% unclass(child)) == prediction_membership_size(child, n))
  }
  if (is_exclusion_membership(parent)) {
    return(!any(child %in% unclass(parent)))
  }
  all(child %in% parent)
}

# Resolve the legacy marker for effective membership equal to the rows
# supplied to fitting.
prediction_effective_membership <- function(train) {
  if (identical(train$effective, "supplied")) train$fit else train$effective
}

# A class tag has a storage cost. Retain exclusions only if they save
# more than twelve integer slots. The canonical fingerprint uses whichever
# vector is shorter regardless of the record's storage threshold.
compact_prediction_slots <- function(slots, n, canonical = FALSE) {
  if (is.null(slots) || identical(slots, "planned")) {
    return(slots)
  }
  size <- prediction_membership_size(slots, n)
  minimum_gain <- if (canonical) 0L else 12L
  if (is_exclusion_membership(slots)) {
    if (size - length(slots) > minimum_gain) {
      return(slots)
    }
    return(prediction_membership_positions(slots, n))
  }
  if (size == n && size > 0L && canonical && !is.unsorted(slots, strictly = TRUE)) {
    return("planned")
  }
  if (size < n && size - (n - size) > minimum_gain && !is.unsorted(slots, strictly = TRUE)) {
    return(exclusion_membership(seq_len(n)[-slots]))
  }
  slots
}

# Normalize legacy membership aliases and compact comparable stages without
# changing their ordered slots.
compact_prediction_stages <- function(stages, n, canonical = FALSE) {
  if ("effective" %in% names(stages)) {
    stages["effective"] <- list(prediction_effective_membership(stages))
  }
  fields <- intersect(names(stages), c("callback", "fit", "effective", "supplied", "returned"))
  stages[fields] <- lapply(stages[fields], compact_prediction_slots, n = n, canonical = canonical)
  effective <- stages$effective
  if (prediction_membership_size(effective, n) > 1L &&
      !identical(effective, "planned") && identical(effective, stages$fit)) {
    stages$effective <- "supplied"
  }
  stages
}

# Apply the stage encoding independently to training and held-out membership.
compact_prediction_membership <- function(membership, info, canonical = FALSE) {
  list(train = compact_prediction_stages(membership$train, info$n_train, canonical),
       test = compact_prediction_stages(membership$test, info$n_test, canonical))
}

# Fingerprints bind a tagged canonical payload of plain R values.
prediction_membership_payload <- function(slots) {
  if (is_exclusion_membership(slots)) list(exclude = unclass(slots)) else slots
}

# Accept only the two currently supported record encodings for ordered
# membership.
prediction_record_version <- function(version) {
  identical(version, 1L) || identical(version, 2L)
}
