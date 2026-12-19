# Design, task populations and membership. Expose selected split memberships
# with observation IDs and occurrence order for review and interchange.

# Compact training draws are the complement of sorted exclusions in the
# shared registry order. Test positions retain their own order and repeats.
exclusion_membership <- function(excluded) {
  structure(excluded, class = "sperrorest_exclusion")
}

# Distinguish the class used for omitted registry positions from an ordinary
# vector of included training draws.
is_exclusion_membership <- function(train) inherits(train, "sperrorest_exclusion")

# Expand an ordered compact complement against the registry size; explicit
# draws retain their order and multiplicity.
training_positions <- function(train, n) {
  if (!is_exclusion_membership(train)) {
    return(train)
  }
  excluded <- unclass(train)
  if (!length(excluded)) {
    return(seq_len(n))
  }
  seq_len(n)[-excluded]
}

# Map selected training-draw slots to original registry row positions. For
# a compact complement and few requested slots, avoid expanding all retained
# rows: adjusted exclusion indices count the retained rows before each
# excluded row, and findInterval counts exclusions before each requested slot.
# Explicit draw lists preserve order and repeated occurrences.
training_registry_positions <- function(train, n, slots) {
  if (is_exclusion_membership(train) && length(slots) < training_size(train, n) / 2) {
    excluded <- unclass(train)
    return(slots + findInterval(slots - 1L, excluded - seq_along(excluded)))
  }
  training_positions(train, n)[slots]
}

# Count all training draws without expanding compact complements or removing
# explicit bootstrap multiplicity.
training_size <- function(train, n) {
  if (is_exclusion_membership(train)) {
    return(n - length(train))
  }
  length(train)
}

# Count distinct training observations, using the complement length directly
# where repeated draws cannot occur.
training_unique_size <- function(train, n) {
  if (is_exclusion_membership(train)) {
    return(training_size(train, n))
  }
  length(unique(train))
}

# Retrieve a fold by the stored repetition and split positions, independently
# of optional human-readable labels.
planned_fold <- function(design, position) {
  design$partitions[[design$splits$repetition_pos[position]]][[design$splits$split_pos[position]]]
}

# Visit folds in the split table's order, passing both the stored membership
# and its split-table position to the callback.
map_planned_folds <- function(design, fun) {
  lapply(seq_len(nrow(design$splits)), function(position) {
    fun(planned_fold(design, position), position)
  })
}

# Expand only the training complement in one fold, leaving its test order and
# other metadata intact.
materialize_fold <- function(fold, n) {
  fold$train <- training_positions(fold$train, n)
  fold
}

# Input lists may mix explicit and compact folds. A compact container uses
# its own class so it cannot be passed off as a legacy represampling object.
compact_partition_plan <- function(repetitions) {
  if (!is.list(repetitions)) {
    stop("Supply a list of compact repetitions.")
  }
  class(repetitions) <- "sperrorestcompact"
  normalise_design_partitions(repetitions)
}

# Convert compact internal partitions back to explicit nested draws for legacy
# consumers.
materialize_partition_plan <- function(partitions, n) {
  if (!inherits(partitions, "sperrorestcompact")) {
    return(partitions)
  }
  parts <- lapply(partitions, function(repetition) {
    structure(lapply(repetition, materialize_fold, n = n), class = "resampling")
  })
  structure(parts, class = "represampling")
}

# Schema 2 uses exclusions canonically only if shorter. Explicit and compact
# inputs encode the same ordered train/test occurrences. Materialization of
# a dense exclusion list is bounded by the size of that exclusion list.
split_membership_fingerprint <- function(dataset_id, fold, n, schema) {
  train <- fold$train
  if (schema == 1L) {
    return(design_fingerprint("split", list(dataset_id, as.integer(train), as.integer(fold$test))))
  }
  if (is_exclusion_membership(train) && length(train) < training_size(train, n)) {
    payload <- list(kind = "complement", positions = as.integer(train))
  } else {
    positions <- as.integer(training_positions(train, n))
    if (length(positions) > n - length(positions) && !is.unsorted(positions, strictly = TRUE)) {
      payload <- list(kind = "complement", positions = seq_len(n)[-positions])
    } else {
      payload <- list(kind = "explicit", positions = positions)
    }
  }
  design_fingerprint("split-membership-v2", list(dataset_id, payload, as.integer(fold$test)))
}

# Convert only folds for which the shared observation order represents the
# exact original vector and the stored complement is shorter. Keep explicit
# annotations, numeric index types and names when a fold cannot be converted.
compact_explicit_plan <- function(partitions, n, policy) {
  parts <- normalise_design_partitions(partitions)
  for (i in seq_along(parts)) {
    for (j in seq_along(parts[[i]])) {
      fold <- parts[[i]][[j]]
      check_design_fold(fold, n, policy, i, j)
      train <- fold$train
      if (is.integer(train) && is.null(attributes(train)) &&
          length(train) > n - length(train) && !is.unsorted(train, strictly = TRUE)) {
        fold$train <- exclusion_membership(seq_len(n)[-train])
        parts[[i]][[j]] <- fold
      }
    }
  }
  compact_partition_plan(parts)
}
