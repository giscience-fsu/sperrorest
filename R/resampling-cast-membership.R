# Spatial validation designs. Convert CAST inputs and returned indices to
# checked observation positions and record which target and training data the
# backend received.

# Use the training list order as the fold order. If both lists are named,
# match by label without changing any within-fold index order.
cast_fold_labels <- function(x) {
  labels <- names(x)
  if (!is.null(labels) && (anyNA(labels) || any(!nzchar(labels)) || anyDuplicated(labels))) {
    stop("CAST returned invalid fold labels.")
  }
  labels
}

# Align CAST's train and test lists by labels when available, otherwise
# require the expected positional count.
align_cast_folds <- function(x, labels, size) {
  if (!is.list(x) || is.data.frame(x) || length(x) != size) {
    stop("CAST returned mismatched index lists.")
  }
  given <- cast_fold_labels(x)
  if (!is.null(given) && !is.null(labels)) {
    if (!setequal(given, labels)) {
      stop("CAST returned mismatched fold labels.")
    }
    x <- x[labels]
  }
  x
}

# Translate CAST's returned draw indices to ordered package folds and
# determine the applicable membership policy.
cast_partitions <- function(result, n) {
  train <- result$indx_train
  test <- result$indx_test
  if (!is.list(train) || !length(train) || !is.list(test)) {
    stop("CAST did not return training and validation index lists.")
  }
  labels <- cast_fold_labels(train)
  if (is.null(labels)) {
    labels <- cast_fold_labels(test)
  }
  test <- align_cast_folds(test, labels, length(train))
  reported <- result$indx_exclude
  if (!is.null(reported)) {
    reported <- align_cast_folds(reported, labels, length(train))
  }
  # CAST's distance matrix can attach the input row numbers to each index.
  # These names can be recovered exactly from their positions. Keep all other
  # index annotations on the explicit membership path.
  positional_names <- vapply(train, function(index) {
    !is.null(names(index)) && identical(names(index), as.character(index))
  }, logical(1))
  train[positional_names] <- lapply(train[positional_names], unname)
  folds <- Map(function(train, test) list(train = train, test = test), train, test)
  names(folds) <- labels
  replacement <- any(vapply(folds, function(fold) {
    anyDuplicated(fold$train) > 0L || anyDuplicated(fold$test) > 0L
  }, logical(1)))
  assessment <- if (replacement) "custom" else "heldout"
  policy <- design_membership_policy(assessment, FALSE, replacement)
  plan <- compact_explicit_plan(list(`1` = folds), n, policy)
  excluded <- lapply(seq_along(train), function(i) {
    extra <- setdiff(seq_len(n), c(train[[i]], test[[i]]))
    if (!is.null(reported)) {
      indices <- reported[[i]]
      if (length(indices)) {
        check_positions(indices, n)
      }
      if (anyDuplicated(indices) || !setequal(extra, indices)) {
        stop("CAST exclusion indices disagree with the realized training and validation indices.")
      }
      return(indices)
    }
    extra
  })
  list(partitions = plan, assessment = assessment, replacement = replacement, excluded = excluded,
       positional_train_names = unname(positional_names),
       exclusion_source = if (is.null(reported)) "derived from realized indices" else "CAST indx_exclude")
}

# Build a keyed validation plan from checked CAST membership and attach the
# backend settings and conditions used to produce it.
finish_cast_design <- function(registry, predictors, membership, target, spec, settings) {
  design <- new_validation_design(registry, membership$partitions,
    assessment = membership$assessment, allow_overlap = FALSE, replacement = membership$replacement)
  design$predictors <- predictors
  descriptor <- characterize_tasks(design, descriptor_neighbours, predictors = character())
  tasks <- cbind(design$tasks[c("task_id", "split_id", "obs_id")],
                 realized_m = descriptor$values$nn_1_m, base_mass = 1)
  if (any(!is.finite(tasks$realized_m))) {
    stop("Realized CAST validation distances must be finite in metres.")
  }
  design$descriptors$cast_nn <- descriptor
  splits <- design$splits[c("split_id", "label", "fingerprint", "n_test", "n_train")]
  splits$n_excluded <- lengths(membership$excluded)
  splits$positional_train_names <- membership$positional_train_names
  excluded <- stats::setNames(membership$excluded, splits$split_id)
  diagnostics <- list(status = settings$status, tasks = tasks, splits = splits, excluded = excluded,
    exclusion_source = membership$exclusion_source, n_fits = nrow(splits), n_tasks = nrow(tasks),
    distance = buffer_distance_convention(spec), target = target$rows,
    target_provenance = target$provenance,
    wasserstein_m = buffer_wasserstein(tasks$realized_m, tasks$base_mass, target$rows),
    backend = settings)
  design$diagnostics$cast <- diagnostics
  generation_id <- design_fingerprint("cast-generation", descriptor_payload(list(
    design$identity$design_id, target$provenance$distribution_id,
    settings[c("package", "version", "method", "effective", "seed", "rng",
               "target_sampling", "backend_distance", "status")])))
  design$provenance$recorded$cast <- c(list(generation_id = generation_id,
    target = target$provenance, split_fingerprints = splits$fingerprint), settings)
  design
}
