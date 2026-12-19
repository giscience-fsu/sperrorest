# Design, task populations and membership. Build and check validation plans
# from ordered training and test draws. Keep display labels separate from the
# keys used to associate tasks and predictions. Recompute validation design
# keys and check serialized design contents. Split access may expand a single
# compact membership on demand.

# This validator belongs to the design layer. Legacy resampling functions and
# validators continue to use their existing list conventions.
normalise_design_partitions <- function(partitions) {
  compact <- inherits(partitions, "sperrorestcompact")
  plain <- is.list(partitions) && !is.object(partitions)
  # Recognize a single fold by its train or test vectors so it can be wrapped
  # into the nested plan layout.
  fold_list <- function(x) {
    if (!is.list(x)) {
      return(FALSE)
    }
    members <- x[intersect(c("train", "test"), names(x))]
    length(members) > 0L && any(!vapply(members, is.list, logical(1)))
  }
  if (inherits(partitions, "resampling") ||
      (plain && any(vapply(partitions, fold_list, logical(1))))) {
    partitions <- list(partitions)
  }
  if (!is.list(partitions) || !length(partitions) ||
      (is.object(partitions) && !compact && !inherits(partitions, "represampling"))) {
    stop("Expected nonempty realized resampling partitions.")
  }
  for (i in seq_along(partitions)) {
    repetition <- partitions[[i]]
    if (!is.list(repetition) || !length(repetition) ||
        (is.object(repetition) && !inherits(repetition, "resampling"))) {
      stop("Invalid repetition at position ", i, ".")
    }
    class(repetition) <- "resampling"
    partitions[[i]] <- repetition
  }
  class(partitions) <- if (compact) "sperrorestcompact" else "represampling"
  partitions
}

# Determine allowed train-test overlap and repeated draws from the assessment
# mode and explicit overrides.
design_membership_policy <- function(assessment, allow_overlap, replacement) {
  assessment <- match.arg(assessment, c("heldout", "bootstrap", "custom"))
  if (is.null(allow_overlap)) {
    allow_overlap <- assessment == "bootstrap"
  }
  if (is.null(replacement)) {
    replacement <- assessment == "bootstrap"
  }
  for (flag in list(allow_overlap, replacement)) {
    if (!identical(flag, TRUE) && !identical(flag, FALSE)) {
      stop("allow_overlap and replacement must each be TRUE or FALSE.")
    }
  }
  if (assessment == "heldout" && (allow_overlap || replacement)) {
    stop("Held-out designs require disjoint membership without replacement.")
  }
  list(assessment = assessment, allow_overlap = allow_overlap, replacement = replacement)
}

# Validate ordered train and test indices against the registered population
# and the assessment mode's overlap and replacement rules.
check_design_fold <- function(fold, n, policy, repetition, split) {
  location <- paste0(" (repetition ", repetition, ", split ", split, ").")
  if (!is.list(fold) || is.object(fold) || anyDuplicated(names(fold)) ||
      !all(c("train", "test") %in% names(fold))) {
    stop("A split must contain train and test membership", location)
  }
  for (role in c("train", "test")) {
    index <- fold[[role]]
    if (role == "train" && is_exclusion_membership(index)) {
      excluded <- unclass(index)
      if (!is.integer(excluded) || !is.null(attributes(excluded)) ||
          anyNA(excluded) || any(excluded < 1L | excluded > n) ||
          is.unsorted(excluded, strictly = TRUE)) {
        stop("Invalid sorted unique training exclusions", location)
      }
      if (length(excluded) == n) {
        stop("Empty train membership", location)
      }
      next
    }
    if (!length(index)) {
      stop("Empty ", role, " membership", location)
    }
    if (is.object(index)) {
      stop("Invalid ", role, " indices", location)
    }
    tryCatch(check_positions(index, n), error = function(e) {
      stop("Invalid ", role, " indices", location, " ", conditionMessage(e), call. = FALSE)
    })
    if (!policy$replacement && anyDuplicated(index)) {
      stop("Repeated ", role, " membership requires replacement", location)
    }
  }
  if (!policy$allow_overlap) {
    overlap <- if (is_exclusion_membership(fold$train)) {
      any(!fold$test %in% unclass(fold$train))
    } else {
      any(fold$test %in% fold$train)
    }
    if (overlap) {
      stop("Overlapping train and test membership", location)
    }
  }
}

# Preserve supplied list names as display labels, with missing labels for
# unnamed positions.
design_label <- function(x) {
  if (is.null(names(x))) {
    return(rep(NA_character_, length(x)))
  }
  canonical_text(names(x))
}

# A split fingerprint is independent of its position in the design. Its key
# also identifies the occurrence of that split in this particular design.
build_planned_design <- function(registry, partitions, policy, schema = 1L) {
  if (!identical(schema, 1L) && !identical(schema, 2L)) {
    stop("Unsupported validation design identity schema.")
  }
  compact <- inherits(partitions, "sperrorestcompact")
  if (compact && schema != 2L) {
    stop("Compact membership requires validation design identity schema 2.")
  }
  n <- length(registry$obs_id)
  dataset_id <- dataset_fingerprint(registry)
  repetitions <- seq_along(partitions)
  fold_counts <- lengths(partitions)
  repetition_pos <- rep(repetitions, fold_counts)
  split_pos <- sequence(fold_counts)
  split_hashes <- character(length(split_pos))
  test_sizes <- integer(length(split_pos))
  train_sizes <- integer(length(split_pos))
  for (k in seq_along(split_pos)) {
    i <- repetition_pos[k]
    j <- split_pos[k]
    fold <- partitions[[i]][[j]]
    if (is_exclusion_membership(fold$train) && !compact) {
      stop("Exclusion membership requires a compact partition container.")
    }
    check_design_fold(fold, n, policy, i, j)
    split_hashes[k] <- split_membership_fingerprint(dataset_id, fold, n, schema)
    train_sizes[k] <- training_size(fold$train, n)
    test_sizes[k] <- length(fold$test)
  }
  split_labels <- unlist(lapply(partitions, design_label), use.names = FALSE)
  domain <- if (schema == 1L) "design" else "design-membership-v2"
  design_id <- design_fingerprint(domain, list(
    dataset_id, unname(fold_counts), design_label(partitions), split_labels,
    split_hashes, policy
  ))
  repetition_id <- paste0(design_id, "/r", repetitions)
  split_id <- paste0(repetition_id[repetition_pos], "/s", split_pos)
  repetition_table <- data.frame(repetition_id = repetition_id,
                                 label = design_label(partitions),
                                 position = repetitions, stringsAsFactors = FALSE)
  # first_task addresses the contiguous stretch of held-out tasks for this
  # split. A split ID includes its repetition and position even when another
  # split has identical ordered training and test draws.
  split_table <- data.frame(split_id = split_id, fingerprint = split_hashes,
                            repetition_id = repetition_id[repetition_pos],
                            label = split_labels, repetition_pos = repetition_pos,
                            split_pos = split_pos, n_train = train_sizes,
                            n_test = test_sizes, first_task = cumsum(as.double(test_sizes)) -
                              test_sizes + 1, stringsAsFactors = FALSE)
  test_ids <- unlist(lapply(partitions, function(repetition) {
    lapply(repetition, function(fold) registry$obs_id[fold$test])
  }), use.names = FALSE)
  occurrence <- sequence(test_sizes)
  task_split <- rep(split_id, test_sizes)
  tasks <- data.frame(task_id = paste0(task_split, "/test/", occurrence),
                      split_id = task_split, role = "test",
                      occurrence = occurrence, obs_id = canonical_text(test_ids),
                      stringsAsFactors = FALSE)
  list(identity = list(schema = schema, dataset_id = dataset_id, design_id = design_id),
       repetitions = repetition_table, splits = split_table, tasks = tasks)
}

# Call the declared resampling generator against the original data and check
# its result before constructing stable keys.
sample_design_partitions <- function(registry, smp_fun, smp_args) {
  if (!is.function(smp_fun) || !is.list(smp_args) ||
      (length(smp_args) && (is.null(names(smp_args)) || anyNA(names(smp_args)) ||
        any(!nzchar(names(smp_args))) || anyDuplicated(names(smp_args)))) ||
      any(c("data", "coords") %in% names(smp_args))) {
    stop("Supply a sampler and unique named smp_args other than data and coords.")
  }
  coords <- registry$coord_names
  if (is.null(registry$xy)) {
    spatial_samplers <- list(partition_kmeans, partition_tiles, partition_disc,
                            represampling_tile_bootstrap, represampling_kmeans_bootstrap,
                            represampling_disc_bootstrap)
    if (any(vapply(spatial_samplers, identical, logical(1), smp_fun))) {
      require_spatial_geometry(registry, "Spatial resampling")
    }
    if (identical(smp_fun, partition_loo)) {
      buffer <- smp_args[["buffer"]]
      if (!is.null(buffer) && (!is.numeric(buffer) || length(buffer) != 1L ||
                               !isTRUE(buffer == 0))) {
        require_spatial_geometry(registry, "Buffered leave-one-out resampling")
      }
      # The existing LOO sampler skips distance calculations for a NULL buffer.
      smp_args["buffer"] <- list(NULL)
    }
    data <- registry_native(registry)
    if (!any(c("coords", "...") %in% names(formals(smp_fun)))) {
      return(do.call(smp_fun, c(list(data = data), smp_args)))
    }
  } else if (is.null(coords)) {
    data <- registry$attributes
    coords <- tail(make.unique(c(names(data), "x", "y")), 2L)
    data[coords] <- as.data.frame(registry$xy)
  } else {
    data <- registry_native(registry)
  }
  do.call(smp_fun, c(list(data = data, coords = coords), smp_args))
}

# Only planned membership is populated. Effective, supplied-to-fit,
# model-confirmed and scored membership are recorded during execution.
new_validation_design <- function(registry, partitions = NULL, smp_fun = NULL,
                                  smp_args = list(), assessment = "heldout",
                                  allow_overlap = NULL, replacement = NULL,
                                  support = list(), declarations = list(),
                                  membership_schema = NULL) {
  if (is.null(partitions) == is.null(smp_fun) ||
      (!is.null(partitions) && length(smp_args))) {
    stop("Supply either realized partitions or a sampling function with its arguments.")
  }
  if (!is.list(declarations)) {
    stop("Provenance declarations must be a list.")
  }
  policy <- design_membership_policy(assessment, allow_overlap, replacement)
  source <- list(partition_source = "realized")
  if (!is.null(smp_fun)) {
    generators <- list(random_cv = partition_cv, stratified_cv = partition_cv_strat,
      leave_block_out = partition_kmeans, leave_one_out = partition_loo)
    matches <- names(generators)[vapply(generators, identical, logical(1), smp_fun)]
    source <- list(partition_source = "sampler", sampler = if (length(matches)) matches[1L],
                   sampler_settings = report_numeric_settings(smp_args))

    partitions <- sample_design_partitions(registry, smp_fun, smp_args)
  }
  partitions <- normalise_design_partitions(partitions)
  if (is.null(membership_schema)) {
    membership_schema <- if (inherits(partitions, "sperrorestcompact")) 2L else 1L
  }
  planned <- build_planned_design(registry, partitions, policy, membership_schema)
  check_design_support(support, registry$obs_id, planned$tasks$task_id)
  structure(c(list(registry = registry, partitions = partitions, policy = policy),
              planned, list(deployment = list(), descriptors = list(), weights = list(),
                            diagnostics = list(), support = support,
                            provenance = list(verified = planned$identity,
                                              declared = declarations,
                                              recorded = source))),
            class = "sperrorestdesign")
}

# Validate named support declarations against known observation and task
# identities so scenarios cannot silently change the assessment population.
check_design_support <- function(support, obs_id, task_id) {
  if (!is.list(support) || (length(support) &&
      (is.null(names(support)) || anyNA(names(support)) ||
       any(!nzchar(names(support))) || anyDuplicated(names(support))))) {
    stop("Support scenarios must be a uniquely named list.")
  }
  for (scenario in support) {
    if (!is.list(scenario)) {
      stop("Each support scenario must be a list.")
    }
    for (view in c("measurement", "prediction")) {
      records <- scenario[[view]]
      if (!is.null(records)) {
        keys <- if (view == "measurement") obs_id else task_id
        key_name <- if (view == "measurement") "obs_id" else "task_id"
        key <- if (is.data.frame(records)) records[[key_name]] else NULL
        if (!is.character(key) || anyNA(key) || anyDuplicated(key) || !all(key %in% keys)) {
          stop("Support ", view, " records require unique, known ", key_name, " keys.")
        }
      }
    }
  }
}

# Rebuild the expected partition and task identities and reject a malformed or
# edited design before execution or descriptor reuse.
validate_validation_design <- function(design) {
  if (!inherits(design, "sperrorestdesign")) {
    stop("Expected a sperrorestdesign object.")
  }
  policy <- design$policy
  checked <- design_membership_policy(policy$assessment, policy$allow_overlap,
                                     policy$replacement)
  if (!identical(checked, policy)) {
    stop("Invalid design membership policy.")
  }
  partitions <- normalise_design_partitions(design$partitions)
  if (!identical(design$partitions, partitions)) {
    stop("Invalid realized partition structure.")
  }
  planned <- build_planned_design(design$registry, partitions, checked, design$identity$schema)
  for (field in names(planned)) {
    if (!identical(design[[field]], planned[[field]])) {
      stop("Inconsistent design ", field, ".")
    }
  }
  if (!identical(design$provenance$verified, planned$identity)) {
    stop("Inconsistent verified design provenance.")
  }
  check_design_support(design$support, design$registry$obs_id, design$tasks$task_id)
  invisible(TRUE)
}

# Translate train/test positions only. Other fold fields are opaque annotations.
# Replay against a verified equivalent registry. Keys stay stable while
# row positions, including repeated draws, follow the candidate registry.
replay_validation_design <- function(design, registry = design$registry,
                                     allow_reorder = FALSE) {
  validate_validation_design(design)
  compatibility <- registry_compatibility(design$registry, registry, allow_reorder)
  positions <- compatibility$original_to_candidate
  parts <- materialize_partition_plan(design$partitions, length(positions))
  if (!identical(positions, seq_along(positions))) {
    for (i in seq_along(parts)) {
      for (j in seq_along(parts[[i]])) {
        fold <- parts[[i]][[j]]
        fold$train <- positions[fold$train]
        fold$test <- positions[fold$test]
        parts[[i]][[j]] <- fold
      }
    }
  }
  list(partitions = parts, compatibility = compatibility)
}
