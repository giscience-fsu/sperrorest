# Design, task populations and membership. Join ordered split memberships back
# to observations for plots or downstream inspection, retaining native
# geometry when available. Expand requested split roles in occurrence order
# and link held-out rows to their task IDs.

#' Attach split roles to observation data
#'
#' @inheritParams split_membership
#' @param roles Unique roles to include, in output order. Choose from
#'   `"train"`, `"test"` and `"excluded"`. By default return held-out rows.
#' @param data Optional data frame or sf object to join instead of the
#'   observations stored in the design.
#' @param id Name of the observation ID column in supplied `data`. The
#'   design must have been created with explicit observation IDs.
#' @return A data frame, or an sf object if the observations are sf.
#'   It includes the source columns and adds `obs_id`, `repetition_id`,
#'   `repetition_label`, `split_id`, `split_label`, `role`, `occurrence`,
#'   `task_id` and `buffer_m`. The buffer is in metres for held-out
#'   rows in a buffered design and is missing otherwise.
#' @details Results follow the requested split and role order. Repeated
#'   draws remain separate rows. Excluded observations are in original
#'   data order and belong to neither training nor testing in that split.
#'   A design that allows overlap may return an observation in both
#'   roles. Only held-out occurrences have a task ID.
#'
#'   When supplying `data`, use the same observation identities even if
#'   the rows are reordered. All selected observations must be present.
#'   Source column names must be distinct from the added columns, except
#'   when `obs_id` already contains the observation IDs.
#'
#'   For fixed-buffer designs, `buffer_m` records the requested radius.
#'   For target-buffered designs, it records the selected exclusion
#'   threshold. The threshold is independent of the distance to the
#'   closest retained observation.
#' @seealso [split_membership()], [plot_validation_split()]
#' @examples
#' d <- data.frame(site = letters[1:4], x = 1:4, y = 0)
#' design <- validation_design(d, c("x", "y"), id = "site",
#'   partitions = list(west = list(train = 3:4, test = 1L)))
#' split_data(design, roles = c("test", "excluded"))
#' split_data(design, data = d[4:1, ], id = "site")
#' @export
split_data <- function(design, splits = NULL, roles = "test", data = NULL, id = NULL) {
  membership <- split_membership_rows(design, splits, roles)
  ids <- design$registry$obs_id
  if (is.null(data)) {
    if (!is.null(id)) {
      stop("Supply data when specifying its ID column.")
    }
    data <- registry_native(design$registry)
    if (inherits(data, "SpatialPointsDataFrame")) {
      data <- sf::st_as_sf(data)
    } else if (inherits(data, "SpatVector")) {
      data <- sf::st_as_sf(data)
    }
    index <- membership$registry_row
  } else {
    if (!is.null(design$registry$id_scope) || !is.data.frame(data) ||
        !is.character(id) || length(id) != 1L || !id %in% names(data)) {
      stop("Joining supplied data requires a data frame or sf object and explicit observation IDs.")
    }
    if (anyDuplicated(names(data))) {
      stop("Supplied column names must be unique.")
    }
    key <- data[[id]]
    if (!(is.character(key) || is.factor(key) || is.numeric(key)) ||
        !is.null(dim(key)) || anyNA(key) ||
        (is.numeric(key) && any(!is.finite(key)))) {
      stop("Observation IDs must be finite numbers or nonmissing labels.")
    }
    key <- as.character(key)
    if (anyDuplicated(key) || any(!nzchar(key))) {
      stop("Supplied observation IDs must be nonempty and unique.")
    }
    index <- match(membership$obs_id, key)
    if (anyNA(index)) {
      stop("Supplied data is missing selected observation IDs.")
    }
    ids <- key
  }
  membership$buffer_m <- split_buffer_m(design, membership)
  membership$registry_row <- NULL
  conflicts <- intersect(names(membership), names(data))
  if ("obs_id" %in% conflicts && identical(as.character(data$obs_id), ids)) {
    conflicts <- setdiff(conflicts, "obs_id")
  }
  if (length(conflicts)) {
    stop("Rename source columns reserved for split data: ", paste(conflicts, collapse = ", "), ".")
  }
  result <- data[index, , drop = FALSE]
  for (name in names(membership)) {
    result[[name]] <- membership[[name]]
  }
  result
}

# Align assigned buffer radii with the selected test rows and leave other
# roles and unbuffered designs without an assigned radius.
split_buffer_m <- function(design, rows) {
  buffer <- rep(NA_real_, nrow(rows))
  test <- rows$role == "test"
  if (!any(test)) {
    return(buffer)
  }
  if (!is.null(design$diagnostics$buffered_loo)) {
    source <- design$diagnostics$buffered_loo$tasks
    position <- match(rows$task_id[test], source$task_id)
  } else if (!is.null(design$diagnostics$buffered_lmo)) {
    source <- design$diagnostics$buffered_lmo$splits
    position <- match(rows$split_id[test], source$split_id)
  } else {
    return(buffer)
  }
  radius <- source$nominal_buffer_m[position]
  if (length(radius) != sum(test) || any(!is.finite(radius) | radius < 0)) {
    stop("Assigned buffer radii are missing or invalid for the selected split.")
  }
  buffer[test] <- radius
  buffer
}

#' Inspect ordered split membership
#'
#' @param design A [validation_design()] object, including designs produced by
#'   spatial and buffered design generators.
#' @param splits Optional unique split IDs or one-based positions in the
#'   design's split order, counting across repetitions. The default selects
#'   every split. Results follow the requested split order.
#' @param roles Unique roles to include, in output order. Choose from
#'   `"train"` and `"test"`.
#' @return A data frame with one row per selected occurrence. It includes
#'   `repetition_id`, `repetition_label`, `split_id`, `split_label`,
#'   `role`, `occurrence` within the role and split, `obs_id`,
#'   `registry_row` in the original data order, and `task_id` for held-out
#'   occurrences. Unlabelled repetitions and splits have missing labels.
#' @details The table describes membership in the supplied design. Use
#'   [realized_task_design()] to construct a design for a supported realized
#'   reference context before inspecting that context. Duplicate bootstrap
#'   draws occupy separate rows. Training task IDs from prediction records
#'   are outside this design view.
#'
#'   Use observation IDs to remap the table to reordered data when the design
#'   has explicit stable IDs. Generated row labels have local scope.
#'   Use registry positions with the original input order only. Choose
#'   selected splits or `roles = "test"` on large leave-one-out designs to
#'   limit the materialized output.
#' @seealso [split_data()], [plot_validation_split()], [validation_design()],
#'   [realized_task_design()], [import_predictions()]
#' @examples
#' d <- data.frame(id = letters[1:4], x = 1:4, y = 0)
#' design <- validation_design(d, c("x", "y"), id = "id",
#'   partitions = list(run1 = list(fold1 = list(train = c(3L, 3L, 1L), test = 2L))),
#'   assessment = "bootstrap")
#' split_membership(design, splits = 1L)
#' # Use the stable IDs to obtain training indices in a reordered table.
#' train <- split_membership(design, roles = "train")
#' match(train$obs_id, rev(d$id))
#' @export
split_membership <- function(design, splits = NULL, roles = c("train", "test")) {
  split_membership_rows(design, splits, roles, allowed = c("train", "test"))
}

# Expand selected split roles into ordered rows with stable observation IDs
# and held-out task IDs, including repeated draws.
split_membership_rows <- function(design, splits, roles,
                                  allowed = c("train", "test", "excluded")) {
  validate_validation_design(design)
  if (!is.character(roles) || !is.null(dim(roles)) || !length(roles) || anyDuplicated(roles) ||
      !all(roles %in% allowed)) {
    stop("Select unique roles from ", paste(shQuote(allowed), collapse = ", "), ".")
  }
  keys <- design$splits$split_id
  if (is.null(splits)) {
    splits <- seq_along(keys)
  } else if (is.character(splits) && is.null(dim(splits))) {
    splits <- match(splits, keys)
    if (anyNA(splits)) {
      stop("Unknown split ID.")
    }
  }
  check_positions(splits, length(keys))
  if (!length(splits) || anyDuplicated(splits)) {
    stop("Select one or more distinct splits.")
  }

  ids <- design$registry$obs_id
  rows <- lapply(splits, function(i) {
    fold <- planned_fold(design, i)
    split <- design$splits[i, , drop = FALSE]
    repetition <- design$repetitions[split$repetition_pos, , drop = FALSE]
    parts <- lapply(roles, function(role) {
      index <- switch(role, train = training_positions(fold$train, length(ids)),
        test = fold$test, excluded = split_omissions(fold, length(ids)))
      n <- length(index)
      tasks <- rep(NA_character_, n)
      if (role == "test") {
        tasks <- design$tasks$task_id[split$first_task - 1 + seq_len(n)]
      }
      data.frame(repetition_id = rep(split$repetition_id, n),
        repetition_label = rep(repetition$label, n), split_id = rep(split$split_id, n),
        split_label = rep(split$label, n), role = rep(role, n),
        occurrence = seq_len(n), obs_id = ids[index], registry_row = as.integer(index),
        task_id = tasks, stringsAsFactors = FALSE)
    })
    do.call(rbind, parts)
  })
  do.call(rbind, rows)
}

# Identify registry positions that belong to neither training nor assessment
# for the selected split.
split_omissions <- function(fold, n) {
  if (is_exclusion_membership(fold$train)) {
    return(setdiff(unclass(fold$train), fold$test))
  }
  setdiff(seq_len(n), c(fold$train, fold$test))
}
