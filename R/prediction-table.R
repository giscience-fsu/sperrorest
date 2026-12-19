# Retained predictions. Expose keyed prediction rows from native and imported
# records, optionally selecting training rows or a subset of models and tasks.

#' Inspect retained validation predictions
#'
#' @param predictions A validation run from [run_validation()],
#'   [read_validation_run()] or a prediction importer, or one raw prediction
#'   collection from a run or [export_validation()].
#' @param role View held-out predictions (`"test"`, the default) or retained
#'   training predictions (`"train"`).
#' @param model Model entry name. For a run with several models, select one.
#'   A single-model run uses its only entry by default. A standalone collection
#'   has no model entry name.
#' @param tasks Optional unique prediction task IDs to retain. The output
#'   follows the stored occurrence order.
#' @return A list with `tasks`, `auxiliary`, `schema` and `metadata`.
#'   The task data frame includes model, observation, repetition, split and
#'   occurrence keys, observed and predicted values, and the `recorded`,
#'   `supplied`, `returned`, `available` and `status` fields.
#'   `auxiliary` is a row-aligned data frame, or NULL when there are no
#'   auxiliary columns. `schema` describes stored types and primary
#'   prediction semantics, including binary event orientation when
#'   supplied. `metadata` lists prediction declarations by split.
#' @details The held-out view includes the full intended population unless
#'   subset by task ID. An absent split record has status `"unrecorded"`.
#'   Its observed and predicted values are missing. A returned missing
#'   primary value can have usable auxiliary outputs. Availability describes
#'   the recorded primary value. [estimate_performance()] applies its own
#'   metric-specific eligibility and assessment masses.
#'
#'   The training view shows only retained prediction rows, with a zero-row
#'   task table when there are none. It does not construct training
#'   predictions or expand the planned training population. This inspection
#'   leaves raw values and response-scale declarations intact.
#' @seealso [prediction_result()], [split_membership()], [estimate_performance()]
#' @examples
#' d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = (1:6)^2)
#' design <- validation_design(d, c("x", "y"), id = "id",
#'   partitions = list(list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2)))
#' run <- run_validation(design, model_spec(stats::lm, formula = z ~ x), seed = 41L,
#'   execution = list(budget = list(jobs = 1L)))
#' view <- prediction_table(run)
#' view$tasks[c("obs_id", "prediction", "status")]
#' @export
prediction_table <- function(predictions, role = c("test", "train"),
                             model = NULL, tasks = NULL) {
  role <- match.arg(role)
  context <- NULL
  if (inherits(predictions, "sperrorestrun")) {
    context <- validation_run_context(predictions)
    models <- names(predictions$predictions)
    if (is.null(model) && length(models) == 1L) {
      model <- models
    }
    if (!prediction_label(model) || !model %in% models) {
      stop("Select one model entry from the validation run.")
    }
    predictions <- predictions$predictions[[model]]
  } else if (!is.null(model)) {
    stop("Select models on a validation run.")
  }

  if (!is.null(tasks)) {
    shift_keys(tasks, "Prediction task selection")
  }
  verified <- verified_test_predictions(predictions, context)
  if (role == "test") {
    view <- verified[c("tasks", "auxiliary", "schema", "metadata")]
  } else {
    splits <- names(predictions$records)
    if (!is.null(tasks)) {
      splits <- intersect(splits, sub("/train/[0-9]+$", "", tasks))
    }
    view <- bind_prediction_batches(predictions, role, splits)
    if (is.null(view$tasks)) {
      view$tasks <- verified$tasks[integer(), , drop = FALSE]
    }
    view$tasks$recorded <- rep(TRUE, nrow(view$tasks))
    view$metadata <- lapply(predictions$records[splits], function(record) {
      record$batches$train$output$metadata
    })
  }
  if (!is.null(tasks) && !all(tasks %in% view$tasks$task_id)) {
    stop("Select known task IDs for the requested model and role.")
  }
  keep <- if (is.null(tasks)) seq_len(nrow(view$tasks)) else which(view$tasks$task_id %in% tasks)
  model_label <- if (is.null(model)) NA_character_ else model
  view$tasks <- data.frame(model = rep(model_label, length(keep)), view$tasks[keep, , drop = FALSE],
    row.names = NULL, stringsAsFactors = FALSE)
  if (!is.null(view$auxiliary)) {
    view$auxiliary <- view$auxiliary[keep, , drop = FALSE]
    rownames(view$auxiliary) <- NULL
  }
  view$metadata <- view$metadata[intersect(unique(view$tasks$split_id), names(view$metadata))]
  view
}
