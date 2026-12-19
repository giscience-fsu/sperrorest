# Task descriptors. List available task descriptor columns together with their
# attachment and metadata so weighting inputs can be chosen explicitly.

#' List attached task descriptor columns
#'
#' @param object A [validation_design()] or [deployment_task()] object.
#' @return A data frame in attachment and column order with the fields
#'   `attachment`, `column`, `definition`, `unit`, `missing`, and
#'   `value_class`, the R class of the stored values. An object without
#'   attachments returns zero rows.
#' @details The table lists stored metadata and keeps column names as
#'   declared, including names shared by different attachments. Pass
#'   attachment names to the `descriptors` argument of [diagnose_shift()] or
#'   [weight_calibration()]. Calibration feature choices use column names.
#'   Select attachments with distinct column names when combining them.
#'   Downstream diagnostics and weighting check comparability and validate
#'   the corresponding task values.
#' @seealso [attach_task_descriptors()], [characterize_tasks()], [weight_calibration()]
#' @examples
#' d <- data.frame(x = 1:4, y = 0, elevation = 11:14)
#' target <- deployment_task(d, d[1:2, ], coords = c("x", "y"),
#'   training = 3:4, predictors = "elevation")
#' target <- attach_task_descriptors(target, "terrain",
#'   characterize_tasks(target, descriptor_predictors, list(columns = "elevation")))
#' task_descriptor_columns(target)
#' @export
task_descriptor_columns <- function(object) {
  if (!inherits(object, c("sperrorestdesign", "sperrorestdeployment"))) {
    stop("Supply a validation_design() or deployment_task() object.")
  }
  descriptors <- object$descriptors
  if (!length(descriptors)) {
    return(data.frame(attachment = character(), column = character(), definition = character(),
      unit = character(), missing = character(), value_class = character(), stringsAsFactors = FALSE))
  }
  rows <- lapply(names(descriptors), function(name) {
    result <- descriptors[[name]]
    columns <- result$columns
    value_class <- vapply(result$values[columns$column], function(x) {
      paste(class(x), collapse = "/")
    }, character(1), USE.NAMES = FALSE)
    data.frame(attachment = name, columns, value_class = value_class, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
