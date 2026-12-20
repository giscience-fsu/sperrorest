library(sperrorest)

# Run against an installed package in a library containing only hard dependencies.
optional <- c("sf", "sp", "terra", "s2", "CAST", "mlr3", "caret", "tune", "shiny",
              "ggplot2", "glmnet")
stopifnot(!any(vapply(optional, requireNamespace, logical(1), quietly = TRUE)))

# Loading the packaged station object requires no spatial dependency.
utils::data("no2_stations", package = "sperrorest")
stopifnot(inherits(no2_stations, "sf"), nrow(no2_stations) == 200L,
          !anyNA(no2_stations$site), !anyDuplicated(no2_stations$site),
          !isNamespaceLoaded("sf"))

expect_missing_backend <- function(expr, package) {
  error <- tryCatch(force(expr), error = identity)
  if (!inherits(error, "error")) {
    stop("Expected an error for missing optional package ", package,
         ", but the expression completed.", call. = FALSE)
  }
  actual <- conditionMessage(error)
  if (!grepl(package, actual, fixed = TRUE) || !grepl("optional|is required", actual)) {
    stop("Expected an error for missing optional package ", package,
         ". Actual error: ", actual, call. = FALSE)
  }
}

expect_missing_backend(model_spec_mlr3(NULL, "z"), "mlr3")
expect_missing_backend(import_mlr3(NULL, NULL, NULL, "z"), "mlr3")
expect_missing_backend(import_caret(NULL, NULL, NULL, "z"), "caret")
expect_missing_backend(import_tidymodels(NULL, NULL, NULL, "z"), "tune")
expect_missing_backend(plot_shift(NULL, "x"), "ggplot2")

d <- data.frame(id = letters[1:6], x = 1:6, y = 0, feature = (1:6) + 0.25, z = (1:6)^2)
# Supply coordinates so the spatial input check reaches the CAST dependency check.
expect_missing_backend(nndm_design(d, NULL, coords = c("x", "y")), "CAST")
design <- validation_design(d, c("x", "y"), id = "id", predictors = "feature", partitions = list(
  west = list(train = 1:4, test = 5:6),
  east = list(train = 3:6, test = 1:2)
))
spec <- model_spec(stats::lm, formula = z ~ x)
run <- run_validation(design, spec, seed = 41L)
tasks <- prediction_table(run)$tasks
# Each held-out linear extrapolation has error -5 or -11.
stopifnot(identical(tasks$obs_id, d$id[c(5, 6, 1, 2)]),
          isTRUE(all.equal(tasks$prediction, c(20, 25, -10, -1))),
          isTRUE(all.equal(estimate_performance(run, "rmse")$estimates$estimate,
                           sqrt(73))))

membership <- split_membership(design)
memberships <- lapply(unique(membership$split_id), function(split_id) {
  members <- membership[membership$split_id == split_id, ]
  list(train = members$obs_id[members$role == "train"],
       test = members$obs_id[members$role == "test"])
})
names(memberships) <- unique(membership$split_id)
imported <- import_predictions(design, tasks[c("task_id", "obs_id", "prediction")],
                               "z", memberships)
stopifnot(isTRUE(all.equal(estimate_performance(imported, "rmse")$estimates$estimate,
                           sqrt(73))))

target <- deployment_task(d, d, c("x", "y"), id = "id", newid = "id", predictors = "feature")
describe <- function(x) {
  attach_task_descriptors(x, "environment",
    characterize_tasks(x, descriptor_predictors, list(columns = "feature")))
}
shift <- diagnose_shift(describe(design), describe(target), descriptors = "environment")
expect_missing_backend(weight_density_ratio(shift, classifier = "glmnet"), "glmnet")

local({
  path <- tempfile("sperrorest core ")
  on.exit(unlink(path, recursive = TRUE))
  storage <- list(path = path, jobs = 1L, implementation = "core-lm-v1")
  run_validation(design, spec, seed = 41L, execution = list(
    storage = storage, budget = list(jobs = 1L)
  ))
  partial <- read_validation_run(path)
  stopifnot(sum(prediction_table(partial)$tasks$available) == 2L)
  storage$resume <- TRUE
  run_validation(design, spec, seed = 41L, execution = list(storage = storage))
  complete <- read_validation_run(path)
  stopifnot(identical(run$id, complete$id),
            identical(partial$id, read_validation_run(path, partial$storage$snapshot_id)$id))

  expect_missing_backend(monitor_validation(path), "shiny")
})

local({
  old_plan <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(old_plan))
  parallel_run <- run_validation(design, spec, seed = 41L, execution = list(
    backend = "future", batch_size = 1L
  ))
  stopifnot(identical(run$id, parallel_run$id))
})

cat(R.version.string, "\n")
print(installed.packages()[, c("Package", "Version", "Built")])
