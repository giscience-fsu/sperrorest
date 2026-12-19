membership_fixture <- function() {
  d <- data.frame(id = sprintf("r%02d", 1:40), x = 1:40, y = 0, feature = (1:40)^2, z = 2 * (1:40))
  train <- c(1:32, 2L, 2L)
  design <- validation_design(d, c("x", "y"), id = "id", assessment = "bootstrap",
    allow_overlap = FALSE, partitions = list(list(train = train, test = 33:35)),
    predictors = "feature")
  retained <- setdiff(seq_along(train), c(5L, 33L))
  list(data = d, design = design, train = train, slots = retained, rows = train[retained])
}

membership_prepare <- function(data, tasks) {
  rows <- seq_len(nrow(tasks))[-c(5L, 33L)]
  list(data = data[rows, , drop = FALSE], rows = rows)
}

membership_attach <- function(object, fun, args = list(), version = NULL, scenario = NULL) {
  attach_task_descriptors(object, "fixture", characterize_tasks(
    object, fun, descriptor_args = args, version = version, support_scenario = scenario))
}

test_that("compact membership operations use occurrence ranks and preserve explicit order", {
  plan <- exclusion_membership(c(2L, 3L, 7L))
  expect_identical(training_registry_positions(plan, 12L, c(3L, 1L, 2L)), c(5L, 1L, 4L))
  expect_identical(training_registry_positions(plan, 12L, integer()), integer())
  changed <- realized_training_membership(plan, exclusion_membership(c(2L, 4L)), 12L)
  expect_identical(unclass(changed), c(2L, 3L, 4L, 6L, 7L))
  expect_identical(training_positions(changed, 12L), c(1L, 5L, 8:12))

  ordered <- c(1:20, 22:30)
  compact <- compact_prediction_slots(ordered, 30L)
  expect_identical(unclass(compact), 21L)
  expect_identical(prediction_membership_size(compact, 30L), 29L)
  expect_identical(prediction_membership_positions(compact, 30L), ordered)
  expect_identical(compact_prediction_slots(c(3L, 1L), 30L), c(3L, 1L))
  expect_identical(compact_prediction_slots(rev(ordered), 30L), rev(ordered))
  expect_identical(prediction_membership_positions("planned", 30L), 1:30)
  expect_identical(prediction_membership_positions(integer(), 30L), integer())
  expect_null(prediction_membership_positions(NULL, 30L))
  expect_false(prediction_membership_contains(compact, exclusion_membership(22L), 30L))
  expect_true(prediction_membership_contains(compact, exclusion_membership(c(21L, 22L)), 30L))
  expect_true(prediction_membership_contains(ordered, compact, 30L))
  small <- c(1L, 3:6)
  expect_identical(compact_prediction_slots(small, 6L), small)
  expect_identical(compact_prediction_slots(small, 6L, canonical = TRUE), exclusion_membership(2L))
  expect_identical(compact_prediction_slots(exclusion_membership(1:4), 6L, canonical = TRUE), 5:6)
})

test_that("native compact stages keep fitting weights and training predictions aligned", {
  f <- membership_fixture()
  spec <- model_spec(function(data, weights) list(z = data$z, weights = weights,
      weighted = sum(weights * data$z) / sum(weights)), response = "z", prepare = membership_prepare,
    fit_weights = function(data, tasks) stats::setNames(rev(tasks$occurrence), rev(tasks$task_id)),
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))),
    pred_fun = function(object, newdata) rep(object$weighted, nrow(newdata)), retain = "model")
  run <- run_validation(f$design, spec, seed = 41L, training_predictions = TRUE)
  collection <- run$predictions$model
  record <- collection$records[[1]]
  stage <- record$membership$train
  expect_identical(record$version, 2L)
  expect_identical(unclass(stage$callback), c(5L, 33L))
  expect_identical(stage$fit, stage$callback)
  expect_identical(stage$effective, "supplied")
  expect_false("effective" %in% names(record$realized$fit$settings))
  expect_identical(unclass(stage$supplied), c(5L, 33L))
  expected <- f$data$z[f$rows]
  model <- run$artifacts$model[[1]]$model
  expect_identical(model$z, expected)
  expect_equal(model$weights, f$slots)
  weighted <- sum(expected * f$slots) / sum(f$slots)
  expect_equal(prediction_table(collection)$tasks$prediction, rep(weighted, 3L))
  training <- prediction_table(collection, "train")$tasks
  expect_identical(training$occurrence, f$slots)
  expect_identical(training$obs_id, f$data$id[f$rows])
  expect_identical(training$observed, expected)
  expect_equal(estimate_performance(run, "mae")$estimates$estimate,
               mean(abs(f$data$z[33:35] - weighted)))
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  saveRDS(run, file)
  expect_identical(readRDS(file), run)

  explicit <- record
  explicit$membership$train$callback <- explicit$membership$train$fit <-
    explicit$membership$train$effective <- explicit$membership$train$supplied <- f$slots
  expect_identical(prediction_record_id(explicit), record$record_id)
  expect_identical(new_prediction_collection(prediction_context(f$design, "z"), list(explicit))$identity,
                   collection$identity)
  explicit$membership$train$effective <- rev(f$slots)
  expect_false(identical(prediction_record_id(explicit), record$record_id))
  planned <- realized_task_design(run)
  expect_identical(planned_fold(planned, 1L)$train, f$rows)
  size <- characterize_tasks(planned, descriptor_training_size)$values
  expect_equal(size$training_occurrences, rep(32L, 3L))
  expect_equal(size$training_unique, rep(31L, 3L))
})

test_that("invalid compact slots and invalid stage references are rejected after rehashing", {
  f <- membership_fixture()
  ctx <- prediction_context(f$design, "z")
  split <- f$design$splits$split_id[1L]
  source <- new_prediction_record(ctx, split,
    train = list(fit = f$slots, effective = f$slots), test = list(supplied = "planned", output = 1:3))
  verify <- function(record, message) {
    record$record_id <- prediction_record_id(record)
    expect_error(new_prediction_collection(ctx, list(record)), message)
  }
  for (excluded in list(c(5L, 5L), c(33L, 5L), c(5L, 35L), 5, integer())) {
    bad <- source
    bad$membership$train$fit <- exclusion_membership(excluded)
    verify(bad, "Invalid compact occurrence exclusions")
  }
  bad <- source
  bad$membership$train["fit"] <- list(NULL)
  verify(bad, "Confirmed membership requires known")
  bad <- source
  bad$membership$train$fit <- "supplied"
  verify(bad, "positions")
  bad <- source
  bad$membership$train$effective <- exclusion_membership(4L)
  verify(bad, "preceding stage")
  bad <- source
  bad$realized <- list(fit = list(settings = list(effective = f$slots)))
  verify(bad, "verified stages")
  bad <- source
  bad$version <- 1L
  bad$membership$train$fit <- f$slots
  verify(bad, "positions")
  empty <- source
  empty$membership$train$effective <- integer()
  unknown <- source
  unknown$membership$train["effective"] <- list(NULL)
  expect_false(identical(prediction_record_id(empty), prediction_record_id(unknown)))
  expect_identical(prediction_effective_membership(empty$membership$train), integer())
  expect_null(prediction_effective_membership(unknown$membership$train))
})

test_that("external compact memberships retain return coverage and evidence for support weights", {
  f <- membership_fixture()
  design <- f$design
  design$support <- list(area = list(prediction = data.frame(
    task_id = design$tasks$task_id, width = rep(2, 3))))
  members <- stats::setNames(list(list(train = f$data$id[f$train], test = f$data$id[33:35],
    fit = f$slots, effective = f$slots, fit_weights = c(0, rep(1, length(f$slots) - 1L)))),
    design$splits$split_id)
  rows <- data.frame(design$tasks[c(1L, 3L), c("task_id", "obs_id")], prediction = c(66, NA_real_))
  run <- import_predictions(design, rows, "z", members, inputs = "unchanged")
  record <- run$predictions$external$records[[1]]
  expect_identical(record$version, 2L)
  expect_identical(record$membership$train$effective, "supplied")
  expect_identical(record$batches$test$tasks$returned, c(TRUE, FALSE, TRUE))
  expect_equal(record$realized$fit$settings$weights$positive, 31)
  rebuilt <- realized_task_design(run)
  expect_identical(rebuilt$provenance$recorded$realized_context$version, 2L)
  expect_identical(rebuilt$support$area$prediction$task_id, rebuilt$tasks$task_id)

  target <- deployment_task(f$data, f$data[33:35, ], c("x", "y"), id = "id", newid = "id",
    training = unique(f$rows), predictors = "feature",
    prediction_support = data.frame(obs_id = f$data$id[33:35], width = rep(2, 3)))
  support <- function(batch, reference_model) list(
    values = data.frame(task_id = batch$tasks$task_id, width = batch$support$prediction$width),
    columns = descriptor_columns("width", "Declared support width", "m", "Always defined"))
  attr(support, "sperrorest_dependencies") <- "support"
  weights <- weight_uniform(membership_attach(rebuilt, support, version = "width", scenario = "area"),
                            membership_attach(target, support, version = "width"))
  expect_true(check_task_compatibility(run, weights)$admissible)
  changed <- run
  changed$design$support$area$prediction$width[] <- 4
  expect_identical(check_task_compatibility(changed, weights, compatibility = "assumed")$status,
                   "incompatible")
  expect_true(all(is.na(estimate_performance(run, "mae", list(realized = weights))$estimates$estimate)))
  estimate <- estimate_performance(run, "mae", list(realized = weights), missing = "available")$estimates
  expect_equal(estimate$estimate, c(0, 0))
  expect_equal(estimate$retained_mass, c(1, 1))

  planned <- weight_uniform(membership_attach(design, descriptor_training_size),
                            membership_attach(target, descriptor_training_size))
  members[[1]]["effective"] <- list(NULL)
  members[[1]]$prediction_phase <- list(status = "failed", error = "No returned rows")
  failed <- import_predictions(design, rows[integer(), ], "z", members, inputs = "unchanged")
  expect_identical(failed$predictions$external$records[[1]]$version, 2L)
  expect_null(failed$predictions$external$records[[1]]$membership$train$effective)
  expect_identical(check_task_compatibility(failed, planned, compatibility = "assumed")$status, "incompatible")
})

test_that("the optional mlr3 adapter uses compact supplied records without confirming membership", {
  skip_if_not_installed("mlr3", "1.2.0")
  f <- membership_fixture()
  spec <- model_spec_mlr3("regr.featureless", "z", predictors = "feature", prepare = membership_prepare)
  run <- run_validation(f$design, spec, seed = 41L)
  record <- run$predictions$model$records[[1]]
  expect_identical(record$version, 2L)
  expect_identical(unclass(record$membership$train$fit), c(5L, 33L))
  expect_null(record$membership$train$effective)
  expect_equal(prediction_table(run$predictions$model)$tasks$prediction, rep(mean(f$data$z[f$rows]), 3L))
  expect_error(realized_task_design(run), "unknown")
  expect_identical(planned_fold(realized_task_design(run, compatibility = "assumed"), 1L)$train, f$rows)
})

test_that("recharacterized compact contexts preserve analytical descriptor values", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  f <- membership_fixture()
  make_design <- function(train) validation_design(f$data, c("x", "y"), id = "id", crs = 3857,
    assessment = "bootstrap", allow_overlap = FALSE, predictors = "feature",
    partitions = list(list(train = train, test = 33:35)))
  before <- make_design(f$train)
  spec <- function(prepare = NULL) model_spec(function(data) 0, response = "z", prepare = prepare,
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))),
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  drop <- function(data, tasks) {
    slots <- seq_len(nrow(tasks))[-c(32L, 33L)]
    list(data = data[slots, , drop = FALSE], rows = slots)
  }
  run <- run_validation(before, list(whole = spec(), cut = spec(drop)), seed = 41L)
  actual <- realized_task_design(run, "cut")
  explicit <- make_design(f$train[-c(32L, 33L)])
  cases <- list(
    list(descriptor_neighbours, list(), "nn_1_m", c(2, 3, 4)),
    list(descriptor_local_density, list(radii = 3), "count_r1", c(2, 1, 0)),
    list(descriptor_angular_coverage, list(k = 2L), "max_gap_k2_deg", rep(360, 3L)),
    list(descriptor_feature_distance, list(columns = "feature", scales = list(feature = 1)),
         NULL, c(128, 195, 264)),
    list(descriptor_semivariogram, list(scale = 2, partial_sill = 1),
         "semivariance_k1", 1 - exp(-c(2, 3, 4) / 2)))
  for (case in cases) {
    a <- characterize_tasks(actual, case[[1]], case[[2]])$values[-1L]
    b <- characterize_tasks(explicit, case[[1]], case[[2]])$values[-1L]
    expect_identical(a, b)
    if (!is.null(case[[3L]])) {
      expect_equal(a[[case[[3L]]]], case[[4]])
    } else {
      expect_equal(a[[1L]], case[[4]])
    }
  }
  target <- deployment_task(f$data, f$data[33:35, ], c("x", "y"), id = "id", newid = "id",
                            crs = 3857, training = f$train, predictors = "feature")
  held_out <- function(x) membership_attach(x, descriptor_predictors, list(columns = "feature"))
  weights <- weight_uniform(held_out(before), held_out(target))
  expect_true(all(check_task_compatibility(run, weights)$admissible))
  distance <- function(x) membership_attach(x, descriptor_neighbours)
  weights <- weight_uniform(distance(actual), distance(target))
  expect_identical(check_task_compatibility(run, weights)$status, c("incompatible", "confirmed"))
})
