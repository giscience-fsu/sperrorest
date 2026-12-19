test_that("mlr3 regression iterations import their own partitions and match both estimands", {
  skip_if_not_installed("mlr3", "1.2.0")
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = (1:6)^2)
  order <- c(5, 2, 1, 6, 4, 3)
  task <- mlr3::as_task_regr(d[order, c("x", "z")], target = "z")
  map <- data.frame(row_id = task$row_ids, obs_id = d$id[order])
  resampling <- mlr3::rsmp("custom")
  resampling$instantiate(task, train_sets = list(c(5L, 3L, 2L), c(6L, 1L)),
                         test_sets = list(c(6L, 4L, 1L), c(5L, 2L)))
  learner <- mlr3::lrn("regr.featureless")
  external <- mlr3::resample(task, learner, resampling, store_models = FALSE)
  run <- import_mlr3(external, d[6:1, ], map[6:1, ], c("x", "y"), id = "id",
    inputs = "unchanged", provenance = list(version = "original declaration"))
  raw <- prediction_table(run$predictions[[1]])$tasks
  mae <- estimate_performance(run, "mae", aggregation = "split")$estimates$estimate
  prediction <- c(rep(mean(c(16, 1, 4)), 3), rep(mean(c(9, 25)), 2))
  truth <- c(9, 36, 25, 16, 4)
  expect_identical(raw$obs_id, map$obs_id[c(6, 4, 1, 5, 2)])
  expect_equal(raw$prediction, prediction)
  expect_equal(mae, c(mean(abs(truth - prediction)[1:3]), mean(abs(truth - prediction)[4:5])))
  expect_equal(mae, external$score(mlr3::msr("regr.mae"))$regr.mae)
  expect_equal(estimate_performance(run, "mae")$estimates$estimate, mean(abs(truth - prediction)))
  native <- run_validation(run$design, model_spec_mlr3(learner, "z", predictors = "x"), seed = 41)
  expect_equal(prediction_table(native$predictions$model)$tasks$prediction, prediction)
  expect_equal(estimate_performance(native, "mae")$estimates$estimate, mean(abs(truth - prediction)))
  expect_identical(run$manifest$models[[1]]$declaration$declared$version, "original declaration")
  expect_identical(run$manifest$import_environment$packages[["mlr3"]],
                   as.character(utils::packageVersion("mlr3")))
  expect_error(import_mlr3(external, d, transform(map, obs_id = rev(obs_id)), c("x", "y"), id = "id"),
               "responses disagree")
})

test_that("mlr3 probabilities and class labels retain explicit binary orientation", {
  skip_if_not_installed("mlr3", "1.2.0")
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0,
    z = factor(c("case","case","case","well","case","well"), levels = c("well", "case")))
  task <- mlr3::as_task_classif(d[c("x", "z")], target = "z", positive = "case")
  map <- data.frame(row_id = task$row_ids, obs_id = d$id)
  split <- mlr3::rsmp("custom")
  split$instantiate(task, train_sets = list(1:4), test_sets = list(c(6L, 5L)))
  make <- function(type) mlr3::resample(task, mlr3::lrn("classif.featureless", predict_type = type), split)
  probabilities <- make("prob")
  expect_error(import_mlr3(probabilities, d, map, c("x", "y"), id = "id"), "explicit event label")
  cases <- import_mlr3(probabilities, d, map, c("x", "y"), id = "id", event_level = "case")
  wells <- import_mlr3(probabilities, d, map, c("x", "y"), id = "id", event_level = "well")
  expect_equal(prediction_table(cases$predictions[[1]])$tasks$prediction, rep(.75, 2))
  expect_equal(prediction_table(wells$predictions[[1]])$tasks$prediction, rep(.25, 2))
  expect_equal(estimate_performance(cases, "brier")$estimates$estimate, (.75^2 + .25^2) / 2)
  expect_equal(estimate_performance(wells, "brier")$estimates$estimate, (.75^2 + .25^2) / 2)
  expect_identical(prediction_table(cases$predictions[[1]])$schema$class_levels, levels(d$z))
  labels <- import_mlr3(make("response"), d, map, c("x", "y"), id = "id")
  expect_identical(as.character(prediction_table(labels$predictions[[1]])$tasks$prediction),
                   rep("case", 2))
  expect_equal(estimate_performance(labels, "misclassification", event = "case")$estimates$estimate, .5)
})

test_that("mlr3 repeated CV, bootstrap and learner roles keep external membership evidence", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3learners")
  d <- data.frame(id = letters[1:8], x = 1:8, y = 0, z = (1:8)^2,
                  fit_w = c(0, 3, 5, 2, 4, 8, 2, 1), measure_w = 8:1)
  task <- mlr3::as_task_regr(d[c("x", "z", "fit_w", "measure_w")], target = "z")
  task$set_col_roles("fit_w", "weights_learner")
  task$set_col_roles("measure_w", "weights_measure")
  map <- data.frame(row_id = task$row_ids, obs_id = d$id)
  split <- mlr3::rsmp("custom")
  split$instantiate(task, train_sets = list(c(1L, 2L, 3L, 4L)), test_sets = list(5:8))
  fitted <- mlr3::resample(task, mlr3::lrn("regr.lm"), split)
  run <- import_mlr3(fitted, d, map, c("x", "y"), id = "id")
  record <- run$predictions[[1]]$records[[1]]
  expect_identical(record$realized$fit$settings$weights$positive, 3L)
  expect_true(run$manifest$models[[1]]$declaration$measure_weights_present)
  expect_equal(sum(estimate_performance(run, "mae")$models[[1]]$masses$unweighted$expected_mass), 4)

  plain <- mlr3::as_task_regr(d[c("x", "z")], target = "z")
  set.seed(11)
  repeated <- mlr3::resample(plain, mlr3::lrn("regr.featureless"),
                            mlr3::rsmp("repeated_cv", folds = 2L, repeats = 2L))
  run <- import_mlr3(repeated, d, map, c("x", "y"), id = "id")
  expect_identical(run$design$repetitions$label, c("1", "2"))
  expect_identical(run$design$splits$label, c("1", "2", "1", "2"))
  expect_true(all(table(run$design$tasks$obs_id) == 2L))
  boot <- mlr3::resample(plain, mlr3::lrn("regr.featureless"), mlr3::rsmp("bootstrap", repeats = 2))
  run <- import_mlr3(boot, d, map, c("x", "y"), id = "id")
  expect_identical(planned_fold(run$design, 1)$train, boot$resampling$train_set(1))
  expect_true(anyDuplicated(planned_fold(run$design, 1)$train) > 0L)
})
