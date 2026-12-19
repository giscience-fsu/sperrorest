caret_fixture <- function() {
  d <- data.frame(id = letters[1:12], x = 1:12, y = 0, feature = 1:12, z = (1:12)^2,
                  group = factor(ifelse(1:12 %in% 4:9, "near", "far")))
  list(data = d, map = data.frame(row_id = seq_len(nrow(d)), obs_id = d$id))
}

caret_mae <- function(data, lev = NULL, model = NULL) c(MAE = mean(abs(data$pred - data$obs)))

test_that("caret import preserves ordered repeated CV and verifies held-out identity", {
  skip_if_not_installed("caret")
  f <- caret_fixture()
  d <- f$data
  train <- lapply(list(Fold1.Rep1 = c(5:12), Fold2.Rep1 = c(3, 2, 1, 4, 9:12),
                      Fold1.Rep2 = 1:8, Fold2.Rep2 = c(1:4, 9:12)), as.integer)
  test <- lapply(train, function(x) rev(setdiff(seq_len(nrow(d)), x)))
  control <- caret::trainControl(method = "repeatedcv", number = 2L, repeats = 2L,
    index = train, indexOut = test, savePredictions = "all", allowParallel = FALSE)
  fit <- caret::train(d["feature"], d$z, method = "lm", trControl = control)
  fit$pred <- fit$pred[rev(seq_len(nrow(fit$pred))), ]
  run <- import_caret(fit, d[12:1, ], f$map[12:1, ], "z", c("x", "y"), id = "id",
    provenance = list(original_version = "archived declaration", master_seed = 41L),
    source_provenance = list(example = list(title = "Repeated CV fixture")))
  expect_identical(run$design$repetitions$label, c("Rep1", "Rep2"))
  expect_identical(run$design$splits$label, names(train))
  expect_identical(run$design$tasks$obs_id, d$id[unlist(test, use.names = FALSE)])
  expect_identical(run$design$registry$obs_id[planned_fold(run$design, 2)$train], d$id[train[[2]]])
  record <- run$predictions$lm$records[[1]]
  expect_identical(record$phases$fit$status, "unknown")
  expect_identical(record$phases$test_prediction$status, "unknown")
  expect_null(record$membership$train$effective)
  expect_identical(run$manifest$models$lm$declaration$assessment_use, "fixed_configuration")
  expect_identical(run$manifest$models$lm$declaration$declared$original_version, "archived declaration")
  expect_identical(package_version(run$manifest$import_environment$packages[["caret"]]),
                   utils::packageVersion("caret"))
  expect_identical(run$design$provenance$declared$data_sources$example$title, "Repeated CV fixture")

  errors <- Map(function(ref, query) {
    predicted <- stats::predict(stats::lm(z ~ feature, d[ref, ]), d[query, ])
    predicted - d$z[query]
  }, train, test)
  expected <- sqrt(mean(unlist(errors, use.names = FALSE)^2))
  expect_equal(estimate_performance(run, "rmse")$estimates$estimate, expected)
  expect_equal(estimate_performance(run, "rmse", aggregation = "split")$estimates$estimate,
               unname(vapply(errors, function(x) sqrt(mean(x^2)), numeric(1))))
  copied <- unserialize(serialize(run, NULL))
  expect_identical(copied$predictions, run$predictions)
  expect_error(import_caret(fit, d, transform(f$map, obs_id = rev(obs_id)), "z",
                            c("x", "y"), id = "id"), "training responses disagree")
  bad <- fit
  bad$control$indexOut <- NULL
  expect_error(import_caret(bad, d, f$map, "z", c("x", "y"), id = "id"), "Retain both ordered")
  bad <- fit
  names(bad$control$indexOut)[2L] <- "alien"
  expect_error(import_caret(bad, d, f$map, "z", c("x", "y"), id = "id"), "labels contradict")
  bad <- fit
  bad$pred$obs[1L] <- -1
  expect_error(import_caret(bad, d, f$map, "z", c("x", "y"), id = "id"), "observed responses")
  bad <- fit
  bad$pred$rowIndex[1L] <- train[[4]][1L]
  expect_error(import_caret(bad, d, f$map, "z", c("x", "y"), id = "id"), "Unexpected or duplicate")
  bad <- fit
  bad$pred <- NULL
  expect_error(import_caret(bad, d, f$map, "z", c("x", "y"), id = "id"), "savePredictions")
})

test_that("caret resample submodels require one explicit tuning configuration", {
  skip_if_not_installed("caret")
  skip_if_not_installed("rpart")
  f <- caret_fixture()
  d <- f$data
  train <- list(A = 1:6, B = 7:12)
  grid <- data.frame(cp = c(0, .2, 1))
  fit <- caret::train(d["feature"], d$z, method = "rpart", tuneGrid = grid,
    metric = "MAE", control = rpart::rpart.control(minsplit = 4L, xval = 0L),
    trControl = caret::trainControl(method = "cv", number = 2L, index = train,
      savePredictions = "all", summaryFunction = caret_mae, allowParallel = FALSE))
  expect_gt(nrow(fit$modelInfo$loop(grid)$submodels[[1]]), 0L)
  expect_error(import_caret(fit, d, f$map, "z", c("x", "y"), id = "id"),
               "configuration explicitly")
  run <- import_caret(fit, d, f$map, "z", c("x", "y"), id = "id",
                     configuration = list(cp = 1))
  expected <- mean(c(abs(d$z[7:12] - mean(d$z[1:6])), abs(d$z[1:6] - mean(d$z[7:12]))))
  expect_equal(estimate_performance(run, "mae")$estimates$estimate, expected)
  expect_identical(run$manifest$models$rpart$declaration$assessment_use, "tuning_resample_reuse")
  expect_identical(run$manifest$models$rpart$declaration$configuration$cp, 1)
  expect_identical(run$manifest$models$rpart$declaration$best_tune$cp, fit$bestTune$cp)
  expect_equal(nrow(run$manifest$models$rpart$declaration$candidate_configurations), 3L)
  expect_error(import_caret(fit, d, f$map, "z", c("x", "y"), id = "id", configuration = list(cp = .3)),
               "recorded tuning")
  corrupt <- fit
  corrupt$pred$cp[1] <- .3
  expect_error(import_caret(corrupt, d, f$map, "z", c("x", "y"), id = "id", configuration = list(cp = 1)),
               "recorded tuning")
  lost <- fit
  lost$pred <- fit$pred[fit$pred$cp != 1, ]
  unreturned <- import_caret(lost, d, f$map, "z", c("x", "y"), id = "id",
                             configuration = list(cp = 1))
  expect_equal(sum(unreturned$predictions$rpart$coverage$returned), 0)
  expect_true(is.na(estimate_performance(unreturned, "mae")$estimates$estimate))
  final <- fit
  final$control$savePredictions <- "final"
  final$pred <- fit$pred[fit$pred$cp == fit$bestTune$cp, ]
  expect_identical(import_caret(final, d, f$map, "z", c("x", "y"), id = "id")$
    manifest$models$rpart$declaration$configuration$cp, fit$bestTune$cp)
})

test_that("caret binary probability and label imports preserve explicit event semantics", {
  skip_if_not_installed("caret")
  skip_if_not_installed("rpart")
  f <- caret_fixture()
  d <- f$data[1:8, ]
  map <- f$map[1:8, ]
  y <- factor(c("case","case","case","well","case","well","case","well"), c("case","well"))
  d$z <- factor(y, levels = c("well", "case"))
  control <- function(probs) caret::trainControl(method = "cv", number = 2L,
    index = list(A = 1:4, B = 5:8), classProbs = probs, savePredictions = "final",
    allowParallel = FALSE)
  make <- function(probs) caret::train(d["feature"], y, method = "rpart",
                                       tuneGrid = data.frame(cp = 1), trControl = control(probs))
  fit <- make(TRUE)
  expect_error(import_caret(fit, d, map, "z", c("x", "y"), id = "id"), "explicit event label")
  cases <- import_caret(fit, d, map, "z", c("x", "y"), id = "id", event_level = "case")
  wells <- import_caret(fit, d, map, "z", c("x", "y"), id = "id", event_level = "well")
  raw <- prediction_table(cases$predictions$rpart)
  expect_identical(raw$schema$class_levels, levels(d$z))
  expect_equal(raw$tasks$prediction, rep(c(.75, .5), each = 4L))
  expect_equal(prediction_table(wells$predictions$rpart)$tasks$prediction, 1 - raw$tasks$prediction)
  expect_equal(estimate_performance(cases, "brier")$estimates$estimate, (.3125 + .25) / 2)
  expect_equal(estimate_performance(wells, "brier")$estimates$estimate, (.3125 + .25) / 2)
  labels <- import_caret(make(FALSE), d, map, "z", c("x", "y"), id = "id")
  expect_identical(levels(prediction_table(labels$predictions$rpart)$tasks$prediction), levels(d$z))
  expect_equal(estimate_performance(labels, "misclassification", event = "case")$estimates$estimate, .375)
  expect_error(import_caret(fit, d, map, "z", c("x", "y"), id = "id", event_level = "case",
                            metadata = list(event_level = "well")), "contradicts")
})

test_that("caret import separates missing returns from missing values and reuses weights", {
  skip_if_not_installed("caret")
  f <- caret_fixture()
  d <- f$data
  fit <- caret::train(d["feature"], d$z, method = "lm", trControl =
    caret::trainControl(method = "cv", number = 2L, index = list(A = 1:6, B = 7:12),
                        savePredictions = "final", returnData = FALSE, allowParallel = FALSE))
  run <- import_caret(fit, d, f$map, "z", c("x", "y"), id = "id",
    predictors = "group", inputs = "unchanged")
  describe <- function(x) attach_task_descriptors(x, "group", characterize_tasks(
    x, descriptor_predictors, descriptor_args = list(columns = "group")))
  target <- deployment_task(d, d[c(6, 1), ], c("x", "y"), id = "id", newid = "id",
                            predictors = "group", mass = c(1, 3))
  weights <- weight_calibration(describe(run$design), describe(target))
  expect_true(all(check_task_compatibility(run, weights)$admissible))
  expected <- with(fit$pred, abs(pred - obs))
  is_near <- d$group[fit$pred$rowIndex] == "near"
  result <- estimate_performance(run, "mae", list(weighted = weights))
  expect_equal(result$estimates$estimate, c(36, 45))
  expect_equal(result$estimates$estimate, c(mean(expected),
                                           .25 * mean(expected[is_near]) + .75 * mean(expected[!is_near])))
  expect_identical(run$manifest$models$lm$declaration$original_fitting_weights$source, "unknown or incomplete")
  partial <- fit
  partial$pred <- partial$pred[-1, ]
  partial$pred$pred[1] <- NA_real_
  out <- import_caret(partial, d, f$map, "z", c("x", "y"), id = "id")
  expect_true(is.na(estimate_performance(out, "mae")$estimates$estimate))
  scored <- estimate_performance(out, "mae", missing = "available")
  expect_equal(scored$estimates$expected_mass, 12)
  expect_equal(scored$estimates$retained_mass, 10)
  expect_equal(scored$estimates$unreturned_mass, 1)
  expect_equal(scored$estimates$unavailable_value_mass, 1)
})

test_that("caret fitted weights are verified and remain separate from assessment", {
  skip_if_not_installed("caret")
  f <- caret_fixture()
  d <- f$data
  case <- c(0, 2:12)
  train <- list(A = 1:6, B = 7:12)
  fit <- caret::train(d["feature"], d$z, weights = case, method = "lm", trControl =
    caret::trainControl(method = "cv", number = 2L, index = train, savePredictions = "final",
                        allowParallel = FALSE))
  run <- import_caret(fit, d, f$map, "z", c("x", "y"), id = "id", inputs = "unchanged")
  reference <- unlist(lapply(train, function(index) {
    stats::predict(stats::lm(z ~ feature, d, subset = index, weights = case),
                   d[setdiff(seq_len(nrow(d)), index), ])
  }), use.names = FALSE)
  raw <- prediction_table(run$predictions$lm)$tasks
  expect_equal(raw$prediction, reference)
  expect_equal(estimate_performance(run, "mae")$estimates$estimate, mean(abs(raw$observed - reference)))
  expect_identical(run$predictions$lm$records[[1]]$realized$fit$settings$weights$positive, 5L)
  expect_identical(run$manifest$models$lm$declaration$original_fitting_weights$values,
                   stats::setNames(case, as.character(1:12)))
  size <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  target <- deployment_task(d, d[c(6, 1), ], c("x", "y"), id = "id", newid = "id", training = 1:6)
  weights <- weight_uniform(size(run$design), size(target))
  expect_identical(check_task_compatibility(run, weights, compatibility = "assumed")$status,
                   c("unresolved", "assumed"))
  confirmed <- import_caret(fit, d, f$map, "z", c("x", "y"), id = "id",
    inputs = "unchanged", effective = list(A = "planned", B = "planned"))
  expect_identical(check_task_compatibility(confirmed, weights)$status, rep("confirmed", 2))
  expect_error(import_caret(fit, d, f$map, "z", c("x", "y"), id = "id",
                            fit_weights = stats::setNames(rep(1, 12), as.character(1:12))),
               "weights disagree")
})

test_that("native caret fixed weights and nested training-local selection use the common runner", {
  skip_if_not_installed("caret")
  skip_if_not_installed("rpart")
  n <- 24L
  d <- data.frame(x = seq_len(n), y = 0,
    feature = c(1:12, 101:112), nuisance = rep(c(0, 1), each = 12L),
    block = c(rep(1:2, 6L), rep(3:4, 6L)),
    z = rep(c(rep(0, 6), rep(4, 6)), 2),
    case = c(0, 2:24))
  parts <- list(list(train = 1:12, test = 13:24), list(train = 13:24, test = 1:12))
  design <- validation_design(d, c("x", "y"), partitions = parts)
  fixed <- model_spec(function(data, weights) {
    caret::train(data["feature"], data$z, method = "lm", weights = weights,
                 trControl = caret::trainControl(method = "none", allowParallel = FALSE))
  }, pred_fun = function(object, newdata) stats::predict(object, newdata["feature"]),
  response = "z", packages = "caret", fit_weights = function(data, tasks) data$case)
  fixed_run <- run_validation(design, fixed, seed = 41)
  exact <- unlist(lapply(parts, function(fold) {
    stats::predict(stats::lm(z ~ feature, d, weights = case, subset = fold$train), d[fold$test, ])
  }), use.names = FALSE)
  expect_equal(prediction_table(fixed_run$predictions$model)$tasks$prediction, exact)
  expect_false(isTRUE(all.equal(exact, unlist(lapply(parts, function(fold) {
    stats::predict(stats::lm(z ~ feature, d, subset = fold$train), d[fold$test, ])
  }), use.names = FALSE))))

  fits <- 0L
  tune <- function(data) {
    fits <<- fits + 1L
    stopifnot(nrow(data) == 12L, length(unique(data$block)) == 2L,
              all(data$feature <= 12) || all(data$feature >= 101))
    inner <- split(seq_len(nrow(data)), data$block)
    tests <- lapply(inner, function(x) setdiff(seq_len(nrow(data)), x))
    caret::train(data[c("feature", "nuisance")], data$z, method = "rpart",
      tuneGrid = data.frame(cp = c(0, 1)), preProcess = c("nzv", "center", "scale"),
      control = rpart::rpart.control(minsplit = 4L, xval = 0L), metric = "MAE",
      trControl = caret::trainControl(method = "cv", number = 2L, index = inner,
        indexOut = tests, summaryFunction = caret_mae, allowParallel = FALSE))
  }
  evidence <- function(model, data, tasks) {
    list(settings = list(chosen = model$bestTune$cp, center = model$preProcess$mean[["feature"]],
                         removed = model$preProcess$method$remove,
                         inner_training_size = unname(lengths(model$control$index))),
         artifacts = list(tuning = model$results))
  }
  spec <- function(retain = character()) model_spec(tune, response = "z",
    pred_fun = function(object, newdata) {
      stopifnot(!"z" %in% names(newdata))
      stats::predict(object, newdata[c("feature", "nuisance")])
    }, packages = c("caret", "rpart"), fit_evidence = evidence, retain = retain)
  run <- run_validation(design, spec(c("model", "tuning")), seed = 42)
  expect_true(all(run$predictions$model$coverage$available))
  for (i in seq_along(parts)) {
    slot <- run$predictions$model$records[[i]]
    fit <- run$artifacts$model[[i]]$model
    settings <- slot$realized$fit$settings$realized
    expect_equal(settings$center, mean(d$feature[parts[[i]]$train]))
    expect_identical(settings$removed, "nuisance")
    expect_identical(settings$inner_training_size, c(6L, 6L))
    expect_equal(settings$chosen, fit$finalModel$tuneValue$cp)
    expect_equal(settings$chosen, fit$results$cp[which.min(fit$results$MAE)])
    expect_named(run$artifacts$model[[i]], c("model", "tuning"), ignore.order = TRUE)
  }
  before <- fits
  expect_true(is.finite(estimate_performance(run, "mae")$estimates$estimate))
  expect_identical(fits, before)
  no_artifacts <- run_validation(design, spec(), seed = 42)
  expect_identical(no_artifacts$predictions$model$identity, run$predictions$model$identity)
  expect_length(no_artifacts$artifacts$model, 0)
})

test_that("caret bootstrap import retains ordered draws on a mapped subset of the original data", {
  skip_if_not_installed("caret")
  f <- caret_fixture()
  keep <- c(3:8, 1:2)
  d <- f$data
  fit_data <- d[keep, ]
  map <- data.frame(row_id = seq_along(keep), obs_id = fit_data$id)
  train <- list(First = c(1L, 3L, 1L, 4L, 2L, 3L, 5L, 6L),
                Second = c(8L, 8L, 4L, 7L, 3L, 3L, 6L, 4L))
  test <- lapply(train, function(x) rev(setdiff(seq_along(keep), x)))
  fit <- caret::train(fit_data["feature"], fit_data$z, method = "lm", trControl =
    caret::trainControl(method = "boot", number = 2L, index = train, indexOut = test,
                        savePredictions = "final", allowParallel = FALSE))
  run <- import_caret(fit, d, map, "z", c("x", "y"), id = "id")
  expect_identical(run$design$policy$assessment, "bootstrap")
  expect_identical(planned_fold(run$design, 1)$train, keep[train[[1]]])
  expect_identical(run$design$tasks$obs_id, fit_data$id[unlist(test, use.names = FALSE)])
  value <- lapply(seq_along(train), function(i) {
    predict(lm(z ~ feature, fit_data[train[[i]], ]), fit_data[test[[i]], ])
  })
  expect_equal(prediction_table(run$predictions$lm)$tasks$prediction, unname(unlist(value)))
})
