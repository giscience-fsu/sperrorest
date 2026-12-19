tidy_fixture <- function() {
  d <- data.frame(id = letters[1:12], x = 1:12, y = 0, feature = 1:12, z = (1:12)^2,
                  group = factor(ifelse(1:12 %in% 4:9, "near", "far")))
  list(data = d, map = data.frame(row_id = seq_len(nrow(d)), obs_id = d$id))
}

tidy_split <- function(data, train = list(1:6, 7:12), test = list(12:7, 6:1)) {
  splits <- Map(function(a, b) rsample::make_splits(
    list(analysis = as.integer(a), assessment = as.integer(b)), data), train, test)
  rsample::manual_rset(splits, paste0("Fold", seq_along(splits)))
}

tidy_linear <- function() parsnip::set_engine(parsnip::linear_reg(), "lm")

tidy_tree <- function(cp = hardhat::tune("penalty"), mode = "regression") {
  parsnip::set_engine(parsnip::decision_tree(cost_complexity = !!cp, min_n = 2L,
                                             tree_depth = 3L, mode = mode), "rpart")
}

tidy_recipe_workflow <- function(model, recipe) {
  workflows::add_recipe(workflows::add_model(workflows::workflow(), model), recipe)
}

test_that("tidymodels import verifies rsample IDs and ordered rows and supports weighted reassessment", {
  skip_if_not_installed("tune")
  f <- tidy_fixture()
  d <- f$data
  set.seed(41)
  fit <- tune::fit_resamples(tidy_linear(), z ~ feature, resamples = tidy_split(d),
    control = tune::control_resamples(save_pred = TRUE, save_workflow = TRUE))
  fit$.predictions[[1L]] <- fit$.predictions[[1L]][6:1, ]
  run <- import_tidymodels(fit, d[12:1, ], f$map[12:1, ], "z", c("x", "y"), id = "id",
    predictors = "group", inputs = "unchanged",
    source_provenance = list(example = list(title = "Tidymodels source")),
    provenance = list(seed = 41L, original_package = "archived version"))
  collection <- run$predictions$tidymodels
  expected <- c(12:7, 6:1)
  expect_identical(collection$expected_tasks$obs_id, d$id[expected])
  expect_identical(collection$records[[1]]$phases$fit$status, "unknown")
  expect_null(collection$records[[1]]$membership$train$effective)
  entry <- run$manifest$models$tidymodels$declaration
  expect_identical(entry$assessment_use, "fixed_configuration")
  expect_identical(entry$declared$original_package, "archived version")
  expect_identical(run$design$provenance$declared$data_sources$example$title, "Tidymodels source")
  observed <- tune::collect_metrics(fit, summarize = FALSE)
  native <- estimate_performance(run, "rmse", aggregation = "split")$estimates$estimate
  expect_equal(native, observed$.estimate[observed$.metric == "rmse"])

  describe <- function(x) attach_task_descriptors(x, "group", characterize_tasks(
    x, descriptor_predictors, descriptor_args = list(columns = "group")))
  target <- deployment_task(d, d[c(6, 1), ], c("x", "y"), id = "id", newid = "id", mass = c(1, 3), predictors = "group")
  weights <- weight_calibration(describe(run$design), describe(target))
  expect_true(all(check_task_compatibility(run, weights)$admissible))
  expect_equal(estimate_performance(run, "mae", list(target = weights))$estimates$estimate, c(36, 45))
  expect_identical(unserialize(serialize(run, NULL))$predictions, run$predictions)
  expect_error(import_tidymodels(fit, d, transform(f$map, obs_id = rev(obs_id)), "z",
                                 c("x", "y"), id = "id"), "stable IDs")
  wrong <- fit
  altered <- d
  altered$group[1] <- "near"
  expect_error(import_tidymodels(fit, altered, f$map, "z", c("x", "y"), id = "id",
    predictors = "group", inputs = "unchanged"), "archived predictor values")
  wrong$.predictions[[1]]$z[1] <- -1
  expect_error(import_tidymodels(wrong, d, f$map, "z", c("x", "y"), id = "id"), "observed responses")
  wrong <- fit
  wrong$splits[[1]]$out_id[1] <- 1L
  expect_error(import_tidymodels(wrong, d, f$map, "z", c("x", "y"), id = "id"), "assessment membership")
  wrong <- fit
  wrong$.predictions[[1]]$.row[1] <- wrong$.predictions[[1]]$.row[2]
  expect_error(import_tidymodels(wrong, d, f$map, "z", c("x", "y"), id = "id"), "duplicate .row")
})

test_that("tidymodels retains repetition and bootstrap draws without pooling saved returns", {
  skip_if_not_installed("tune")
  f <- tidy_fixture()
  d <- f$data
  set.seed(42)
  result <- tune::fit_resamples(tidy_linear(), z ~ feature, resamples = rsample::vfold_cv(d, v = 2, repeats = 2),
    control = tune::control_resamples(save_pred = TRUE))
  imported <- import_tidymodels(result, d, f$map, "z", c("x", "y"), id = "id")
  expect_identical(imported$design$repetitions$label, c("Repeat1", "Repeat2"))
  expect_true(all(table(imported$design$tasks$obs_id) == 2L))
  expect_null(imported$predictions$tidymodels$records[[1]]$membership$train$fit)

  train <- list(c(2L, 1L, 2L, 4L, 3L, 6L))
  test <- list(12:7)
  boot <- tune::fit_resamples(tidy_linear(), z ~ feature, resamples = tidy_split(d, train, test),
    control = tune::control_resamples(save_pred = TRUE, save_workflow = TRUE))
  imported <- import_tidymodels(boot, d, f$map, "z", c("x", "y"), id = "id")
  expect_identical(planned_fold(imported$design, 1)$train, train[[1]])
  ref <- stats::predict(stats::lm(z ~ feature, d[train[[1]], ]), d[test[[1]], ])
  expect_equal(prediction_table(imported$predictions$tidymodels)$tasks$prediction, unname(ref))
})

test_that("tidymodels keeps missing rows, NA returns and recipe membership uncertainty visible", {
  skip_if_not_installed("tune")
  skip_if_not_installed("recipes")
  f <- tidy_fixture()
  d <- transform(f$data, keep = c(0, rep(1, 11)))
  prep <- recipes::step_rm(recipes::step_filter(recipes::recipe(z ~ feature + keep, data = d),
                                                keep > 0, skip = TRUE), keep)
  result <- tune::fit_resamples(tidy_recipe_workflow(tidy_linear(), prep), tidy_split(d),
    control = tune::control_resamples(save_pred = TRUE, save_workflow = TRUE))
  result$.predictions[[1]] <- result$.predictions[[1]][-1, ]
  result$.predictions[[1]]$.pred[1] <- NA_real_
  imported <- import_tidymodels(result, d, f$map, "z", c("x", "y"), id = "id", inputs = "unchanged")
  score <- estimate_performance(imported, "mae", missing = "available")$estimates
  expect_equal(unname(unlist(score[c("expected_mass", "retained_mass", "unreturned_mass",
                                    "unavailable_value_mass")])), c(12, 10, 1, 1))
  expect_true(is.na(estimate_performance(imported, "mae")$estimates$estimate))
  expect_error(realized_task_design(imported, compatibility = "assumed"), "No supplied reference membership")
  archived <- import_tidymodels(result, d, f$map, "z", c("x", "y"), id = "id", inputs = "unchanged",
    evidence = list(Fold1 = list(fit = 2:6, effective = 2:6),
                    Fold2 = list(fit = "planned", effective = "planned")))
  expect_identical(planned_fold(realized_task_design(archived), 1)$train, 2:6)
  expect_identical(archived$predictions$tidymodels$records[[1]]$phases$test_prediction$status, "unknown")
})

test_that("tidymodels checks binary probabilities and deliberate tuning selection", {
  skip_if_not_installed("tune")
  skip_if_not_installed("rpart")
  skip_if_not_installed("yardstick")
  f <- tidy_fixture()
  d <- f$data[1:8, ]
  d$z <- factor(c("case","case","case","well","case","well","case","well"), c("well", "case"))
  result <- tune::fit_resamples(tidy_tree(1, "classification"), z ~ feature,
    resamples = tidy_split(d, list(1:4, 5:8), list(5:8, 1:4)),
    metrics = yardstick::metric_set(yardstick::accuracy, yardstick::brier_class),
    control = tune::control_resamples(save_pred = TRUE))
  map <- f$map[1:8, ]
  run <- import_tidymodels(result, d, map, "z", c("x", "y"), id = "id", event_level = "case",
                           auxiliary = ".pred_well")
  view <- prediction_table(run$predictions$tidymodels)
  expect_equal(view$tasks$prediction, rep(c(.75, .5), each = 4L))
  expect_equal(view$auxiliary$.pred_well, 1 - view$tasks$prediction)
  expect_equal(estimate_performance(run, "brier")$estimates$estimate, .28125)
  out <- tune::collect_predictions(result, summarize = FALSE)
  expect_equal(estimate_performance(run, "brier")$estimates$estimate,
               yardstick::brier_class(out, truth = z, .pred_case, event_level = "second")$.estimate)
  labels <- import_tidymodels(result, d, map, "z", c("x", "y"), id = "id")
  expect_identical(levels(prediction_table(labels$predictions$tidymodels)$tasks$prediction), levels(d$z))
  expect_error(import_tidymodels(result, d, map, "z", c("x", "y"), id = "id", event_level = "unknown"),
               "explicit event label")

  d <- f$data
  result <- tune::tune_grid(tidy_tree(), z ~ feature, resamples = tidy_split(d),
    grid = data.frame(penalty = c(0, .2, 1)), metrics = yardstick::metric_set(yardstick::mae),
    control = tune::control_grid(save_pred = TRUE, save_workflow = TRUE))
  configurations <- tune::collect_metrics(result)
  key <- configurations$.config[configurations$penalty == 1][1]
  expect_error(import_tidymodels(result, d, f$map, "z", c("x", "y"), id = "id"),
               "explicitly by .config")
  run <- import_tidymodels(result, d, f$map, "z", c("x", "y"), id = "id", configuration = key)
  expect_equal(estimate_performance(run, "mae")$estimates$estimate, 78)
  expect_identical(run$manifest$models$tidymodels$declaration$assessment_use, "tuning_resample_reuse")
  single <- result
  single$.predictions <- lapply(result$.predictions, function(x) x[x$.config == key, ])
  single$.metrics <- lapply(result$.metrics, function(x) x[x$.config == key, ])
  expect_error(import_tidymodels(single, d, f$map, "z", c("x", "y"), id = "id"),
               "explicitly by .config")
  wrong <- result
  wrong$.predictions[[1]]$penalty[1] <- .375
  expect_error(import_tidymodels(wrong, d, f$map, "z", c("x", "y"), id = "id", configuration = key),
               "recorded tidymodels tuning values")
})

test_that("archived frequency weights are fitting evidence rather than assessment masses", {
  skip_if_not_installed("tune")
  skip_if_not_installed("hardhat")
  f <- tidy_fixture()
  d <- f$data
  weights <- c(0L, 2:12)
  source <- transform(d, weight = hardhat::frequency_weights(weights))
  workflow <- workflows::add_case_weights(workflows::add_formula(
    workflows::add_model(workflows::workflow(), tidy_linear()), z ~ feature), weight)
  result <- tune::fit_resamples(workflow, tidy_split(source),
    control = tune::control_resamples(save_pred = TRUE, save_workflow = TRUE))
  run <- import_tidymodels(result, d, f$map, "z", c("x", "y"), id = "id", inputs = "unchanged")
  raw <- prediction_table(run$predictions$tidymodels)$tasks
  ref <- c(stats::predict(stats::lm(z ~ feature, d, subset = 1:6, weights = weights), d[12:7, ]),
           stats::predict(stats::lm(z ~ feature, d, subset = 7:12, weights = weights), d[6:1, ]))
  expect_equal(raw$prediction, unname(ref))
  expect_identical(run$predictions$tidymodels$records[[1]]$realized$fit$settings$weights$positive, 5L)
  expect_equal(estimate_performance(run, "mae")$estimates$estimate,
               mean(abs(raw$observed - ref)))
  size <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  target <- deployment_task(d, d[1:2, ], c("x", "y"), id = "id", newid = "id", training = 1:6)
  solution <- weight_uniform(size(run$design), size(target))
  expect_identical(check_task_compatibility(run, solution, compatibility = "assumed")$status,
                   c("unresolved", "assumed"))
})

test_that("a verified recipe prediction failure keeps the expected mass and backend note", {
  skip_if_not_installed("tune")
  skip_if_not_installed("recipes")
  f <- tidy_fixture()
  d <- transform(f$data, keep = c(0, rep(1, 11)))
  prep <- recipes::step_rm(recipes::step_filter(recipes::recipe(z ~ feature + keep, data = d),
                                                keep > 0, skip = FALSE), keep)
  result <- tune::fit_resamples(tidy_recipe_workflow(tidy_linear(), prep), tidy_split(d),
    metrics = yardstick::metric_set(yardstick::mae),
    control = tune::control_resamples(save_pred = TRUE, save_workflow = TRUE))
  run <- import_tidymodels(result, d, f$map, "z", c("x", "y"), id = "id")
  failure <- run$predictions$tidymodels$records[[2]]
  expect_identical(failure$phases$test_prediction$status, "failed")
  expect_identical(failure$phases$fit$status, "unknown")
  expect_match(failure$phases$test_prediction$error$message, "assessment set rows")
  expect_equal(estimate_performance(run, "mae", missing = "available")$estimates$retained_mass, 6)
})

test_that("native workflows verify frequency and importance weights in fitting and recipe centering", {
  skip_if_not_installed("parsnip")
  skip_if_not_installed("workflows")
  skip_if_not_installed("recipes")
  f <- tidy_fixture()
  d <- transform(f$data, case_weight = c(0, 2:12))
  parts <- list(list(train = 1:6, test = 7:12), list(train = 7:12, test = 1:6))
  design <- validation_design(d, c("x", "y"), id = "id", partitions = parts)
  spec <- function(kind) model_spec(function(data, weights, kind) {
    input <- data[c("z", "feature")]
    input$weight <- if (kind == "frequency") hardhat::frequency_weights(as.integer(weights)) else
      hardhat::importance_weights(weights)
    recipe <- recipes::step_center(recipes::recipe(z ~ feature + weight, data = input), feature)
    workflow <- workflows::add_case_weights(tidy_recipe_workflow(tidy_linear(), recipe), weight)
    workflows::fit(workflow, data = input)
  }, model_args = list(kind = kind), response = "z",
  packages = c("workflows", "recipes", "parsnip", "hardhat"),
  fit_weights = function(data, tasks) data$case_weight,
  fit_evidence = function(model, data, tasks) {
    recipe <- workflows::extract_recipe(model, estimated = TRUE)
    list(settings = list(center = unname(recipe$steps[[1]]$means)))
  }, pred_fun = function(object, newdata) stats::predict(object, new_data = newdata["feature"])$.pred)
  run <- run_validation(design, list(frequency = spec("frequency"), importance = spec("importance")), seed = 41)
  exact <- unlist(lapply(parts, function(split) {
    stats::predict(stats::lm(z ~ feature, d, subset = split$train, weights = case_weight), d[split$test, ])
  }), use.names = FALSE)
  for (model in names(run$predictions)) {
    expect_equal(prediction_table(run$predictions[[model]])$tasks$prediction, exact)
  }
  center <- function(model) run$predictions[[model]]$records[[1]]$realized$fit$settings$realized$center
  expect_equal(c(center("frequency"), center("importance")), c(4.5, 3.5))
  expect_identical(run$predictions$frequency$records[[1]]$membership$train$fit, "planned")
  expect_false(isTRUE(all.equal(exact, unlist(lapply(parts, function(split) {
    stats::predict(stats::lm(z ~ feature, d, subset = split$train), d[split$test, ])
  }), use.names = FALSE))))
})

test_that("native tidymodels tuning prepares inner and final recipes within outer training", {
  skip_if_not_installed("tune")
  skip_if_not_installed("recipes")
  skip_if_not_installed("rpart")
  d <- data.frame(x = 1:24, y = 0, feature = c(1:12, 101:112), nuisance = rep(0:1, each = 12L),
    block = c(rep(1:2, 6), rep(3:4, 6)), z = rep(rep(c(0, 4), each = 6L), 2))
  parts <- list(list(train = c(1:12, 1L), test = 13:24), list(train = 13:24, test = 1:12))
  design <- validation_design(d, c("x", "y"), partitions = parts, assessment = "bootstrap",
                             allow_overlap = FALSE)
  fits <- 0L
  inner_center <- function(fit) unname(workflows::extract_recipe(fit, estimated = TRUE)$steps[[2]]$means)
  fit_workflow <- function(data) {
    fits <<- fits + 1L
    stopifnot(all(data$feature <= 12) || all(data$feature >= 101), length(unique(data$block)) == 2L)
    inner <- rsample::group_vfold_cv(data, group = block, v = 2L)
    for (split in inner$splits) {
      stopifnot(all(split$data$feature %in% data$feature),
                !any(rsample::analysis(split)$block %in% rsample::assessment(split)$block))
    }
    rec <- recipes::step_normalize(recipes::step_zv(recipes::recipe(z ~ feature + nuisance, data = data),
                                                     nuisance), feature)
    workflow <- tidy_recipe_workflow(tidy_tree(), rec)
    result <- tune::tune_grid(workflow, inner, grid = data.frame(penalty = c(0, 1)),
      metrics = yardstick::metric_set(yardstick::mae),
      control = tune::control_grid(extract = inner_center, allow_par = FALSE))
    local <- tune::collect_extracts(result)
    centers <- vapply(inner$splits, function(x) mean(rsample::analysis(x)$feature), numeric(1))
    stopifnot(isTRUE(all.equal(unlist(local$.extracts, use.names = FALSE),
                              centers[match(local$id, inner$id)])))
    choice <- tune::select_best(result, metric = "mae")
    final <- workflows::fit(tune::finalize_workflow(workflow, choice), data = data)
    list(fit = final, best = choice$penalty, tuning = tune::collect_metrics(result),
         inner_centers = centers)
  }
  evidence <- function(model, data, tasks) {
    recipe <- workflows::extract_recipe(model$fit, estimated = TRUE)
    list(settings = list(center = inner_center(model$fit), removed = recipe$steps[[1]]$removals,
                         selected = model$best, inner_centers = model$inner_centers),
         artifacts = list(tuning = model$tuning))
  }
  spec <- function(retain = character()) model_spec(fit_workflow, response = "z",
    packages = c("tune", "rsample", "workflows", "parsnip", "recipes", "hardhat", "yardstick", "rpart"),
    fit_evidence = evidence, retain = retain, pred_fun = function(object, newdata) {
      stopifnot(!"z" %in% names(newdata))
      stats::predict(object$fit, new_data = newdata[c("feature", "nuisance")])$.pred
    })
  run <- run_validation(design, spec(c("model", "tuning")), seed = 42)
  expect_true(all(run$predictions$model$coverage$available))
  for (i in seq_along(parts)) {
    realized <- run$predictions$model$records[[i]]$realized$fit$settings$realized
    retained <- run$artifacts$model[[i]]
    expect_equal(realized$center, mean(d$feature[parts[[i]]$train]))
    expect_identical(realized$removed, "nuisance")
    expect_equal(realized$selected, unclass(workflows::extract_spec_parsnip(retained$model$fit)$args$cost_complexity)[[2L]])
    expect_equal(retained$tuning$mean[match(realized$selected, retained$tuning$penalty)],
                 min(retained$tuning$mean))
  }
  before <- fits
  expect_true(is.finite(estimate_performance(run, "mae")$estimates$estimate))
  expect_identical(fits, before)
  minimal <- run_validation(design, spec(), seed = 42)
  expect_identical(run$predictions$model$identity, minimal$predictions$model$identity)
  expect_length(minimal$artifacts$model, 0)
})
