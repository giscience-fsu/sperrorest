support_fixture <- function(test = list(1:4), scenario = NULL, metadata = NULL, persist = NULL) {
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = c(0, 2, 4, 6, 0, 2),
    forecast = c(1, 0, 6, 6, 1, 0), band = factor(rep(c("a", "b"), 3)))
  design <- validation_design(d, c("x", "y"), id = "id", assessment = "bootstrap",
    partitions = lapply(test, function(i) list(train = 5:6, test = i)), predictors = "band",
    support = if (is.null(scenario)) list() else list(block = scenario))
  spec <- model_spec(function(data) 0, response = "z", predictors = "forecast",
    pred_fun = function(object, newdata) newdata$forecast, prediction_metadata = metadata,
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))))
  list(data = d, design = design, spec = spec,
       run = run_validation(design, list(first = spec, second = spec), seed = 41,
         execution = if (!is.null(persist)) list(storage = list(path = persist))))
}

support_scenario <- function(error = .2, difference = .3) {
  list(target = "assessment_support", assumptions = "conditional_moments", unit = "m",
    assessment_support = list(type = "grid_cell", width = 100),
    measurement_error_variance = error, support_difference = difference,
    provenance = list(source = "independent fixture"))
}

support_fixture_weights <- function(f, base, target_mass = c(1, 1)) {
  target <- deployment_task(f$data, f$data[5:6, ], c("x", "y"),
    id = "id", predictors = "band", mass = target_mass)
  attach <- function(x) {
    attach_task_descriptors(x, "band", characterize_tasks(x, descriptor_predictors,
      list(columns = "band"), predictors = "band"))
  }
  weight_calibration(attach(f$design), attach(target),
    base_mass = stats::setNames(base, f$design$tasks$task_id))
}

test_that("support adjustment shares the raw estimator and reproduces standalone formulas", {
  scenario <- support_scenario(.02, .03)
  f <- support_fixture(scenario = scenario)
  metrics <- c("mse", "rmse", "pearson", "r2_cor", "r_squared")
  raw <- estimate_performance(f$run, metrics)
  fit <- estimate_performance(f$run, metrics, support = "block")
  expect_identical(fit$estimates, raw$estimates)
  expect_identical(fit$models$first$provenance, raw$models$first$provenance)
  y <- f$data$z[1:4]
  p <- f$data$forecast[1:4]
  v <- mean((y - mean(y))^2)
  mse <- mean((p - y)^2)
  r <- stats::cor(y, p)
  standalone <- Map(function(metric, value) {
    support_adjust_performance(metric, value, .02, v, support_difference = .03)$adjusted
  }, c("mse", "rmse", "correlation", "r2_cor", "r2_pred"),
     c(mse, sqrt(mse), r, r^2, 1 - mse / v))
  expect_equal(subset(fit$support_adjusted$estimates, model == "first")$estimate, unlist(standalone, use.names = FALSE))
  expect_identical(fit$support_adjusted$comparison$identical_eligible_tasks, rep(TRUE, 5))
  zero <- estimate_performance(f$run, metrics, support = support_scenario(0, 0))
  expect_identical(zero$support_adjusted$estimates$estimate, raw$estimates$estimate)
  expect_false(identical(zero$support_adjusted$provenance$estimator_id,
                         fit$support_adjusted$provenance$estimator_id))
  expect_equal(fit$models$first$support_adjusted$provenance$raw_estimator_id,
    raw$models$first$provenance$estimator_id)
})

test_that("target weighting uses pooled weighted moments and model-specific masses", {
  f <- support_fixture()
  w <- support_fixture_weights(f, c(1, 3, 2, 4))
  w2 <- support_fixture_weights(f, c(1, 3, 2, 4), c(3, 1))
  scenario <- support_scenario(difference = .05)
  scenario$measurement_error_variance <- NULL
  e <- c(.05, .01, .02, .03)
  scenario$measurement <- data.frame(obs_id = letters[4:1], measurement_error_variance = rev(e))
  weighted <- estimate_performance(f$run, c("mse", "rmse", "pearson", "r2_cor", "r_squared"),
    weights = list(target = list(first = w, second = w2)), support = scenario)
  y <- f$data$z[1:4]
  x <- f$data$forecast[1:4]
  probabilities <- c(1/6, 3/14, 1/3, 2/7)
  err <- sum(probabilities * e)
  mse <- sum(probabilities * (y - x)^2) - err - .05
  v <- sum(probabilities * (y - sum(probabilities * y))^2)
  vx <- sum(probabilities * (x - sum(probabilities * x))^2)
  cv <- sum(probabilities * (x - sum(probabilities * x)) * (y - sum(probabilities * y)))
  adjusted <- subset(weighted$support_adjusted$estimates, model == "first" & solution == "target")
  correlation <- cv / sqrt(vx * (v - err - .05))
  expect_equal(adjusted$estimate, c(mse, sqrt(mse), correlation, correlation^2, 1 - mse / (v - err - .05)))
  expect_equal(adjusted$observation_variance[3:5], rep(v, 3))
  expect_equal(adjusted$assessment_variance[3:5], rep(v - err - .05, 3))
  expect_equal(adjusted$measurement_error_variance, rep(err, 5))
  expect_true(all(!subset(weighted$support_adjusted$comparison,
    solution == "target")$identical_assessment_distribution))
})

test_that("keyed repeated tasks and heterogeneous contrasts have explicit mass accounting", {
  f <- support_fixture(list(c(1L, 2L), c(1L, 3L)))
  scenario <- support_scenario()
  scenario$measurement_error_variance <- scenario$support_difference <- NULL
  scenario$measurement <- data.frame(obs_id = c("b", "a", "c"), measurement_error_variance = c(.2, .1, .3))
  keys <- f$design$tasks$task_id
  scenario$prediction <- data.frame(task_id = keys[c(4, 2, 3, 1)], support_difference = c(.4, NA, .3, .2))
  collect <- f$run$predictions$first
  strict <- estimate_performance(collect, c("mse", "pearson"), support = scenario)
  expect_equal(strict$support_adjusted$estimates$retained_mass, c(3, 3))
  expect_equal(strict$support_adjusted$estimates$support_missing_mass, c(1, 1))
  expect_identical(strict$support_adjusted$estimates$status, rep("missing_mass", 2))
  avail <- estimate_performance(collect, c("mse", "rmse", "r_squared"),
    support = scenario, missing = "available")
  expect_equal(avail$support_adjusted$eligibility$measurement_error_variance, c(.1, .2, .1, .3))
  mse <- mean(c(1, 1, 4)) - mean(c(.1, .1, .3)) - mean(c(.2, .3, .4))
  expect_equal(avail$support_adjusted$estimates$estimate[1:2], c(mse, sqrt(mse)))
  expect_identical(avail$support_adjusted$estimates$status[3], "heterogeneous_support")
  expect_equal(avail$support_adjusted$estimates$raw_estimate[1], 2)
  chosen <- estimate_performance(collect, "mse", support = scenario, tasks = keys[c(1, 3)])
  expect_equal(chosen$support_adjusted$estimates$estimate, .65)
  scenario$prediction$task_id[1] <- "other"
  expect_error(estimate_performance(collect, "mse", support = scenario), "unknown keys")
})

test_that("grouped RMSE is transformed after each group correction", {
  f <- support_fixture(list(1:2, 3:4))
  s <- support_scenario(.2, .3)
  pooled <- estimate_performance(f$run, "rmse", support = s)$support_adjusted$estimates
  groups <- estimate_performance(f$run, "rmse", support = s, aggregation = "equal_split")$support_adjusted
  expect_equal(pooled$estimate, rep(sqrt(2.25 - .5), 2))
  expect_equal(groups$components$estimate, rep(sqrt(c(2.5, 2) - .5), 2))
  expect_equal(groups$estimates$estimate, rep(mean(sqrt(c(2.5, 2) - .5)), 2))
  expect_false(isTRUE(all.equal(groups$estimates$estimate, pooled$estimate)))
  # The pooled variance of Y has a between-group component of 4.
  result <- estimate_performance(f$run, "r_squared", support = s)$support_adjusted
  expect_equal(result$estimates$observation_variance, rep(5, 2))
  expect_equal(result$estimates$estimate, rep(1 - 1.75 / 4.5, 2))
})

test_that("known unit disagreement and inadmissible moments preserve ordinary results", {
  f <- support_fixture(metadata = list(primary_unit = "mm"))
  raw <- estimate_performance(f$run, "mse")
  adjusted <- estimate_performance(f$run, "mse", support = support_scenario())
  expect_identical(adjusted$estimates, raw$estimates)
  expect_equal(adjusted$support_adjusted$estimates$support_incompatible_mass, c(4, 4))
  f <- support_fixture()
  scores <- estimate_performance(f$run, c("mse", "r2_cor"), support = support_scenario(2, 1))
  expect_identical(scores$support_adjusted$estimates$status, rep("non_informative", 4))
  expect_equal(scores$support_adjusted$estimates$candidate[c(1, 3)], rep(-.75, 2))
  expect_error(estimate_performance(f$run$predictions$first, "mse",
    support = support_scenario(error = NULL)), "measurement_error_variance")
})

test_that("imports and persistent snapshots use the existing assessment intake", {
  path <- tempfile()
  s <- support_scenario()
  f <- support_fixture(scenario = s, persist = path)
  cols <- c("task_id", "obs_id")
  rows <- data.frame(f$design$tasks[cols], prediction = f$data$forecast[1:4], observed = f$data$z[1:4])
  members <- stats::setNames(list(list(train = letters[5:6], test = letters[1:4], fit = "planned")),
    f$design$splits$split_id)
  imported <- import_predictions(f$design, rows[c(4, 1, 2, 3), ], "z", members)
  from_import <- estimate_performance(imported, "mse", support = "block")
  expect_equal(from_import$support_adjusted$estimates$estimate, 1.75)
  snapshot <- read_validation_run(path)
  resumed <- estimate_performance(snapshot, "mse", support = "block")
  original <- estimate_performance(f$run, "mse", support = "block")
  expect_identical(resumed$support_adjusted, original$support_adjusted)
  expect_identical(snapshot$id, f$run$id)
})

test_that("support-dependent weights must match the adjustment scenario", {
  s <- support_scenario()
  f <- support_fixture()
  s$prediction <- data.frame(task_id = f$design$tasks$task_id, width = 100)
  f$design$support <- list(block = s)
  f$run$design <- f$design
  target <- deployment_task(f$data, f$data[5:6, ], c("x", "y"), id = "id", newid = "id",
    predictors = "band", prediction_support = data.frame(obs_id = letters[5:6], width = c(100, 100)))
  descriptor <- function(batch, reference_model) {
    value <- descriptor_training_size(batch)
    value$values$training_occurrences <- as.numeric(batch$support$prediction$width)
    value
  }
  attr(descriptor, "sperrorest_dependencies") <- "support"
  attach <- function(x, scenario = NULL) attach_task_descriptors(x, "width",
    characterize_tasks(x, descriptor, version = "width-v1", support_scenario = scenario))
  w <- weight_uniform(attach(f$design, "block"), attach(target))
  matching <- estimate_performance(f$run, "mse", list(w = w), support = "block")
  expect_equal(matching$support_adjusted$estimates$estimate, rep(1.75, 4))
  s$assessment_support$width <- 50
  s$prediction$width <- 50
  alternate <- estimate_performance(f$run, "mse", list(w = w), support = s)
  expect_identical(alternate$estimates, matching$estimates)
  expect_equal(subset(alternate$support_adjusted$estimates, solution == "w")$support_incompatible_mass,
               c(4, 4))
  expect_true(all(is.na(subset(alternate$support_adjusted$estimates, solution == "w")$estimate)))
})

test_that("incomplete snapshots retain both the warning and intended mass", {
  f <- support_fixture(list(1:2, 3:4), scenario = support_scenario())
  path <- tempfile()
  run_validation(f$design, f$spec, seed = 41L, execution = list(
    storage = list(path = path), budget = list(jobs = 1L)))
  saved <- read_validation_run(path)
  expect_warning(result <- estimate_performance(saved, "r_squared", missing = "available",
    support = "block"), "may be biased")
  adj <- result$support_adjusted$estimates
  expect_equal(adj$expected_mass, 4)
  expect_equal(adj$retained_mass, 2)
  expect_equal(adj$estimate, -3)
  expect_identical(adj$status, "ok")
})
