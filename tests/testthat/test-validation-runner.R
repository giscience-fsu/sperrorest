runner_fixture <- function() {
  d <- data.frame(x = 1:6, y = 0, fid = 21:26, z = 2 * (1:6), band = rep(c("a", "b"), 3))
  parts <- list(list(list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2)))
  list(data = d, design = validation_design(d, c("x", "y"), partitions = parts, predictors = "band"))
}

test_that("a shared design supports multiple models and independent reassessment", {
  f <- runner_fixture()
  fits <- 0L
  lm_fit <- function(...) {
    fits <<- fits + 1L
    stats::lm(...)
  }
  models <- list(linear = model_spec(lm_fit, formula = z ~ x, retain = "model"),
    mean = model_spec(lm_fit, formula = z ~ 1), log = model_spec(lm_fit, formula = log(z) ~ log(x),
      pred_fun = function(object, newdata) exp(stats::predict(object, newdata)), response_scale = "original"))
  expect_error(run_validation(f$design, models[c(1, 1)], seed = 41), "unique")
  expect_error(run_validation(f$design, models, response = "fid", seed = 41), "common assessment")
  testthat::local_mocked_bindings(characterize_tasks = function(...) stop("unexpected characterization"))
  run <- run_validation(f$design, models, seed = 41)
  estimates <- estimate_performance(run, "mae")
  expect_equal(estimates$estimates$estimate, c(0, 6, 0), tolerance = 1e-12)
  expect_identical(estimates$estimates$model, names(models))
  expect_true(estimates$comparison$identical_eligible_tasks)
  expect_identical(run$design, f$design)
  expect_identical(fits, 6L)
  expect_identical(names(run$artifacts$linear[[1]]), "model")
  expect_length(run$artifacts$mean, 0L)
  expect_identical(estimate_performance(unserialize(serialize(run, NULL)), "mae")$estimates,
                   estimates$estimates)
  expect_equal(estimate_performance(run$predictions$linear, "mae")$estimates$estimate, 0, tolerance = 1e-12)
  expect_identical(fits, 6L)
})

test_that("failures, held-out coverage and auxiliary-only predictions remain separate", {
  f <- runner_fixture()
  model <- model_spec(function(data) {
    if (min(data$x) == 1) stop("fit failed")
    4
  }, response = "z", pred_fun = function(object, newdata) {
    if (any(newdata$x > 2)) stop("training prediction failed")
    prediction_result(rep(NA_real_, nrow(newdata)), data.frame(lo = rep(0, nrow(newdata)),
      hi = rep(4, nrow(newdata))), list(probabilistic = list(version = 1L,
        intervals = data.frame(coverage = .8, lower = "lo", upper = "hi", type = "central"))))
  })
  run <- run_validation(f$design, model, seed = 3, training_predictions = TRUE)
  records <- run$predictions$model$records
  expect_identical(records[[1]]$phases$fit$status, "failed")
  expect_identical(records[[2]]$phases$train_prediction$status, "failed")
  expect_identical(records[[2]]$phases$test_prediction$status, "success")
  expect_false(any(run$predictions$model$coverage$available))
  expect_identical(sum(run$predictions$model$coverage$returned), 2L)
  metric <- list(interval = list(metric = "interval_score", probability = .8))
  expect_equal(estimate_performance(run, metric, missing = "available")$estimates$estimate, 4)
  expect_true(is.na(estimate_performance(run, metric)$estimates$estimate))
  never <- run_validation(f$design, model_spec(function(data) stop("all failed"), response = "z"), seed = 3)
  expect_true(all(never$predictions$model$coverage$recorded))
  expect_false(any(never$predictions$model$coverage$returned))
})

test_that("RNG assignment is keyed, replayable and isolated across stages", {
  f <- runner_fixture()
  spec <- model_spec(function(data) runif(1), response = "z",
                    pred_fun = function(object, newdata) object + runif(nrow(newdata)), seed = 9)
  models <- list(one = spec, two = spec)
  set.seed(87)
  state <- .Random.seed
  a <- run_validation(f$design, models)
  expect_identical(.Random.seed, state)
  expect_identical(a$manifest$rng$master_seed, 9L)
  b <- run_validation(f$design, rev(models), training_predictions = TRUE)
  raw <- function(run, model) prediction_table(run$predictions[[model]])$tasks$prediction
  expect_identical(raw(a, "one"), raw(b, "one"))
  expect_false(identical(raw(b, "one"), raw(b, "two")))
  expect_true(all(grepl("/train/", prediction_table(b$predictions$one, "train")$tasks$task_id)))
  coupled <- run_validation(f$design, models, seed = 8, common_random_numbers = TRUE)
  expect_identical(raw(coupled, "one"), raw(coupled, "two"))
  plan <- validation_execution_plan(f$design, rev(models))
  ctx <- validation_local_context(plan)
  ids <- f$design$splits$split_id
  run_job <- function(model, split) validation_job(plan, ctx, model, split)
  j <- run_job("one", ids[2L])
  expect_identical(j$record, run_job("one", ids[2L])$record)
  order <- expand.grid(model = names(models), split = ids, stringsAsFactors = FALSE)
  jobs <- Map(run_job, rev(order$model), rev(order$split))
  expect_identical(assemble_validation_run(plan, jobs)$id, a$id)
  partial <- assemble_validation_run(plan, list(j))
  expect_equal(sum(partial$predictions$one$coverage$recorded), 2)
  expect_false(any(partial$predictions$two$coverage$recorded))
  expect_error(assemble_validation_run(plan, list(j, j)), "Duplicate")
  expect_error(run_validation(f$design, models, seed = 0.1), "integer master seed")
  with_validation_rng({
    rm(".Random.seed", envir = .GlobalEnv)
    expect_error(with_validation_rng({ runif(1); stop("failure") },
      plan$manifest$rng$states[[ids[1L]]]$one$fit), "failure")
    expect_false(exists(".Random.seed", .GlobalEnv, inherits = FALSE))
  })
  expect_identical(.Random.seed, state)
})

test_that("compact confirmation and post-hoc target weighting reuse the same fits", {
  f <- runner_fixture()
  registry <- observation_registry(f$data, c("x", "y"))
  design <- new_validation_design(registry, partitions = compact_loo_partitions(registry))
  fits <- 0L
  model <- model_spec(function(data, weights) {
    fits <<- fits + 1L
    stopifnot(length(weights) == nrow(data), "fid" %in% names(data))
    0
  }, fit_weights = function(data, tasks) rep(2, nrow(data)), response = "z",
  fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))),
  pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  describe <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  target <- deployment_task(f$data, f$data[1:2, ], c("x", "y"), training = 1:5)
  w <- weight_uniform(describe(design), describe(target))
  run <- run_validation(describe(design), model, seed = 3)
  record <- run$predictions$model$records[[1]]
  expect_identical(record$membership$train$effective, "planned")
  expect_null(record$batches$train)
  expect_true(is_exclusion_membership(planned_fold(run$design, 1)$train))
  altered <- deployment_task(f$data, f$data[4:5, ], c("x", "y"), training = 1:5)
  subsequent <- weight_uniform(run$design, describe(altered))
  score <- estimate_performance(run, "mae", weights = list(precomputed = w, new_target = subsequent))
  expect_equal(score$estimates$estimate, rep(7, 3))
  expect_equal(fits, 6L)
  expect_identical(score$models$model$provenance$solution_status["new_target"], c(new_target = "confirmed"))
})

test_that("mlr3 and native models share runner coverage without sharing fits", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3learners")
  loadNamespace("mlr3learners")
  f <- runner_fixture()
  learner <- mlr3::lrn("regr.lm")
  run <- run_validation(f$design, list(native = model_spec(stats::lm, formula = z ~ x),
    external = model_spec_mlr3(learner, "z", predictors = "x")), seed = 19,
    training_predictions = TRUE)
  a <- prediction_table(run$predictions$native)$tasks
  b <- prediction_table(run$predictions$external)$tasks
  expect_identical(a$task_id, b$task_id)
  expect_equal(unname(a$prediction), unname(b$prediction))
  expect_true(all(prediction_table(run$predictions$external, "train")$tasks$available))
  expect_null(learner$state)
})

test_that("packed terra jobs use process-local caches and replay on two workers", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  input <- data.frame(x = 1:24, y = 0, fid = 21:44, z = 2 * (1:24))
  points <- terra::vect(input, geom = c("x", "y"), crs = "EPSG:3857")
  d <- validation_design(points, partitions = list(
    list(train = 1:20, test = 21:23), list(train = 5:24, test = 1:3)))
  spec <- model_spec(function(data) {
    stopifnot(inherits(data, "SpatVector"), "fid" %in% names(data))
    runif(1)
  }, pred_fun = function(object, newdata) {
    stopifnot(is.data.frame(newdata), "fid" %in% names(newdata))
    rep(object, nrow(newdata))
  }, response = "z", model_data = "native", pred_data = "attributes",
    prepare = function(data, tasks) {
      rows <- seq_len(nrow(tasks))[-7L]
      list(data = data[rows, ], rows = rows)
    }, fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))))
  plan <- validation_execution_plan(d, spec, seed = 3)
  ctx <- validation_local_context(plan)
  expect_true(inherits(plan$context$design$registry$native, "PackedSpatVector"))
  expect_s4_class(ctx$input_cache$native, "SpatVector")
  ids <- d$splits$split_id
  wanted <- lapply(ids, function(id) validation_job(plan, ctx, "model", id)$record)
  expect_identical(unclass(wanted[[1]]$membership$train$fit), 7L)
  expect_identical(wanted[[1]]$membership$train$effective, "supplied")
  prior <- future::plan("list")
  on.exit(future::plan(prior), add = TRUE)
  future::plan(future::multisession, workers = 2)
  path <- getNamespaceInfo(asNamespace("sperrorest"), "path")
  is_source <- file.exists(file.path(path, "R", "run_validation.R"))
  packed <- serialize(plan, NULL)
  worker <- function(id, input, path, source) {
    if (source) {
      pkgload::load_all(path, quiet = TRUE)
    } else {
      loadNamespace("sperrorest", lib.loc = dirname(path))
    }
    ns <- asNamespace("sperrorest")
    plan <- unserialize(input)
    ctx <- ns$validation_local_context(plan)
    list(pid = Sys.getpid(), path = getNamespaceInfo(ns, "path"),
         versions = ns$model_package_versions(c("sperrorest", "terra", "sf")),
         record = ns$validation_job(plan, ctx, "model", id)$record)
  }
  observed <- future.apply::future_lapply(ids, worker, input = packed, path = path, source = is_source,
    future.globals = FALSE, future.seed = TRUE)
  expect_length(unique(vapply(observed, function(x) x$pid, integer(1))), 2L)
  expect_true(all(vapply(observed, function(x) identical(normalizePath(x$path), normalizePath(path)), logical(1))))
  versions <- model_package_versions(c("sperrorest", "terra", "sf"))
  expect_true(all(vapply(observed, function(x) identical(x$versions, versions), logical(1))))
  expect_identical(lapply(observed, function(x) x$record), wanted)
})


test_that("binary event orientation and common eligible tasks are explicit", {
  d <- runner_fixture()$data
  d$z <- factor(rep(c("event", "control"), 3), c("event", "control"))
  design <- validation_design(d, c("x", "y"), partitions = list(list(
    list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2))))
  make <- function(filter = FALSE) {
    model_spec(function(data) TRUE, response = "z", pred_fun = function(object, newdata) {
      prediction_result(ifelse(newdata$x %% 2 == 1, .9, .2), metadata = list(kind = "probability",
        event_level = "event", class_levels = c("event", "control")))
    }, preprocess = if (filter) list(apply = function(data, state, role, tasks) {
      rows <- if (role == "test") 1L else seq_len(nrow(data))
      list(data = data[rows, , drop = FALSE], rows = rows)
    }))
  }
  run <- run_validation(design, list(all = make(), subset = make(TRUE)), seed = 43)
  score <- estimate_performance(run, "brier", missing = "available")
  expect_equal(score$estimates$estimate, c(.025, .01))
  expect_false(score$comparison$identical_eligible_tasks)
  expect_equal(score$comparison$common_tasks, 2)
  expect_true(any(run$predictions$subset$coverage$recorded & !run$predictions$subset$coverage$returned))
  common <- run$predictions$subset$coverage
  aligned <- estimate_performance(run, "brier", tasks = common$task_id[common$available])
  expect_equal(aligned$estimates$estimate, c(.01, .01))
  expect_true(aligned$comparison$identical_eligible_tasks)
})


test_that("native training views isolate edits and preserve bootstrap occurrences", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  d <- runner_fixture()$data
  points <- terra::vect(d, geom = c("x", "y"), crs = "EPSG:3857")
  design <- validation_design(points, partitions = list(list(
    list(train = c(2L, 1L, 2L), test = c(5L, 5L, 6L)),
    list(train = c(2L, 1L, 2L), test = 3:4))), assessment = "bootstrap")
  model <- model_spec(function(data) {
    stopifnot(identical(as.numeric(data$fid), c(22, 21, 22)))
    data$fid <- data$fid + 1000
    mean(data$z)
  }, pred_fun = function(object, newdata) {
    stopifnot(all(newdata$fid <= 26))
    rep(object, nrow(newdata))
  }, response = "z", model_data = "native")
  run <- run_validation(design, model, seed = 41, training_predictions = TRUE)
  collection <- run$predictions$model
  train <- prediction_table(collection, "train")$tasks
  expect_identical(train$obs_id, rep(c("2", "1", "2"), 2))
  expect_length(unique(train$task_id), 6L)
  expect_equal(train$prediction, rep(10 / 3, 6))
  test <- prediction_table(collection)$tasks
  expect_identical(head(test$obs_id, 3), c("5", "5", "6"))
  expect_equal(test$prediction, rep(10 / 3, 5))
  expect_equal(estimate_performance(run, "mae")$estimates$estimate, 46 / 5 - 10 / 3)
})
