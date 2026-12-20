parallel_fixture <- function() {
  d <- data.frame(x = seq_len(8), y = 0, z = 2 * seq_len(8))
  parts <- lapply(1:4, function(i) {
    test <- c(2 * i - 1L, 2 * i)
    list(train = setdiff(seq_len(8), test), test = test)
  })
  validation_design(d, c("x", "y"), partitions = parts)
}

parallel_options <- function(size = 1L) list(backend = "future", batch_size = size)

# These stateless callbacks need base R and stats. Avoid capturing the test
# frame, which can contain a future plan with a live worker reference.
parallel_stochastic_spec <- function(retain = character()) {
  fit <- function(data) stats::runif(1)
  predict <- function(object, newdata) object + stats::rnorm(nrow(newdata))
  environment(fit) <- environment(predict) <- baseenv()
  model_spec(fit, response = "z", pred_fun = predict, retain = retain)
}

# Include the recorded job keys, stages and conditions in CI failure output.
expect_no_parallel_failures <- function(run) {
  failures <- run$scheduling$failures
  details <- if (length(failures)) paste(capture.output(dput(failures)), collapse = "\n")
  expect_true(length(failures) == 0L, info = details)
}

test_that("scheduling and retention do not change controlled scientific results", {
  d <- parallel_fixture()
  spec <- parallel_stochastic_spec()
  models <- list(a = spec, b = spec)
  expect_error(run_validation(d, spec, execution = parallel_options(0)), "positive integer")
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  options_before <- options(future.rng.onMisuse = "error")
  on.exit(options(options_before), add = TRUE)
  set.seed(147)
  state <- .Random.seed
  policy <- future::plan()
  serial <- run_validation(d, models, seed = 41L)
  a <- sperrorest(design = d, models = models, seed = 41L, execution = parallel_options())
  b <- run_validation(d, rev(models), seed = 41L, execution = parallel_options(3L))
  expect_identical(.Random.seed, state)
  expect_identical(future::plan(), policy)
  expect_identical(a$scheduling$backend, "future")
  expect_no_parallel_failures(a)
  expect_identical(a$id, serial$id)
  expect_identical(b$id, serial$id)
  expect_true(any(vapply(a$scheduling$batches, function(x) isTRUE(x$worker$cache_reused), logical(1))))

  plan <- validation_execution_plan(d, models, seed = 41L)
  keys <- rev(validation_job_table(plan)$key[c(1L, 3L, 6L)])
  partial <- dispatch_validation(plan, validation_execution_options(parallel_options(2L)), keys)
  expect_equal(sum(partial$predictions$a$coverage$recorded), 4L)
  expect_equal(sum(partial$predictions$b$coverage$recorded), 2L)
  for (model in names(models)) {
    records <- partial$predictions[[model]]$records
    expect_identical(records, serial$predictions[[model]]$records[names(records)])
  }
  split <- d$splits$split_id[1L]
  stream <- serial$manifest$rng$states[[split]]$a
  expected <- with_validation_rng(stats::runif(1), stream$fit) +
    with_validation_rng(stats::rnorm(2), stream$test)
  values <- function(run, model = "a") prediction_table(run$predictions[[model]])$tasks$prediction
  expect_identical(values(a)[1:2], expected)
  expect_equal(estimate_performance(a, "mae")$estimates$estimate[1], mean(abs(2 * (1:8) - values(a))))

  # R CMD check can impose a two-worker ceiling.
  if (!nzchar(Sys.getenv("_R_CHECK_LIMIT_CORES_"))) {
    future::plan(future::multisession, workers = 3L)
  }
  retained <- parallel_stochastic_spec(retain = "model")
  c <- run_validation(d, list(a = retained, b = spec), seed = 41L, execution = parallel_options(2L))
  extra <- run_validation(d, list(a = retained, b = spec), seed = 41L, training_predictions = TRUE,
    execution = parallel_options(2L))
  expect_identical(c$id, a$id)
  expect_identical(values(extra), values(a))
  expect_length(extra$artifacts$a, 4L)
  expect_equal(nrow(prediction_table(extra$predictions$a, "train")$tasks), 24L)
  coupled <- run_validation(d, models, seed = 41L, common_random_numbers = TRUE,
    execution = parallel_options(2L))
  expect_identical(values(coupled, "a"), values(coupled, "b"))

  pointer_fit <- function(data) methods::new("externalptr")
  pointer_pred <- function(object, newdata) rep(0, nrow(newdata))
  environment(pointer_fit) <- environment(pointer_pred) <- baseenv()
  opaque <- model_spec(pointer_fit, pred_fun = pointer_pred, response = "z", retain = "model")
  state <- .Random.seed
  rm(".Random.seed", envir = .GlobalEnv)
  pointer_run <- run_validation(d, opaque, seed = 41L, execution = parallel_options(2L))
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
  assign(".Random.seed", state, envir = .GlobalEnv)
  expect_length(pointer_run$artifacts$model, 0)
  expect_length(pointer_run$scheduling$artifact_errors, 4)
  expect_true(all(pointer_run$predictions$model$coverage$available))

  if (requireNamespace("mlr3", quietly = TRUE) && utils::packageVersion("mlr3") >= "1.2.0") {
    learner <- model_spec_mlr3("regr.featureless", "z", predictors = "x")
    mlr_serial <- run_validation(d, learner, seed = 41L)
    mlr_worker <- run_validation(d, learner, seed = 41L, execution = parallel_options(2L))
    expect_no_parallel_failures(mlr_worker)
    expect_identical(mlr_worker$id, mlr_serial$id)
    expect_equal(values(mlr_worker, "model"), rep(c(11, 29 / 3, 25 / 3, 7), each = 2))
  }
})

test_that("the parent accepts a fast job while an independent job is still fitting", {
  d <- parallel_fixture()
  marker <- tempfile()
  on.exit(unlink(marker), add = TRUE)
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  fit <- function(data, marker) {
    if (!1L %in% data$x) {
      deadline <- Sys.time() + 40
      while (!file.exists(marker) && Sys.time() < deadline) {
        Sys.sleep(0.02)
      }
      if (!file.exists(marker)) stop("Parent had not accepted the independent job.")
    }
    mean(data$z)
  }
  environment(fit) <- baseenv()
  spec <- model_spec(fit, model_args = list(marker = marker), response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  plan <- validation_execution_plan(d, spec, seed = 17L)
  original <- accept_validation_job
  testthat::local_mocked_bindings(accept_validation_job = function(collector, job, expected = NULL) {
    status <- original(collector, job, expected)
    if (identical(expected, "2") && identical(status, "accepted")) {
      file.create(marker)
    }
    status
  })
  run <- dispatch_validation(plan, validation_execution_options(parallel_options()), c("1", "2"))
  expect_true(file.exists(marker))
  expect_equal(vapply(run$scheduling$batches, function(x) x$completion_order, numeric(1)), c(2, 1))
  expect_true(all(run$predictions$model$coverage$returned[1:4]))
})

test_that("replicated, contradictory and invalid worker records are distinct", {
  plan <- validation_execution_plan(parallel_fixture(), model_spec(function(data) 1, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata))), seed = 17L)
  ctx <- validation_local_context(plan)
  collector <- new_validation_collector(plan)
  keys <- collector$table
  first <- validation_job(plan, ctx, "model", keys$split[1])
  other <- validation_job(plan, ctx, "model", keys$split[2])
  expect_identical(accept_validation_job(collector, first), "accepted")
  changed <- first
  changed$instance$id <- "another attempt"
  expect_identical(accept_validation_job(collector, changed), "duplicate")
  receive_validation_job(collector, "4", list(job = other))
  expect_identical(collector$failures[["4"]]$stage, "invalid_return")
  changed$record$realized$rng$test <- changed$record$realized$rng$fit
  changed$record$record_id <- prediction_record_id(changed$record)
  expect_error(accept_validation_job(collector, changed), "assigned RNG")
  changed <- first
  changed$record$execution$spec_id <- "wrong"
  changed$record$record_id <- prediction_record_id(changed$record)
  expect_error(accept_validation_job(collector, changed), "model, adapter or software")
  expect_identical(accept_validation_job(collector, other), "accepted")
  changed <- first
  changed$record$realized$fit$settings$backend$test_evidence <- 3
  changed$record$record_id <- prediction_record_id(changed$record)
  expect_identical(accept_validation_job(collector, changed), "contradictory")
  run <- finish_validation_run(collector, list())
  expect_identical(run$scheduling$duplicate_returns, 1L)
  expect_identical(run$scheduling$failures[["1"]]$stage, "contradictory_return")
  expect_identical(names(run$predictions$model$records), other$split)
  expect_true(is.na(estimate_performance(run, "mae")$estimates$estimate))
  expect_equal(estimate_performance(run, "mae", missing = "available")$estimates$estimate, 6)
})

test_that("failed future batches preserve split records and independent successes", {
  d <- parallel_fixture()
  fit <- function(data) {
    if (!1L %in% data$x) stop("fit failed independently")
    4
  }
  environment(fit) <- baseenv()
  spec <- model_spec(fit, response = "z", pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  original <- validation_submit_batch
  testthat::local_mocked_bindings(validation_submit_batch = function(batch, payload, ordinal) {
    if (ordinal == 2L) return(future::future(stop("result unavailable")))
    if (ordinal == 3L) stop("submission unavailable")
    original(batch, payload, ordinal)
  })
  set.seed(498L)
  state <- .Random.seed
  run <- run_validation(d, spec, seed = 17L, execution = parallel_options())
  expect_identical(.Random.seed, state)
  expect_identical(run$scheduling$failures[["2"]]$stage, "result_failure")
  expect_identical(run$scheduling$failures[["3"]]$stage, "submission_failure")
  expect_identical(run$predictions$model$records[[1]]$phases$fit$status, "failed")
  expect_identical(run$predictions$model$coverage$recorded, rep(c(TRUE, FALSE, FALSE, TRUE), each = 2))
  expect_equal(estimate_performance(run, "mae", missing = "available")$estimates$estimate, 11)
  testthat::local_mocked_bindings(validation_submit_batch = original)
  pred <- function(object, newdata) {
    if (3L %in% newdata$x) stop("prediction failed independently")
    rep(object, nrow(newdata))
  }
  environment(pred) <- baseenv()
  spec <- model_spec(fit, response = "z", pred_fun = pred)
  same_batch <- run_validation(d, spec, seed = 17L, execution = parallel_options(3L))
  expect_no_parallel_failures(same_batch)
  expect_identical(same_batch$predictions$model$records[[2]]$phases$test_prediction$status, "failed")
  expect_true(all(same_batch$predictions$model$coverage$returned[5:8]))
})

test_that("a worker verifies its transport context before using the local cache", {
  spec <- model_spec(function(data) 1, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  plan <- validation_execution_plan(parallel_fixture(), spec, seed = 17L)
  payload <- validation_worker_payload(plan)
  jobs <- validation_job_table(plan)[1:2, ]
  expect_false(validation_worker_entry(jobs, payload)$worker$cache_reused)
  expect_true(validation_worker_entry(jobs, payload)$worker$cache_reused)
  wrong <- payload
  wrong$source$version <- "0.0.0"
  expect_match(validation_worker_entry(jobs, wrong)$error$message, "namespace path or version")
  bundle <- unserialize(payload$bytes)
  bundle$plan$models$model$response <- "x"
  wrong <- payload
  wrong$bytes <- serialize(bundle, NULL)
  expect_match(validation_worker_entry(jobs, wrong)$error$message, "intact model_spec", fixed = TRUE)
  expect_error(validation_transport(list(pointer = methods::new("externalptr"))), "live external reference")
})

test_that("packed native points, bootstrap order and compact records survive parallel collection", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  d <- data.frame(x = seq_len(28), y = 0, fid = 100 + seq_len(28), z = seq_len(28),
                  feature = seq_len(28)^2)
  native <- terra::vect(d, geom = c("x", "y"), crs = "EPSG:3857")
  sets <- list(list(train = c(1:24, 4L, 4L), test = 25:26),
               list(train = c(1:24, 5L, 5L), test = 27:28))
  design <- validation_design(native, predictors = "feature", assessment = "bootstrap", partitions = sets)
  fit <- function(data) {
    stopifnot(inherits(data, "SpatVector"), all(data$fid == 100 + data$z))
    score <- mean(data$z)
    data$fid <- -1
    score
  }
  prepare <- function(data, tasks) {
    slots <- seq_len(nrow(tasks))[-2L]
    list(data = data[slots, ], rows = slots)
  }
  evidence <- function(model, data, tasks) list(effective = seq_len(nrow(tasks)))
  pred <- function(object, newdata) {
    stopifnot(!"z" %in% names(newdata), all(newdata$fid > 100))
    prediction_result(rep(object, nrow(newdata)),
      data.frame(lo = rep(object - 1, nrow(newdata)), hi = rep(object + 1, nrow(newdata))),
      list(probabilistic = list(version = 1L,
        intervals = data.frame(coverage = .8, lower = "lo", upper = "hi", type = "central"))))
  }
  # Keep the live SpatVector outside the callbacks' lexical environments.
  environment(fit) <- environment(prepare) <- environment(evidence) <- baseenv()
  environment(pred) <- asNamespace("sperrorest")
  specs <- list(whole = model_spec(fit, pred_fun = pred, response = "z", model_data = "native",
    fit_evidence = evidence), cut = model_spec(fit, pred_fun = pred, response = "z", model_data = "native",
    fit_evidence = evidence, prepare = prepare))
  serial <- run_validation(design, specs, seed = 31L)
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  run <- run_validation(design, specs, seed = 31L, execution = parallel_options())
  errors <- vapply(run$scheduling$failures, function(x) paste(x$stage, x$condition$message), "")
  expect_true(length(errors) == 0L, info = paste(unique(errors), collapse = ", "))
  expect_identical(run$id, serial$id)
  expect_identical(run$predictions$whole$records[[1]]$version, 1L)
  record <- run$predictions$cut$records[[1]]
  expect_identical(record$version, 2L)
  expect_identical(unclass(record$membership$train$fit), 2L)
  expect_equal(prediction_table(run$predictions$cut)$tasks$prediction,
    rep(vapply(sets, function(x) mean(d$z[x$train[-2L]]), numeric(1)), each = 2))
  realized <- realized_task_design(run, "cut")
  expect_identical(planned_fold(realized, 1L)$train, sets[[1]]$train[-2L])
  deploy <- deployment_task(native, native[25:28, ], training = sets[[1]]$train, predictors = "feature")
  attach_size <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  weights <- weight_uniform(attach_size(realized), attach_size(deploy))
  expect_identical(check_task_compatibility(run, weights)$status,
    rep(c("incompatible", "confirmed"), each = 2L))
  metrics <- list(mae = "mae", interval = list(metric = "interval_score", probability = .8))
  alternatives <- list(realized = list(cut = weights))
  assessed <- estimate_performance(run, metrics, alternatives)
  expect_identical(assessed$estimates,
    estimate_performance(unserialize(serialize(serial, NULL)), metrics, alternatives)$estimates)
  expect_true(all(assessed$estimates$model[assessed$estimates$solution == "realized"] == "cut"))
  attach_feature <- function(x) attach_task_descriptors(x, "feature",
    characterize_tasks(x, descriptor_predictors, list(columns = "feature")))
  planned <- weight_uniform(attach_feature(design), attach_feature(deploy))
  expect_true(all(check_task_compatibility(run, planned)$admissible))
  reference <- estimate_performance(run, "mae", list(planned = planned))$estimates
  expect_equal(reference$estimate[reference$solution == "planned"],
    c(mean(abs(d$z[25:28] - rep(vapply(sets, function(x) mean(d$z[x$train]), numeric(1)), each = 2))),
      mean(abs(d$z[25:28] - prediction_table(run$predictions$cut)$tasks$prediction))))

  sometimes <- function(data, tasks) {
    slots <- seq_len(nrow(tasks))
    if (sum(data$z == 4L) > 1L) {
      slots <- slots[-2L]
    }
    list(data = data[slots, ], rows = slots)
  }
  environment(sometimes) <- baseenv()
  mixed <- model_spec(fit, pred_fun = pred, response = "z", model_data = "native",
    fit_evidence = evidence, prepare = sometimes)
  one_collection <- run_validation(design, mixed, seed = 31L, execution = parallel_options())
  expect_identical(unname(vapply(one_collection$predictions$model$records, function(x) x$version,
    integer(1))), c(2L, 1L))
  expect_equal(prediction_table(one_collection$predictions$model)$tasks$prediction,
    rep(c(mean(d$z[sets[[1]]$train[-2L]]), mean(d$z[sets[[2]]$train])), each = 2))
})
