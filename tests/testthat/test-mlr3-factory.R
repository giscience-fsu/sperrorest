# Portable, namespace-qualified learner constructors. Keep closure environments
# independent of the test frame, including its running future workers.
factory_tree <- function(depth = 2L) {
  mlr3::lrn("regr.rpart", cp = 0, xval = 0L, minsplit = 2L, maxdepth = depth)
}

# Both search dimensions and the uninstantiated CV are recreated for every
# outer training population. Neither the filter nor the task crosses workers.
factory_tuner <- function(filtered = FALSE) {
  tree <- mlr3::lrn("regr.rpart", cp = 0, xval = 0L, minsplit = 2L,
                    maxdepth = paradox::to_tune(1L, 2L))
  if (filtered) {
    screen <- mlr3pipelines::po("filter", filter = mlr3filters::flt("correlation"),
                               filter.nfeat = paradox::to_tune(1L, 2L))
    tree <- mlr3pipelines::GraphLearner$new(mlr3pipelines::`%>>%`(screen, tree))
  }
  mlr3tuning::auto_tuner(
    tuner = mlr3tuning::tnr("grid_search", resolution = 2L), learner = tree,
    resampling = mlr3::rsmp("cv", folds = 2L), measure = mlr3::msr("regr.rmse"),
    terminator = mlr3tuning::trm("evals", n_evals = if (filtered) 4L else 2L),
    store_tuning_instance = TRUE)
}
environment(factory_tree) <- environment(factory_tuner) <- baseenv()

# Two independent spatial holdouts, each with a nonconstant response.
factory_data <- function() {
  data.frame(x = 1:32, y = 0, a = sin(1:32), b = cos(1:32), z = (1:32) %% 7 + sin(1:32))
}

test_that("factory declarations are lazy, fingerprinted and executable for final fitting", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("rpart")
  spec <- model_spec_mlr3(response = "z", predictors = c("x", "a"), packages = "rpart",
    learner_factory = factory_tree, factory_args = list(depth = 2L))
  expect_null(spec$learner)
  expect_true("input/learner_factory" %in% spec$provenance$unverified)
  expect_identical(verify_model_spec(validation_untransport(validation_transport(spec)))$provenance,
                   spec$provenance)
  changed <- spec
  changed$factory_args$depth <- 3L
  expect_error(verify_model_spec(changed), "intact")
  changed <- spec
  changed$learner_factory <- function(depth) mlr3::lrn("regr.featureless")
  expect_error(verify_model_spec(changed), "intact")
  expect_error(model_spec_mlr3("regr.rpart", "z", learner_factory = factory_tree), "either")
  expect_error(model_spec_mlr3(response = "z", learner_factory = factory_tree,
    factory_args = list(2L)), "named")
  expect_error(model_spec_mlr3(response = "z", learner_factory = 1), "function")
  expect_error(model_spec_mlr3(response = "z", learner_factory = factory_tree,
    packages = "missingFactoryBackend"), "missingFactoryBackend")

  d <- factory_data()
  fit <- fit_model(spec, d, seed = 41L)
  expect_equal(fit$provenance$fit$settings$backend$number_rows, nrow(d))
  grid <- data.frame(x = c(1L, 21L), a = c(.2, .5))
  expect_equal(predict(fit, grid)$prediction, fit$model$predict_newdata(grid)$response)
  expect_equal(predict(fit, transform(grid, z = -500))$prediction, predict(fit, grid)$prediction)
  expect_null(spec$learner)
  expect_length(fit$provenance$fit$settings$backend$factory_configuration$id, 1)
  expect_error(fit_model(model_spec_mlr3(response = "z", learner_factory = factory_tree),
                         d, seed = 41L), "rpart")
  bad <- model_spec_mlr3(response = "z", learner_factory = function() list())
  expect_error(fit_model(bad, d, seed = 11L), "learner")
})

test_that("a worker-created classifier keeps the declared event orientation", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("rpart")
  d <- factory_data()
  d$z <- factor(ifelse(d$z > 3, "high", "low"), levels = c("low", "high"))
  build <- function() mlr3::lrn("classif.rpart", predict_type = "prob", minsplit = 2L)
  design <- validation_design(d, c("x", "y"), partitions = list(list(list(train = 1:24, test = 25:32))))
  make <- function(label) {
    model_spec_mlr3(response = "z", learner_factory = build, event_level = label, packages = "rpart")
  }
  run <- run_validation(design, list(low = make("low"), high = make("high")), seed = 41L)
  low <- prediction_table(run$predictions$low)$tasks$prediction
  high <- prediction_table(run$predictions$high)$tasks$prediction
  expect_true(all(is.finite(low)) && length(low) == 8L)
  expect_equal(low + high, rep(1, 8))
})

test_that("fresh multisession workers tune only the outer training rows and return predictions", {
  for (p in c("mlr3", "mlr3tuning", "mlr3pipelines", "mlr3filters", "paradox", "rpart")) {
    skip_if_not_installed(p)
  }
  skip_if_not_installed("mlr3", "1.2.0")
  d <- factory_data()
  design <- validation_design(d, c("x", "y"), partitions = list(
    list(train = 1:16, test = 17:32), list(train = 17:32, test = 1:16)))
  packages <- c("mlr3tuning", "mlr3pipelines", "mlr3filters", "rpart", "bbotk", "paradox",
                "mlr3measures")
  spec <- model_spec_mlr3(response = "z", learner_factory = factory_tuner, packages = packages,
                          factory_args = list(filtered = TRUE), retain = c("model", "tuning"))
  all_features <- model_spec_mlr3(response = "z", learner_factory = factory_tuner, packages = packages)
  native <- model_spec(stats::lm, formula = stats::reformulate(c("x", "a", "b"), "z", env = baseenv()))
  models <- list(linear = native, tree = model_spec_mlr3("regr.rpart", "z"),
                 all = all_features, filtered = spec)
  previous <- future::plan(future::sequential)
  on.exit(future::plan(previous), add = TRUE)
  set.seed(127)
  state <- .Random.seed
  serial <- run_validation(design, models, seed = 41L)
  expect_identical(.Random.seed, state)
  expect_length(serial$scheduling$failures, 0)
  expect_length(serial$artifacts$filtered, 2L)
  expect_true(all(serial$predictions$filtered$coverage$available))
  expect_true(length(serial$manifest$models$filtered$configuration$unverified) > 0L)
  for (i in seq_along(serial$artifacts$filtered)) {
    item <- serial$artifacts$filtered[[i]]
    training <- if (i == 1L) 1:16 else 17:32
    expect_equal(item$tuning$objective$task$truth(), d$z[training])
    expect_equal(item$tuning$objective$task$row_ids, 1:16)
  }
  future::plan(list(future::tweak(future::multisession, workers = 2L), future::sequential))
  policy <- future::plan()
  state <- .Random.seed
  parallel_run <- run_validation(design, models, seed = 41L,
                                 execution = list(backend = "future", batch_size = 1L))
  expect_identical(.Random.seed, state)
  expect_identical(future::plan(), policy)
  expect_length(parallel_run$scheduling$failures, 0)
  expect_identical(parallel_run$id, serial$id)
  expect_length(unique(vapply(parallel_run$scheduling$batches, function(x) x$worker$pid, integer(1))), 2L)
  for (name in names(models)) {
    p <- parallel_run$predictions[[name]]
    expect_length(p$records, 2L)
    expect_true(all(p$coverage$available))
    expect_identical(prediction_table(p)$tasks, prediction_table(serial$predictions[[name]])$tasks)
    expect_true(all(is.finite(prediction_table(p)$tasks$prediction)))
    if (name %in% c("all", "filtered")) {
      # Check the realized inner choices as well as predictions.
      selected <- function(model) {
        lapply(model$records, function(r) r$realized$fit$settings$realized$selected_parameters)
      }
      expect_true(all(lengths(selected(p)) > 0L))
      expect_identical(selected(p), selected(serial$predictions[[name]]))
    }
    for (record in p$records) {
      expect_identical(record$phases$fit$status, "success")
      expect_identical(record$phases$test_prediction$status, "success")
    }
  }
  expect_identical(estimate_performance(serial, c("rmse", "mae"))$estimates,
                   estimate_performance(parallel_run, c("rmse", "mae"))$estimates)
  # A nonportable fitted graph or tuning archive is reported separately.
  expect_equal(length(parallel_run$artifacts$filtered) +
               length(parallel_run$scheduling$artifact_errors), 2L)
  expect_null(spec$learner)
})

test_that("factory controls participate in persistent replay and resumption", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("rpart")
  d <- factory_data()
  design <- validation_design(d, c("x", "y"), partitions = list(list(train = 1:24, test = 25:32)))
  spec <- model_spec_mlr3(response = "z", learner_factory = factory_tree,
    factory_args = list(depth = 2L), packages = "rpart")
  path <- tempfile()
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  execute <- function(model, resume) {
    run_validation(design, model, seed = 41L,
      execution = list(storage = list(path = path, resume = resume, implementation = "factory-1")))
  }
  original <- execute(spec, FALSE)
  expect_identical(read_validation_store(path)$predictions, original$predictions)
  expect_identical(execute(spec, TRUE)$id, original$id)
  other <- model_spec_mlr3(response = "z", learner_factory = factory_tree,
    factory_args = list(depth = 3L), packages = "rpart")
  expect_error(execute(other, TRUE), "model|manifest|configuration|design")
})

test_that("only the supported table reference can cross the validation transport", {
  skip_if_not_installed("data.table")
  tab <- data.table::data.table(value = 1:3)
  restored <- validation_untransport(validation_transport(tab))
  expect_identical(restored$value, 1:3)
  expect_null(attr(restored, ".internal.selfref", exact = TRUE))
  # A null-address pointer in a different attribute or a fake self-reference
  # must never qualify just because its address is null.
  attr(tab, ".internal.selfref") <- methods::new("externalptr")
  expect_error(validation_transport(tab), "live external reference")
  plain <- stats::reformulate("x", response = "z", env = baseenv())
  expect_identical(validation_untransport(validation_transport(plain)), plain)
})

test_that("a raster captured by a model remains a named plan preparation failure", {
  skip_if_not_installed("terra")
  skip_if_not_installed("mlr3", "1.2.0")
  # A formula can retain a large object even without mentioning it. Give the
  # factory a similarly small enclosing frame with a genuinely live pointer.
  scope <- new.env(parent = baseenv())
  scope$grid <- terra::rast(nrows = 2L, ncols = 2L)
  unsafe <- stats::reformulate("a", response = "z", env = scope)
  expect_error(validation_transport(unsafe), "live external reference")
  build <- function() mlr3::lrn("regr.featureless")
  environment(build) <- scope
  bad <- model_spec_mlr3(response = "z", learner_factory = build)
  good <- model_spec(stats::lm, formula = stats::reformulate("a", "z", env = baseenv()))
  plan <- validation_design(factory_data(), c("x", "y"),
    partitions = list(list(list(train = 1:24, test = 25:32))))
  payload <- validation_execution_plan(plan, list(linear = good, captured = bad), seed = 41L)
  expect_error(validation_worker_payload(payload), "captured.*live external reference")
  expect_error(validation_transport(list(reference = methods::new("externalptr"))),
               "live external reference")
})

test_that("a portable factory discovers globals and reports construction errors at fit input", {
  skip_if_not_installed("mlr3", "1.2.0")
  # This is deliberately a global helper as in a top-level teaching script.
  symbol <- ".mlr3_factory_key"
  if (exists(symbol, globalenv(), inherits = FALSE)) {
    previous <- get(symbol, globalenv(), inherits = FALSE)
    on.exit(assign(symbol, previous, globalenv()), add = TRUE)
  } else {
    on.exit(rm(list = symbol, envir = globalenv()), add = TRUE)
  }
  assign(symbol, "regr.featureless", globalenv())
  build <- function() mlr3::lrn(.mlr3_factory_key)
  environment(build) <- globalenv()
  spec <- model_spec_mlr3(response = "z", learner_factory = build)
  expect_identical(validation_worker_globals(list(one = spec))$values$.mlr3_factory_key,
                   "regr.featureless")
  d <- factory_data()
  design <- validation_design(d, c("x", "y"), partitions = list(list(list(train = 1:24, test = 25:32))))
  bad <- model_spec_mlr3(response = "z", learner_factory = function() stop("factory failed"))
  failed <- run_validation(design, bad, seed = 41L)
  expect_length(failed$scheduling$failures, 0)
  record <- failed$predictions$model$records[[1]]
  expect_identical(record$phases$fit$status, "failed")
  expect_match(record$phases$fit$error$message, "factory failed")
  expect_false(any(failed$predictions$model$coverage$available))
})
