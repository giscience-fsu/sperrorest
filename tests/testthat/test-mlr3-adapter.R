mlr3_fixture <- function(d, train, test, bootstrap = FALSE, id = NULL) {
  coords <- if (!inherits(d, c("sf", "SpatVector", "SpatialPointsDataFrame"))) c("x", "y")
  v <- validation_design(d, coords, id = id, assessment = if (bootstrap) "bootstrap" else "heldout",
                          partitions = list(list(list(train = train, test = test))))
  list(design = v, context = prediction_context(v, "response"), split = v$splits$split_id[1L])
}

mlr3_run_fixture <- function(spec, fixture) {
  run_model_split(spec, fixture$context, fixture$split)
}

mlr3_fixture_records <- function(fixture, run) {
  new_prediction_collection(fixture$context, list(run$record))
}

mlr3_fixture_weight <- function(f, data, mass) {
  target <- deployment_task(data, data[1:2, ], coords = c("x", "y"), training = 1:3)
  attach <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  weight_uniform(attach(f$design), attach(target),
                 base_mass = rev(stats::setNames(mass, f$design$tasks$task_id)))
}

test_that("native specifications are usable without an optional learner package", {
  expect_s3_class(model_spec(stats::lm), "sperrorest_model_spec")
  if (!requireNamespace("mlr3", quietly = TRUE)) {
    expect_error(model_spec_mlr3("regr.featureless", "response"), "optional mlr3 adapter")
  }
})

test_that("learner specifications verify identity and isolate mutable configuration", {
  skip_if_not_installed("mlr3", "1.2.0")
  l <- mlr3::lrn("regr.rpart", minsplit = 2L)
  a <- model_spec_mlr3(l, "response", predictors = "fid", provenance = list(version = "fixture-v1"))
  expect_s3_class(a, "sperrorest_model_spec")
  expect_s3_class(a, "sperrorest_mlr3_spec")
  expect_identical(a$provenance$adapter, list(name = "mlr3", version = 1L))
  expect_true(any(grepl("R6 environments", a$provenance$unverified, fixed = TRUE)))
  expect_false(identical(a$learner, l))
  expect_identical(verify_model_spec(unserialize(serialize(a, NULL)))$provenance, a$provenance)
  b <- model_spec_mlr3("regr.rpart", "response", predictors = "fid")
  expect_false(identical(a$provenance$spec_id, b$provenance$spec_id))
  l$param_set$values$minsplit <- 4L
  expect_identical(a$learner$param_set$values$minsplit, 2L)
  expect_identical(verify_model_spec(a)$provenance$spec_id, a$provenance$spec_id)
  broken <- unserialize(serialize(a, NULL))
  broken$learner$param_set$values$minsplit <- 4L
  expect_error(verify_model_spec(broken), "intact")
  expect_error(model_spec_mlr3(l, NULL), "assessment response")
  expect_error(model_spec_mlr3(list(), "response"), "learner")
  expect_error(model_spec_mlr3(l, "response", predictors = c("x", "x")), "unique")
  expect_error(model_spec_mlr3(l, "response", fit_weights = list(1)), "weights")
  expect_error(model_spec_mlr3(l, "response", event_level = "yes"), "binary")
  expect_error(model_spec_mlr3(mlr3::lrn("classif.rpart", predict_type = "prob"), "response"),
               "explicit event_level")
  l$encapsulate("try", fallback = mlr3::lrn("regr.featureless"))
  expect_error(model_spec_mlr3(l, "response"), "Fallback")
  trained <- mlr3::lrn("regr.rpart")$train(mlr3::as_task_regr(data.frame(y = 1:5, x = 1:5), "y"))
  expect_error(model_spec_mlr3(trained, "response"), "unfitted")
})

test_that("native and mlr3 linear regressions share records and assessment estimators", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3learners")
  d <- data.frame(x = 1:7, y = 0, fid = 101:107,
                  response = c(3, 5, 7, 9, 11, 14, 18))
  f <- mlr3_fixture(d, 1:5, 6:7)
  native <- model_spec(stats::lm, formula = response ~ fid, predictors = "fid")
  l <- mlr3::lrn("regr.lm")
  spec <- model_spec_mlr3(l, "response", predictors = "fid", retain = c("model", "diagnostics"))
  direct <- stats::predict(stats::lm(response ~ fid, data = d[1:5, ]), d[6:7, , drop = FALSE])
  a <- mlr3_run_fixture(native, f)
  b <- mlr3_run_fixture(spec, f)
  expect_equal(unname(a$record$batches$test$output$prediction), c(13, 15))
  expect_equal(unname(b$record$batches$test$output$prediction), unname(direct))
  expect_identical(b$artifacts$diagnostics$feature_names, "fid")
  expect_named(b$artifacts, c("model", "diagnostics"))
  expect_null(l$state)
  expect_null(spec$learner$state)
  expect_null(b$record$membership$train$effective)
  expect_identical(b$record$membership$train$fit, "planned")
  expect_identical(b$record$membership$test$input, "unchanged")
  expect_identical(b$record$realized$fit$settings$realized$stored_training_rows, "supplied")

  w <- mlr3_fixture_weight(f, d, c(1, 3))
  assess <- function(x) estimate_performance(mlr3_fixture_records(f, x), "mae",
    list(target = w), compatibility = "assumed")
  expect_equal(assess(a)$estimates$estimate, c(2, 2.5))
  expect_equal(assess(b)$estimates$estimate, c(2, 2.5))
  expect_identical(assess(b)$provenance$solution_status["target"], c(target = "assumed"))
  expect_error(estimate_performance(mlr3_fixture_records(f, b), "mae", list(target = w)), "confirmed")
  expect_false(identical(a$record$record_id, b$record$record_id))
  copy <- spec
  copy$retain <- character()
  separate <- mlr3_run_fixture(copy, f)
  expect_length(separate$artifacts, 0)
  expect_identical(separate$record$record_id, b$record$record_id)
  expect_identical(separate$prediction$output_id, b$prediction$output_id)
  other <- mlr3_fixture(d, 1:4, 5:7)
  rerun <- mlr3_run_fixture(spec, other)
  expect_null(spec$learner$state)
  expect_null(l$state)
  expect_identical(rerun$record$execution$spec_id, b$record$execution$spec_id)
  expect_false(identical(rerun$fitting$id, b$fitting$id))
})

test_that("learner weights, occurrence keys and assessment masses remain separate", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("rpart")
  d <- data.frame(x = 1:6, y = 0, fid = c(0, 0, 1, 1, 0, 1),
                  response = c(0, 2, 4, 8, 2, 8))
  f <- mlr3_fixture(d, c(1L, 1L, 2:4), 5:6, bootstrap = TRUE)
  prepare <- function(data, tasks) {
    stopifnot(identical(data$response, c(0, 0, 2, 4, 8)))
    rows <- c(5L, 2L, 4L, 1L, 3L)
    list(data = data[rows, ], rows = rows)
  }
  fitting <- function(data, tasks) {
    rev(stats::setNames(c(3, 0, 1, 0, 1), tasks$task_id))
  }
  l <- mlr3::lrn("regr.rpart", minsplit = 2L, minbucket = 1L, maxdepth = 1L, cp = 0)
  spec <- model_spec_mlr3(l, "response", predictors = "fid", prepare = prepare,
    fit_weights = fitting, retain = c("model", "diagnostics"))
  result <- mlr3_run_fixture(spec, f)
  expect_equal(result$record$batches$test$output$prediction, c(2, 7))
  expect_identical(result$record$membership$train$callback, c(5L, 2L, 4L, 1L, 3L))
  expect_identical(result$record$membership$train$fit, c(5L, 2L, 4L, 1L, 3L))
  expect_null(result$record$membership$train$effective)
  rows <- result$artifacts$diagnostics$training_rows
  expect_identical(rows$backend_id, 1:5)
  expect_identical(rows$occurrence, c(5L, 2L, 4L, 1L, 3L))
  expect_identical(rows$obs_id, c("4", "1", "3", "1", "2"))
  expect_length(unique(rows$task_id), 5)
  expect_identical(result$artifacts$diagnostics$feature_names, "fid")
  expect_length(result$artifacts$diagnostics$col_roles$weights_learner, 1)
  expect_length(result$artifacts$diagnostics$col_roles$weights_measure, 0)
  expect_equal(result$artifacts$diagnostics$learner_weights$weight, c(3, 0, 1, 0, 1))
  expect_equal(result$fitting$settings$weights$total, 5)
  expect_equal(result$fitting$settings$backend$zero_weight_rows, 2)

  fixed <- model_spec_mlr3(l, "response", predictors = "fid",
                           fit_weights = c(0, 0, 1, 1, 3))
  plain <- mlr3_run_fixture(fixed, f)
  expect_equal(plain$record$batches$test$output$prediction, c(2, 7))
  records <- mlr3_fixture_records(f, plain)
  w <- mlr3_fixture_weight(f, d, c(1, 3))
  assessed <- estimate_performance(records, "mae", list(w = w), compatibility = "assumed")
  expect_equal(assessed$estimates$estimate, c(.5, .75))
  expect_equal(plain$fitting$settings$weights$total, 5)

  ignore <- mlr3::lrn("regr.rpart")
  ignore$use_weights <- "ignore"
  bad <- model_spec_mlr3(ignore, "response", predictors = "fid", fit_weights = 1:5)
  denied <- mlr3_run_fixture(bad, f)
  expect_match(denied$phases$fit_input$error$message, "cannot use")
  expect_identical(denied$phases$predict$status, "not_run")

  featureless <- model_spec_mlr3("regr.featureless", "response", predictors = "fid",
                                 fit_weights = c(0, 0, 1, 1, 3))
  expect_equal(mlr3_run_fixture(featureless, f)$record$batches$test$output$prediction, rep(6, 2))
})

test_that("weighted lm uses occurrence-aligned learner weights on compatible versions", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3learners")
  d <- data.frame(x = 1:6, y = 0, fid = c(0, 0, 1, 1, 0, 1),
                  response = c(0, 2, 4, 8, 2, 8))
  train <- c(1L, 1L, 2:4)
  f <- mlr3_fixture(d, train, 5:6, bootstrap = TRUE)
  rows <- c(5L, 2L, 4L, 1L, 3L)
  weights <- c(3, 0.25, 1, 0.75, 4)
  prepare <- function(data, tasks) list(data = data[rows, ], rows = rows)
  fitting <- function(data, tasks) rev(stats::setNames(weights, tasks$task_id))
  learner <- mlr3::lrn("regr.lm")
  spec <- model_spec_mlr3(learner, "response", predictors = "fid", prepare = prepare,
                          fit_weights = fitting, retain = "diagnostics")
  result <- mlr3_run_fixture(spec, f)
  if (utils::packageVersion("mlr3learners") < "0.11.0") {
    expect_match(result$phases$fit_input$error$message, "requires mlr3learners")
    expect_identical(result$phases$predict$status, "not_run")
  } else {
    selected <- d[train[rows], ]
    reference <- stats::lm(response ~ fid, data = selected, weights = weights)
    reference <- unname(stats::predict(reference, newdata = d[5:6, ]))
    unweighted <- model_spec_mlr3(learner, "response", predictors = "fid", prepare = prepare)
    unweighted <- mlr3_run_fixture(unweighted, f)$record$batches$test$output$prediction
    expect_equal(reference, c(1.6, 7))
    expect_equal(result$record$batches$test$output$prediction, reference)
    expect_equal(unweighted, c(2 / 3, 6))
    expect_identical(result$artifacts$diagnostics$training_rows$occurrence, rows)
    expect_equal(result$artifacts$diagnostics$learner_weights$weight, weights)
    expect_equal(result$fitting$settings$weights$total, sum(weights))
    expect_null(result$record$membership$train$effective)
    expect_null(learner$state)
  }
})

test_that("prediction row IDs are verified before using class or regression values", {
  keys <- c("a", "b", "c")
  input <- list(prediction = list(row_ids = c(3L, 1L, 2L), response = c(3, 1, NA_real_)),
                rows = data.frame(backend_id = 1:3, task_id = keys), predict_type = "response")
  result <- mlr3_normalize_prediction(list(), input, keys)
  expect_equal(result$prediction, c(1, NA_real_, 3))
  for (ids in list(c(1L, 1L, 2L), 1:2, c(1L, NA_integer_, 3L), c(1L, 3L, 9L))) {
    wrong <- input
    wrong$prediction$row_ids <- ids
    expect_error(mlr3_normalize_prediction(list(), wrong, keys), "row IDs")
  }
  wrong <- input
  wrong$class_levels <- c("no", "yes")
  wrong$predict_type <- "prob"
  wrong$prediction$prob <- matrix(.5, nrow = 3L, ncol = 2L, dimnames = list(NULL, c("foo", "bar")))
  expect_error(mlr3_normalize_prediction(list(event_level = "yes"), wrong, keys), "class labels")
})

test_that("binary learners orient probabilities by label and preserve class levels", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("rpart")
  d <- data.frame(x = 1:8, y = 0, feature = c(0, 0, 0, 1, 1, 1, 0, 1),
    response = factor(c("event", "event", "no", "event", "no", "no", "event", "no"),
                      levels = c("no", "event")))
  f <- mlr3_fixture(d, 1:6, 7:8)
  learner <- mlr3::lrn("classif.rpart", predict_type = "prob", minsplit = 2L,
                      minbucket = 1L, cp = 0, maxdepth = 1L)
  spec <- model_spec_mlr3(learner, "response", predictors = "feature", event_level = "event", retain = "model")
  run <- mlr3_run_fixture(spec, f)
  output <- run$record$batches$test$output
  expect_equal(output$prediction, c(2 / 3, 1 / 3))
  expect_identical(output$metadata$event_level, "event")
  expect_identical(output$metadata$class_levels, c("no", "event"))
  expect_equal(estimate_performance(mlr3_fixture_records(f, run), c("brier", "auroc"))$estimates$estimate,
               c(1 / 9, 1))
  x <- run$artifacts$model
  fitted <- mlr3_model_adapter()$fit(spec, f$context, f$split)
  view <- model_input(spec, f$context, f$split, "test")
  expect_false("response" %in% names(view$data))
  expect_true(all(is.na(mlr3_predict_backend(spec, view, fitted)$prediction$truth)))

  learner$predict_type <- "response"
  labels <- model_spec_mlr3(learner, "response", predictors = "feature")
  checked <- mlr3_run_fixture(labels, f)
  expect_identical(checked$record$batches$test$output$prediction,
                   factor(c("event", "no"), levels = c("no", "event")))
  expect_equal(estimate_performance(mlr3_fixture_records(f, checked), "misclassification",
    event = "event")$estimates$estimate, 0)
  expect_null(learner$state)
  expect_null(spec$learner$state)
  expect_identical(x$predict_type, "prob")
  weighted <- model_spec_mlr3(spec$learner, "response", predictors = "feature", event_level = "event",
                              fit_weights = c(1, 1, 6, 4, 1, 1))
  expect_equal(mlr3_run_fixture(weighted, f)$record$batches$test$output$prediction, c(1 / 4, 2 / 3))
})

test_that("ordinary regression SE stays unclassified and backend failures are captured", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3learners")
  d <- data.frame(x = 1:6, y = 0, feature = 1:6, response = c(1, 4, 2, 8, 9, 10))
  f <- mlr3_fixture(d, 1:4, 5:6)
  spec <- model_spec_mlr3(mlr3::lrn("regr.lm", predict_type = "se"), "response", predictors = "feature")
  run <- mlr3_run_fixture(spec, f)
  direct <- stats::predict(stats::lm(response ~ feature, data = d[1:4, ]), d[5:6, ], se.fit = TRUE)
  expect_equal(run$record$batches$test$output$prediction, unname(direct$fit))
  expect_equal(run$record$batches$test$output$auxiliary$se, unname(direct$se.fit), tolerance = 1e-8)
  expect_null(run$record$batches$test$output$metadata$probabilistic)
  expect_identical(estimate_performance(mlr3_fixture_records(f, run),
                                       "gaussian_crps")$estimates$status, "missing_mass")
  expect_error(model_spec_mlr3(spec$learner, "response",
    prediction_metadata = list(probabilistic = list(version = 1L, family = "gaussian"))),
    "provenance.*uncertainty")

  bad <- d
  bad$feature <- as.Date("2000-01-01") + (1:6)
  badfit <- mlr3_run_fixture(model_spec_mlr3("regr.rpart", "response", predictors = "feature"),
                              mlr3_fixture(bad, 1:4, 5:6))
  expect_identical(badfit$record$phases$fit$status, "failed")
  expect_false(any(badfit$record$batches$test$tasks$returned))

  other <- d
  other$feature <- factor(c("a", "a", "b", "b", "a", "new"))
  badpred <- mlr3_run_fixture(model_spec_mlr3(mlr3::lrn("regr.lm"), "response", predictors = "feature"),
                               mlr3_fixture(other, 1:4, 5:6))
  expect_identical(badpred$record$phases$fit$status, "success")
  expect_identical(badpred$phases$predict$status, "failed")
  expect_false(any(badpred$record$batches$test$tasks$returned))
})

test_that("native spatial attributes retain geometry as separate occurrence metadata", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("sf")
  skip_if_not_installed("sp")
  skip_if_not_installed("terra")
  d <- data.frame(x = 1:6, y = 0, fid = 11:16, response = c(1, 3, 5, 7, 9, 11))
  points <- sf::st_as_sf(d, coords = c("x", "y"), crs = 3857)
  sp <- sp::SpatialPointsDataFrame(d[c("x", "y")], d[c("fid", "response")],
                                   proj4string = sp::CRS("EPSG:3857"))
  terra <- terra::vect(d, geom = c("x", "y"), crs = "EPSG:3857")
  for (data in list(points, sp, terra)) {
    f <- mlr3_fixture(data, 1:4, 5:6)
    spec <- model_spec_mlr3("regr.featureless", "response", retain = "diagnostics")
    run <- mlr3_run_fixture(spec, f)
    expect_equal(run$record$batches$test$output$prediction, c(4, 4))
    expect_identical(run$artifacts$diagnostics$feature_names, "fid")
    expect_equal(run$artifacts$diagnostics$training_rows$x, 1:4)
    expect_true(nzchar(run$artifacts$diagnostics$crs))
  }
})

test_that("GraphLearner clones fit centering only on the current split", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3pipelines")
  skip_if_not_installed("mlr3learners")
  d <- data.frame(x = 1:7, y = 0, feature = c(1:5, 100, 200),
                  response = 2 * c(1:5, 100, 200) + 1)
  f <- mlr3_fixture(d, 1:5, 6:7)
  chain <- getExportedValue("mlr3pipelines", "%>>%")
  graph <- mlr3pipelines::GraphLearner$new(chain(mlr3pipelines::po("scale", center = TRUE, scale = FALSE),
                                                 mlr3::lrn("regr.lm")))
  spec <- model_spec_mlr3(graph, "response", predictors = "feature", retain = "preprocessing")
  first <- mlr3_run_fixture(spec, f)
  expect_equal(unname(first$artifacts$preprocessing$pipeops$scale$state$center), 3)
  expect_equal(first$record$batches$test$output$prediction, c(201, 401))
  expect_identical(first$record$realized$transformation$declarations$backend, "algorithm_only")
  expect_identical(first$record$membership$test$input, "unchanged")
  other <- mlr3_fixture(d, c(1:4, 6L), c(5L, 7L))
  second <- mlr3_run_fixture(spec, other)
  expect_equal(unname(second$artifacts$preprocessing$pipeops$scale$state$center), 22)
  expect_equal(unname(first$artifacts$preprocessing$pipeops$scale$state$center), 3)
  expect_null(graph$graph$pipeops$scale$state)
  expect_null(spec$learner$graph$pipeops$scale$state)
  expect_null(spec$learner$state)
  expect_false(identical(first$fitting$id, second$fitting$id))

  fallback <- mlr3::lrn("regr.rpart")
  fallback$encapsulate("try", fallback = mlr3::lrn("regr.featureless"))
  unsafe <- mlr3pipelines::GraphLearner$new(chain(mlr3pipelines::po("scale"), fallback))
  expect_error(model_spec_mlr3(unsafe, "response"), "Fallback")
})

test_that("AutoTuner uses grouped training occurrences and keeps selected settings", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3tuning")
  skip_if_not_installed("paradox")
  skip_if_not_installed("rpart")
  d <- data.frame(x = 1:10, y = 0, feature = c(1:8, 100, 200), response = c(1:8, 500, 700))
  f <- mlr3_fixture(d, c(1L, 1L, 2:8), 9:10, bootstrap = TRUE)
  tune <- function(resampling) mlr3tuning::auto_tuner(
    tuner = mlr3tuning::tnr("grid_search", resolution = 2),
    learner = mlr3::lrn("regr.rpart", minsplit = 2L, cp = 0, maxdepth = paradox::to_tune(1L, 2L)),
    resampling = resampling, measure = mlr3::msr("regr.mse"),
    terminator = mlr3tuning::trm("evals", n_evals = 2L), store_tuning_instance = TRUE)
  declared <- tune(mlr3::rsmp("cv", folds = 2L))
  spec <- model_spec_mlr3(declared, "response", predictors = "feature", seed = 914L,
                          retain = c("tuning", "model", "diagnostics"))
  first <- mlr3_run_fixture(spec, f)
  expect_identical(first$phases$fit$status, "success")
  objective <- first$artifacts$tuning$objective
  expect_identical(objective$task$row_ids, 1:9)
  expect_equal(objective$task$truth(), c(1, 1, 2:8))
  for (i in seq_len(objective$resampling$iters)) {
    ids <- objective$resampling$test_set(i)
    expect_identical(1L %in% ids, 2L %in% ids)
  }
  expect_true(first$fitting$settings$backend$grouped_inner_occurrences)
  expect_true(first$fitting$settings$internal_subsampling$inner_resampling)
  chosen <- first$fitting$settings$realized$selected_parameters
  expect_equal(chosen$maxdepth, 2)
  expect_s3_class(first$artifacts$model, "LearnerRegrRpart")
  expect_equal(first$artifacts$model$param_set$values$maxdepth, chosen$maxdepth)
  expect_null(first$artifacts$model$tuning_instance)
  expect_null(first$record$membership$train$effective)
  expect_false(declared$instance_args$resampling$is_instantiated)
  expect_null(declared$state)
  expect_null(spec$learner$state)
  stripped <- spec
  stripped$retain <- character()
  second <- mlr3_run_fixture(stripped, f)
  expect_length(second$artifacts, 0)
  expect_identical(second$fitting$settings$realized$selected_parameters, chosen)
  expect_equal(second$record$batches$test$output$prediction, first$record$batches$test$output$prediction)

  task <- mlr3::as_task_regr(d[1:8, c("feature", "response")], target = "response")
  instantiated <- mlr3::rsmp("cv", folds = 2L)
  instantiated$instantiate(task)
  expect_error(model_spec_mlr3(tune(instantiated), "response"), "uninstantiated")
})

test_that("mlr3 splits replay in two workers with the intended package namespace", {
  skip_if_not_installed("mlr3", "1.2.0")
  previous <- future::plan("list")
  on.exit(future::plan(previous), add = TRUE)
  future::plan(future::multisession, workers = 2L)
  d <- data.frame(x = 1:6, y = 0, fid = 91:96, response = c(1, 3, 5, 7, 9, 11))
  f <- mlr3_fixture(d, 1:4, 5:6)
  spec <- model_spec_mlr3("regr.featureless", "response", predictors = "fid", seed = 26L)
  expected <- mlr3_run_fixture(spec, f)$record
  source <- normalizePath(getNamespaceInfo(asNamespace("sperrorest"), "path"), winslash = "/")
  development <- file.exists(file.path(source, "R", "mlr3_model_adapter.R"))
  backend <- as.character(getNamespaceVersion("mlr3"))
  backend_path <- normalizePath(getNamespaceInfo(asNamespace("mlr3"), "path"), winslash = "/")
  payload <- serialize(list(spec = spec, context = f$context, split_id = f$split), NULL)
  operation <- function(i) {
    if (development) {
      pkgload::load_all(source, quiet = TRUE, export_all = FALSE, helpers = FALSE)
    } else {
      loadNamespace("sperrorest", lib.loc = dirname(source))
    }
    package <- asNamespace("sperrorest")
    stopifnot(identical(normalizePath(getNamespaceInfo(package, "path"), winslash = "/"), source))
    loadNamespace("mlr3", lib.loc = dirname(backend_path))
    stopifnot(identical(normalizePath(getNamespaceInfo(asNamespace("mlr3"), "path"), winslash = "/"),
                        backend_path))
    stopifnot(identical(as.character(getNamespaceVersion("mlr3")), backend),
              identical(package$mlr3_adapter_id(), list(name = "mlr3", version = 1L)))
    list(pid = Sys.getpid(), record = do.call(package$run_model_split, unserialize(payload))$record)
  }
  runs <- future.apply::future_lapply(1:2, operation, future.seed = TRUE,
    future.globals = list(development = development, source = source, backend = backend,
                          backend_path = backend_path, payload = payload))
  expect_length(unique(vapply(runs, `[[`, integer(1), "pid")), 2L)
  for (run in runs) {
    expect_identical(run$record, expected)
  }
})

