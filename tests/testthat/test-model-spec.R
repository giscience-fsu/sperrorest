model_fixture <- function(data = data.frame(x = 1:6, y = 0, feature = 1:6,
                                            response = 2 * (1:6), fid = 91:96),
                          train = 1:4, test = 5:6, id = NULL, bootstrap = FALSE) {
  coords <- if (!inherits(data, c("sf", "SpatVector", "SpatialPointsDataFrame"))) c("x", "y")
  v <- validation_design(data, coords, id = id, assessment = if (bootstrap) "bootstrap" else "heldout",
                          partitions = list(list(list(train = train, test = test))))
  list(design = v, context = prediction_context(v, "response"), split = v$splits$split_id[1L])
}

model_fixture_run <- function(spec, fixture) {
  run_model_split(spec, fixture$context, fixture$split)
}

model_fixture_value <- function(run) run$record$batches$test$output$prediction

test_that("model specifications verify reusable configuration without hashing functions", {
  a <- model_spec(stats::lm, formula = response ~ feature, model_args = list(singular.ok = FALSE),
                  packages = "stats", provenance = list(version = "fixture-v1"))
  b <- model_spec(stats::lm, formula = response ~ feature, model_args = list(singular.ok = FALSE),
                  packages = "stats", provenance = list(version = "fixture-v1"), retain = "model")
  expect_s3_class(a, "sperrorest_model_spec")
  expect_identical(a$response, "response")
  expect_identical(a$provenance$spec_id, b$provenance$spec_id)
  expect_identical(a$provenance$adapter$version, 1L)
  expect_true(all(c("input/model_fun", "input/formula") %in% a$provenance$unverified))
  expect_named(a$provenance$declared_package_versions, "stats")
  expect_identical(model_spec(stats::lm, model_args = NULL, pred_fun = NULL,
                              pred_args = NULL)$provenance, model_spec(stats::lm)$provenance)
  expect_identical(unserialize(serialize(a, NULL))$provenance, a$provenance)
  changed <- model_spec(stats::lm, formula = response ~ feature, model_args = list(singular.ok = TRUE),
                       packages = "stats", provenance = list(version = "fixture-v1"))
  expect_false(identical(a$provenance$spec_id, changed$provenance$spec_id))
  ambient <- new.env()
  opaque <- model_spec(stats::lm, model_args = list(resource = ambient))
  expect_true("input/model_args/resource" %in% opaque$provenance$unverified)
  fm <- function(link) model_spec(stats::glm, model_args = list(family = stats::binomial(link)))
  expect_false(identical(fm("logit")$provenance$spec_id, fm("probit")$provenance$spec_id))
  changed <- a
  changed$model_args$singular.ok <- TRUE
  expect_error(verify_model_spec(changed), "intact")
  expect_error(model_spec("lm"), "functions")
  expect_error(model_spec(stats::lm, pred_fun = 1), "functions")
  expect_error(model_spec(stats::lm, model_args = list(data = NULL)), "reserved")
  expect_error(model_spec(stats::lm, model_args = list(subset = 1:2)), "reserved")
  expect_error(model_spec(stats::lm, pred_args = list(object = NULL)), "reserved")
  expect_error(model_spec(stats::lm, formula = ~ feature), "two-sided")
  expect_error(model_spec(stats::lm, preprocess = list(fit = identity)), "preprocess")
  expect_error(model_spec(stats::lm, model_args = list(weights = 1), fit_weights = identity),
               "either")
  expect_error(model_spec(stats::lm, prediction_metadata = list(task_id = "x")), "prediction callback")
  expect_error(model_spec(stats::lm, seed = .5), "integer")
  expect_error(model_spec(stats::lm, retain = "unknown"), "artifact")
  expect_error(model_spec(stats::lm, predictors = c("fid", "fid")), "unique")
  expect_error(model_spec(stats::lm, response = NA_character_), "response scale")
})

test_that("formula models preserve user predictors and keep raw assessment separate", {
  f <- model_fixture()
  spec <- model_spec(stats::lm, formula = response ~ ., predictors = "fid",
                    model_args = list(x = TRUE), retain = "model")
  result <- model_fixture_run(spec, f)
  expect_equal(unname(model_fixture_value(result)), c(10, 12))
  expect_identical(names(model_fixture_value(result)), c("5", "6"))
  expect_identical(colnames(result$artifacts$model$x), c("(Intercept)", "fid"))
  expect_identical(stats::model.frame(result$artifacts$model)$fid, 91:94)
  expect_identical(result$record$membership$train$fit, "planned")
  expect_null(result$record$membership$train$effective)
  expect_identical(result$record$membership$test$input, "unchanged")
  expect_identical(result$record$batches$test$output$metadata$response_scale, "original")
  collection <- new_prediction_collection(f$context, list(result$record))
  assessed <- estimate_performance(collection, "mae")
  expect_equal(assessed$estimates$estimate, 0, tolerance = 1e-12)

  spec$retain <- character()
  other <- model_fixture_run(spec, f)
  expect_length(other$artifacts, 0L)
  expect_identical(other$record$record_id, result$record$record_id)
  expect_false(identical(other$instance$id, result$instance$id))
  other_split <- model_fixture(train = 1:3, test = 4:6)
  reused <- model_fixture_run(spec, other_split)
  expect_identical(reused$record$execution$spec_id, other$record$execution$spec_id)
  expect_false(identical(reused$fitting$id, other$fitting$id))
  expect_false(identical(reused$record$record_id, other$record$record_id))
  expect_identical(result$record$realized$fit$id, result$fitting$id)
  expect_identical(result$record$realized$prediction$output_id, result$prediction$output_id)
  expect_identical(other$prediction$output_id, result$prediction$output_id)
  expect_false(identical(result$prediction$output_id, result$prediction$id))

  alt <- data.frame(x = 1:6, y = 0, feature = 1:6, response = exp(1:6), stored_log = 1:6)
  fixture <- model_fixture(alt)
  forward <- function(object, newdata) exp(stats::predict(object, newdata = newdata))
  logged <- model_spec(stats::lm, formula = log(response) ~ feature, response = "response",
                       pred_fun = forward)
  denied <- model_fixture_run(logged, fixture)
  expect_identical(denied$phases$normalize$status, "failed")
  expect_match(denied$phases$normalize$error$message, "assessment-response scale")
  logged <- model_spec(stats::lm, formula = log(response) ~ feature, response = "response",
                       pred_fun = forward, response_scale = "original")
  expect_equal(unname(model_fixture_value(model_fixture_run(logged, fixture))), exp(5:6))
  separate <- model_spec(stats::lm, formula = stored_log ~ ., response = "response",
    pred_fun = forward, response_scale = "original", retain = "model")
  alternative <- model_fixture_run(separate, fixture)
  expect_false("response" %in% names(stats::model.frame(alternative$artifacts$model)))
  expect_equal(unname(model_fixture_value(alternative)), exp(5:6))
})

test_that("native preparation and fitted preprocessing use only ordered training occurrences", {
  d <- data.frame(x = 1:5, y = 0, fid = 1:5, feature = c(10, 20, 30, 100, 200),
                  response = c(1, 3, 7, 101, 103))
  f <- model_fixture(d, train = c(1L, 1L, 2L, 3L), test = 4:5, bootstrap = TRUE)
  prepare <- function(data, tasks) {
    stopifnot(identical(data$response, c(1, 1, 3, 7)), identical(tasks$occurrence, 1:4))
    rows <- c(4L, 2L, 3L)
    list(data = data[rows, ], rows = rows, settings = list(filter = "fixture"))
  }
  preprocess <- list(
    fit = function(data, tasks) {
      stopifnot(identical(data$feature, c(30, 10, 20)))
      list(center = mean(data$feature))
    },
    apply = function(data, state, role, tasks) {
      if (role == "test") {
        stopifnot(!"response" %in% names(data))
      }
      data$z <- data$feature - state$center
      rows <- if (role == "test") rev(seq_len(nrow(data))) else seq_len(nrow(data))
      data$feature <- NULL
      list(data = data[rows, ], rows = rows, artifacts = list(features = "z"))
    }, effect = "algorithm_only")
  learner <- function(data, weights, offset) {
    stopifnot(identical(data$z, c(10, -10, 0)), identical(weights, c(3, 1, 2)))
    x <- data["z"]
    y <- data$response
    list(center = sum(weights * y) / sum(weights), xnames = names(x), offset = offset)
  }
  predict <- function(object, newdata, prediction_keys, multiplier) {
    order <- rev(seq_len(nrow(newdata)))
    prediction_result(multiplier * (object$center + object$offset + newdata$z)[order],
      data.frame(sigma = rep(2, nrow(newdata))), list(task_id = prediction_keys[order]))
  }
  fit <- function(model, data, tasks) list(effective = c(1L, 3L),
    settings = list(selected_offset = model$offset),
    internal_subsampling = list(method = "internal draws"),
    artifacts = list(tuning = list(candidates = c(1, 2)), diagnostics = data$z))
  spec <- model_spec(learner, model_args = list(offset = 2), pred_fun = predict,
    pred_args = list(multiplier = 3), response = "response", prepare = prepare,
    preprocess = preprocess, fit_weights = function(data, tasks) {
      rev(stats::setNames(as.numeric(data$fid), tasks$task_id))
    }, fit_evidence = fit, retain = c("preprocessing", "model", "tuning", "features", "diagnostics"),
    prediction_metadata = list(probabilistic = list(version = 1L, family = "gaussian",
      location = list(column = ".primary", parameter = "mean"),
      scale = list(column = "sigma", parameter = "sd"), unit = "m")),
    provenance = list(tuning = "declared training-only procedure"))
  result <- model_fixture_run(spec, f)
  expect_identical(result$record$phases$fit$status, "success")
  expect_identical(result$record$phases$test_prediction$status, "success")
  expect_identical(result$artifacts$preprocessing$center, 20)
  expect_identical(result$artifacts$model$xnames, "z")
  expect_identical(result$record$membership$train$callback, c(4L, 2L, 3L))
  expect_identical(result$record$membership$train$fit, c(4L, 2L, 3L))
  expect_identical(result$record$membership$train$effective, c(4L, 3L))
  expect_identical(result$record$membership$test$supplied, c(2L, 1L))
  expect_null(result$record$membership$test$input)
  expect_identical(result$record$realized$transformation$declarations$prediction_preprocess, "algorithm_only")
  expect_equal(model_fixture_value(result), 3 * (28 / 6 + 2 + c(80, 180)))
  expect_equal(result$record$batches$test$output$auxiliary$sigma, c(2, 2))
  expect_identical(result$fitting$settings$weights$source, "callback")
  expect_equal(result$fitting$settings$weights$total, 6)
  expect_equal(result$fitting$settings$realized$selected_offset, 2)
  expect_identical(result$fitting$settings$internal_subsampling$method, "internal draws")
  expect_equal(result$artifacts$tuning$candidates, c(1, 2))
  expect_named(result$artifacts$features, c("prepare", "preprocess_train", "evidence", "preprocess_test"))
  expect_identical(spec$declared$tuning, "declared training-only procedure")
  assessment <- estimate_performance(new_prediction_collection(f$context, list(result$record)),
                                     c("gaussian_crps", "rmse"))
  expect_true(all(is.finite(assessment$estimates$estimate)))
  expect_null(result$record$artifacts)
})

test_that("case weights remain separate from assessment masses and membership evidence", {
  f <- model_fixture()
  spec <- model_spec(function(data, weights) stats::weighted.mean(data$response, weights),
    model_args = list(weights = c(0, 0, 1, 3)),
    pred_fun = function(object, newdata) rep(object, nrow(newdata)),
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(data))))
  run <- model_fixture_run(spec, f)
  expect_equal(model_fixture_value(run), c(7.5, 7.5))
  expect_identical(run$fitting$settings$weights$source, "model_args")
  expect_identical(run$record$membership$train$effective, 1:4)
  data <- registry_native(f$design$registry)
  target <- deployment_task(data, data[1:2, ], coords = c("x", "y"), training = 1:4)
  attach <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  weights <- weight_uniform(attach(f$design), attach(target),
    base_mass = stats::setNames(c(1, 3), f$design$tasks$task_id))
  records <- new_prediction_collection(f$context, list(run$record))
  result <- estimate_performance(records, "mae", list(assessment = weights))
  expect_equal(result$estimates$estimate, c(3.5, 4))
  expect_identical(result$provenance$solution_status["assessment"], c(assessment = "confirmed"))

  apply <- function(data, state, role, tasks) {
    data$feature <- data$feature + 10
    list(data = data, rows = seq_len(nrow(data)))
  }
  for (effect in c("changed", "algorithm_only", "unknown")) {
    transformed <- model_spec(spec$model_fun, model_args = spec$model_args,
      pred_fun = spec$pred_fun, preprocess = list(apply = apply, effect = effect),
      fit_evidence = spec$fit_evidence)
    produced <- model_fixture_run(transformed, f)
    batch <- new_prediction_collection(f$context, list(produced$record))
    if (effect == "changed") {
      expect_identical(produced$record$membership$test$input, "transformed")
      expect_error(estimate_performance(batch, "mae", list(w = weights), compatibility = "assumed"),
                   "transformed")
    } else {
      expect_null(produced$record$membership$test$input)
      expect_error(estimate_performance(batch, "mae", list(w = weights)), "confirmed")
      assumed <- estimate_performance(batch, "mae", list(w = weights), compatibility = "assumed")
      expect_identical(assumed$provenance$solution_status["w"], c(w = "assumed"))
    }
  }
})

test_that("the native adapter preserves point classes and validates geometry", {
  skip_if_not_installed("sf")
  skip_if_not_installed("sp")
  skip_if_not_installed("terra")
  d <- data.frame(x = 1:6, y = 0, feature = 1:6, response = 2 * (1:6),
                  fid = 91:96, case_id = letters[1:6])
  points <- sf::st_as_sf(d, coords = c("x", "y"), crs = 3857)
  spatial <- sp::SpatialPointsDataFrame(d[c("x", "y")], d[c("feature", "response", "fid", "case_id")],
                                       proj4string = sp::CRS("EPSG:3857"))
  terra_points <- terra::vect(d, geom = c("x", "y"), crs = "EPSG:3857")
  for (source in list(points, spatial, terra_points)) {
    f <- model_fixture(source, id = "case_id", train = c(1L, 1L, 3L, 2L), bootstrap = TRUE)
    spec <- model_spec(function(data) {
      attrs <- model_attributes(data)
      stopifnot(identical(attrs$case_id, c("a", "a", "c", "b")))
      list(class = class(data)[1], fid = attrs$fid)
    }, model_data = "native", pred_data = "attributes", retain = "model",
    pred_fun = function(object, newdata) {
      stopifnot(identical(class(newdata), "data.frame"), !"response" %in% names(newdata),
                !any(c("obs_id", "task_id") %in% names(newdata)))
      newdata$fid
    })
    result <- model_fixture_run(spec, f)
    expect_identical(as.character(result$artifacts$model$class), as.character(class(source)[1]))
    expect_equal(result$artifacts$model$fid, c(91, 91, 93, 92))
    expect_equal(model_fixture_value(result), c(95, 96))

    reverse <- model_spec(function(data) {
      stopifnot(identical(class(data), "data.frame"))
      7
    }, model_data = "attributes", pred_data = "native", predictors = character(),
    pred_fun = function(object, newdata) {
      stopifnot(inherits(newdata, class(source)[1L]), !ncol(model_attributes(newdata)))
      as.double(model_geometry(newdata)$xy[, 1L]) + object
    })
    expect_equal(model_fixture_value(model_fixture_run(reverse, f)), c(12, 13))
  }
  f <- model_fixture(points)
  edited <- model_spec(function(data) 0, model_data = "native",
    preprocess = list(apply = function(data, state, role, tasks) {
      if (role == "test") {
        data <- sf::st_transform(data, 4326)
      }
      list(data = data, rows = seq_len(nrow(data)))
    }), pred_fun = function(object, newdata) rep(0, nrow(newdata)))
  invalid <- model_fixture_run(edited, f)
  expect_identical(invalid$phases$fit$status, "success")
  expect_identical(invalid$phases$preprocess_test$status, "failed")
  expect_match(invalid$phases$preprocess_test$error$message, "geometry, CRS")
  reordered <- model_spec(function(data) 0, model_data = "native",
    preprocess = list(apply = function(data, state, role, tasks) {
      rows <- seq_len(nrow(data))
      if (role == "test") {
        rows <- rev(rows)
      }
      list(data = data[rows, ], rows = rows)
    }), pred_fun = function(object, newdata) as.double(sf::st_coordinates(newdata)[, 1]))
  mapped <- model_fixture_run(reordered, f)
  expect_identical(mapped$record$membership$test$supplied, c(2L, 1L))
  expect_equal(model_fixture_value(mapped), c(5, 6))
})

test_that("event orientation and returned metadata are verified at prediction", {
  d <- data.frame(x = 1:6, y = 0, probability = c(.1, .2, .8, .9, .8, .1),
    response = factor(c("negative", "negative", "event", "event", "event", "negative"),
                      levels = c("event", "negative")))
  f <- model_fixture(d)
  built <- function(pred) model_spec(function(data) TRUE, pred_fun = pred,
    prediction_metadata = list(kind = "probability", event_level = "event",
                               class_levels = c("event", "negative")))
  spec <- built(function(object, newdata) newdata$probability)
  run <- model_fixture_run(spec, f)
  expect_equal(model_fixture_value(run), c(.8, .1))
  expect_identical(run$record$batches$test$output$metadata$event_level, "event")
  metrics <- estimate_performance(new_prediction_collection(f$context, list(run$record)),
                                  c("brier", "auroc"))$estimates
  expect_equal(metrics$estimate, c(.025, 1))
  disagree <- built(function(object, newdata) prediction_result(newdata$probability,
    metadata = list(kind = "probability", event_level = "negative",
                    class_levels = c("event", "negative"))))
  failed <- model_fixture_run(disagree, f)
  expect_identical(failed$phases$predict$status, "success")
  expect_match(failed$phases$normalize$error$message, "Conflicting.*event_level")
  expect_false(any(failed$record$batches$test$tasks$returned))

  extra <- built(function(object, newdata, prediction_keys) {
    prediction_result(rev(newdata$probability), data.frame(tag = factor(c("B", "A"))),
      list(task_id = rev(prediction_keys), auxiliary = list(tag = list(meaning = "fixture"))))
  })
  result <- model_fixture_run(extra, f)
  expect_equal(model_fixture_value(result), c(.8, .1))
  expect_identical(as.character(result$record$batches$test$output$auxiliary$tag), c("A", "B"))

  wrong_keys <- built(function(object, newdata, prediction_keys) {
    prediction_result(newdata$probability, metadata = list(task_id = c(prediction_keys[1], "unknown")))
  })
  expect_match(model_fixture_run(wrong_keys, f)$phases$normalize$error$message, "do not match")
  matrix <- built(function(object, newdata) cbind(newdata$probability, 1 - newdata$probability))
  expect_match(model_fixture_run(matrix, f)$phases$normalize$error$message, "primary prediction")

  d <- data.frame(x = 1:8, y = 0, feature = c(0, 0, 0, 1, 1, 1, 0, 1),
    response = factor(c("event", "event", "negative", "event", "negative", "negative", "event", "negative"),
                      levels = c("event", "negative")))
  f <- model_fixture(d, train = 1:6, test = 7:8)
  logistic <- model_spec(stats::glm, model_args = list(family = stats::binomial()),
    formula = response ~ feature,
    pred_fun = function(object, newdata, type) 1 - stats::predict(object, newdata = newdata, type = type),
    pred_args = list(type = "response"),
    prediction_metadata = list(kind = "probability", event_level = "event",
                               class_levels = c("event", "negative")))
  expect_equal(unname(model_fixture_value(model_fixture_run(logistic, f))), c(2 / 3, 1 / 3), tolerance = 1e-8)
})

test_that("adapter phases handle failures without fabricating data", {
  f <- model_fixture()
  predict <- function(object, newdata) {
    warning("fixture prediction warning")
    rep(object, nrow(newdata))
  }
  fit <- function(data) {
    warning("fixture fit warning")
    12
  }
  optional <- model_spec(fit, pred_fun = predict, fit_evidence = function(...) stop("optional error"))
  good <- model_fixture_run(optional, f)
  expect_equal(model_fixture_value(good), c(12, 12))
  expect_match(good$phases$fit$warnings[[1L]]$message, "fit warning")
  expect_match(good$phases$predict$warnings[[1L]]$message, "prediction warning")
  expect_match(good$phases$fit_evidence$error$message, "optional error")
  expect_null(good$record$membership$train$effective)
  wrong_effective <- model_spec(fit, pred_fun = predict,
    fit_evidence = function(...) list(effective = 99L))
  expect_equal(model_fixture_value(model_fixture_run(wrong_effective, f)), c(12, 12))
  badfit <- model_spec(function(data) stop("fit failed"), pred_fun = predict)
  stopped <- model_fixture_run(badfit, f)
  expect_match(stopped$record$phases$fit$error$message, "fit failed")
  expect_identical(stopped$record$membership$train$fit, "planned")
  expect_identical(stopped$phases$predict$status, "not_run")
  expect_false(any(stopped$record$batches$test$tasks$returned))
  badprep <- model_spec(fit, pred_fun = predict, prepare = function(data, tasks) list(data = data))
  stopped <- model_fixture_run(badprep, f)
  expect_match(stopped$phases$prepare$error$message, "explicit occurrence")
  expect_null(stopped$record$membership$train$fit)
  duplicate <- model_spec(fit, pred_fun = predict,
    prepare = function(data, tasks) list(data = data[c(1L, 1L), ], rows = c(1L, 1L)))
  expect_match(model_fixture_run(duplicate, f)$phases$prepare$error$message, "repeat a planned")
  badweights <- model_spec(fit, pred_fun = predict, fit_weights = function(...) c(-1, 0, 0, 0))
  expect_match(model_fixture_run(badweights, f)$phases$fit_weights$error$message, "nonnegative")
  badstate <- model_spec(fit, pred_fun = predict, preprocess = list(apply = identity,
    fit = function(...) stop("training-local failure")))
  expect_match(model_fixture_run(badstate, f)$phases$preprocess_fit$error$message, "training-local failure")
  badpredict <- model_spec(fit, pred_fun = function(...) stop("prediction failure"), retain = "model")
  partial <- model_fixture_run(badpredict, f)
  expect_equal(partial$artifacts$model, 12)
  expect_match(partial$record$phases$test_prediction$error$message, "prediction failure")
  expect_identical(partial$phases$normalize$status, "not_run")
  expect_true(all(partial$record$batches$test$tasks$supplied))
  expect_false(any(partial$record$batches$test$tasks$returned))
})

test_that("installed and source-loaded multisession workers use the intended implementation", {
  prior <- future::plan("list")
  on.exit(future::plan(prior), add = TRUE)
  future::plan(future::multisession, workers = 2L)
  f <- model_fixture()
  spec <- model_spec(function(data) stats::runif(1),
    pred_fun = function(object, newdata) rep(object, nrow(newdata)), seed = 924L)
  reference <- model_fixture_run(spec, f)
  repeat_run <- model_fixture_run(spec, f)
  expect_identical(reference$record$record_id, repeat_run$record$record_id)
  expect_false(identical(reference$instance$id, repeat_run$instance$id))
  expect_identical(reference$fitting$settings$seed, 924L)
  expected_path <- normalizePath(getNamespaceInfo(asNamespace("sperrorest"), "path"), winslash = "/")
  source <- file.exists(file.path(expected_path, "R", "native_model_adapter.R"))
  payload <- serialize(list(spec = spec, context = f$context, split = f$split), NULL)
  work <- function(i) {
    if (source) {
      pkgload::load_all(expected_path, quiet = TRUE, export_all = FALSE, helpers = FALSE)
    } else {
      loadNamespace("sperrorest", lib.loc = dirname(expected_path))
    }
    package <- asNamespace("sperrorest")
    resolved <- normalizePath(getNamespaceInfo(package, "path"), winslash = "/")
    stopifnot(identical(resolved, expected_path),
              identical(package$native_model_adapter_id(), list(name = "native-r", version = 1L)))
    input <- unserialize(payload)
    result <- do.call(package$run_model_split, input)
    list(pid = Sys.getpid(), path = resolved, record = result$record,
         execution = result$instance$id)
  }
  runs <- future.apply::future_lapply(1:2, work, future.seed = TRUE,
    future.globals = list(source = source, expected_path = expected_path, payload = payload))
  expect_length(unique(vapply(runs, `[[`, integer(1), "pid")), 2L)
  expect_true(all(vapply(runs, `[[`, character(1), "path") == expected_path))
  for (run in runs) {
    expect_identical(run$record, reference$record)
    expect_false(identical(run$execution, reference$instance$id))
  }
})

