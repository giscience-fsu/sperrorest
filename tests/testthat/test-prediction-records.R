prediction_fixture <- function() {
  d <- data.frame(id = letters[1:4], x = 1:4, y = 0, fid = 90:93,
                  response = factor(c("well", "case", "case", "well"), c("well", "case")))
  plan <- list(one = list(a = list(train = c(1L, 1L), test = c(2L, 2L, 3L))),
               two = list(a = list(train = 1:2, test = 3:4),
                          b = list(train = 3:4, test = 1:2)))
  prediction_context(validation_design(d, c("x", "y"), id = "id",
                                       partitions = plan, assessment = "bootstrap"), "response")
}

test_that("structured predictions preserve values and declared metadata", {
  x <- factor(c("case", "well"), levels = c("well", "case"))
  aux <- data.frame(sd = c(.2, .5), group = ordered(c("L", "H"), c("H", "L")))
  x <- stats::setNames(x, c("left", "right"))
  result <- prediction_result(x, aux, list(auxiliary = list(sd = list(unit = "m"))))
  expect_s3_class(result, "sperrorestprediction")
  expect_identical(result$prediction, x)
  expect_identical(result$auxiliary, aux)
  expect_error(prediction_result(x, aux[1L, ]), "one row")
  expect_error(prediction_result(matrix(1:4, 2)), "explicit conversion")
  expect_error(normalize_prediction(list(prediction = 1:2), c("a", "b")), "primary prediction")
  expect_identical(normalize_prediction(c("well", "case"), c("b", "a"))$prediction, c("well", "case"))
  expect_identical(normalize_prediction(c(.1, .9), c("b", "a"))$prediction, c(.1, .9))
  expect_error(normalize_prediction(1:3, c("a", "b")), "length")
  expect_error(prediction_result(c(.4, 1.1), metadata = list(kind = "probability",
    class_levels = c("well", "case"), event_level = "case")), "Binary probabilities")
  expect_error(prediction_result(1:2, metadata = list(task_id = c("a", "a"))), "unique")
  expect_error(normalize_prediction(prediction_result(1:2, metadata = list(task_id = c("a", "c"))),
                                    c("a", "b")), "do not match")
  expect_identical(normalize_prediction(result, c("a", "b"))$prediction, x)
  expect_error(normalize_prediction(matrix(1:4, 2), c("a", "b")), "primary prediction")
})

test_that("keyed role records preserve repeats, statuses and model-input metadata", {
  context <- prediction_fixture()
  split <- context$design$splits$split_id[1L]
  spec <- model_spec(stats::lm, formula = response ~ fid)
  model <- model_input(spec, context, split, "train", c(2L, 1L))
  expect_identical(model$data$fid, c(90L, 90L))
  expect_false(any(c("task_id", "obs_id") %in% names(stats::model.frame(response ~ ., model$data))))
  expect_identical(model$tasks$obs_id, c("a", "a"))
  expect_true(all(grepl("/train/", model$tasks$task_id)))
  expected <- context$design$tasks$task_id[1:3]
  supplied <- expected[c(3L, 1L)]
  output <- prediction_result(c(NA_real_, .9), data.frame(sd = c(.1, .2)),
    list(task_id = rev(supplied), kind = "probability",
         event_level = "case", class_levels = c("well", "case")))
  record <- new_prediction_record(context, split,
    train = list(callback = c(2L, 1L), fit = 2L, supplied = 1L),
    test = list(callback = c(3L, 1L), supplied = c(3L, 1L), output = output),
    phases = list(fit = prediction_phase("success"),
      train_prediction = prediction_phase("failed", error = simpleError("training prediction failure")),
      train_metric = prediction_phase("failed", error = "training metric failure"),
      test_metric = prediction_phase("failed", error = "test metric failure")),
    execution = list(model = "fixture", version = 1L))
  test <- record$batches$test
  expect_identical(test$tasks$task_id, expected)
  expect_identical(test$tasks$obs_id, c("b", "b", "c"))
  expect_identical(test$tasks$status, c("missing_value", "not_supplied", "available"))
  expect_identical(test$tasks$returned, c(TRUE, FALSE, TRUE))
  expect_identical(test$output$prediction, c(NA_real_, NA_real_, .9))
  expect_equal(test$output$auxiliary$sd, c(.1, NA, .2))
  expect_null(record$membership$train$effective)
  expect_identical(record$membership$train$fit, 2L)
  expect_identical(record$batches$train$tasks$status, "failed")
  expect_identical(record$phases$train_prediction$error$message, "training prediction failure")
  metric_change <- record
  metric_change$phases$test_metric <- prediction_phase("success")
  expect_identical(prediction_record_id(metric_change), record$record_id)
  expect_error(new_prediction_record(context, split,
    train = list(callback = 1L, fit = 2L)), "preceding")
  expect_error(new_prediction_record(context, split,
    train = list(fit = 1L, effective = 2L)), "preceding")
  expect_error(new_prediction_record(context, split,
    test = list(supplied = c(1L, 1L))), "repeat")
  expect_error(new_prediction_record(context, split,
    test = list(supplied = c(3L, 1L), output = output),
    phases = list(test_prediction = prediction_phase("failed"))), "disagrees")
})

test_that("collections align mixed batches, preserve types and report absent splits", {
  context <- prediction_fixture()
  ids <- context$design$splits$split_id
  labels <- factor(c("case", NA, "well"), levels = c("well", "case"))
  a <- new_prediction_record(context, ids[1L], test = list(supplied = "planned",
    output = prediction_result(labels, data.frame(code = factor(letters[1:3])))))
  b <- new_prediction_record(context, ids[2L], test = list(supplied = "planned"),
    phases = list(test_prediction = prediction_phase("failed", warnings = list("prediction failed"))))
  collection <- new_prediction_collection(context, list(b, a))
  expect_identical(collection$identity, new_prediction_collection(context, list(a, b))$identity)
  expect_identical(collection$coverage$recorded, c(rep(TRUE, 5), FALSE, FALSE))
  expect_identical(collection$coverage$available, c(TRUE, FALSE, TRUE, rep(FALSE, 4)))
  extracted <- bind_prediction_batches(collection)
  expect_identical(extracted$tasks$prediction, labels[c(1:3, NA, NA)])
  expect_identical(extracted$auxiliary$code, factor(letters[1:3])[c(1:3, NA, NA)])
  expect_identical(extracted$tasks$status, c("available", "missing_value", "available", "failed", "failed"))
  expect_identical(unserialize(serialize(collection, NULL)), collection)
  expect_error(new_prediction_collection(context, list(a, a)), "Duplicate")
  modified <- a
  modified$batches$test$output$prediction[1] <- "well"
  expect_error(new_prediction_collection(context, list(modified)), "modified")
  wrong <- new_prediction_record(context, ids[2L], test = list(supplied = "planned", output = 1:2))
  expect_error(new_prediction_collection(context, list(a, wrong)), "primary")
  wrong_aux <- new_prediction_record(context, ids[2L], test = list(supplied = "planned",
    output = prediction_result(labels[1:2], data.frame(code = 1:2))))
  expect_error(new_prediction_collection(context, list(a, wrong_aux)), "auxiliary")
  new_aux <- new_prediction_record(context, ids[2L], test = list(supplied = "planned",
    output = prediction_result(labels[1:2], data.frame(variance = c(1, 2)))))
  expect_equal(prediction_table(new_prediction_collection(context, list(a, new_aux)))$auxiliary$variance,
               c(NA, NA, NA, 1, 2, NA, NA))
})

test_that("compact membership and native model data stay outside prediction records", {
  skip_if_not_installed("sf")
  d <- sf::st_as_sf(data.frame(x = 1:3, y = 0, fid = 11:13, response = 1:3),
                   coords = c("x", "y"), crs = 3857)
  registry <- observation_registry(d)
  design <- new_validation_design(registry, partitions = compact_loo_partitions(registry))
  context <- prediction_context(design, "response")
  split <- design$splits$split_id[1L]
  spec <- model_spec(stats::lm, formula = response ~ fid, model_data = "native")
  view <- model_input(spec, context, split, "train")
  expect_s3_class(view$data, "sf")
  expect_identical(view$data$fid, 12:13)
  expect_false("task_id" %in% names(view$data))
  record <- new_prediction_record(context, split, train = list(callback = "planned", fit = "planned"),
    test = list(supplied = "planned", output = 2.5))
  expect_true(is_exclusion_membership(planned_fold(context$design, 1L)$train))
  expect_identical(record$membership$train$fit, "planned")
  expect_null(record$batches$train)
  expect_identical(prediction_table(new_prediction_collection(context, list(record)))$tasks$prediction,
                   c(2.5, NA_real_, NA_real_))
})

test_that("legacy and structured output normalize to the same primary values", {
  raw <- c(2, 4)
  observed <- c(1, 7)
  keys <- c("a", "b")
  plain <- normalize_prediction(raw, keys)$prediction
  wrapped <- normalize_prediction(prediction_result(raw, data.frame(sd = c(1, 2))), keys)$prediction
  expect_identical(plain, wrapped)
  expect_identical(err_default(observed, wrapped), err_default(observed, raw))
  expect_equal(err_default(observed, wrapped)$rmse, sqrt(5))
})

test_that("serialized prediction records can be reconstructed on independent workers", {
  previous <- future::plan("list")
  on.exit(future::plan(previous), add = TRUE)
  future::plan(future::multisession, workers = 2L)
  context <- prediction_fixture()
  split <- context$design$splits$split_id[1L]
  expected <- new_prediction_collection(context, list(new_prediction_record(context, split,
    test = list(supplied = "planned", output = 1:3))))
  source <- getNamespaceInfo(asNamespace("sperrorest"), "path")
  if (!file.exists(file.path(source, "R", "prediction_records.R"))) {
    source <- NULL
  }
  run <- function(context, split, source, payload) {
    if (!is.null(source)) {
      pkgload::load_all(source, quiet = TRUE)
    }
    ns <- asNamespace("sperrorest")
    record <- ns$new_prediction_record(context, split,
      test = list(supplied = "planned", output = 1:3))
    list(pid = Sys.getpid(),
         identity = ns$new_prediction_collection(context, list(record))$identity,
         prediction = ns$prediction_table(unserialize(payload))$tasks$prediction)
  }
  payload <- serialize(expected, NULL)
  results <- future.apply::future_lapply(1:2, function(i) run(context, split, source, payload),
    future.globals = list(run = run, context = context, split = split, source = source,
                          payload = payload), future.seed = TRUE)
  expect_length(unique(vapply(results, `[[`, integer(1), "pid")), 2L)
  for (result in results) {
    expect_identical(result$identity, expected$identity)
    expect_identical(result$prediction, c(1:3, rep(NA_integer_, 4L)))
  }
})
