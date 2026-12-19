review_prediction_fixture <- function() {
  d <- data.frame(x = 1:6, y = 0, response = c(1, 2, 4, 8, 2, 7))
  plan <- list(list(list(train = 3:6, test = 1:2),
                    list(train = c(1L, 2L, 5L, 6L), test = 3:4)))
  prediction_context(validation_design(d, c("x", "y"), partitions = plan), "response")
}

review_rehash_collection <- function(collection, index, record) {
  record$record_id <- prediction_record_id(record)
  collection$records[[index]] <- record
  ids <- unname(vapply(collection$records, function(x) x$record_id, character(1)))
  collection$identity <- design_fingerprint("prediction-collection", prediction_payload(list(
    version = 1L, collection$source, collection$expected_coverage_id, ids)))
  collection
}

test_that("pooling checks the returned response scale independently of fitting scale", {
  ctx <- review_prediction_fixture()
  ids <- ctx$design$splits$split_id
  record <- function(i, prediction, metadata = NULL) {
    new_prediction_record(ctx, ids[i], test = list(supplied = "planned",
      output = prediction_result(prediction, metadata = metadata)))
  }
  a <- record(1, c(1, 2), list(response_scale = "original", fitting_response_scale = "identity"))
  b <- record(2, exp(log(c(4, 8))),
              list(response_scale = "original", fitting_response_scale = "log"))
  good <- new_prediction_collection(ctx, list(a, b))
  expect_equal(estimate_performance(good, "mae")$estimates$estimate, 0)
  older <- record(2, c(4, 8))
  expect_null(older$batches$test$output$metadata)
  expect_equal(estimate_performance(new_prediction_collection(ctx, list(a, older)), "mae")$estimates$estimate, 0)

  incompatible <- record(2, log(c(4, 8)), list(response_scale = "log"))
  expect_error(new_prediction_collection(ctx, list(a, incompatible)), "primary response scale")
  expect_error(estimate_performance(review_rehash_collection(good, 2, incompatible), "mae"),
               "primary response scale")
  expect_error(estimate_performance(new_prediction_collection(ctx, list(incompatible)), "mae"),
               "recorded response scale")

  metres <- list(primary_unit = "m", primary_support = list(type = "point"))
  other_unit <- list(primary_unit = "cm", primary_support = list(type = "point"))
  other_support <- list(primary_unit = "m", primary_support = list(type = "block"))
  a <- record(1, c(1, 2), metres)
  for (declaration in list(other_unit, other_support, NULL)) {
    expect_error(new_prediction_collection(ctx, list(a, record(2, c(4, 8), declaration))),
                 "units or declared support")
  }
  expect_equal(estimate_performance(new_prediction_collection(ctx, list(a,
    record(2, c(4, 8), metres))), "mae")$estimates$estimate, 0)
  expect_error(prediction_result(1, metadata = list(response_scale = 3)), "response_scale")
  expect_error(prediction_result(1, metadata = list(primary_unit = "")), "unit")
  expect_error(prediction_result(1, metadata = list(primary_support = "point")), "support")
})

test_that("a declared primary predictive location carries its units and support", {
  ctx <- review_prediction_fixture()
  ids <- ctx$design$splits$split_id
  output <- function(value, unit, support = list(type = "point"), primary_unit = NULL) {
    prediction_result(value, data.frame(sigma = c(1, 1)),
      list(primary_unit = primary_unit, probabilistic = list(version = 1L, family = "gaussian",
        location = list(column = ".primary", parameter = "mean"),
        scale = list(column = "sigma", parameter = "sd"), unit = unit, support = support)))
  }
  record <- function(i, prediction) {
    new_prediction_record(ctx, ids[i], test = list(supplied = "planned", output = prediction))
  }
  a <- record(1L, output(c(1, 2), "m"))
  b <- record(2L, prediction_result(c(4, 8), metadata = list(primary_unit = "m",
    primary_support = list(type = "point"))))
  expect_equal(estimate_performance(new_prediction_collection(ctx, list(a, b)), "mae")$estimates$estimate, 0)
  expect_error(new_prediction_collection(ctx, list(a, record(2L, output(c(4, 8), "cm")))),
               "units or declared support")
  expect_error(new_prediction_collection(ctx, list(a, record(2L, output(c(4, 8), "m",
    support = list(type = "block"))))), "units or declared support")
  expect_error(output(c(1, 2), "m", primary_unit = "cm"), "primary unit disagrees")
})

test_that("rehashed prediction records still require internally consistent evidence", {
  ctx <- review_prediction_fixture()
  split <- ctx$design$splits$split_id[1L]
  good <- new_prediction_record(ctx, split,
    train = list(fit = "planned", effective = 1:3, supplied = c(4L, 1L), output = c(7, 4)),
    test = list(supplied = 2L, output = prediction_result(NA_real_, data.frame(q = 2))))
  collection <- new_prediction_collection(ctx, list(good))
  expect_true(collection$coverage$returned[2L])
  expect_false(collection$coverage$available[2L])
  expect_equal(performance_predictions(collection)$auxiliary$q, c(NA_real_, 2, NA_real_, NA_real_))

  rejects <- function(record, problem) {
    forged <- review_rehash_collection(collection, 1L, record)
    expect_error(new_prediction_collection(ctx, forged$records), problem)
    expect_error(estimate_performance(forged, "mae"), problem)
  }
  bad <- good
  bad$batches$test$tasks$returned[2] <- FALSE
  rejects(bad, "status flags")
  bad <- good
  bad$batches$test$tasks$available[2] <- TRUE
  rejects(bad, "status flags")
  bad <- good
  bad$batches$test$output$prediction[1] <- 99
  rejects(bad, "outside supplied")
  bad <- good
  bad$batches$test$output$auxiliary$q[1] <- 99
  rejects(bad, "outside supplied")
  bad <- good
  bad$batches$test$output$auxiliary <- data.frame(q = 1)
  rejects(bad, "one row")
  bad <- good
  bad$batches$test$output$prediction <- 1
  rejects(bad, "length or row keys")
  bad <- good
  bad$batches$test$output$metadata <- list(kind = "probability")
  rejects(bad, "Binary probabilities")
  bad <- good
  bad$phases$test_prediction <- prediction_phase("failed")
  rejects(bad, "disagrees")
  bad <- good
  bad$phases$fit <- prediction_phase("failed")
  rejects(bad, "cannot supply predictions")
  bad <- good
  bad$phases$test_prediction$error <- list(message = "error on success", classes = character())
  rejects(bad, "phase condition")
  bad <- good
  bad$batches$train$tasks$task_id[1] <- good$batches$test$tasks$task_id[1]
  rejects(bad, "occurrence keys")
  bad <- good
  bad$membership$train$fit <- 4L
  rejects(bad, "preceding stage")
  bad <- good
  bad$batches$test$tasks$observed <- c(11, 12)
  forged <- review_rehash_collection(collection, 1L, bad)
  expect_error(new_prediction_collection(ctx, forged$records), "observed responses")
  bad <- good
  bad$batches$train$tasks$obs_id <- c("unrelated", "unrelated")
  expect_error(new_prediction_collection(ctx, review_rehash_collection(collection, 1L, bad)$records),
               "observation keys")
})
