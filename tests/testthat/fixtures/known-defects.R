# Opt-in desired-behavior tests for defects reproduced in M0. Run from root:
# pkgload::load_all(); testthat::test_file("tests/testthat/fixtures/known-defects.R")
# Move a case to the regular suite when its fix and interface are agreed.
library(testthat)
library(sperrorest)

audit_data <- function() {
  data.frame(y = 1:6, x = c(1:5, NA), fid = 101:106)
}

audit_fold <- function(pred_fun = NULL, err_fun = err_default) {
  split <- list(A = list(train = 1:3, test = 4:6))
  runfolds(j = 1L, i = 1L, data = audit_data(), current_sample = split,
           current_res = split, model_fun = stats::lm, formula = y ~ x,
           response = "y", pred_fun = pred_fun, err_fun = err_fun,
           importance = FALSE, progress = FALSE)
}

test_that("callbacks see the user's fid values", {
  seen <- list()
  predict_rows <- function(object, newdata) {
    seen[[length(seen) + 1L]] <<- newdata$fid
    stats::predict(object, newdata)
  }
  audit_fold(pred_fun = predict_rows)
  expect_identical(seen, list(101:103, 104:105))
})

test_that("scored membership is recoverable after predictor omission", {
  fold <- audit_fold()
  expect_equal(fold$current_res$test$count, 2)
  # If a future API keeps planned membership here, read effective IDs instead.
  expect_identical(fold$resampling$A$test, 4:5)
})

test_that("a test metric error preserves valid out-of-fold predictions", {
  metric <- function(obs, pred) {
    if (length(obs) == 2L) {
      stop("deliberately undefined test metric")
    }
    list(bias = mean(obs - pred))
  }
  fold <- audit_fold(err_fun = metric)
  expect_equal(unname(fold$pooled_pred_test), c(4, 5))
})

test_that("a failed fit leaves the successful fold intact without recycling", {
  splits <- list(A = list(train = 1:3, test = 4:6),
                 B = list(train = 4:6, test = 1:3))
  model <- function(formula, data) {
    if (1L %in% data$x) {
      stop("deliberate failure for A")
    }
    stats::lm(formula, data)
  }
  d <- data.frame(y = 1:6, x = 1:6)
  expect_warning(result <- sperrorest(y ~ x, d, model_fun = model,
    smp_fun = function(...) as.represampling(list(R = splits)),
    mode_rep = "sequential", progress = FALSE), NA)
  expect_equal(result$error_fold[[1]][[2]]$test$count, 3)
  expect_equal(result$error_rep$test_rmse, 0, tolerance = 1e-10)
})

test_that("index validation rejects missing, negative and fractional positions", {
  for (bad in c(NA_real_, -1, 1.5)) {
    expect_false(validate.resampling(list(A = list(train = bad, test = 2L))))
  }
})

test_that("three draws at the same disc center produce three tasks", {
  d <- data.frame(x = 0:4, y = 0)
  r <- partition_disc(d, radius = -1, ndisc = 3L, replace = TRUE,
                      prob = c(1, 0, 0, 0, 0))
  expect_identical(unname(vapply(r[[1]], function(f) f$test, integer(1))),
                   rep(1L, 3))
})

test_that("a singleton stratum always contributes its actual observation", {
  set.seed(2)
  d <- data.frame(id = 1:4, g = factor(c("a", "a", "a", "b")))
  sample <- resample_strat_uniform(d, list(strat = "g", nstrat = 1))
  expect_identical(sample$id[sample$g == "b"], 4L)
})

test_that("AUROC treats the second declared factor level as the event", {
  # Tied positive/negative pair earns half credit: 3.5 / 4.
  obs <- factor(c("well", "well", "case", "case"), levels = c("well", "case"))
  result <- err_default(obs, c(0.2, 0.5, 0.5, 0.9))
  expect_equal(result$auroc, 7 / 8)
})
