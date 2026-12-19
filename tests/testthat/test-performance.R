performance_fixture <- function(response, test = list(seq_along(response)), band = NULL,
                                partitions = NULL) {
  n <- length(response)
  d <- data.frame(x = seq_len(n + 2L), y = 0, response = c(response, response[1:2]),
                  band = if (is.null(band)) rep(c("a", "b"), length.out = n + 2L) else
                    c(band, "a", "b"))
  if (is.null(partitions)) {
    partitions <- list(first = lapply(test, function(i) list(train = n + 1:2, test = i)))
  }
  design <- validation_design(d, c("x", "y"), partitions = partitions, assessment = "bootstrap", predictors = "band")
  list(context = prediction_context(design, "response"), data = d)
}

performance_fixture_record <- function(fixture, i, output = NULL, fit = "planned",
                                       effective = "planned", input = "unchanged",
                                       supplied = "planned", failed = FALSE) {
  context <- fixture$context
  phases <- if (failed) list(test_prediction = prediction_phase("failed", error = "fixture error")) else list()
  new_prediction_record(context, context$design$splits$split_id[i],
    train = list(fit = fit, effective = effective),
    test = list(supplied = supplied, input = input, output = output), phases = phases)
}

performance_fixture_collection <- function(fixture, ...) {
  new_prediction_collection(fixture$context, list(...))
}

performance_fixture_weights <- function(fixture, mass, calibrated = FALSE, missing = "error", density = FALSE) {
  d <- fixture$data
  target <- deployment_task(d, tail(d, 2), coords = c("x", "y"), predictors = "band")
  validation <- fixture$context$design
  attach <- function(x) {
    attach_task_descriptors(x, "band", characterize_tasks(x, descriptor_predictors,
      list(columns = "band"), predictors = "band"))
  }
  keys <- validation$tasks$task_id
  supplied <- stats::setNames(mass, keys)
  if (calibrated) {
    return(weight_calibration(attach(validation), attach(target),
      base_mass = rev(supplied), missing = missing))
  }
  if (density) {
    return(weight_density_ratio(attach(validation), attach(target),
      base_mass = rev(supplied), missing = missing, estimation = "apparent"))
  }
  weight_uniform(attach(validation), attach(target), base_mass = rev(supplied), missing = missing)
}

test_that("weighted regression follows independently calculated moments and final masses", {
  fixture <- performance_fixture(c(0, 2, 4, 6))
  records <- performance_fixture_collection(fixture,
    performance_fixture_record(fixture, 1L, c(1, 0, 6, 6)))
  mass <- c(1, 3, 2, 4)
  uniform <- performance_fixture_weights(fixture, mass)
  calibration <- performance_fixture_weights(fixture, mass, calibrated = TRUE)
  metrics <- c("bias", "mae", "mse", "rmse", "r_squared", "pearson")
  result <- estimate_performance(records, metrics, weights = list(uniform = uniform, cal = calibration))
  expect_s3_class(result, "sperrorestperformance")
  expect_equal(subset(result$estimates, solution == "uniform")$estimate,
               c(-.1, 1.1, 2.1, sqrt(2.1), 1 - 2.1 / 4.36, 5.14 / sqrt(4.36 * 8.01)))
  expect_equal(subset(result$estimates, solution == "unweighted")$estimate[1:3], c(.25, 1.25, 2.25))
  expect_equal(subset(result$estimates, solution == "uniform")$kish_ess, rep(100 / 30, 6))
  expect_identical(result$masses$uniform$task_id, records$expected_tasks$task_id)
  expect_equal(result$masses$uniform$expected_mass, mass)
  expect_equal(subset(result$estimates, solution == "cal")$estimate[3], 33 / 14)
  expect_identical(result$provenance$solution_status["cal"], c(cal = "confirmed"))
  ratio <- performance_fixture_weights(fixture, mass, density = TRUE)
  shrunk <- regularize_weights(calibration, lambda = .5)
  reused <- estimate_performance(records, "mse", list(ratio = ratio, shrunk = shrunk))
  expect_equal(reused$estimates$estimate, c(2.25, 33 / 14, (2.1 + 33 / 14) / 2))
  expect_identical(reused$provenance$weights$ratio$id, ratio$provenance$result_id)

  # Simulate integrity-preserving transport in task-key order differing from
  # the design, and separately a self-consistent fingerprint on invalid mass.
  reordered <- uniform
  reordered$weights <- reordered$weights[4:1, ]
  reordered$provenance$result_id <- weight_result_id(reordered)
  keyed <- estimate_performance(records, "mse", list(reordered = reordered))
  expect_equal(keyed$estimates$estimate[2], 2.1)
  invalid <- uniform
  invalid$weights$mass[1] <- 100
  expect_error(estimate_performance(records, "rmse", list(bad = invalid)), "fingerprint")
  invalid$provenance$result_id <- weight_result_id(invalid)
  expect_error(estimate_performance(records, "rmse", list(bad = invalid)), "normalization")
  failed <- uniform
  failed$status <- "failed"
  expect_error(estimate_performance(records, "rmse", list(bad = failed)), "successful")

  other <- performance_fixture(c(0, 2, 4, 7))
  expect_error(estimate_performance(records, "mse", list(w = performance_fixture_weights(other, mass))),
               "same validation design")
  wrong <- uniform
  wrong$weights$task_id[1] <- "other"
  wrong$provenance$result_id <- weight_result_id(wrong)
  expect_error(estimate_performance(records, "mse", list(w = wrong)), "expected held-out")
  wrong <- uniform
  wrong$provenance$source$validation[[1]]$source$reference_ids[1] <- "other"
  wrong$provenance$result_id <- weight_result_id(wrong)
  expect_error(estimate_performance(records, "mse", list(w = wrong)), "descriptor provenance")
})

test_that("regression handles negative predictive R squared, degeneracy and extreme inputs", {
  fit <- function(y, p, metrics) {
    f <- performance_fixture(y)
    estimate_performance(performance_fixture_collection(f, performance_fixture_record(f, 1L, p)),
                         metrics)$estimates
  }
  expect_equal(fit(c(0, 2), c(5, 5), "r_squared")$estimate, -16)
  expect_identical(fit(c(3, 3), c(3, 6), c("r_squared", "pearson"))$status,
                   c("undefined", "undefined"))
  expect_identical(fit(c(1, 2), c(0, 0), "pearson")$status, "undefined")
  expect_equal(fit(c(0, 0), c(1e-250, 1e-250), "rmse")$estimate / 1e-250, 1)
  extreme <- fit(c(-1e308, 1e308), c(1e308, -1e308), c("bias", "rmse", "r_squared", "pearson"))
  expect_equal(extreme$estimate, c(0, Inf, -3, -1))
  expect_identical(extreme$status[2], "overflow")
})

test_that("binary scores are event oriented, weighted and explicit about degenerate classes", {
  y <- factor(c("yes", "yes", "no", "no"), levels = c("yes", "no"))
  p <- c(.9, .4, .4, .1)
  f <- performance_fixture(y)
  r <- performance_fixture_collection(f, performance_fixture_record(f, 1L, p))
  w <- performance_fixture_weights(f, c(1, 3, 2, 4))
  metrics <- c("brier", "log_loss", "auroc", "misclassification",
               "sensitivity", "specificity", "balanced_accuracy")
  expect_error(estimate_performance(r, metrics), "explicit event")
  scored <- estimate_performance(r, metrics, list(w = w), event = "yes", threshold = .4)
  pair <- outer(p[1:2], p[3:4], function(a, b) (a > b) + .5 * (a == b))
  auc <- sum(pair * outer(c(1, 3), c(2, 4))) / 24
  expect_equal(auc, .875)
  expect_equal(subset(scored$estimates, solution == "w")$denominator,
               c(10, 10, NA, 10, 4, 6, NA))
  expect_equal(subset(scored$estimates, solution == "w")$estimate,
               c(1.45 / 10, -(5 * log(.9) + 3 * log(.4) + 2 * log(.6)) / 10,
                 auc, .2, 1, 2 / 3, 5 / 6))

  reversed <- performance_fixture(factor(as.character(y), levels = c("no", "yes")))
  output <- prediction_result(p, metadata = list(kind = "probability",
    class_levels = c("no", "yes"), event_level = "yes"))
  records <- performance_fixture_collection(reversed, performance_fixture_record(reversed, 1L, output))
  expect_equal(estimate_performance(records, "auroc")$estimates$estimate,
               subset(scored$estimates, solution == "unweighted" & metric == "auroc")$estimate)
  expect_error(estimate_performance(records, "auroc", event = "no"), "conflicts")

  one <- estimate_performance(records, metrics, tasks = records$expected_tasks$task_id[1:2])
  expect_identical(one$estimates$status, c("ok", "ok", "undefined", "ok", "ok", "undefined", "undefined"))
  expect_equal(one$estimates$event_mass, rep(2, 7))

  endpoints <- performance_fixture_collection(f, performance_fixture_record(f, 1L, c(1, 0, 1, 0)))
  scored <- estimate_performance(endpoints, c("log_loss", "brier"), event = "yes")
  expect_equal(scored$estimates$estimate, c(Inf, .5))
  expect_identical(scored$estimates$status, c("infinite_loss", "ok"))
  correct <- estimate_performance(endpoints, "log_loss", event = "yes",
                                  tasks = endpoints$expected_tasks$task_id[c(1, 4)])
  expect_equal(correct$estimates$estimate, 0)
  labels <- performance_fixture_collection(f, performance_fixture_record(f, 1L,
    factor(c("yes", "no", "no", "no"), levels = c("no", "yes"))))
  expect_equal(estimate_performance(labels, "misclassification", event = "yes")$estimates$estimate, .25)
  expect_error(estimate_performance(labels, "auroc", event = "yes"), "require event probabilities")
})

test_that("loss of assessment mass is reported at each stage using separate keys", {
  f <- performance_fixture(c(0, 2, NA, 6, 7, 8, 9), list(c(1L, 1L, 2:5), 6L, 7L),
                           band = c("a", "b", "b", "a", NA, "b", "a"))
  a <- performance_fixture_record(f, 1L, c(1, NA, 3, Inf), supplied = c(1L, 2L, 4L, 5L))
  b <- performance_fixture_record(f, 2L, failed = TRUE)
  r <- performance_fixture_collection(f, b, a)
  w <- performance_fixture_weights(f, c(2, 3, 4, 5, 6, 7, 8, 9), missing = "complete")
  available <- estimate_performance(r, "mae", list(w = w), missing = "available")
  row <- subset(available$estimates, solution == "w")
  expect_identical(r$expected_tasks$obs_id[1:2], rep(r$expected_tasks$obs_id[1], 2))
  expect_identical(available$coverage$status, c("available", "missing_value",
    "not_supplied", "available", "available", "not_supplied", "failed", "unrecorded"))
  expect_equal(row$weight_excluded_base_mass, 7)
  expect_equal(unlist(row[c("unrecorded_mass", "not_supplied_mass", "unreturned_mass",
    "unavailable_value_mass", "metric_excluded_mass")], use.names = FALSE), c(9, 4, 8, 3, 11))
  expect_equal(row$expected_mass, 37)
  expect_equal(row$retained_fraction, 2 / 37)
  expect_equal(row$denominator, 2)
  expect_equal(row$estimate, 1)
  strict <- estimate_performance(r, "mae", list(w = w))
  expect_true(all(strict$estimates$status == "missing_mass"))
  expect_true(all(is.na(strict$estimates$estimate)))
  expect_identical(strict$provenance$collection_id, available$provenance$collection_id)
  expect_false(identical(strict$provenance$estimator_id, available$provenance$estimator_id))
  common <- estimate_performance(r, "mae", list(w = w), tasks = r$expected_tasks$task_id[1])
  expect_equal(common$estimates$estimate, c(1, 1))
  expect_equal(common$estimates$comparison_excluded_mass[2], 35)
  expect_error(estimate_performance(r, "mae", tasks = "other"), "Comparison tasks")
  empty <- performance_fixture_collection(f)
  expect_identical(estimate_performance(empty, "mae")$estimates$status, "missing_mass")
})

test_that("planned weight reuse distinguishes assumed and known changed contexts", {
  f <- performance_fixture(1:3)
  w <- list(w = performance_fixture_weights(f, c(0, 1, 2)))
  build <- function(...) performance_fixture_collection(f, performance_fixture_record(f, 1, 1:3, ...))
  unknown <- build(effective = NULL)
  expect_error(estimate_performance(unknown, "mse", w), "confirmed effective")
  assumed <- estimate_performance(unknown, "mse", w, compatibility = "assumed")
  expect_identical(assumed$provenance$solution_status["w"], c(w = "assumed"))
  expect_identical(assumed$reference_context$fit_context, "unknown_effective")
  expect_equal(assumed$estimates$eligible_tasks, c(3, 2))
  expect_equal(assumed$masses$w$expected_mass, c(0, 1, 2))
  expect_error(estimate_performance(build(fit = NULL, effective = NULL), "mse", w,
     compatibility = "assumed"), "unknown|unverified")
  expect_error(estimate_performance(build(fit = 2L, effective = 2L), "mse", w,
     compatibility = "assumed"), "deviating")
  expect_error(estimate_performance(build(effective = 1L), "mse", w,
     compatibility = "assumed"), "deviating")
  expect_error(estimate_performance(build(input = "transformed"), "mse", w,
     compatibility = "assumed"), "transformed")
  known_reordered <- build(fit = c(2L, 1L), effective = c(1L, 2L))
  expect_error(estimate_performance(known_reordered, "mse", w), "deviating")
  no_declaration <- estimate_performance(build(input = NULL), "mse", w, compatibility = "assumed")
  expect_identical(no_declaration$reference_context$prediction_input, "unknown")
  expect_equal(estimate_performance(build(input = "transformed"), "mse")$estimates$estimate, 0)
})

test_that("pooled, split and repetition estimands have independent denominators", {
  f <- performance_fixture(c(0, 0, 0, 0), partitions = list(
    r1 = list(a = list(train = 5:6, test = 1L), b = list(train = 5:6, test = 2:3)),
    r2 = list(c = list(train = 5:6, test = 4L))))
  records <- performance_fixture_collection(f, performance_fixture_record(f, 1L, 1),
    performance_fixture_record(f, 2L, c(2, 2)), performance_fixture_record(f, 3L, 4))
  aggregate <- function(level) estimate_performance(records, "rmse", aggregation = level)
  expect_equal(aggregate("pooled")$estimates$estimate, 2.5)
  split <- aggregate("split")$estimates
  expect_equal(split$estimate, c(1, 2, 4))
  expect_equal(split$denominator, c(1, 2, 1))
  expect_equal(aggregate("repetition")$estimates$estimate, c(sqrt(3), 4))
  equal <- aggregate("equal_split")
  expect_equal(equal$estimates$estimate, 7 / 3)
  expect_equal(equal$components$estimate, c(1, 2, 4))
  expect_equal(aggregate("mass_split")$estimates$estimate, 9 / 4)
  expect_equal(aggregate("equal_repetition")$estimates$estimate, (sqrt(3) + 4) / 2)
  expect_equal(aggregate("mass_repetition")$estimates$estimate, (3 * sqrt(3) + 4) / 4)

  single <- performance_fixture(c("yes", "no"), list(1L, 2L))
  splits <- performance_fixture_collection(single, performance_fixture_record(single, 1L, .8),
    performance_fixture_record(single, 2L, .2))
  expect_equal(estimate_performance(splits, "auroc", event = "yes")$estimates$estimate, 1)
  within <- estimate_performance(splits, "auroc", event = "yes", aggregation = "equal_split")
  expect_identical(within$components$status, rep("undefined", 2))
  expect_identical(within$estimates$status, "undefined_group")

  mixed <- performance_fixture(c("yes", "no", "yes", "no"), list(1:2, 3:4))
  ranked <- performance_fixture_collection(mixed, performance_fixture_record(mixed, 1L, c(.3, .2)),
    performance_fixture_record(mixed, 2L, c(.9, .8)))
  expect_equal(estimate_performance(ranked, "auroc", event = "yes")$estimates$estimate, .75)
  expect_equal(estimate_performance(ranked, "auroc", event = "yes",
    aggregation = "equal_split")$estimates$estimate, 1)
})

test_that("custom metrics receive typed auxiliary inputs and keep their conditions", {
  f <- performance_fixture(c(1, 2, 3))
  r <- performance_fixture_collection(f, performance_fixture_record(f, 1L,
    prediction_result(c(1, 2, 3), data.frame(aux = c(2, NA, 8)))))
  spec <- list(version = "aux-v1", args = list(scale = 2),
    eligible = function(data, args) is.finite(data$auxiliary$aux),
    evaluate = function(data, mass, args) {
      warning("documented fixture warning")
      list(estimate = sum(mass * data$auxiliary$aux) / sum(mass) * args$scale, status = "ok")
    })
  result <- estimate_performance(r, list(aux = spec, rmse = "rmse"), missing = "available")
  expect_equal(result$estimates$estimate, c(10, 0))
  expect_identical(result$metric_eligibility$aux, c(TRUE, FALSE, TRUE))
  expect_equal(result$estimates$denominator, c(2, 3))
  expect_identical(result$conditions[[1]]$warnings$all, "documented fixture warning")
  expect_identical(estimate_performance(r, list(aux = spec))$estimates$status, "missing_mass")
  expect_identical(unserialize(serialize(result, NULL)), result)
  modified <- r
  modified$records[[1]]$batches$test$output$prediction[1] <- 9
  expect_error(estimate_performance(modified, "rmse"), "modified")
  modified <- r
  modified$coverage$available[1] <- FALSE
  expect_error(estimate_performance(modified, "rmse"), "coverage is inconsistent")
  revised <- spec
  revised$version <- "aux-v2"
  newer <- estimate_performance(r, list(aux = revised, rmse = "rmse"), missing = "available")
  expect_false(identical(result$provenance$estimator_id, newer$provenance$estimator_id))
  expect_identical(result$provenance$collection_id, newer$provenance$collection_id)
  spec$evaluate <- function(...) stop("custom failure")
  expect_identical(estimate_performance(r, list(aux = spec), missing = "available")$estimates$message,
                   "custom failure")
  spec$evaluate <- function(...) list(estimate = NA_real_, status = "ok")
  expect_identical(estimate_performance(r, list(aux = spec), missing = "available")$estimates$status,
                   "metric_error")
  spec$eligible <- function(...) FALSE
  expect_match(estimate_performance(r, list(aux = spec))$estimates$message, "one nonmissing logical")
})

test_that("two multisession workers reproduce weighted performance and provenance", {
  previous <- future::plan("list")
  on.exit(future::plan(previous), add = TRUE)
  future::plan(future::multisession, workers = 2L)
  f <- performance_fixture(c(1, 2))
  r <- performance_fixture_collection(f, performance_fixture_record(f, 1L, c(1, 4)))
  w <- list(w = performance_fixture_weights(f, c(1, 3)))
  reference <- estimate_performance(r, c("mae", "mse"), w)
  source <- getNamespaceInfo(asNamespace("sperrorest"), "path")
  if (!file.exists(file.path(source, "R", "estimate_performance.R"))) {
    source <- NULL
  }
  payload <- serialize(list(r, w), NULL)
  evaluate <- function(i) {
    if (!is.null(source)) {
      pkgload::load_all(source, quiet = TRUE)
    }
    input <- unserialize(payload)
    list(pid = Sys.getpid(), result = sperrorest::estimate_performance(input[[1]], c("mae", "mse"), input[[2]]))
  }
  runs <- future.apply::future_lapply(1:2, evaluate, future.seed = TRUE,
                                      future.globals = list(source = source, payload = payload))
  expect_length(unique(vapply(runs, `[[`, integer(1), "pid")), 2L)
  for (run in runs) {
    expect_identical(run$result, reference)
  }
  expect_equal(reference$estimates$estimate, c(1, 2, 1.5, 3))
})

