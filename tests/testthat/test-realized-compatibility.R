compatibility_fixture <- function(tie = FALSE) {
  d <- data.frame(x = c(0, 2, 4, 6, if (tie) 5 else 7, 9), y = 0, response = c(0, 0, 0, 0, 2, 4),
                  feature = c(0, 2, 4, 6, 7, 9), group = factor(rep(c("a", "b"), 3)))
  design <- validation_design(d, c("x", "y"), crs = 3857,
    partitions = list(list(list(train = 1:4, test = 5:6))), predictors = c("feature", "group"))
  target <- function(train = 1:4, mass = c(1, 1)) {
    deployment_task(d, d[5:6, ], c("x", "y"), crs = 3857,
                    training = train, mass = mass, predictors = c("feature", "group"))
  }
  list(d = d, design = design, target = target)
}

compatibility_attach <- function(x, fun, args = list(), version = NULL, name = "descriptor") {
  attach_task_descriptors(x, name, characterize_tasks(x, fun, args, version = version))
}

compatibility_spec <- function(prepare = NULL, evidence = TRUE, weights = NULL,
                               pred_fun = function(object, newdata) rep(object, nrow(newdata)),
                               fit = function(data, ...) 0, preprocess = NULL) {
  model_spec(fit, response = "response", prepare = prepare, preprocess = preprocess,
    fit_weights = weights, pred_fun = pred_fun,
    fit_evidence = if (evidence) function(model, data, tasks) list(effective = seq_len(nrow(tasks))))
}

test_that("a removed neighbour invalidates distance weights but leaves held-out weights usable", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  f <- compatibility_fixture()
  desc <- function(x) compatibility_attach(x, descriptor_neighbours)
  groups <- function(x) compatibility_attach(x, descriptor_predictors, list(columns = "group"))
  planned <- desc(f$design)
  before <- weight_calibration(planned, desc(f$target()), features = c(nn_1_m = "moment"))
  heldout <- weight_calibration(groups(f$design), groups(f$target(mass = c(1, 3))))
  fits <- 0L
  fit <- function(data, ...) {
    fits <<- fits + 1L
    0
  }
  keep <- compatibility_spec(fit = fit)
  cut <- compatibility_spec(prepare = function(data, tasks) list(data = data[1:3, ], rows = 1:3), fit = fit)
  internal <- compatibility_spec(fit = function(data, ...) {
    fit(data)
    mean(data$feature)
  }, pred_fun = function(object, newdata) (newdata$feature - object) * 0)
  run <- run_validation(f$design, list(keep = keep, internal = internal, cut = cut), seed = 41)
  initial_ids <- vapply(run$predictions, function(x) x$identity, character(1))
  expect_equal(planned$descriptors$descriptor$values$nn_1_m, c(1, 3))
  check <- check_task_compatibility(run, before, compatibility = "assumed")
  expect_identical(check$status, c("confirmed", "confirmed", "incompatible"))
  expect_true(all(check_task_compatibility(run, heldout)$admissible))
  expect_error(estimate_performance(run$predictions$cut, "mae", list(old = before),
                                   compatibility = "assumed"), "deviating")
  realized <- realized_task_design(run, "cut")
  expect_false(identical(realized$identity, run$design$identity))
  expect_identical(realized$provenance$recorded$realized_context$keys$original, f$design$tasks$task_id)
  expect_identical(realized$tasks$obs_id, f$design$tasks$obs_id)
  actual <- desc(realized)
  expect_equal(actual$descriptors$descriptor$values$nn_1_m, c(3, 5))
  counts <- characterize_tasks(realized, descriptor_training_size)$values
  expect_equal(counts$training_occurrences, c(3, 3))
  feature <- characterize_tasks(realized, descriptor_feature_distance,
    list(columns = "feature", scales = list(feature = 1)))
  expect_equal(unname(unlist(feature$values[-1L])), c(3, 5))
  refreshed <- weight_calibration(actual, desc(f$target(1:3, c(1, 3))), features = c(nn_1_m = "moment"))
  expect_identical(refreshed$status, "success")
  expect_equal(refreshed$weights$probability, c(.25, .75), tolerance = 1e-7)
  expect_error(estimate_performance(run$predictions$keep, "mae", list(actual = refreshed)), "differs")
  out <- estimate_performance(run, "mae",
    list(old = before, heldout = heldout, updated = list(cut = refreshed)))
  expect_equal(subset(out$estimates, model == "cut")$estimate, c(3, 3.5, 3.5), tolerance = 1e-7)
  expect_match(out$weight_conditions$cut$old, "deviating")
  expect_equal(subset(out$comparison, solution == "old")$compared_models, 2)
  shared_label <- estimate_performance(run, "mae",
    list(target = list(keep = before, cut = refreshed)))
  paired <- subset(shared_label$comparison, solution == "target")
  expect_true(paired$identical_eligible_tasks)
  expect_false(paired$identical_assessment_distribution)
  shrunk <- regularize_weights(refreshed, method = "shrink", lambda = .5)
  shrunk_score <- estimate_performance(run$predictions$cut, "mae", list(updated = shrunk))
  expect_equal(shrunk_score$estimates$estimate, c(3, 3.25), tolerance = 1e-7)
  expect_identical(vapply(run$predictions, function(x) x$identity, character(1)), initial_ids)
  expect_equal(fits, 3L)
})

test_that("reordering, unknown membership, zero weights and transformations differ", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  f <- compatibility_fixture(tie = TRUE)
  desc <- function(x) compatibility_attach(x, descriptor_neighbours)
  count <- function(x) compatibility_attach(x, descriptor_training_size)
  feature <- function(x) compatibility_attach(x, descriptor_feature_distance,
                                            list(columns = "feature", scales = list(feature = 1)))
  size_w <- weight_uniform(count(f$design), count(f$target()))
  space_w <- weight_uniform(feature(f$design), feature(f$target()))
  geo_w <- weight_uniform(desc(f$design), desc(f$target()))
  reorder <- compatibility_spec(prepare = function(data, tasks) {
    rows <- rev(seq_len(nrow(data)))
    list(data = data[rows, ], rows = rows)
  })
  zero <- function(data, tasks) c(0, rep(1, nrow(data) - 1))
  declared <- compatibility_spec(weights = zero)
  unknown_zero <- compatibility_spec(weights = zero, evidence = FALSE)
  unknown <- compatibility_spec(evidence = FALSE)
  transformed <- compatibility_spec(preprocess = list(effect = "algorithm_only",
    apply = function(data, state, role, tasks) {
      data$feature <- data$feature + 100
      list(data = data, rows = seq_len(nrow(data)))
    }))
  run <- run_validation(f$design, list(reordered = reorder, declared = declared,
    unknown_zero = unknown_zero, unknown = unknown, transformed = transformed), seed = 21)
  expect_identical(check_task_compatibility(run, geo_w)$status,
    c("incompatible", "confirmed", "unresolved", "assumed", "confirmed"))
  expect_true(check_task_compatibility(run, size_w, model = "reordered")$admissible)
  expect_true(check_task_compatibility(run, geo_w, model = "unknown", compatibility = "assumed")$admissible)
  expect_false(check_task_compatibility(run, geo_w, model = "unknown_zero", compatibility = "assumed")$admissible)
  expect_match(check_task_compatibility(run, geo_w, model = "unknown_zero")$reason, "Zero fitting weights")
  expect_error(realized_task_design(run, "unknown"), "unknown")
  expect_s3_class(realized_task_design(run, "unknown", compatibility = "assumed"), "sperrorestdesign")
  expect_error(realized_task_design(run, "unknown_zero", compatibility = "assumed"), "Zero fitting weights")
  expect_false(check_task_compatibility(run, space_w, model = "transformed", compatibility = "assumed")$admissible)
  expect_error(realized_task_design(run, "transformed"), "descriptor predictors")
  spatial <- realized_task_design(run, "transformed", predictors = character())
  expect_equal(characterize_tasks(spatial, descriptor_neighbours)$values$nn_1_m, c(1, 3))
  expect_error(characterize_tasks(spatial, descriptor_feature_distance, list(columns = "feature")),
               "column|predictor")
})

test_that("custom evidence and the full eligibility input control compatibility", {
  f <- compatibility_fixture()
  callback <- function(batch, reference_model) descriptor_predictors(batch, reference_model, "group")
  custom <- function(x, fun) compatibility_attach(x, fun, version = "fixture-v1")
  undeclared <- weight_uniform(custom(f$design, callback), custom(f$target(), callback))
  attr(callback, "sperrorest_dependencies") <- "prediction_predictors"
  declared <- weight_uniform(custom(f$design, callback), custom(f$target(), callback))
  cut <- compatibility_spec(prepare = function(data, tasks) list(data = data[1:3, ], rows = 1:3))
  run <- run_validation(f$design, cut, seed = 19)
  expect_identical(check_task_compatibility(run, undeclared)$status, "unresolved")
  expect_identical(check_task_compatibility(run, declared)$status, "confirmed")
  attach_both <- function(x) compatibility_attach(custom(x, callback), descriptor_training_size, name = "counts")
  both <- weight_calibration(attach_both(f$design), attach_both(f$target()),
    features = c(group = "category"), missing = "complete")
  expect_true("incompatible" %in% check_task_compatibility(run, both)$status)
  separate <- weight_uniform(custom(f$design, callback), custom(f$target(), callback))
  expect_true(check_task_compatibility(run, separate)$admissible)
})

test_that("unavailable predictions stay in the reconstructed assessment population", {
  f <- compatibility_fixture()
  model <- compatibility_spec(pred_fun = function(object, newdata) c(0, NA_real_))
  run <- run_validation(f$design, model, seed = 1)
  actual <- realized_task_design(run)
  size <- function(x) compatibility_attach(x, descriptor_training_size)
  w <- weight_uniform(size(actual), size(f$target()))
  strict <- estimate_performance(run, "mae", list(realized = w))
  available <- estimate_performance(run, "mae", list(realized = w), missing = "available")
  expect_equal(strict$estimates$expected_mass, c(2, 2))
  expect_equal(strict$estimates$unavailable_value_mass, c(1, 1))
  expect_true(all(is.na(strict$estimates$estimate)))
  expect_equal(available$estimates$estimate, c(2, 2))
  expect_equal(w$weights$base_mass, c(1, 1))
  pair <- unserialize(serialize(list(run = run, weights = w), NULL))
  expect_identical(check_task_compatibility(pair$run, pair$weights), check_task_compatibility(run, w))
})

test_that("reconstructed LOO exclusions remain compact and preserve correspondence", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- data.frame(x = 1:12, y = 0, response = 1:12)
  design <- buffered_loo_design(d, c("x", "y"), crs = 3857, buffer_m = 0)
  model <- compatibility_spec(prepare = function(data, tasks) {
    rows <- seq_len(nrow(data) - 1L)
    list(data = data[rows, ], rows = rows)
  })
  run <- run_validation(design, model, seed = 28)
  actual <- realized_task_design(run)
  expect_true(all(vapply(seq_len(12), function(i) {
    is_exclusion_membership(planned_fold(actual, i)$train)
  }, logical(1))))
  expect_identical(actual$tasks$obs_id, design$tasks$obs_id)
  expect_equal(characterize_tasks(actual, descriptor_training_size)$values$training_occurrences, rep(10, 12))
})


test_that("removing a repeated draw changes occurrence count without changing unique count", {
  d <- compatibility_fixture()$d
  design <- validation_design(d, c("x", "y"), assessment = "bootstrap",
    partitions = list(list(list(train = c(1L, 1L, 2L, 3L), test = c(5L, 5L, 6L)))))
  cut <- compatibility_spec(prepare = function(data, tasks) {
    list(data = data[2:4, ], rows = 2:4)
  })
  run <- run_validation(design, cut, seed = 12)
  actual <- realized_task_design(run)
  size <- characterize_tasks(actual, descriptor_training_size)$values
  expected <- actual$provenance$recorded$realized_context$keys
  expect_identical(expected$original, design$tasks$task_id)
  expect_identical(expected$obs_id, c("5", "5", "6"))
  expect_equal(size$training_occurrences, rep(3, 3))
  expect_equal(size$training_unique, rep(3, 3))
  expect_equal(characterize_tasks(design, descriptor_training_size)$values$training_occurrences, rep(4, 3))
})

test_that("realized weights preserve correspondence across multisession transport", {
  f <- compatibility_fixture()
  cut <- compatibility_spec(prepare = function(data, tasks) list(data = data[1:3, ], rows = 1:3))
  run <- run_validation(f$design, cut, seed = 14)
  actual <- realized_task_design(run)
  size <- function(x) compatibility_attach(x, descriptor_training_size)
  fit <- weight_uniform(size(actual), size(f$target(1:3)))
  previous <- future::plan("list")
  on.exit(future::plan(previous), add = TRUE)
  future::plan(future::multisession, workers = 2)
  path <- getNamespaceInfo(asNamespace("sperrorest"), "path")
  source <- file.exists(file.path(path, "R", "realized_task_design.R"))
  payload <- serialize(list(run = run, weights = fit), NULL)
  worker <- function(i, payload, path, source) {
    if (source) {
      pkgload::load_all(path, quiet = TRUE)
    } else {
      loadNamespace("sperrorest", lib.loc = dirname(path))
    }
    ns <- asNamespace("sperrorest")
    input <- unserialize(payload)
    list(pid = Sys.getpid(), path = getNamespaceInfo(ns, "path"),
         result = ns$estimate_performance(input$run, "mae", list(updated = input$weights))$estimates)
  }
  observed <- future.apply::future_lapply(1:2, worker, payload = payload, path = path, source = source,
                                         future.globals = FALSE, future.seed = TRUE)
  expected <- estimate_performance(run, "mae", list(updated = fit))$estimates
  expect_length(unique(vapply(observed, function(x) x$pid, integer(1))), 2L)
  for (x in observed) {
    expect_identical(normalizePath(x$path), normalizePath(path))
    expect_identical(x$result, expected)
  }
})


test_that("a known incompatible context remains in the weighting population when prediction fails", {
  d <- compatibility_fixture()$d
  design <- validation_design(d, c("x", "y"), partitions = list(list(
    list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2))))
  prepare <- function(data, tasks) {
    keep <- if (min(data$x) == 0) 1:3 else 1:4
    list(data = data[keep, ], rows = keep)
  }
  spec <- compatibility_spec(prepare, pred_fun = function(object, newdata) {
    if (min(newdata$x) > 2) stop("Unavailable prediction")
    rep(object, nrow(newdata))
  })
  run <- run_validation(design, spec, seed = 41)
  size <- function(x) compatibility_attach(x, descriptor_training_size)
  target <- deployment_task(d, d[1:2, ], c("x", "y"), training = 1:4)
  planned <- weight_uniform(size(design), size(target))
  expect_error(estimate_performance(run$predictions$model, "mae", list(planned = planned),
    missing = "available", compatibility = "assumed"), "deviating")
  realized <- realized_task_design(run)
  updated <- weight_uniform(size(realized), size(target))
  scores <- estimate_performance(run, "mae", list(updated = updated), missing = "available")
  expect_equal(scores$estimates$expected_mass, c(4, 4))
  expect_equal(scores$estimates$unreturned_mass, c(2, 2))
})
