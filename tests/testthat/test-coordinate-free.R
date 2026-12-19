test_that("coordinate-free repeated CV agrees with independent fitted models", {
  d <- data.frame(site = letters[seq_len(12)], x = 1:12, y = 1:12 %% 3,
                  outcome = (1:12)^1.2)
  design <- validation_design(d, id = "site", smp_fun = partition_cv,
    smp_args = list(nfold = 3, repetition = 2, seed1 = 19))
  expect_null(design$registry$xy)
  expect_null(design$registry$crs)
  expect_null(registry_dataset_payload(design$registry)$xy)
  expect_named(design$registry$attributes, c("x", "y", "outcome"))
  spatial <- validation_design(d, coords = c("x", "y"), id = "site",
    partitions = design$partitions)
  expect_false(identical(design$identity$dataset_id, spatial$identity$dataset_id))
  reordered <- split_data(design, data = d[nrow(d):1, ], id = "site")
  expect_identical(reordered$site, design$tasks$obs_id)

  spec <- model_spec(lm, formula = outcome ~ x + y)
  run <- run_validation(design, spec, seed = 41L)
  actual <- prediction_table(run)$tasks
  expected <- numeric(nrow(actual))
  for (split in unique(actual$split_id)) {
    training <- split_data(design, splits = split, roles = "train")
    testing <- actual$split_id == split
    expected[testing] <- stats::predict(lm(outcome ~ x + y, training),
      d[match(actual$obs_id[testing], d$site), ])
  }
  expect_equal(actual$prediction, expected)
  expect_equal(estimate_performance(run, "rmse")$estimates$estimate,
               sqrt(mean((actual$observed - expected)^2)))
  expect_identical(nrow(actual), 2L * nrow(d))
  realized <- realized_task_design(run, compatibility = "assumed")
  expect_identical(realized$identity$dataset_id, design$identity$dataset_id)
  expect_identical(split_data(realized)$obs_id, actual$obs_id)

  members <- lapply(design$splits$split_id, function(split) {
    ordered <- split_data(design, splits = split, roles = c("train", "test"))
    list(train = ordered$obs_id[ordered$role == "train"],
         test = ordered$obs_id[ordered$role == "test"])
  })
  names(members) <- design$splits$split_id
  imported <- import_predictions(design, actual[c("task_id", "obs_id", "prediction")],
                                 "outcome", members)
  expect_equal(estimate_performance(imported, "rmse")$estimates$estimate,
               sqrt(mean((actual$observed - expected)^2)))
})

test_that("ordinary LOO and bootstrap do not require or fabricate geometry", {
  d <- data.frame(x = rep(1, 8), y = rep(0, 8), value = 1:8)
  loo <- validation_design(d, smp_fun = partition_loo)
  expect_identical(split_data(loo)$obs_id, as.character(1:8))
  expect_equal(loo$splits$n_train, rep(7L, 8))
  expect_false(any(split_data(loo, roles = "train")$role != "train"))
  boot <- validation_design(d, smp_fun = represampling_bootstrap, assessment = "bootstrap",
                            smp_args = list(nboot = 20, repetition = 2, seed1 = 4))
  train <- split_data(boot, splits = 1L, roles = "train")
  expect_gt(anyDuplicated(train$obs_id), 0)
  expect_identical(train$occurrence, 1:20)
  expect_equal(nrow(split_data(boot)), 40L)
  grouped <- validation_design(d, smp_fun = partition_factor,
    smp_args = list(fac = rep(letters[1:4], each = 2)))
  expect_equal(grouped$splits$n_test, rep(2L, 4))
})

test_that("coordinate-free classification and task weights have independent references", {
  d <- data.frame(site = letters[1:8], value = 1:8,
    band = factor(rep(c("dry", "wet"), c(6, 2))),
    response = factor(rep(c("event", "control"), 4), c("event", "control")))
  partitions <- list(first = list(train = 5:8, test = 1:4),
                     second = list(train = 1:4, test = 5:8))
  design <- validation_design(d, id = "site", partitions = partitions,
                              predictors = c("band", "value"))
  spec <- model_spec(function(data) mean(data$response == "event"), response = "response",
    pred_fun = function(object, newdata) {
      prediction_result(rep(object, nrow(newdata)), metadata = list(kind = "probability",
        event_level = "event", class_levels = c("event", "control")))
    })
  run <- run_validation(design, spec, seed = 3L)
  expect_equal(estimate_performance(run, "brier")$estimates$estimate, .25)

  newdata <- data.frame(band = factor(rep(c("dry", "wet"), each = 4)), value = 8:15)
  target <- deployment_task(d, newdata, id = "site", predictors = c("band", "value"))
  descriptors <- function(object) {
    characterize_tasks(object, descriptor_predictors, list(columns = "band"))
  }
  v <- descriptors(design)
  p <- descriptors(target)
  expect_identical(v$values$band, d$band)
  expect_identical(p$values$band, newdata$band)
  nearest <- characterize_tasks(target, descriptor_feature_distance, list(columns = "value",
    scales = list(value = 2)))
  expect_equal(nearest$values$seuclidean_nn_1, (0:7) / 2)
  expect_equal(characterize_tasks(target, descriptor_training_size)$values[[2]],
               rep(8L, 8))
  shift <- diagnose_shift(attach_task_descriptors(design, "band", v),
                          attach_task_descriptors(target, "band", p))
  expected <- ifelse(d$band == "dry", 2/3, 2)
  weights <- weight_calibration(shift)
  expect_equal(weights$weights$multiplier, expected)
  expect_equal(weight_density_ratio(shift, estimation = "apparent")$weights$multiplier,
               expected, tolerance = 1e-6)
  expect_equal(sum(regularize_weights(weights, method = "shrinkage", lambda = .2,
                                     diagnostic = shift)$weights$probability), 1)
  assessed <- estimate_performance(run, "brier", weights = list(target = weights))
  expect_equal(assessed$estimates$estimate, rep(.25, nrow(assessed$estimates)))
})

test_that("a nonspatial tibble stays a native model input and geometry is checked", {
  skip_if_not_installed("tibble")
  d <- tibble::tibble(x = 1:10, y = 1:10 %% 3, z = (1:10)^2)
  design <- validation_design(d, smp_fun = partition_cv, smp_args = list(nfold = 2),
                              predictors = "x")
  expect_s3_class(split_data(design), "tbl_df")
  spec <- model_spec(function(data) {
    stopifnot(inherits(data, "tbl_df"), identical(names(data), names(d)))
    mean(data$z)
  }, response = "z", model_data = "native",
  pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  run <- run_validation(design, spec, seed = 2L)
  expect_true(all(prediction_table(run)$tasks$available))
  expect_error(validation_design(d, crs = 3857, smp_fun = partition_cv), "coordinate columns")
  expect_error(validation_design(d, smp_fun = partition_kmeans), "requires spatial coordinates")
  expect_error(validation_design(d, smp_fun = partition_loo,
    smp_args = list(buffer = 1)), "requires spatial coordinates")
  expect_error(buffered_loo_design(d), "requires spatial coordinates")
  expect_error(buffered_lmo_design(d), "requires spatial coordinates")
  expect_error(target_buffered_loo_design(d, NULL), "requires spatial coordinates")
  expect_error(target_buffered_lmo_design(d, NULL), "requires spatial coordinates")
  expect_error(nndm_design(d, NULL), "requires spatial coordinates")
  expect_error(knndm_design(d, NULL), "requires spatial coordinates")
  for (descriptor in list(descriptor_neighbours, descriptor_local_density,
                         descriptor_angular_coverage, descriptor_semivariogram)) {
    expect_error(characterize_tasks(design, descriptor), "requires spatial coordinates")
  }
  expect_error(plot_validation_split(design), "requires spatial coordinates")
})

test_that("coordinate-free records survive resumption and archival reassessment", {
  d <- data.frame(value = 1:15, outcome = (1:15)^2)
  design <- validation_design(d, smp_fun = partition_cv,
    smp_args = list(nfold = 3, seed1 = 17))
  spec <- model_spec(lm, formula = outcome ~ value)
  path <- tempfile()
  options <- list(path = path, jobs = 1L, implementation = "nonspatial-test-v1")
  partial <- run_validation(design, spec, seed = 21L, execution = list(
    storage = options, budget = list(jobs = 1L)))
  expect_equal(sum(partial$predictions$model$coverage$recorded), 5L)
  resumed <- run_validation(design, spec, execution = list(
    storage = c(options, list(resume = TRUE))))
  current <- read_validation_run(path)
  original <- run_validation(design, spec, seed = 21L)
  expect_identical(prediction_table(current)$tasks, prediction_table(original)$tasks)
  report <- reproducibility_report(resumed)
  expect_equal(report$coverage$expected, 15)
  out <- export_validation(current, tempfile(), include = c("design", "observations"))
  evidence <- readRDS(file.path(out, "evidence.rds"))
  expect_null(evidence$observations$xy)
  expect_identical(estimate_performance(evidence$run, "rmse")$estimates,
                   estimate_performance(original, "rmse")$estimates)
})
