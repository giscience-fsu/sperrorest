test_that("independent descriptor definitions ignore unrelated predictor declarations", {
  d <- data.frame(id = letters[1:4], x = 1:4, y = 0, a = 1:4, b = 4:1)
  v <- validation_design(d, id = "id", predictors = "a",
    partitions = list(list(train = 1:2, test = 3:4)))
  p <- deployment_task(d, d, id = "id", newid = "id", predictors = "b")
  size <- characterize_tasks(v, descriptor_training_size)
  target <- characterize_tasks(p, descriptor_training_size)
  expect_identical(size$provenance$verified$descriptor_id, target$provenance$verified$descriptor_id)
  v <- attach_task_descriptors(v, "size", size)
  p <- attach_task_descriptors(p, "size", target)
  expect_equal(diagnose_shift(v, p)$marginal$wasserstein, c(2, 2))

  # Reconstruct a genuine version 4.0.0 definition and its stored identifiers.
  old <- size
  old$provenance$recorded$definition$predictors <- "a"
  verified <- old$provenance$verified
  verified$descriptor_id <- design_fingerprint("descriptor",
    descriptor_payload(old$provenance$recorded$definition))
  verified$result_id <- descriptor_result_id(verified, old$values, old$columns)
  old$provenance$verified <- verified
  legacy <- attach_task_descriptors(v, "size", unserialize(serialize(old, NULL)))
  expect_equal(diagnose_shift(legacy, p)$marginal$wasserstein, c(2, 2))
  expect_identical(legacy$descriptors$size, old)

  v <- attach_task_descriptors(v, "predictor",
    characterize_tasks(v, descriptor_predictors, list(columns = "a")))
  p <- attach_task_descriptors(p, "predictor",
    characterize_tasks(p, descriptor_predictors, list(columns = "b")))
  expect_error(diagnose_shift(v, p, descriptors = "predictor"),
    "predictor: columns.column differs")
})

test_that("log distance matching changes the chosen distance, not its units", {
  skip_if_not_installed("sf")
  d <- data.frame(id = letters[1:3], x = c(0, 1000, 9000), y = 0)
  target <- data.frame(distance_m = 4500, mass = 1)
  common <- list(data = d, target = target, coords = c("x", "y"), id = "id",
    crs = 3857, min_train = 1L, target_provenance = "synthetic")
  loo <- function(...) do.call(target_buffered_loo_design,
    c(common, list(include_unbuffered = FALSE, matching = "quantile_closest", ...)))
  lmo <- function(...) do.call(target_buffered_lmo_design,
    c(common, list(groups = as.list(1:3), matching = "quantile_closest", ...)))
  a <- loo()
  b <- loo(distance_transform = "log1p", distance_scale_m = 1000)
  expect_identical(a, loo(distance_transform = "identity"))
  expect_equal(a$diagnostics$buffered_loo$tasks$realized_m, c(1000, 1000, 8000))
  expect_equal(b$diagnostics$buffered_loo$tasks$realized_m, c(9000, 8000, 8000))
  expect_equal(abs(log1p(c(1000, 9000) / 1000) - log1p(4.5)),
    c(log(5.5 / 2), log(10 / 5.5)))
  expect_equal(split_membership(b, roles = "train")$obs_id,
    split_membership(lmo(distance_transform = "log1p"), roles = "train")$obs_id)
  info <- b$diagnostics$buffered_loo
  expect_equal(info$comparison$wasserstein_m[2], mean(abs(c(9000, 8000, 8000) - 4500)))
  expect_equal(info$comparison$wasserstein_transformed[2], mean(log(c(10, 9, 9) / 5.5)))
  expect_identical(info$comparison$transformed_unit, c("1", "1"))
  expect_false(identical(a$provenance$recorded$buffered_loo$generation_id,
    b$provenance$recorded$buffered_loo$generation_id))
  expect_identical(report_validation_design(b, NULL)$settings$distance_transform, "log1p")
  expect_equal(report_validation_design(b, NULL)$settings$distance_scale_m, 1000)
  for (run in list(loo, lmo)) {
    expect_error(run(distance_transform = "sqrt"), "arg")
    for (scale in list(0, -1, Inf, NA_real_, c(1, 2))) {
      expect_error(run(distance_scale_m = scale), "distance_scale_m")
    }
  }
})

test_that("the common-radius objective honors group masses and zero distance", {
  metric <- buffer_distance_metric("log1p", 1)
  expect_identical(metric(0), 0)
  expect_true(is.finite(buffer_distance_metric("log1p", 1e-300)(1e300)))
  distances <- rbind(c(1, 8), c(9, 10))
  desired <- c(6, 9)
  a <- lmo_search_thresholds(distances, c(1, 8), desired, c(1, 20), 1L, metric)
  b <- lmo_search_thresholds(distances, c(1, 8), desired, c(1, 1), 1L, metric)
  expect_equal(a$realized, c(1, 9))
  expect_equal(a$objective_transformed, log(7 / 2) / 21)
  expect_equal(b$realized, c(8, 10))
  expect_equal(b$objective_transformed, (log(9 / 7) + log(11 / 10)) / 2)
  expect_equal(b$objective_m, 1.5)
})
