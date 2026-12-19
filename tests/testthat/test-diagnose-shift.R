shift_external_fixture <- function(values, ids, mass = rep(1, length(ids))) {
  fields <- names(values)
  list(values = data.frame(task_id = ids, values),
       columns = data.frame(column = fields, definition = fields, unit = "test units",
                            missing = "NA means unavailable"),
       definition = list(version = 1L, preprocessing = "none"),
       mass = stats::setNames(mass, ids))
}

test_that("weighted continuous diagnostics agree with independent two-point calculations", {
  a <- shift_external_fixture(list(x = c(0, 2)), c("a", "b"), c(3, 1))
  b <- shift_external_fixture(list(x = c(0, 2, 2)), c("x", "y", "z"), c(2, 1, 1))
  weights <- list(aligned = c(b = 3, a = 1), reverse = c(a = 1, b = 9))
  result <- diagnose_shift(a, b, weights = weights)
  m <- result$marginal
  expect_identical(m$solution, c("base", "aligned", "reverse"))
  expect_equal(m$validation_mean, c(.5, 1, 1.5))
  expect_equal(m$deployment_mean, rep(1, 3))
  expect_equal(m$validation_variance, c(.75, 1, .75))
  expect_equal(m$deployment_variance, rep(1, 3))
  expect_equal(m$variance_ratio, c(.75, 1, .75))
  expect_equal(m$reference_scale, rep(sqrt(7 / 8), 3))
  expect_equal(m$smd, c(-.5, 0, .5) / sqrt(7 / 8))
  expect_equal(m$abs_smd, abs(m$smd))
  expect_equal(m$ks, c(.25, 0, .25))
  expect_equal(m$wasserstein, c(.5, 0, .5))
  expect_equal(m$standardized_wasserstein, m$wasserstein / sqrt(7 / 8))
  # P(validation > deployment) is 1/8; ties contribute half of 1/2.
  expect_equal(m$auc_validation_above_deployment, c(.375, .5, .625))
  expect_equal(m$rank_discrimination, c(.625, .5, .625))
  final <- subset(result$weight_summary, type == "final_mass")
  expect_equal(final$kish_ess, c(16 / 10, 2, 1.6))
  expect_equal(final$max_share, c(.75, .5, .75))
  expect_equal(final$fraction_zero, c(0, 0, 0))
  expect_equal(result$masses$validation$mass, c(3, 1, 3, 3, 3, 9))
  alternate <- diagnose_shift(a, b, weights = weights, scales = c(x = 2))
  expect_equal(alternate$marginal$smd, c(-.25, 0, .25))
  expect_equal(alternate$marginal$reference_scale, rep(2, 3))
  expect_false(identical(result$provenance$diagnostic_id, alternate$provenance$diagnostic_id))
  reordered <- lapply(weights, rev)
  expect_identical(diagnose_shift(a, b, weights = reordered), result)
  expect_identical(unserialize(serialize(result, NULL)), result)
  expect_equal(buffer_cdf_at(buffer_distance_cdf(c(0, 2, 2), c(2, 1, 1)), c(-1, 0, 1, 2)),
               c(0, .5, .5, 1))
})

test_that("constant and extreme finite distributions have explicit limiting results", {
  a <- shift_external_fixture(list(x = c(1, 1)), c("a", "b"))
  b <- a
  same <- diagnose_shift(a, b)$marginal
  expect_equal(same$wasserstein, 0)
  expect_equal(same$ks, 0)
  expect_equal(same$rank_discrimination, .5)
  expect_true(all(is.na(same[c("smd", "variance_ratio", "standardized_wasserstein")])))
  b$values$x[] <- 2
  different <- diagnose_shift(a, b)$marginal
  expect_equal(different$wasserstein, 1)
  expect_equal(different$ks, 1)
  expect_equal(different$auc_validation_above_deployment, 0)
  expect_equal(different$rank_discrimination, 1)
  expect_true(is.na(different$smd))
  expect_equal(diagnose_shift(a, b, scales = c(x = 2))$marginal$smd, -.5)
  b$values$x <- c(1, 3)
  expect_equal(diagnose_shift(a, b)$marginal$variance_ratio, 0)
  a$values$x <- c(-1e308, 1e308)
  b$values$x <- c(0, 0)
  extreme <- diagnose_shift(a, b)$marginal
  expect_equal(extreme$validation_mean, 0)
  expect_identical(extreme$validation_variance, Inf)
  expect_equal(extreme$wasserstein, 1e308)
  expect_equal(extreme$standardized_wasserstein, sqrt(2))
  expect_equal(extreme$rank_discrimination, .5)
  b$values$x <- c(1e308, Inf)
  expect_error(diagnose_shift(a, b), "Infinite descriptor")
})

test_that("common complete cases retain an explicit mass ledger for all alternatives", {
  a <- shift_external_fixture(list(x = c(NA_real_, 1), z = c(0, 1)), c("a", "b"), c(2, 3))
  b <- shift_external_fixture(list(x = c(0, 2), z = c(0, NA_real_)), c("x", "y"), c(1, 4))
  expect_error(diagnose_shift(a, b), "Positive .* mass has missing descriptors")
  r <- diagnose_shift(a, b, missing = "complete",
    weights = list(excluded_only = c(a = 2, b = 0), eligible_only = c(a = 0, b = 4)),
    base_mass = c(b = 3, a = 2))
  expect_equal(r$mass_summary$original_mass, c(5, 4, 12, 5))
  expect_equal(r$mass_summary$eligible_mass, c(3, 0, 12, 1))
  expect_equal(r$mass_summary$excluded_mass, c(2, 4, 0, 4))
  expect_equal(r$mass_summary$retained_fraction, c(.6, 0, 1, .2))
  expect_equal(r$masses$validation$eligible, rep(c(FALSE, TRUE), 3))
  expect_true(all(is.na(subset(r$marginal, solution == "excluded_only")$wasserstein)))
  expect_equal(subset(r$weight_summary, type == "final_mass")$kish_ess, c(1, NA, 1))
  expect_equal(subset(r$weight_summary, type == "multiplier")$fraction_zero, c(0, 1, 0))
  expect_true(is.na(subset(r$weight_summary, type == "final_mass" & solution == "excluded_only")$cv))
  expect_error(diagnose_shift(a, b, missing = "complete", weights = list(zero = c(a = 0, b = 0))),
               "positive finite total")
  a$mass <- c(a = 0, b = 1)
  b$mass <- c(x = 1, y = 0)
  expect_equal(diagnose_shift(a, b)$mass_summary$excluded_mass, c(0, 0))
})

test_that("nominal label unions and ordinal cumulative comparisons preserve meaning", {
  a <- shift_external_fixture(list(habitat = factor(c("wet", "dry"), levels = c("wet", "dry")),
    order = ordered(c("low", "high"), levels = c("low", "middle", "high"))),
    c("a", "b"), c(3, 1))
  b <- shift_external_fixture(list(habitat = factor(c("dry", "mixed")),
    order = ordered(c("middle", "high"), levels = c("low", "middle", "high"))),
    c("x", "y"), c(1, 1))
  r <- diagnose_shift(a, b)
  nominal <- subset(r$categories, column == "habitat")
  expect_identical(nominal$category, c("dry", "mixed", "wet"))
  expect_equal(nominal$validation_proportion, c(.25, 0, .75))
  expect_equal(nominal$deployment_proportion, c(.5, .5, 0))
  expect_equal(nominal$difference, c(-.25, -.5, .75))
  expect_equal(r$marginal$total_variation, c(.75, .75))
  ordinal <- subset(r$categories, column == "order")
  expect_equal(ordinal$cumulative_difference, c(.75, .25, 0))
  expect_equal(r$marginal$ordinal_ks, c(NA, .75))
  expect_false("wasserstein" %in% names(r$marginal))
  b$values$order <- ordered(b$values$order, levels = c("high", "middle", "low"))
  expect_error(diagnose_shift(a, b), "identical levels")
  b$values$order <- a$values$order
  b$columns$unit[1] <- "changed"
  expect_error(diagnose_shift(a, b), "Incompatible descriptor definitions")

  absent <- shift_external_fixture(list(label = addNA(factor(c("wet", NA)))), c("a", "b"))
  expect_error(diagnose_shift(absent, absent), "Positive .* mass has missing descriptors")
  expect_equal(diagnose_shift(absent, absent, missing = "complete")$mass_summary$excluded_mass,
               c(1, 1))
})

shift_attach <- function(object, name, fun, args = list()) {
  attach_task_descriptors(object, name, characterize_tasks(object, fun, args, predictors = character()))
}

test_that("verified attachments preserve repeated occurrences and reject stale results", {
  d <- data.frame(x = 1:4, y = 0)
  fold <- list(train = 3:4, test = 1:2)
  v <- validation_design(d, c("x", "y"), partitions = list(one = list(a = fold), two = list(a = fold)))
  p <- deployment_task(d, d[1:2, ], c("x", "y"))
  v <- shift_attach(v, "size", descriptor_training_size)
  p <- shift_attach(p, "reference", descriptor_training_size)
  spec <- c(size = "reference")
  a <- diagnose_shift(v, p, spec)
  expect_equal(nrow(a$tasks$validation), 4)
  expect_equal(length(unique(a$tasks$validation$obs_id)), 2)
  expect_equal(length(unique(a$tasks$validation$repetition_id)), 2)
  expect_equal(a$marginal$wasserstein, c(2, 2))
  expect_equal(a$masses$validation$base_mass, rep(1, 4))
  p <- shift_attach(p, "other", descriptor_training_size)
  v <- shift_attach(v, "third", descriptor_training_size)
  expect_error(diagnose_shift(v, p, c(size = "reference", third = "other")), "collision")
  p$descriptors$reference$values$training_occurrences[1] <- 70
  expect_error(diagnose_shift(v, p, spec), "Incompatible or modified")
})

test_that("external tables and weights are checked by task key", {
  a <- shift_external_fixture(list(x = c(1, 2)), c("a", "b"))
  b <- shift_external_fixture(list(x = 1), "x")
  a$tasks <- data.frame(task_id = c("b", "a"), obs_id = c("same", "same"))
  q <- diagnose_shift(a, b, base_mass = c(a = 2, b = 5))
  expect_equal(q$values$validation$x, c(2, 1))
  expect_equal(q$masses$validation$base_mass, c(5, 2))
  expect_error(diagnose_shift(a, b, weights = list(w = c(a = 1, x = 1))), "exactly the task IDs")
  expect_error(diagnose_shift(a, b, weights = list(w = c(a = 1, b = -1))), "nonnegative")
  expect_error(diagnose_shift(a, b, weights = list(base = c(a = 1, b = 1))), "reserved")
  b$definition$preprocessing <- "different"
  expect_error(diagnose_shift(a, b), "Incompatible descriptor definitions")
  a$tasks$task_id[2] <- "b"
  expect_error(diagnose_shift(a, b), "unique nonempty task IDs")
})

test_that("buffered generator masses are verified and LMO task order is respected", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- data.frame(x = c(0, 10, 20, 30), y = 0)
  p <- deployment_task(d, d[1:2, ], c("x", "y"), crs = 3857)
  p <- shift_attach(p, "nn", descriptor_neighbours)
  target <- data.frame(distance_m = 10, mass = 1)
  a <- target_buffered_loo_design(d, target, c("x", "y"), crs = 3857,
    target_provenance = "test", base_mass = 1:4, include_unbuffered = FALSE)
  b <- target_buffered_lmo_design(d, target, c("x", "y"), crs = 3857,
    groups = list(c(4L, 3L), c(2L, 1L)), target_provenance = "test", base_mass = 1:4,
    min_train = 1L)
  spec <- c(buffered_loo_nn = "nn")
  expect_equal(diagnose_shift(a, p, spec)$masses$validation$base_mass, 1:4)
  expect_equal(diagnose_shift(b, p, c(buffered_lmo_nn = "nn"))$masses$validation$base_mass, 4:1)
  a$diagnostics$buffered_loo$tasks <- a$diagnostics$buffered_loo$tasks[4:1, ]
  expect_equal(diagnose_shift(a, p, spec)$masses$validation$base_mass, 1:4)
  a$diagnostics$buffered_loo$tasks$base_mass[1] <- 10
  expect_error(diagnose_shift(a, p, spec), "Incompatible generator validation base mass")
  override <- stats::setNames(rep(1, 4), a$tasks$task_id)
  expect_identical(diagnose_shift(a, p, spec, base_mass = override)$provenance$mass_source, "supplied")
})

test_that("feature distances compare scaling rules and retain realized parameters", {
  d <- data.frame(x = 1:6, y = 0, height = c(0, 1, 2, 3, 5, 10))
  v <- validation_design(d, c("x", "y"), predictors = "height",
    partitions = list(fold = list(train = 3:6, test = 1:2)))
  p <- deployment_task(d, d[1:2, ], c("x", "y"), predictors = "height", training = 1:6)
  add <- function(o, args) {
    attach_task_descriptors(o, "feature", characterize_tasks(o, descriptor_feature_distance, args))
  }
  estimated <- list(columns = "height")
  result <- diagnose_shift(add(v, estimated), add(p, estimated))
  realized <- result$provenance$descriptor_preprocessing
  expect_equal(realized$validation[[1]][[1]]$settings$variables$scale, sd(d$height[3:6]))
  expect_equal(realized$deployment[[1]][[1]]$settings$variables$scale, sd(d$height))
  args <- list(columns = "height", scales = list(height = 2))
  expect_true(is.finite(diagnose_shift(add(v, args), add(p, args))$marginal$wasserstein))
  expect_error(diagnose_shift(add(v, estimated), add(p, args)), "Incompatible descriptor definitions")
  expect_error(diagnose_shift(add(v, args), add(p, list(columns = "height", scales = list(height = 3)))),
               "Incompatible descriptor definitions")
  gower <- list(columns = "height", method = "gower")
  expect_true(is.finite(diagnose_shift(add(v, gower), add(p, gower))$marginal$wasserstein))
  p_other <- deployment_task(d, d[1:2, ], c("x", "y"), predictors = "height", training = 1:3)
  expect_true(is.finite(diagnose_shift(add(v, estimated), add(p_other, estimated))$marginal$wasserstein))
})

test_that("context-dependent inactive features stay visible and compatible across designs", {
  d <- data.frame(x = 1:6, y = 0, lo = c(0, 0, 0, 0, 2, 4), hi = 1:6)
  fields <- c("lo", "hi")
  a <- validation_design(d, c("x", "y"), predictors = fields,
    partitions = list(one = list(train = 1:3, test = 4:6),
                      two = list(train = 4:6, test = 1:3)))
  b <- validation_design(d, c("x", "y"), predictors = fields,
    partitions = list(one = list(train = 2:5, test = c(1L, 6L))))
  p <- deployment_task(d, d[1:2, ], c("x", "y"), predictors = fields)
  add <- function(o) attach_task_descriptors(o, "feature",
    characterize_tasks(o, descriptor_feature_distance, list(columns = fields)))
  target <- add(p)
  r <- diagnose_shift(add(a), target)
  r2 <- diagnose_shift(add(b), target)
  context <- r$provenance$descriptor_preprocessing$validation[[1]]
  expect_identical(context[[1]]$settings$variables$active, c(FALSE, TRUE))
  expect_identical(context[[2]]$settings$variables$active, c(TRUE, TRUE))
  expect_identical(r$provenance$preprocessing_rules, r2$provenance$preprocessing_rules)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_s3_class(plot_shift(list(A = r, B = r2), "seuclidean_nn_1"), "ggplot")
  }
})
