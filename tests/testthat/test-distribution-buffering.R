# Independent CDF integration over support intervals, optionally taking the
# one-sided mismatch that cannot be removed by raising validation distances.
distribution_reference_w1 <- function(x, w, target, transform = identity, one_sided = FALSE) {
  x <- transform(x)
  y <- transform(target$distance_m)
  cuts <- sort(unique(c(x, y)))
  gap <- vapply(utils::head(cuts, -1), function(z) {
    sum(target$mass[y <= z]) / sum(target$mass) - sum(w[x <= z]) / sum(w)
  }, numeric(1))
  sum(diff(cuts) * if (one_sided) pmax(gap, 0) else abs(gap))
}

test_that("assignment integrates empirical quantile intervals across target atoms", {
  target <- data.frame(distance_m = c(0, 4, 10), mass = c(30, 21, 49))
  cdf <- buffer_distance_cdf(target$distance_m, target$mass)
  integral <- buffer_quantile_integral(cdf)
  fit <- buffer_rank_costs(c(0, 10), c(0, 1), 4, cdf, integral)
  # The midpoint target 4 is closer to 0, but the integrated cost favours 10.
  expect_equal(fit$index, 2)
  expect_equal(fit$cost, .3 * 10 + .21 * 6)
  expect_equal(integral(c(.4, .75)), c(.1 * 4, .21 * 4 + .24 * 10))
})

test_that("pooled exact LOO agrees with exhaustive geometry-only enumeration", {
  skip_if_not_installed("sf")
  d <- data.frame(id = letters[1:4], x = c(0, 2, 5, 11), y = 0)
  t <- data.frame(distance_m = c(0, 3, 5, 12), mass = c(1, 2, 4, 3))
  pair <- abs(outer(d$x, d$x, "-"))
  allowed <- lapply(1:4, function(i) sort(pair[i, -i])[1:2])
  common <- list(data = d, target = t, coords = c("x", "y"), id = "id",
    crs = 3857, min_train = 2L, target_provenance = "synthetic", repetition = 2L)
  for (metric in c("identity", "log1p")) {
    transform <- if (metric == "identity") identity else function(x) log1p(x / 2)
    settings <- c(common, list(distance_transform = metric, distance_scale_m = 2))
    loo <- do.call(target_buffered_loo_design, settings)
    stats <- loo$diagnostics$buffered_loo
    base <- rep(vapply(allowed, min, numeric(1)), 3L)
    possible <- expand.grid(rep(allowed, 2L))
    w <- rep(1, 12L)
    scores <- apply(possible, 1L, function(x) {
      distribution_reference_w1(c(x, base[9:12]), w, t, transform)
    })
    expect_equal(stats$optimization$final, min(scores), tolerance = 1e-12)
    expect_equal(stats$optimization$lower_bound_transformed,
      distribution_reference_w1(base, w, t, transform, one_sided = TRUE))
    expect_equal(stats$optimization$lower_bound_m,
      distribution_reference_w1(base, w, t, one_sided = TRUE))
    expect_true(stats$optimization$global_optimum)
    expect_true(all(is.na(stats$tasks$desired_m) & is.na(stats$tasks$target_quantile)))
    expect_equal(shift_generator_mass(loo), w)
    expect_equal(nrow(loo$splits), 12)
    expect_equal(anyDuplicated(loo$tasks$task_id), 0)
    a <- do.call(target_buffered_loo_design, c(settings, list(include_unbuffered = FALSE)))
    b <- do.call(target_buffered_lmo_design, c(settings, list(group_size = 1L)))
    expect_identical(a$partitions, b$partitions)
    expect_identical(a$identity, b$identity)
  }
  exact_target <- data.frame(distance_m = vapply(allowed, min, numeric(1)), mass = 1)
  a <- do.call(target_buffered_loo_design, utils::modifyList(common, list(target = exact_target)))
  expect_true(all(a$splits$n_train == 3))
  expect_equal(a$diagnostics$buffered_loo$optimization$final, 0)
})

test_that("group candidate scores compare exact weighted global discrepancies", {
  candidates <- rbind(c(0, 2, 5, 7), c(1, 2, 2, 3), c(0, 1, 4, 6))
  mass <- c(.07, .13, .2)
  other <- c(0, 2, 4, 9)
  other_mass <- c(.15, .1, .2, .15)
  target <- data.frame(distance_m = c(0, 1, 1, 5, 7, 9), mass = 1:6)
  actual <- buffer_group_costs(candidates, mass, other, other_mass,
    buffer_distance_cdf(target$distance_m, target$mass))
  expected <- apply(candidates, 2, function(x) {
    distribution_reference_w1(c(other, x), c(other_mass, mass), target)
  })
  expect_equal(actual - actual[1], expected - expected[1], tolerance = 1e-12)
})

test_that("weighted grouped and singleton plans preserve geometry and base masses", {
  skip_if_not_installed("sf")
  d <- data.frame(id = letters[1:8], x = c(0, 0, 3, 6, 8, 11, 20, 33), y = 0)
  mass <- c(0, 1, 1, 2, 3, 0, 2, 4)
  t <- data.frame(distance_m = c(0, 3, 6, 17, 100), mass = c(1, 4, 1, 3, 1))
  for (size in c(1L, 2L, 3L)) {
    a <- target_buffered_lmo_design(d, t, c("x", "y"), "id", 3857,
      group_size = size, min_train = 3L, repetition = 2, group_seed = 19L,
      base_mass = mass, target_provenance = "synthetic", distance_transform = "log1p",
      distance_scale_m = 3, comparison_loo = TRUE, comparison_buffer_m = 0)
    info <- a$diagnostics$buffered_lmo
    expect_false(info$optimization$global_optimum)
    expect_lte(info$optimization$final, info$optimization$baseline + info$optimization$tolerance)
    expect_equal(info$optimization$final, distribution_reference_w1(info$tasks$realized_m,
      info$tasks$base_mass, t, function(x) log1p(x / 3)))
    for (j in seq_len(nrow(a$splits))) {
      f <- planned_fold(a, j)
      train <- training_positions(f$train, nrow(d))
      lag <- abs(outer(d$x[f$test], d$x[train], "-"))
      expect_equal(apply(lag, 1L, min), info$tasks$realized_m[info$tasks$split_id == a$splits$split_id[j]])
      expect_true(length(train) >= 3 && !any(f$test %in% train))
      if (all(mass[f$test] == 0)) {
        expect_equal(length(train), nrow(d) - length(f$test))
      }
    }
    expect_equal(shift_generator_mass(a), info$tasks$base_mass)
  }
})

test_that("appended ordinary LOO retains coincident neighbours in geographic data", {
  skip_if_not_installed("sf")
  d <- data.frame(id = letters[1:5], x = c(0, 0, .1, .15, .2), y = 0)
  t <- data.frame(distance_m = c(0, 10000, 30000), mass = c(1, 4, 2))
  a <- target_buffered_loo_design(d, t, c("x", "y"), "id", 4326,
    coincident = "location", min_train = 2, target_provenance = "synthetic")
  info <- a$diagnostics$buffered_loo
  expect_equal(info$tasks$realized_m[6:7], c(0, 0))
  expect_equal(info$tasks$n_train[6:10], rep(4, 5))
  expect_identical(info$tasks$obs_id, rep(d$id, 2L))
  expect_equal(info$optimization$final, distribution_reference_w1(
    info$tasks$realized_m, info$tasks$base_mass, t))
  expect_lte(info$optimization$lower_bound_m, info$optimization$final)
  expect_identical(characterize_tasks(a, descriptor_neighbours)$values,
                   a$descriptors$buffered_loo_nn$values)
})
