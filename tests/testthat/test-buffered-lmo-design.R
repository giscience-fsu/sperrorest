lmo_points <- function(x) {
  data.frame(x = x, y = 0, id = as.character(seq_along(x)))
}

lmo_stats <- function(design) design$diagnostics$buffered_lmo

lmo_external <- function(d, distance, mass = rep(1, length(distance)), ..., min_train = 1L) {
  target_buffered_lmo_design(d, data.frame(distance_m = distance, mass = mass),
    c("x", "y"), "id", 3857, target_provenance = "Hand-calculated point distances",
    min_train = min_train, matching = "quantile_closest", ...)
}

test_that("fixed LMO unions overlapping buffers and keeps ordered group membership", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- lmo_points(c(0, 2, 4, 6, 9, 13))
  groups <- list(A = c("3", "1"), B = c("2", "4", "5"), C = "6")
  a <- buffered_lmo_design(d, c("x", "y"), "id", 3857, groups = groups,
    buffer_m = c(2, 0, 4))
  expect_identical(a$identity$schema, 2L)
  expect_true(inherits(a$partitions, "sperrorestcompact"))
  splits <- replay_validation_design(a)$partitions[[1]]
  expect_identical(names(splits), names(groups))
  expect_equal(lapply(splits, `[[`, "test"), lapply(groups, as.integer))
  expect_identical(lapply(splits, `[[`, "train"), list(A = 5:6, B = c(1L, 3L, 6L), C = 1:4))
  stats <- lmo_stats(a)
  expect_equal(stats$tasks$realized_m, c(5, 9, 2, 2, 4, 7))
  expect_equal(stats$splits$n_train, c(2, 3, 4))
  expect_identical(stats$tasks$split_id, a$tasks$split_id)
  expect_identical(stats$tasks$obs_id, a$tasks$obs_id)
  expect_identical(stats$n_fits, 3L)
  expect_error(buffered_lmo_design(d, c("x", "y"), "id", 3857, groups = groups,
    buffer_m = 2, min_train = 3), "Fixed buffer.*A")
})

test_that("LMO grouping is reproducible and independent of outcome values", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- lmo_points(seq(0, 100, by = 10))
  fixed <- function(...) buffered_lmo_design(d, c("x", "y"), "id", 3857, ...)
  original <- RNGkind()
  rng_present <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  if (rng_present) {
    rng <- .Random.seed
  }
  a <- fixed(group_size = 5)
  b <- fixed(group_size = 5)
  expect_identical(a$identity, b$identity)
  expect_identical(lmo_stats(a), lmo_stats(b))
  expect_equal(a$splits$n_test, c(5, 5, 1))
  expect_equal(fixed(n_groups = 4)$splits$n_test, c(3, 3, 3, 2))
  expect_identical(RNGkind(), original)
  expect_identical(exists(".Random.seed", .GlobalEnv, inherits = FALSE), rng_present)
  if (rng_present) {
    expect_identical(.Random.seed, rng)
  }
  d$response <- rev(seq_len(nrow(d)))
  expect_identical(a$partitions, fixed(group_size = 5)$partitions)
  expect_error(fixed(groups = list(1:10, 10:11)), "exactly once")
  expect_error(fixed(groups = list(1:8, 10:11)), "exactly once")
  expect_error(fixed(groups = list(1:11, integer())), "cannot be empty")
  expect_error(fixed(groups = list(1:7, 8:12)), "positions")
  expect_error(fixed(groups = list("unknown", "5")), "positions")
  expect_error(fixed(group_size = 3, n_groups = 3), "only one")
  expect_error(fixed(n_groups = 1), "Unbuffered.*violates min_train")
})

test_that("the group objective uses actual common training and validation masses", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- lmo_points(c(0, 10, 20, 30))
  groups <- list(west = 1:2, east = 3:4)
  a <- lmo_external(d, 20, groups = groups, comparison_loo = TRUE, comparison_buffer_m = 10)
  stats <- lmo_stats(a)
  # Group 1 can attain (20, 10) or (30, 20), but never (20, 20).
  # Group 2 has the mirror image. Equal objectives retain more training rows.
  expect_equal(stats$tasks$realized_m, c(20, 10, 10, 20))
  expect_equal(stats$splits$nominal_buffer_m, c(0, 0))
  expect_equal(stats$splits$candidate_count, c(2, 2))
  expect_equal(stats$splits$objective_m, c(5, 5))
  expect_identical(stats$tasks$feasibility, c("exact", "group_compromise", "group_compromise", "exact"))
  expect_equal(stats$comparison$n_fits, c(2, 2, 2, 4))
  expect_equal(stats$comparison$wasserstein_m, c(5, 5, 5, 0))

  weighted <- lmo_stats(lmo_external(d, 20, groups = groups, base_mass = c(1, 3, 3, 1)))
  expect_equal(weighted$tasks$realized_m, c(30, 20, 20, 30))
  expect_equal(weighted$splits$nominal_buffer_m, c(10, 10))
  expect_equal(weighted$splits$objective_m, c(2.5, 2.5))
  expect_equal(weighted$comparison$wasserstein_m, c(7.5, 2.5))
  constrained <- lmo_stats(lmo_external(d, 20, groups = groups, min_train = 2,
    base_mass = c(1, 3, 3, 1), comparison_buffer_m = 10))
  expect_equal(constrained$tasks$maximum_attainable_m, c(20, 10, 10, 20))
  expect_equal(constrained$comparison$wasserstein_m, c(7.5, 7.5, NA))
  expect_identical(constrained$comparison$feasible, c(TRUE, TRUE, FALSE))
  expect_error(lmo_external(d, 20, groups = groups, min_train = 3), "Unbuffered.*west")
  zero <- lmo_stats(lmo_external(d, 30, groups = groups, base_mass = c(0, 0, 1, 1)))
  expect_equal(zero$splits$n_train[1], 2)
  expect_true(is.na(zero$splits$objective_m[1]))
})

test_that("ties, coincident observations and unattainable distances have explicit diagnostics", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- lmo_points(c(0, 0, 3, 3, 10, 14))
  groups <- list(A = c(1L, 3L), B = c(2L, 4L), C = 5:6)
  a <- lmo_external(d, 7, groups = groups, base_mass = c(1, 1, 3, 3, 0, 0))
  stats <- lmo_stats(a)
  expect_equal(stats$splits$candidate_count[1], 3)
  expect_equal(stats$splits$nominal_buffer_m[1], 0)
  expect_true(stats$splits$threshold_inclusive[1])
  expect_equal(stats$tasks$unbuffered_m[1:2], c(0, 0))
  expect_equal(stats$tasks$realized_m[1:2], c(10, 7))
  expect_identical(stats$tasks$feasibility[1:2], c("unattainable_step", "exact"))
  expect_identical(replay_validation_design(a)$partitions[[1]]$A$train, 5:6)
  locate <- lmo_external(d, 7, groups = groups, coincident = "location")
  expect_equal(lmo_stats(locate)$tasks$unbuffered_m[1:2], c(10, 7))
  expect_identical(lmo_stats(locate)$tasks$feasibility[1:2], c("below_minimum", "exact"))
  expect_error(lmo_external(d, 7, groups = groups, coincident = "location", min_train = 3),
               "Unbuffered.*after location exclusion")
})

test_that("singleton LMO retains LOO keys, quantile assignments and descriptors", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- lmo_points(c(0, 0, 10, 20, 35, 40))
  target <- data.frame(distance_m = c(5, 20, 30), mass = c(1, 4, 2))
  mass <- c(2, 2, 1, 1, 5, 1)
  a <- target_buffered_loo_design(d, target, c("x", "y"), "id", 3857, seed = 7L,
    base_mass = mass, target_provenance = "Synthetic", matching = "quantile_closest", min_train = 1L, include_unbuffered = FALSE)
  b <- target_buffered_lmo_design(d, target, c("x", "y"), "id", 3857, seed = 7L,
    group_size = 1, base_mass = mass, target_provenance = "Synthetic", matching = "quantile_closest", min_train = 1L)
  expect_identical(a$identity, b$identity)
  expect_identical(a$partitions, b$partitions)
  expect_identical(a$tasks, b$tasks)
  expect_identical(a$diagnostics$buffered_loo$tasks$target_quantile, lmo_stats(b)$tasks$target_quantile)
  expect_identical(a$diagnostics$buffered_loo$tasks$desired_m, lmo_stats(b)$tasks$desired_m)
  expect_identical(a$descriptors$buffered_loo_nn$provenance$verified,
                   b$descriptors$buffered_lmo_nn$provenance$verified)
  f <- buffered_loo_design(d, c("x", "y"), "id", 3857, buffer_m = 6)
  g <- buffered_lmo_design(d, c("x", "y"), "id", 3857, group_size = 1, buffer_m = 6)
  expect_identical(f$identity, g$identity)
})

test_that("compact LMO distances verify after serialization and support target attachments", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- lmo_points(seq(0, 90, 10))
  groups <- list(A = c(3L, 1L), B = c(2L, 4L), C = 5:6, D = 7:8, E = 9:10)
  p <- deployment_task(d, data.frame(x = c(24, 110), y = 0), c("x", "y"), "id", 3857,
    mass = c(1, 3))
  p <- attach_task_descriptors(p, "nearest", characterize_tasks(p, descriptor_neighbours))
  a <- target_buffered_lmo_design(d, p, c("x", "y"), "id", 3857, groups = groups)
  expect_identical(lmo_stats(a)$target_provenance$origin, "attached")
  expect_equal(lmo_stats(a)$target$distance_m, c(4, 20))
  expect_equal(lmo_stats(a)$target$mass, c(1, 3))
  b <- unserialize(serialize(a, NULL))
  expect_identical(b, a)
  expect_true(validate_validation_design(b))
  result <- characterize_tasks(b, descriptor_neighbours)
  expect_identical(result$values, b$descriptors$buffered_lmo_nn$values)
  expect_identical(result$provenance$verified, b$descriptors$buffered_lmo_nn$provenance$verified)
  expect_identical(attach_task_descriptors(b, "reused", b$descriptors$buffered_lmo_nn)$descriptors$reused,
                   a$descriptors$buffered_lmo_nn)
})

test_that("LMO respects metric units and bounds the group distance workspace", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- lmo_points(c(0, 10, 30, 40))
  a <- buffered_lmo_design(d, c("x", "y"), "id", 2263,
    groups = list(c(1L, 3L), c(2L, 4L)), buffer_m = 3)
  expect_equal(lmo_stats(a)$tasks$realized_m, rep(10 * 1200 / 3937, 4))
  d <- data.frame(x = 1:3000, y = 0)
  expect_error(buffered_lmo_design(d, c("x", "y"), crs = 3857, n_groups = 2),
               "two-million-distance workspace")
})
