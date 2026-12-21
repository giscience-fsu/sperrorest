buffered_points <- function(x) {
  data.frame(x = x, y = 0, id = letters[seq_along(x)])
}

buffered_diagnostics <- function(design) {
  design$diagnostics$buffered_loo
}

external_buffered_design <- function(data, distances, mass = rep(1, length(distances)),
                                     ..., min_train = 1L) {
  target_buffered_loo_design(data, data.frame(distance_m = distances, mass = mass),
    coords = c("x", "y"), id = "id", crs = 3857,
    target_provenance = list(source = "Hand-calculated point distances"),
    min_train = min_train, include_unbuffered = FALSE, matching = "quantile_closest", ...)
}

test_that("fixed radii exclude whole distance groups and preserve registry order", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- buffered_points(c(0, 0, 3, 7, 12))
  fixed <- function(...) buffered_loo_design(d, c("x", "y"), "id", 3857, ...)
  ordinary <- fixed()
  location <- fixed(coincident = "location")
  expect_equal(buffered_diagnostics(ordinary)$tasks$realized_m, c(0, 0, 3, 4, 5))
  expect_equal(buffered_diagnostics(location)$tasks$realized_m, c(3, 3, 3, 4, 5))
  expect_identical(replay_validation_design(ordinary)$partitions[[1]][[1]]$train, 2:5)
  expect_identical(replay_validation_design(location)$partitions[[1]][[1]]$train, 3:5)
  a <- fixed(buffer_m = c(0, 3, 1, 4, 0))
  expected <- list(2:5, 4:5, c(1L, 2L, 4L, 5L), c(1L, 2L, 5L), 1:4)
  parts <- replay_validation_design(a)$partitions[[1]]
  expect_equal(unname(lapply(parts, function(x) x$train)), expected)
  expect_identical(unname(lapply(parts, function(x) x$test)), as.list(1:5))
  expect_equal(buffered_diagnostics(a)$tasks$realized_m, c(0, 7, 3, 5, 5))
  expect_identical(a$identity$schema, 2L)
  expect_true(inherits(a$partitions, "sperrorestcompact"))
  expect_true(validate_validation_design(a))
  expect_error(fixed(buffer_m = 10, min_train = 2L), "violates min_train")
  expect_error(fixed(buffer_m = -1), "nonnegative")
  expect_error(fixed(buffer_m = c(0, 1)), "one per observation")
  expect_error(fixed(min_train = 5L), "positive integer")
  expect_error(buffered_loo_design(d, c("x", "y")), "known CRS")
})

test_that("fixed radii use metres for projected feet and geographic coordinates", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- buffered_points(c(0, 10, 30))
  a <- buffered_loo_design(d, c("x", "y"), crs = 2263, buffer_m = 3.1)
  expect_equal(buffered_diagnostics(a)$tasks$realized_m, c(30, 20, 20) * 1200 / 3937)
  expect_equal(a$splits$n_train, c(1, 1, 2))
  d <- buffered_points(c(179, -179, 175))
  a <- buffered_loo_design(d, c("x", "y"), crs = 4326, buffer_m = 250000)
  # The first two points are 2 degrees apart along the equator.
  expect_equal(buffered_diagnostics(a)$tasks$realized_m, c(4, 6, 4) * pi / 180 * 6371010)
  expect_equal(a$splits$n_train, c(1, 1, 2))
})

test_that("target distances are attainable steps with explicit tie and feasibility rules", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- buffered_points(c(0, 10, 20, 30))
  a <- external_buffered_design(d, 20, comparison_buffer_m = 10)
  stats <- buffered_diagnostics(a)
  expect_equal(stats$tasks$desired_m, rep(20, 4))
  expect_equal(stats$tasks$nominal_buffer_m, rep(10, 4))
  expect_equal(stats$tasks$realized_m, rep(20, 4))
  expect_equal(stats$tasks$n_train, c(2, 1, 1, 2))
  expect_equal(stats$tasks$feasibility, rep("exact", 4))
  expect_equal(stats$comparison$wasserstein_m, c(10, 0, 0))
  expect_true(stats$improved_over_ordinary)
  midpoint <- buffered_diagnostics(external_buffered_design(d, 15))
  expect_equal(midpoint$tasks$realized_m, rep(10, 4))
  expect_equal(midpoint$tasks$feasibility, rep("between_steps", 4))
  constrained <- buffered_diagnostics(external_buffered_design(
    d, 100, min_train = 3L, comparison_buffer_m = 10))
  expect_equal(constrained$tasks$maximum_attainable_m, rep(10, 4))
  expect_equal(constrained$tasks$feasibility, rep("above_maximum", 4))
  expect_equal(constrained$comparison$wasserstein_m, c(90, 90, NA))
  expect_equal(constrained$comparison$feasible, c(TRUE, TRUE, FALSE))
  expect_false(constrained$improved_over_ordinary)

  cluster <- buffered_points(c(0, 0, 3, 10))
  a <- external_buffered_design(cluster, 3)
  stats <- buffered_diagnostics(a)
  expect_equal(stats$tasks$realized_m, c(3, 3, 3, 7))
  expect_identical(stats$tasks$threshold_inclusive, c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(stats$tasks$nominal_buffer_m, rep(0, 4))
  expect_identical(stats$tasks$feasibility, c("exact", "exact", "exact", "below_minimum"))
  expect_equal(stats$comparison$wasserstein_m, c(2.5, 1))
  expect_error(external_buffered_design(cluster, 3, min_train = 3L, coincident = "location"),
               "No feasible buffer")
  # With seed 1, two of the three coincident points are assigned 2 m.
  # Their closest available distance is 3 m, shifting too much mass to 3 m.
  worse <- buffered_diagnostics(external_buffered_design(
    buffered_points(c(0, 3, 3, 3)), c(0, 2), seed = 1L))
  expect_equal(worse$tasks$desired_m, c(0, 0, 2, 2))
  expect_equal(worse$tasks$realized_m, c(3, 0, 3, 3))
  expect_equal(worse$comparison$wasserstein_m, c(0.75, 1.25))
  expect_false(worse$improved_over_ordinary)
})

test_that("weighted empirical quantiles use base-mass intervals and preserve the caller RNG", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- buffered_points(c(0, 10, 20, 30))
  had_seed <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    original <- get(".Random.seed", .GlobalEnv, inherits = FALSE)
  }
  on.exit(if (had_seed) {
    assign(".Random.seed", original, .GlobalEnv)
  } else {
    rm(".Random.seed", envir = .GlobalEnv)
  })
  set.seed(246)
  rng <- .Random.seed
  kind <- RNGkind()
  a <- external_buffered_design(d, c(10, 20, NA), c(1, 3, 0), seed = 7L)
  b <- external_buffered_design(d, c(10, 20, NA), c(1, 3, 0), seed = 7L)
  expect_identical(.Random.seed, rng)
  expect_identical(RNGkind(), kind)
  expect_identical(a$identity, b$identity)
  expect_identical(a$tasks, b$tasks)
  expect_identical(buffered_diagnostics(a), buffered_diagnostics(b))
  stats <- buffered_diagnostics(a)
  expect_equal(sort(stats$tasks$target_quantile), c(1, 3, 5, 7) / 8)
  expect_equal(sort(stats$tasks$desired_m), c(10, 20, 20, 20))
  expect_equal(stats$comparison$wasserstein_m, c(7.5, 0))
  expect_true(is.na(stats$target$distance_m[3]))
  expect_equal(stats$target$mass, c(1, 3, 0))

  unequal <- buffered_diagnostics(external_buffered_design(
    d, c(10, 20), c(1, 3), seed = 7L, base_mass = c(0, 2, 1, 1)))
  expect_equal(unequal$tasks$base_mass, c(0, 2, 1, 1))
  expect_equal(unequal$tasks$desired_m, ifelse(unequal$tasks$target_quantile <= 1 / 4, 10, 20))
  expect_error(external_buffered_design(d, c(10, NA), c(1, 1)), "Undefined.*positive mass")
  expect_error(external_buffered_design(d, 10, 0), "positive finite total")
  expect_error(external_buffered_design(d, 10, -1), "nonnegative")
  expect_error(external_buffered_design(d, -1), "negative")
  expect_error(external_buffered_design(d, 10, base_mass = c(1, 0)), "Validation base masses")
})

test_that("deployment targets use ordered reference contexts and verified descriptor attachments", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- buffered_points(c(0, 10, 20, 30))
  p <- data.frame(x = c(4, 25, 100), y = 0)
  target <- deployment_task(d, p, c("x", "y"), id = "id", crs = 3857,
    training = list(near = c(2, 2, 3), far = 4L),
    context = c("near", "far", "far"), mass = c(1, 3, 0))
  plan <- function(x = d, task = target, ...) {
    target_buffered_loo_design(x, task, c("x", "y"), id = "id", crs = 3857,
                               min_train = 1L, include_unbuffered = FALSE, ...)
  }
  a <- plan()
  expect_equal(buffered_diagnostics(a)$target$distance_m, c(6, 5, 70))
  expect_equal(buffered_diagnostics(a)$target$mass, c(1, 3, 0))
  expect_equal(buffered_diagnostics(a)$comparison$wasserstein_m, c(4.75, 4.75))
  result <- characterize_tasks(target, descriptor_neighbours)
  attached <- attach_task_descriptors(target, "nearby", result)
  b <- plan(task = attached, target_descriptor = "nearby")
  expect_identical(b$identity, a$identity)
  expect_identical(buffered_diagnostics(b)$target_provenance$origin, "attached")
  expect_identical(buffered_diagnostics(b)$target_provenance$distribution_id,
                   buffered_diagnostics(a)$target_provenance$distribution_id)
  expect_identical(buffered_diagnostics(plan(task = attached))$target_provenance$origin, "attached")
  attached$descriptors$nearby$values$nn_1_m[1] <- 100
  expect_error(plan(task = attached), "Incompatible or modified descriptor result")
  expect_error(plan(task = attached, target_descriptor = "unknown"), "compatible attached")
  expect_error(plan(x = d[4:1, ]))
  reordered <- plan(x = d[4:1, ], allow_reorder = TRUE)
  expect_equal(buffered_diagnostics(reordered)$target$distance_m, c(6, 5, 70))
  changed <- d
  changed$x[1] <- -1
  expect_error(plan(x = changed, allow_reorder = TRUE))
  expect_error(target_buffered_loo_design(d, target, c("x", "y"), "id", 2263))
})

test_that("buffer generators build exclusions directly and retain reusable distance records", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- buffered_points(seq(0, 110, by = 10))
  construct <- function() {
    namespace <- asNamespace("sperrorest")
    trace("training_positions", tracer = quote(stop("Unexpected expansion")), where = namespace,
          print = FALSE)
    on.exit(untrace("training_positions", where = namespace), add = TRUE)
    a <- buffered_loo_design(d, c("x", "y"), id = "id", crs = 3857, buffer_m = 10)
    b <- external_buffered_design(d, 20)
    expect_true(validate_validation_design(b))
    expect_equal(sum(vapply(b$partitions[[1]], function(s) length(s$train), integer(1))), 34)
    list(a, b)
  }
  design <- construct()
  expect_identical(design[[1]]$identity, design[[2]]$identity)
  expect_identical(design[[1]]$tasks, design[[2]]$tasks)
  expect_false(identical(design[[1]]$provenance$recorded$buffered_loo$generation_id,
                         design[[2]]$provenance$recorded$buffered_loo$generation_id))
  a <- unserialize(serialize(design[[2]], NULL))
  expect_identical(a, design[[2]])
  independent <- characterize_tasks(a, descriptor_neighbours)
  cached <- a$descriptors$buffered_loo_nn
  expect_equal(independent$values$nn_1_m, rep(20, 12))
  expect_identical(cached$values, independent$values)
  expect_identical(cached$provenance$verified, independent$provenance$verified)
  expect_identical(attach_task_descriptors(a, "verified", cached)$descriptors$verified, cached)
})
