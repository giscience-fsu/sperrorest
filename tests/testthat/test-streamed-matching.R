# Synthetic geometry fixtures for streamed pooled matching. Direct CDF
# integration and explicit exclusions provide independent numerical references.

# Evaluate the complete pooled discrepancy on every support interval.
stream_reference <- function(distance, weight, target) {
  cuts <- sort(unique(c(distance, target$distance_m)))
  discrepancy <- vapply(utils::head(cuts, -1), function(at) {
    abs(sum(weight[distance <= at]) / sum(weight) -
        sum(target$mass[target$distance_m <= at]) / sum(target$mass))
  }, numeric(1))
  sum(discrepancy * diff(cuts))
}

test_that("target primitives integrate tied jumps including probability endpoints", {
  t <- data.frame(distance_m = c(0, 0, .3, .7, .8, 1, 3), mass = c(1, 2, 0, 2, 2, 1, 1))
  for (metric in list(identity, log1p)) {
    t$distance_m <- metric(t$distance_m)
    target <- buffer_target_primitive(buffer_distance_cdf(t$distance_m, t$mass))
    for (p in c(0, 1/3, .47, .89, 1)) {
      points <- c(0, t$distance_m, 2.8, 4)
      reference <- vapply(points, function(x) {
        z <- sort(unique(c(0, t$distance_m[t$distance_m < x], x)))
        sum(diff(z) * vapply(utils::head(z, -1), function(q) {
          abs(p - sum(t$mass[t$distance_m <= q]) / sum(t$mass))
        }, numeric(1)))
      }, numeric(1))
      expect_equal(target$absolute(points, p), reference, tolerance = 1e-12)
    }
  }
  point <- buffer_target_primitive(buffer_distance_cdf(0, 1))
  expect_equal(point$absolute(2, 0), 2)
  expect_equal(point$absolute(2, 1), 0)
})

test_that("a sparse threshold scan preserves all common-guard tie and floor rules", {
  d <- rbind(c(0, 0, 3, 5, 6, 8, 11), c(3, 4, 0, 2, 4, 6, 9))
  lag <- apply(d, 2, min)
  path <- buffer_guard_path(d, lag, 2L)
  expect_identical(path$removed, c(0L, 3L, 4L, 5L))
  expect_equal(path$radius, c(0, 0, 2, 4))
  for (ranks in list(1:4, c(1L, 3L, 4L), 2L, c(2L, 4L))) {
    brute <- vapply(ranks, function(j) {
      at <- if (j == 1L) rep(TRUE, ncol(d)) else lag > path$radius[j]
      apply(d[, at, drop = FALSE], 1, min)
    }, numeric(2))
    expect_equal(buffer_guard_values(path, ranks), brute)
  }
})

test_that("weighted group differences use all deployment atoms, including for one group", {
  set.seed(87)
  for (k in c(1L, 2L, 5L)) {
    for (n in c(0L, 11L)) {
      x <- matrix(sample(0:12, k * 15, replace = TRUE), k)
      y <- sample(0:12, n, replace = TRUE)
      mass <- sample(1:5, k + n, replace = TRUE)
      if (k > 1L) mass[1L] <- 0
      mass <- mass / sum(mass)
      target <- data.frame(distance_m = sample(0:14, 33, TRUE), mass = sample(0:6, 33, TRUE))
      score <- buffer_group_costs(x, mass[seq_len(k)], y, mass[-seq_len(k)],
        buffer_distance_cdf(target$distance_m, target$mass))
      exact <- apply(x, 2, function(d) stream_reference(c(d, y), mass, target))
      expect_equal(score - score[1], exact - exact[1], tolerance = 1e-12)
    }
  }
})

test_that("streamed and budgeted searches respect the pooled task population", {
  skip_if_not_installed("sf")
  d <- data.frame(id = letters[1:24], x = c(0, 0, (2:23)^2), y = 0)
  t <- data.frame(distance_m = c(0, 3, 14, 28, 57, 300, 490), mass = c(2, 1, 4, 1, 2, 6, 2))
  common <- list(data = d, target = t, coords = c("x", "y"), id = "id", crs = 3857,
                 target_provenance = "synthetic", min_train = .5, repetition = 2L)
  # Generate designs with one common guard per three held-out observations.
  design <- function(control) {
    do.call(target_buffered_lmo_design, c(common, list(group_size = 3L, group_seed = 19L,
      base_mass = rep(c(0, 1, 2, 3), 6), matching_control = control,
      distance_transform = "log1p", distance_scale_m = 2)))
  }
  full <- design(list(candidate_mode = "exhaustive"))
  # Every split has at most ten guards. A table of 30 entries fits but
  # 21 entries can hold only seven three-task vectors at once.
  settings <- list(candidate_entries = 21, candidate_budget = 7L, sweeps = 2L)
  set.seed(41)
  saved <- .Random.seed
  a <- design(settings)
  b <- design(settings)
  expect_identical(.Random.seed, saved)
  expect_identical(a$partitions, b$partitions)
  expect_identical(a$provenance, b$provenance)
  expect_identical(a$identity, b$identity)
  for (object in list(full, a)) {
    info <- object$diagnostics$buffered_lmo
    record <- info$optimization
    expect_false(record$global_optimum)
    expect_lte(record$final, record$baseline + record$tolerance)
    expect_equal(record$final_m, stream_reference(info$tasks$realized_m, info$tasks$base_mass, t))
    expect_lte(record$envelope_m, record$final_m + 1e-10)
    expect_lte(record$envelope_transformed, record$final + 1e-10)
    expect_gte(record$envelope_m, record$lower_bound_m)
    expect_equal(record$potential_candidates, sum(info$splits$candidate_count))
    expect_equal(record$completed_sweeps, record$iterations)
    expect_equal(shift_generator_mass(unserialize(serialize(object, NULL))), info$tasks$base_mass)
    for (i in seq_len(nrow(object$splits))) {
      fold <- planned_fold(object, i)
      train <- training_positions(fold$train, nrow(d))
      realised <- apply(abs(outer(d$x[fold$test], d$x[train], "-")), 1L, min)
      expect_equal(realised, info$tasks$realized_m[info$tasks$split_id == object$splits$split_id[i]])
      expect_gte(length(train), 12)
    }
  }
  opt <- a$diagnostics$buffered_lmo$optimization
  expect_identical(opt$search, "budgeted_coordinate")
  expect_true(opt$subsampled)
  expect_lte(opt$evaluated_candidates, 7 * 16 * opt$completed_sweeps)
  expect_gt(opt$potential_entries, settings$candidate_entries)
  expect_lte(opt$peak_candidate_entries, settings$candidate_entries)
  expect_identical(full$diagnostics$buffered_lmo$optimization$search, "exhaustive_coordinate")
  expect_identical(opt$selection_reason, "split_workspace")
  expect_identical(opt$strategy, "rank")
  hybrid <- design(c(settings, list(strategy = "hybrid")))
  h <- hybrid$diagnostics$buffered_lmo
  expect_identical(h$optimization$strategy, "hybrid")
  expect_equal(h$optimization$final_m, stream_reference(h$tasks$realized_m, h$tasks$base_mass, t))
  expect_error(design(list(strategy = "unknown")), "strategy")
  # The entire implicit design is larger than one split's workspace. One
  # exhaustive sweep still fits even though a second would exceed the limit.
  ref <- full$diagnostics$buffered_lmo$optimization
  work <- ref$potential_candidates
  automatic <- design(list(candidate_entries = ref$peak_candidate_entries,
                           coordinate_work = work))
  rec <- automatic$diagnostics$buffered_lmo$optimization
  expect_gt(rec$potential_entries, ref$peak_candidate_entries)
  expect_identical(rec$selection_reason, "full_sweep_fits")
  expect_identical(rec$search, "exhaustive_coordinate")
  expect_false(rec$subsampled)
  expect_equal(rec$completed_sweeps, 1)
  expect_equal(rec$evaluated_candidates, work)
  short <- design(list(coordinate_work = 80))
  rec <- short$diagnostics$buffered_lmo$optimization
  expect_identical(rec$selection_reason, "coordinate_work")
  expect_identical(rec$search, "budgeted_coordinate")
  expect_lte(rec$evaluated_candidates, 80)
  limited <- design(c(settings, list(coordinate_work = 112)))
  expect_equal(limited$diagnostics$buffered_lmo$optimization$completed_sweeps, 1)
  expect_error(design(list(coordinate_work = 1)), "complete sweep")
  expect_error(design(list(candidate_entries = 1)), "candidate_entries")
  expect_error(design(list(candidate_mode = "wrong")), "candidate_mode")
  expect_error(design(list(candidate_budget = 2)), "candidate_budget")
  expect_error(design(list(unknown = 3)), "matching_control")
  expect_error(design(list(sweeps = 1, sweeps = 2)), "matching_control")
  expect_error(design(list(assignment_rows = 2001)), "assignment_rows")
})

test_that("budgeted LOO pools ordinary tasks, shortlists ties and retains zero-mass rows", {
  skip_if_not_installed("sf")
  d <- data.frame(x = c(0, 0, seq(1, 18)^2), y = 0)
  target <- data.frame(distance_m = c(1, 10, 23, 80, 320), mass = c(1, 4, 1, 2, 2))
  args <- list(data = d, target = target, coords = c("x", "y"), crs = 3857,
               min_train = .5, target_provenance = "synthetic", repetition = 2L)
  a <- do.call(target_buffered_loo_design, args)
  b <- do.call(target_buffered_loo_design, c(args, list(matching_control = list(
    candidate_mode = "budgeted", candidate_budget = 3L))))
  expect_identical(a$diagnostics$buffered_loo$optimization$search, "global_assignment")
  # Coordinate work does not constrain assignment. The fixed ordinary
  # repetition contributes to the objective but has no choice of guard.
  exact <- do.call(target_buffered_loo_design, c(args, list(matching_control = list(
    candidate_entries = 10L, coordinate_work = 1L))))
  expect_identical(exact$diagnostics$buffered_loo$optimization$selection_reason, "assignment_eligible")
  expect_equal(exact$diagnostics$buffered_loo$tasks$realized_m, a$diagnostics$buffered_loo$tasks$realized_m)
  expect_identical(exact$splits$n_train, a$splits$n_train)
  expect_identical(b$diagnostics$buffered_loo$optimization$search, "budgeted_coordinate")
  expect_equal(b$diagnostics$buffered_loo$tasks$realized_m[41:42], c(0, 0))
  expect_equal(b$splits$n_train[41:60], rep(19L, 20L))
  expect_equal(nrow(b$tasks), 60)
  a <- do.call(target_buffered_loo_design, c(args, list(base_mass = rep(c(0,1,2,1), 5L),
    matching_control = list(candidate_budget = 5L, candidate_mode = "budgeted"))))
  info <- a$diagnostics$buffered_loo
  expect_equal(info$tasks$n_train[info$tasks$base_mass == 0], rep(19,15))
  expect_equal(info$optimization$final_m, stream_reference(info$tasks$realized_m, info$tasks$base_mass, target))
  expect_equal(info$optimization$potential_candidates, sum(info$tasks$attainable_levels))
})
