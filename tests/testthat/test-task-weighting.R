weight_fixture <- function(prefix, values, mass = rep(1, nrow(values)), obs = NULL) {
  key <- paste0(prefix, seq_len(nrow(values)))
  task <- data.frame(task_id = key)
  if (!is.null(obs)) {
    task$obs_id <- obs
  }
  list(values = cbind(task["task_id"], values), tasks = task, mass = stats::setNames(mass, key),
       columns = data.frame(column = names(values), definition = names(values),
                            unit = "1", missing = "NA"),
       definition = "Independent numerical fixture")
}

test_that("uniform multipliers preserve keyed base mass and complete-case coverage", {
  a <- weight_fixture("v", data.frame(x = c(2, 1, NA, 4)), c(2, 6, 3, 0), c("a", "a", "b", "c"))
  b <- weight_fixture("t", data.frame(x = c(1, NA, 2)), c(3, 1, 0))
  a$mass <- rev(a$mass)
  a$values <- a$values[4:1, ]
  expect_error(weight_uniform(a, b), "missing descriptors")
  r <- weight_uniform(a, b, missing = "complete")
  expect_s3_class(r, "sperrorestweights")
  expect_identical(r$status, "success")
  expect_identical(r$weights$task_id, a$tasks$task_id)
  expect_equal(r$weights$base_mass, c(2, 6, 3, 0))
  expect_equal(r$weights$multiplier, c(1, 1, 0, 1))
  expect_equal(r$weights$mass, c(2, 6, 0, 0))
  expect_equal(r$weights$probability, c(.25, .75, 0, 0))
  expect_equal(r$deployment$probability, c(1, 0, 0))
  expect_equal(r$mass_summary$excluded_mass, c(3, 1))
  expect_equal(r$mass_summary$retained_fraction, c(8 / 11, 3 / 4))
  expect_equal(r$normalization, list(base = 8, target = 3, estimation = 8))
  expect_equal(r$weight_summary$kish_ess[r$weight_summary$type == "final_mass"], rep(1.6, 2))
  d <- diagnose_shift(a, b, missing = "complete")
  expect_identical(weight_uniform(d), r)
  expect_error(weight_uniform(d, missing = "error"), "settings")
  b$mass[] <- c(0, 1, 0)
  expect_identical(weight_uniform(a, b, missing = "complete")$status, "undefined_mass")
})

test_that("categorical and ordinal raking achieves known margins and ESS", {
  cells <- data.frame(land = c("A", "A", "B", "B"),
    grade = ordered(c("low", "high", "low", "high"), c("low", "high")))
  a <- weight_fixture("v", cells, c(3, 1, 1, 3), c("a", "a", "b", "b"))
  b <- weight_fixture("t", cells, c(3, 3, 2, 18))
  single <- weight_calibration(a, b, features = c(land = "category"))
  expect_equal(single$weights$probability, c(4.5, 1.5, 5, 15) / 26)
  r <- weight_calibration(a, b, tolerance = 1e-10)
  expect_identical(r$status, "success")
  expect_identical(r$settings$solver, "raking")
  expect_gt(r$fit$iterations, 1)
  expect_equal(r$weights$probability, c(3, 3, 2, 18) / 26, tolerance = 1e-9)
  expect_equal(r$residuals$target, c(6, 20, 5, 21) / 26)
  expect_equal(r$features$level, c("A", "B", "low", "high"))
  final <- subset(r$weight_summary, solution == "calibration" & type == "final_mass")
  expect_equal(final$kish_ess, 26^2 / (3^2 + 3^2 + 2^2 + 18^2), tolerance = 1e-9)
  expect_equal(sum(r$weights$base_mass * r$weights$multiplier) / sum(a$mass), 1)
  expect_equal(r$fit$max_residual, max(r$residuals$absolute_residual))

  # A duplicate margin need not be dropped. Its residual must also pass.
  cells$duplicate <- cells$land
  redundant <- weight_calibration(weight_fixture("v", cells, a$mass),
    weight_fixture("t", cells, b$mass), tolerance = 1e-10)
  expect_identical(redundant$status, "success")
  expect_equal(redundant$weights$probability, r$weights$probability, tolerance = 1e-9)
  expect_equal(nrow(redundant$residuals), 6L)
})

test_that("quantile bins use actual weighted target masses and cover outside values", {
  a <- weight_fixture("v", data.frame(x = c(-100, 0, 10, 100)))
  b <- weight_fixture("t", data.frame(x = c(0, 10, 20, 1000)), c(6, 1, 3, 0))
  default <- weight_calibration(a, b)
  expect_identical(default$status, "success")
  expect_equal(default$features$upper, c(0, Inf))
  expect_equal(default$residuals$target, c(.6, .4))
  expect_equal(default$weights$probability, c(.3, .3, .2, .2))

  exact <- weight_calibration(a, b, breaks = list(x = c(0, 10)))
  expect_equal(exact$features$lower, c(-Inf, 0, 10))
  expect_equal(exact$residuals$target, c(.6, .1, .3))
  expect_equal(exact$weights$probability, c(.3, .3, .1, .3))
  constant <- weight_calibration(a, weight_fixture("t", data.frame(x = rep(10, 3))))
  expect_equal(constant$features$upper, Inf)
  expect_equal(constant$weights$multiplier, rep(1, 4))
  expect_error(weight_calibration(a, b, breaks = list(x = c(1, 1))), "strictly increasing")
  expect_error(weight_calibration(a, b, features = c(x = "category")), "continuous columns")
  expect_error(weight_calibration(a, b, n_intervals = 1.5), "whole number")
})

test_that("continuous and mixed calibration match analytic exponential tilts", {
  a <- weight_fixture("v", data.frame(x = 0:2))
  b <- weight_fixture("t", data.frame(x = 10 / 7))
  r <- weight_calibration(a, b, features = c(x = "moment"), tolerance = 1e-10)
  expect_identical(r$status, "success")
  expect_equal(r$weights$probability, c(1, 2, 4) / 7)
  expect_equal(r$residuals$achieved, 10 / 7)
  expect_equal(r$residuals$target, 10 / 7)
  expect_equal(r$residuals$base, 1)
  expect_identical(r$settings$solver, "coordinate_tilting")

  cells <- data.frame(group = rep(c("A", "B"), each = 2L), x = c(0, 2, 0, 2))
  mv <- weight_fixture("v", cells)
  mt <- weight_fixture("t", cells, c(1, 3, 2, 6))
  f <- c(group = "category", x = "moment")
  mixed <- weight_calibration(mv, mt, features = f)
  expect_identical(mixed$status, "success")
  expect_equal(mixed$weights$probability, c(1, 3, 2, 6) / 12)
  expect_equal(mixed$residuals$target, c(1 / 3, 2 / 3, 1.5))
  expect_identical(mixed, unserialize(serialize(mixed, NULL)))
})

test_that("support reductions provide exact zeros and distinguish failures", {
  a <- weight_fixture("v", data.frame(g = c("A", "B", "C", "A")), c(1, 3, 0, 3))
  b <- weight_fixture("t", data.frame(g = c("A", "C")), c(1, 0))
  zero <- weight_calibration(a, b)
  expect_identical(zero$status, "success")
  expect_equal(zero$weights$probability, c(1, 0, 0, 3) / 4)
  expect_identical(zero$fit$forced_zero_task_ids, "v2")

  b$mass[] <- c(2, 1)
  failed <- weight_calibration(a, b)
  expect_identical(failed$status, "unsupported_target")
  expect_equal(failed$fit$unsupported_target, 1 / 3)
  expect_identical(failed$fit$unsupported_features$level, "C")
  expect_true(all(is.na(failed$weights$multiplier)))
  expect_error(diagnose_shift(a, b, weights = list(bad = failed)), "Only successful")

  x <- weight_fixture("v", data.frame(x = 1:3))
  bound <- weight_calibration(x, weight_fixture("t", data.frame(x = 3)), features = c(x = "moment"))
  expect_equal(bound$weights$probability, c(0, 0, 1))
  expect_identical(weight_calibration(x, weight_fixture("t", data.frame(x = 4)),
    features = c(x = "moment"))$status, "infeasible_moment")

  diag <- data.frame(a = c("A", "B"), b = c("X", "Y"))
  v <- weight_fixture("v", diag)
  forbidden <- weight_fixture("t", data.frame(a = "A", b = "Y"))
  expect_identical(weight_calibration(v, forbidden)$status, "infeasible_constraints")

  crossed <- weight_fixture("t", data.frame(a = c("A", "B"), b = c("Y", "X")), c(1, 3))
  expect_identical(weight_calibration(v, crossed)$status, "infeasible_constraints")
  incomplete <- weight_fixture("v", data.frame(a = c("A", "B", "B"), b = c("Y", "X", "Y")))
  incompatible <- weight_fixture("t", diag, c(4, 1))
  joint <- weight_calibration(incomplete, incompatible, max_iterations = 5)
  expect_identical(joint$status, "nonconverged")
  expect_equal(joint$fit$iterations, 5)
  expect_gte(joint$fit$max_residual, .6 - 1e-12)
  expect_true(all(is.na(joint$weights$mass)))
  early <- weight_calibration(v, weight_fixture("t", diag, c(1, 2)), max_iterations = 0)
  expect_identical(early$status, "nonconverged")
  expect_equal(early$fit$max_residual, 1 / 6)
})

test_that("calibration is numerically stable under mass scaling and extreme values", {
  cells <- data.frame(x = c(-1e308, 1e308))
  a <- weight_fixture("v", cells, c(1e-150, 1))
  b <- weight_fixture("t", data.frame(x = 0))
  args <- c(x = "moment")
  r <- weight_calibration(a, b, features = args)
  expect_identical(r$status, "success")
  expect_equal(r$weights$probability, c(.5, .5))
  expect_gt(r$weights$multiplier[1L], 1e149)
  expect_lt(abs(r$residuals$achieved / 1e308), 1e-8)
  a$mass <- a$mass * 1e150
  b$mass <- b$mass * 1e-150
  scaled <- weight_calibration(a, b, features = args)
  expect_equal(scaled$weights$probability, r$weights$probability)
  expect_equal(scaled$weights$multiplier, r$weights$multiplier)
  expect_false(identical(scaled$provenance$result_id, r$provenance$result_id))

  very_small <- weight_fixture("v", data.frame(x = 1:2), c(1e-320, 1e100))
  expect_identical(weight_uniform(very_small, b)$status, "numerical_failure")
})

test_that("verified diagnostics can consume and reproduce complete-case solutions", {
  a <- weight_fixture("v", data.frame(x = c(1, 2, NA)), c(3, 1, 2))
  b <- weight_fixture("t", data.frame(x = c(1, 2, NA)), c(3, 3, 3))
  options <- list(breaks = list(x = 1))
  r <- do.call(weight_calibration, c(list(a, b, missing = "complete"), options))
  u <- weight_uniform(a, b, missing = "complete")
  raw <- stats::setNames(c(1, 2, 1), a$tasks$task_id)
  after <- diagnose_shift(a, b, missing = "complete", weights = list(cal = r, uniform = u, raw = raw))
  expect_equal(after$marginal$ks[after$marginal$solution == "cal"], 0)
  expect_equal(after$marginal$ks[after$marginal$solution == "uniform"], .25)
  expect_equal(r$mass_summary$excluded_mass, c(2, 3))
  expect_identical(r, do.call(weight_calibration, c(list(after), options)))
  expect_identical(after$provenance$weight_solution_ids$cal, r$provenance$result_id)
  bad <- r
  bad$weights$multiplier[1L] <- 9
  expect_error(diagnose_shift(a, b, weights = list(bad = bad), missing = "complete"), "stale")
  b$values$x[2L] <- 3
  expect_error(diagnose_shift(a, b, weights = list(cal = r), missing = "complete"), "incompatible")
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_true(inherits(plot_weights(after, solutions = "cal"), "ggplot"))
  }
  after$values$validation$x[1L] <- 12
  expect_error(weight_uniform(after), "stale")
})

test_that("matched marginals can retain opposing multivariate distributions", {
  a <- weight_fixture("v", data.frame(x = c(-1, 1), y = c(-1, 1)), c(1, 3))
  b <- weight_fixture("t", data.frame(x = c(-1, 1), y = c(1, -1)))
  r <- weight_calibration(a, b)
  d <- diagnose_shift(a, b, weights = list(cal = r))
  expect_equal(d$marginal$ks[d$marginal$solution == "cal"], c(0, 0))
  joint <- diagnose_shift_multivariate(d, c("x", "y"), scales = c(x = 1, y = 1))
  expect_equal(joint$energy$energy[joint$energy$solution == "cal"], 4 - 2 * sqrt(2))
})
