category_fixture <- function(prefix, values, obs = seq_len(nrow(values))) {
  ids <- paste0(prefix, seq_len(nrow(values)))
  list(values = cbind(data.frame(task_id = ids), values),
       tasks = data.frame(task_id = ids, obs_id = obs),
       columns = data.frame(column = names(values), definition = names(values),
         unit = "1", missing = "NA"),
       definition = "Categorical support fixture")
}

test_that("support separates mass, repeated occurrences and empty levels", {
  classes <- c("crop", "forest", "grass", "unused")
  a <- category_fixture("v", data.frame(cover = factor(
    c(rep("crop", 6), rep("forest", 3), "grass"), classes)),
    obs = c(rep("site-1", 6), "site-2", "site-3", "site-4", "site-5"))
  b <- category_fixture("d", data.frame(cover = factor(
    rep(c("crop", "forest", "grass"), c(2, 4, 4)), classes)))
  withr::local_options(sperrorest.categorical_support = FALSE)
  result <- diagnose_shift(a, b)
  level <- result$categorical_support$base$levels
  expect_identical(level$category, classes[1:3])
  expect_equal(level$validation_mass, c(6, 3, 1))
  expect_equal(level$validation_tasks, c(6, 3, 1))
  expect_equal(level$validation_observations, c(1, 3, 1))
  expect_equal(level$implied_multiplier, c(1/3, 4/3, 4))
  plain <- weight_calibration(result)
  expect_equal(plain$weights$multiplier, rep(c(1/3, 4/3, 4), c(6, 3, 1)))
  expect_equal(diagnose_shift(a, b, weights = list(aligned = plain))$categorical_support$
    aligned$levels$validation_mass, c(2, 4, 4))

  options(sperrorest.categorical_support = TRUE)
  expect_warning(advised <- diagnose_shift(a, b), "many levels.*few distinct observations")
  expect_warning(weighted <- weight_calibration(advised), "Categorical support advisory")
  expect_identical(advised, result)
  expect_identical(weighted, plain)
  options(sperrorest.categorical_support = list(min_observations = 0L,
    max_level_fraction = Inf, check_folds = FALSE))
  expect_no_warning(weight_calibration(result))
})

test_that("nominal and ordered support handle missing, one-domain and unkeyed levels", {
  a <- category_fixture("v", data.frame(cover = factor(c("a", "b", "b", NA)),
    slope = ordered(c("low", "low", "high", "high"), c("low", "high", "unused")),
    size = 1:4), obs = c("one", "two", "two", "three"))
  b <- category_fixture("d", data.frame(cover = factor(c("a", "a", "c")),
    slope = ordered(c("low", "high", "high"), c("low", "high", "unused")),
    size = 1:3))
  b$tasks$obs_id <- NULL
  expect_error(diagnose_shift(a, b), "missing descriptors")
  s <- diagnose_shift(a, b, missing = "complete")
  levels <- s$categorical_support$base$levels
  summary <- s$categorical_support$base$summary
  cover <- levels[levels$column == "cover", ]
  expect_identical(cover$category, c("a", "b", "c"))
  expect_equal(cover$implied_multiplier, c(2, 0, NA))
  expect_equal(cover$deployment_observations, c(NA, 0, NA))
  expect_equal(summary$unsupported_deployment_mass, c(1, 0))
  expect_equal(summary$unsupported_deployment_levels, c(1, 0))
  expect_identical(levels$category[levels$column == "slope"], c("low", "high"))
  expect_identical(weight_calibration(s)$status, "unsupported_target")
})

test_that("ridge handles many supported levels and reports actual inner and outer support", {
  skip_if_not_installed("glmnet")
  cover <- factor(rep(paste0("band", 1:16), each = 15))
  values <- data.frame(cover = cover, size = rep(1:15, 16))
  a <- category_fixture("v", values)
  b <- category_fixture("d", values)
  withr::local_options(sperrorest.categorical_support = TRUE)
  expect_no_warning(s <- diagnose_shift(a, b))
  expect_no_warning(fit <- weight_density_ratio(s, classifier = "glmnet",
                                                folds = 3, seed = 12))
  expect_identical(fit$status, "success")
  f <- fit$details$categorical_support
  expect_equal(length(unique(f$category)), 16)
  expect_equal(length(unique(f$outer_fold)), 3)
  expect_true(any(!is.na(f$inner_fold)))
  expect_true(all(f$training_validation_tasks > 0 & f$training_deployment_tasks > 0))
  expect_true(all(f$training_validation_tasks == f$training_validation_observations))
})

test_that("cross-fitting exposes an assessment level missing from its training rows", {
  skip_if_not_installed("glmnet")
  category <- factor(c(rep("common", 24), "rare"))
  a <- category_fixture("v", data.frame(cover = category, size = c(1:24, 5)))
  b <- category_fixture("d", data.frame(cover = category, size = c(1:24, 5)))
  group <- c(as.character(seq_len(24)), "rare")
  groups <- list(validation = stats::setNames(paste0("v", group), a$tasks$task_id),
                 deployment = stats::setNames(paste0("d", group), b$tasks$task_id))
  groups$validation[25] <- groups$deployment[25] <- "rare"
  fit <- weight_density_ratio(a, b, classifier = "glmnet", classifier_args = list(lambda = .2),
    groups = groups, folds = 3, seed = 1)
  folds <- fit$details$categorical_support
  empty <- folds$category == "rare" & folds$assessment_tasks == 2L
  expect_equal(sum(empty), 1)
  expect_equal(folds$training_validation_tasks[empty] + folds$training_deployment_tasks[empty], 0)
  expect_true(any(fit$fit$folds$status == "prediction_unavailable"))
  expect_false(identical(fit$status, "success"))
})

test_that("ordinary logistic and GAM use the same categorical support screening", {
  skip_if_not_installed("mgcv")
  a <- category_fixture("v", data.frame(cover = factor(rep(c("dry", "wet"), each = 10)),
    size = rep(1:10, 2)))
  b <- category_fixture("d", a$values[-1L])
  for (backend in c("logistic", "gam")) {
    plain <- weight_density_ratio(a, b, classifier = backend, estimation = "apparent")
    expect_identical(plain$status, "success")
    expect_equal(plain$weights$multiplier, rep(1, 20), tolerance = 1e-6)
    expect_equal(sum(plain$details$categorical_support$training_validation_tasks), 20)
  }
})
