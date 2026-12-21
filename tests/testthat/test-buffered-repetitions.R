repeated_buffer_fixture <- function() {
  data.frame(site = LETTERS[1:9], x = c(0, 0, 2, 4, 8, 16, 24, 30, 40),
             y = c(0, 0, 1, 1, 1, 0, 3, 7, 9), z = 1:9)
}

repeated_buffer_target <- function() {
  data.frame(distance_m = c(0, 2, 4, 6, 9, 15, 28), mass = c(1, 2, 1, 3, 4, 1, 7))
}

test_that("single-repetition buffered designs keep their accepted identities and ordering", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  args <- list(data = repeated_buffer_fixture(), coords = c("x", "y"), crs = 3857,
               id = "site", min_train = 4L)
  ext <- list(target = repeated_buffer_target(), target_provenance = "reference assessment design",
              matching = "quantile_closest", seed = 417L, base_mass = c(2, 1, 1, 3, 0, 2, 1, 1, 1), comparison_buffer_m = 1)
  invoke <- function(repetition) {
    args <- c(args, repetition)
    list(do.call(buffered_loo_design, c(args, list(buffer_m = 1))),
         do.call(buffered_lmo_design, c(args, list(buffer_m = 1, group_size = 2, group_seed = 417L))),
         do.call(target_buffered_loo_design, c(args, ext, list(include_unbuffered = FALSE))),
         do.call(target_buffered_lmo_design,
           c(args, ext, list(group_size = 2, group_seed = 417L, comparison_loo = TRUE))))
  }
  current <- invoke(list())
  expect_identical(invoke(list(repetition = 1L)), current)
  expect_identical(lapply(current, function(x) names(x$partitions)), rep(list("1"), 4L))
  for (x in current) {
    generator <- intersect(names(x$diagnostics), c("buffered_loo", "buffered_lmo"))
    expect_identical(x$provenance$recorded[[generator]]$version, 1L)
    expect_equal(nrow(x$tasks), 9L)
  }
})

test_that("target-buffered repetitions stratify desired distances and enforce geometry", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- repeated_buffer_fixture()
  t <- repeated_buffer_target()
  common <- list(data = d, coords = c("x", "y"), id = "site", crs = 3857, target = t,
                 target_provenance = "explicit metre distribution", repetition = 4L,
                 matching = "quantile_closest", seed = 417L, min_train = 4L, coincident = "location")
  distance <- as.matrix(stats::dist(d[c("x", "y")]))
  set.seed(6)
  state <- .Random.seed
  rng <- RNGkind()
  for (kind in c("buffered_loo", "buffered_lmo")) {
    generator <- get(paste0("target_", kind, "_design"))
    args <- if (kind == "buffered_loo") {
      c(common, list(include_unbuffered = FALSE))
    } else {
      c(common, list(group_size = 2, group_seed = 417L))
    }
    design <- do.call(generator, args)
    expect_identical(design, do.call(generator, args))
    expect_identical(design, unserialize(serialize(design, NULL)))
    expect_identical(.Random.seed, state)
    expect_identical(RNGkind(), rng)
    expect_equal(nrow(design$splits), if (kind == "buffered_loo") 36L else 20L)
    info <- design$diagnostics[[kind]]
    record <- design$provenance$recorded[[kind]]
    expect_identical(record$assignments$task_id, design$tasks$task_id)
    expect_identical(record$repetitions, design$repetitions)
    expect_equal(length(unique(record$settings$assignment_seeds)), 4L)
    expect_equal(sort(info$tasks$target_quantile), (seq_len(36) - .5) / 36)
    desired <- vapply(info$tasks$target_quantile, function(u) {
      t$distance_m[which(cumsum(t$mass) / sum(t$mass) >= u)[1L]]
    }, numeric(1L))
    expect_identical(info$tasks$desired_m, desired)
    expect_identical(anyDuplicated(design$tasks$task_id), 0L)
    for (r in 1:4) {
      expect_equal(sort(info$tasks$obs_id[info$tasks$repetition_id == design$repetitions$repetition_id[r]]), d$site)
      expect_equal(floor(sort(info$tasks$target_quantile[
        info$tasks$repetition_id == design$repetitions$repetition_id[r]]) * 9), 0:8)
    }
    radius <- if (kind == "buffered_loo") info$tasks$nominal_buffer_m else info$splits$nominal_buffer_m
    valid <- vapply(seq_len(nrow(design$splits)), function(k) {
      fold <- planned_fold(design, k)
      train <- training_positions(fold$train, nrow(d))
      lag <- distance[fold$test, train, drop = FALSE]
      actual <- info$tasks$realized_m[info$tasks$split_id == design$splits$split_id[k]]
      length(train) >= 4L && !any(fold$test %in% train) && all(lag > radius[k]) &&
        isTRUE(all.equal(unname(apply(lag, 1L, min)), actual))
    }, logical(1))
    expect_true(all(valid))
    expect_equal(shift_generator_mass(design), rep(1, 36L))
    bad <- design
    bad$diagnostics[[kind]]$tasks$base_mass[1L] <- 2
    expect_error(shift_generator_mass(bad), "base mass provenance")
    bad <- design
    bad$provenance$recorded[[kind]]$assignments$desired_m[1L] <- 999
    expect_error(shift_generator_mass(bad), "base mass provenance")
  }
})

test_that("fixed replicas preserve contexts and repeated settings are explicit", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- repeated_buffer_fixture()
  args <- list(data = d, coords = c("x", "y"), id = "site", crs = 3857)
  loo <- do.call(buffered_loo_design, c(args, list(repetition = 3, buffer_m = 1)))
  expect_identical(loo$partitions[[1L]], loo$partitions[[3L]])
  explicit <- list(west = c("A", "B", "D"), middle = c("C", "E", "F"), east = c("G", "H", "I"))
  fixed <- do.call(buffered_lmo_design, c(args, list(groups = explicit, repetition = 3, buffer_m = 1)))
  expect_identical(fixed$partitions[[1L]], fixed$partitions[[3L]])
  expect_identical(names(fixed$partitions[[2L]]), names(explicit))
  expect_equal(nrow(fixed$splits), 9L)
  random <- do.call(buffered_lmo_design, c(args, list(group_size = 2L, repetition = 3)))
  expect_false(identical(random$partitions[[1L]], random$partitions[[2L]]))
  expect_identical(random$partitions,
    do.call(buffered_lmo_design, c(args, list(group_size = 2L, repetition = 3)))$partitions)
  for (bad in list(0, 1.5, Inf, NA, NULL, 1:2, "2", TRUE, .Machine$integer.max)) {
    expect_error(do.call(buffered_loo_design, c(args, list(repetition = bad))), "integer count")
  }
  target <- c(args, list(target = repeated_buffer_target(), target_provenance = "external distribution",
                         repetition = 2L, matching = "quantile_closest", base_mass = c(0, rep(1, 8L))))
  expect_error(do.call(target_buffered_loo_design, target), "equal validation")
  expect_error(do.call(target_buffered_lmo_design, target), "equal validation")
  expect_s3_class(do.call(target_buffered_loo_design,
    utils::modifyList(target, list(base_mass = rep(3, 9L)))), "sperrorestdesign")
})

repeated_weight_row <- function(solution) tail(subset(solution$weight_summary, type == "final_mass"), 1L)

test_that("repeated design diagnostics weight occurrences and observations separately", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- repeated_buffer_fixture()
  deploy <- transform(d, x = x + 3)
  a <- target_buffered_loo_design(d, repeated_buffer_target(), c("x", "y"), id = "site",
    crs = 3857, repetition = 3L, target_provenance = "metres", min_train = 4L,
    include_unbuffered = FALSE,
    predictors = "z")
  b <- deployment_task(d, deploy, coords = c("x", "y"), crs = 3857, id = "site",
                       predictors = "z")
  describe <- function(x) attach_task_descriptors(x, "z",
    characterize_tasks(x, descriptor_predictors, list(columns = "z")))
  shift <- diagnose_shift(describe(a), describe(b))
  weights <- weight_uniform(shift)
  w <- repeated_weight_row(weights)
  expect_equal(w$n, 27L)
  expect_equal(w$n_observations, 9L)
  expect_equal(w$kish_ess, 27)
  expect_equal(w$observation_kish_ess, 9)
  expect_equal(w$max_share, 1 / 27)
  expect_equal(w$observation_max_share, 1 / 9)
  derived <- regularize_weights(weights, lambda = .3)
  expect_equal(repeated_weight_row(derived)$observation_kish_ess, 9)
  shifted <- diagnose_shift(describe(a), describe(b), weights = list(uniform = weights))
  expect_equal(subset(shifted$weight_summary, type == "final_mass")$observation_kish_ess, rep(9, 2))
  expect_identical(shift$values$validation$z, rep(d$z, 3))
  expect_equal(repeated_weight_row(weight_calibration(shift))$observation_kish_ess, 9)
})

test_that("partial observation IDs are unknown and grouped inner fitting uses intact sites", {
  ext <- function(prefix, ids, x) {
    task_id <- paste0(prefix, seq_along(x))
    list(values = data.frame(task_id, x),
         tasks = data.frame(task_id, obs_id = ids),
         columns = data.frame(column = "x", definition = "x", unit = NA_character_, missing = "NA"),
         definition = "Numeric feature")
  }
  x <- rep(1:24, each = 3)
  v <- ext("v", x, x)
  d <- ext("d", 101:124, 1:24 + .1)
  missing <- v
  missing$tasks$obs_id[1L] <- NA
  unknown <- repeated_weight_row(weight_uniform(missing, d))
  expect_true(is.na(unknown$n_observations) && is.na(unknown$observation_kish_ess))
  expect_equal(unknown$kish_ess, 72)
  missing$tasks$obs_id <- NULL
  expect_true(is.na(repeated_weight_row(weight_uniform(missing, d))$observation_max_share))
  first_missing <- v
  first_missing$tasks$obs_id[1L] <- NA
  first_missing$values$x[1L] <- NA
  eligible <- repeated_weight_row(weight_uniform(first_missing, d, missing = "complete"))
  expect_equal(eligible$n, 71)
  expect_equal(eligible$n_observations, 24)
  expect_equal(eligible$observation_kish_ess, 71^2 / (23 * 9 + 4))
  bad_group <- stats::setNames(seq_along(x), v$tasks$task_id)
  expect_error(weight_density_ratio(v, d, groups = list(validation = bad_group)),
               "known observation together")
  skip_if_not_installed("glmnet")
  fit <- weight_density_ratio(v, d, classifier = "glmnet", folds = 4L, seed = 41L)
  expect_identical(fit$status, "success")
  task <- fit$details$partitions
  # The recorded backend validation folds are keyed by fitting task.
  expect_true(all(vapply(split(task$fold, task$group), function(x) length(unique(x)) == 1L, logical(1))))
  for (k in seq_len(nrow(fit$fit$folds))) {
    inner <- fit$fit$backend[[k]]$inner_foldid
    expected <- task$fold != fit$fit$folds$fold[k] & task$reference_probability > 0
    expect_identical(names(inner), task$key[expected])
    known <- task[match(names(inner), task$key), ]
    expect_false(anyNA(known$key))
    expect_true(all(vapply(split(inner, known$group), function(x) length(unique(x)) == 1L, logical(1))))
    expect_length(unique(known$fold), 3L)
  }
  w <- repeated_weight_row(fit)
  by_site <- rowsum(fit$weights$probability, v$tasks$obs_id)
  expect_equal(w$observation_kish_ess, 1 / sum(by_site^2))
  expect_equal(w$observation_max_share, max(by_site))
})

test_that("repeated split jobs replay across parallel execution and storage", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- repeated_buffer_fixture()
  make <- function(r) buffered_lmo_design(d, c("x", "y"), id = "site", crs = 3857,
    groups = list(1:3, 4:6, 7:9), repetition = r)
  design <- make(2L)
  learner <- model_spec(function(data) stats::runif(1), response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  set.seed(55)
  state <- .Random.seed
  old <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(old), add = TRUE)
  reference <- run_validation(design, learner, seed = 19L)
  storage <- list(path = tempfile(), jobs = 1L, implementation = "repeat-test-v1")
  first <- run_validation(design, learner, seed = 19L,
    execution = list(storage = storage, budget = list(jobs = 2L)))
  expect_equal(sum(prediction_table(first)$tasks$available), 6L)
  resume <- list(storage = c(storage, list(resume = TRUE)), backend = "future", batch_size = 1L)
  expect_error(run_validation(make(3L), learner, execution = resume), "verified stored design")
  complete <- run_validation(design, learner, execution = resume)
  observed <- prediction_table(complete)$tasks
  expect_identical(observed, prediction_table(reference)$tasks)
  expect_identical(prediction_table(read_validation_run(storage$path))$tasks, observed)
  expect_equal(length(unique(observed$prediction)), 6L)
  expect_identical(.Random.seed, state)
})
