test_that("target-buffered LOO appends ordinary LOO without changing the assigned tasks", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- data.frame(site = letters[1:12], x = c(0, 0, seq(10, 100, 10)), y = 0)
  target <- data.frame(distance_m = c(0, 5, 20, 50), mass = 1)
  build <- function(...) target_buffered_loo_design(d, target, c("x", "y"), "site",
    3857, target_provenance = "metres", seed = 12L, matching = "quantile_closest", ...)
  ordinary <- buffered_loo_design(d, c("x", "y"), "site", 3857)
  set.seed(10)
  rng <- .Random.seed
  for (r in c(1L, 3L)) {
    base <- build(repetition = r, min_train = 4L, coincident = "location",
                  include_unbuffered = FALSE)
    mixed <- build(repetition = r, min_train = 4L, coincident = "location")
    n <- nrow(d)
    tasks <- mixed$diagnostics$buffered_loo$tasks
    before <- seq_len(n * r)
    after <- n * r + seq_len(n)
    expect_identical(mixed$partitions[seq_len(r)], base$partitions[seq_len(r)])
    expect_identical(mixed$partitions[[r + 1L]], ordinary$partitions[[1L]])
    expect_identical(mixed$tasks$obs_id, rep(d$site, r + 1L))
    expect_equal(nrow(mixed$splits), n * (r + 1L))
    expect_equal(anyDuplicated(mixed$tasks$task_id), 0L)
    expect_identical(tasks$target_quantile[before], base$diagnostics$buffered_loo$tasks$target_quantile)
    expect_true(all(is.na(tasks$target_quantile[after]) & is.na(tasks$desired_m[after])))
    expect_equal(tasks$nominal_buffer_m[after], rep(0, n))
    expect_equal(tasks$realized_m[after][1:2], c(0, 0))
    expect_equal(tasks$n_train[after], rep(n - 1L, n))
    expect_equal(shift_generator_mass(mixed), rep(1, n * (r + 1L)))
    settings <- mixed$provenance$recorded$buffered_loo$settings
    expect_identical(settings$target_buffered_repetitions, r)
    expect_identical(settings$unbuffered_repetition, r + 1L)
    expect_identical(.Random.seed, rng)
    expect_true(validate_validation_design(mixed))
  }
  masses <- 0:11
  unequal <- build(base_mass = masses, min_train = 4L)
  expect_equal(shift_generator_mass(unequal), rep(masses, 2L))
  expect_error(build(include_unbuffered = NA), "TRUE or FALSE")
})

test_that("target training floors use feasible integer sizes and preserve overrides", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- data.frame(x = seq(0, 90, 10), y = 0)
  target <- data.frame(distance_m = 100, mass = 1)
  loo <- function(data = d, ...) target_buffered_loo_design(data, target, c("x", "y"),
    crs = 3857, target_provenance = "metres", ...)
  lmo <- function(data = d, ...) target_buffered_lmo_design(data, target, c("x", "y"),
    crs = 3857, target_provenance = "metres", ...)
  expect_equal(min(loo()$splits$n_train), 8)
  expect_equal(min(lmo()$splits$n_train), 7)
  expect_equal(min(loo(min_train = 3L)$splits$n_train), 3)
  lmo_fraction <- lmo(min_train = .31)
  expect_equal(lmo_fraction$diagnostics$buffered_lmo$settings$min_train, 4)
  expect_true(all(lmo_fraction$splits$n_train >= 4))
  expect_equal(min(loo(min_train = .51)$splits$n_train), 6)
  expect_equal(min(loo(d[1:2, ])$splits$n_train), 1)
  expect_equal(min(lmo(d[1:2, ])$splits$n_train), 1)
  expect_error(lmo(group_size = 4L), "violates min_train")
  expect_error(loo(min_train = 10L), "positive integer smaller")
  expect_error(buffered_loo_design(d, c("x", "y"), crs = 3857, min_train = .5), "positive integer")
})

calibration_screen_fixture <- function(prefix, target = FALSE) {
  key <- paste0(prefix, seq_len(120L))
  land <- factor(rep(c("arable", "forest", "urban"), each = 40L))
  anchor <- rep(seq_len(20L), 6L)
  omitted <- rep(1, length(key))
  omitted[1L] <- NA_real_
  values <- data.frame(task_id = key, anchor, land, alias = land, omitted)
  list(values = values, tasks = data.frame(task_id = key, obs_id = rep(seq_len(60L), 2L)),
       mass = setNames(if (target) rep(c(1, 2, 15), each = 40L) else rep(1, 120L), key),
       columns = data.frame(column = names(values)[-1L], definition = names(values)[-1L],
                           unit = "1", missing = "NA"), definition = "Domain screening fixture")
}

test_that("calibration screens whole terms on fixed balanced domain populations", {
  v <- calibration_screen_fixture("v")
  d <- calibration_screen_fixture("d", target = TRUE)
  shift <- diagnose_shift(v, d, missing = "complete")
  expect_identical(weight_calibration(shift), weight_calibration(shift, descriptor_selection = "none"))
  for (mode in c("forward", "aic", "bic")) {
    result <- weight_calibration(shift, descriptor_selection = mode, max_descriptors = 3L,
                                 required_descriptors = "anchor")
    selection <- result$settings$descriptor_selection
    expect_identical(result$status, "success")
    expect_identical(selection$selected, c("anchor", "land"))
    expect_identical(selection$mandatory, "anchor")
    expect_identical(selection$omitted, c("alias", "omitted"))
    expect_equal(selection$eligible_tasks, c(validation = 119, deployment = 119))
    expect_equal(selection$reference_observations, 60)
    expect_false(result$weights$eligible[1L])
    expect_equal(result$weights$probability[1L], 0)
    expect_equal(result$fit$max_residual, 0, tolerance = 1e-8)
    expect_identical(sort(unique(subset(result$residuals, column == "land")$level)), levels(v$values$land))
    expect_true(is.list(diagnose_shift(v, d, missing = "complete", weights = list(selected = result))))
    v_scaled <- v
    d_scaled <- d
    v_scaled$mass <- 7 * v$mass
    d_scaled$mass <- 7 * d$mass
    scaled <- weight_calibration(v_scaled, d_scaled, missing = "complete",
      descriptor_selection = mode, max_descriptors = 3L, required_descriptors = "anchor")
    expect_identical(scaled$settings$descriptor_selection, selection)
    expect_equal(scaled$weights$probability, result$weights$probability)
    expect_equal(scaled$details$descriptor_selection_fits, result$details$descriptor_selection_fits)
    # Independent factor fit using the same paired complete-case input.
    observed <- rbind(v$values[-1L, ], d$values[-1L, ])
    observed$domain <- rep(0:1, each = 119)
    observed$mass <- c(v$mass[-1L] / sum(v$mass[-1L]), d$mass[-1L] / sum(d$mass[-1L])) / 2
    reference <- stats::glm(domain ~ anchor + land, observed, weights = mass,
                            family = stats::quasibinomial())
    row <- subset(result$details$descriptor_selection_fits, step == 1 & added_descriptor == "land")
    penalty <- switch(mode, forward = 0, aic = 2/60, bic = log(60)/60)
    expect_equal(row$criterion, stats::deviance(reference) + penalty * reference$rank)
    expect_equal(row$rank, 4L)
  }
  one <- weight_calibration(shift, descriptor_selection = "forward", max_descriptors = 1L,
                            required_descriptors = "anchor")
  expect_identical(names(one$settings$features), "anchor")
  expect_error(weight_calibration(shift, descriptor_selection = "forward", max_descriptors = 0L,
    required_descriptors = "anchor"), "smaller")
  expect_error(weight_calibration(shift, descriptor_selection = "forward"), "requires max")
  v_tiny <- v
  v_tiny$mass[-c(2, 3)] <- 0
  v_tiny$mass[2:3] <- c(1, .Machine$double.xmin * .Machine$double.eps)
  expect_error(weight_calibration(v_tiny, d, missing = "complete", descriptor_selection = "forward",
    max_descriptors = 1L), "discard positive-mass tasks")
  v$tasks$obs_id <- NULL
  expect_error(weight_calibration(v, d, missing = "complete", descriptor_selection = "bic"),
               "known distinct")
})

test_that("native difficulty metadata survives diagnostic reuse and all selection modes", {
  d <- data.frame(site = letters[1:8], elevation = 1:8, z = (1:8)^2)
  design <- validation_design(d, id = "site",
    partitions = list(list(train = 1:4, test = 5:8), list(train = 5:8, test = 1:4)))
  target <- deployment_task(d, d, id = "site", training = 1:4)
  attach <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  a <- attach(design)
  b <- attach(target)
  shift <- diagnose_shift(a, b)
  for (mode in c("forward", "aic", "bic")) {
    w <- weight_calibration(shift, descriptor_selection = mode, max_descriptors = 2)
    expect_identical(w$settings$descriptor_selection$mandatory, c("training_occurrences", "training_unique"))
    expect_identical(w$settings$descriptor_selection$selected, w$settings$descriptor_selection$mandatory)
    expect_identical(w, weight_calibration(a, b, descriptor_selection = mode, max_descriptors = 2))
  }
  bad <- shift
  bad$provenance$difficulty$columns <- character()
  expect_error(weight_calibration(bad, descriptor_selection = "bic"), "stale descriptor difficulty")
  none <- weight_calibration(shift, descriptor_selection = "bic")
  spec <- model_spec(stats::lm, formula = z ~ elevation)
  run <- run_validation(a, spec, seed = 2L)
  report <- reproducibility_report(run, weights = list(calibrated = none))
  reported <- report$scientific$weighting[[1L]]$calibrated$details$descriptor_selection
  expect_identical(reported, report_data(none$settings$descriptor_selection))
  file <- tempfile()
  write_reproducibility_report(report, file, "json")
  json <- jsonlite::read_json(file)
  screening <- json$weighting[[1L]]$calibrated$details$descriptor_selection
  expect_identical(screening$selected, as.list(reported$selected))
  expect_identical(screening$omitted, list())
  expect_equal(screening$domain_mass$validation, 0.5)
})

test_that("separating candidates are recorded and zero selected constraints retain base mass", {
  v <- calibration_screen_fixture("v")
  d <- calibration_screen_fixture("d", target = TRUE)
  d$values$anchor <- d$values$anchor + 100
  w <- weight_calibration(v, d, missing = "complete", features = c(anchor = "moment"),
                          descriptor_selection = "bic")
  expect_identical(w$status, "success")
  expect_length(w$settings$descriptor_selection$selected, 0)
  expect_identical(w$details$descriptor_selection_fits$status, c("ok", "separation"))
  expect_equal(w$weights$probability, weight_uniform(v, d, missing = "complete")$weights$probability)
  expect_equal(regularize_weights(w, "shrinkage", lambda = 0.2)$fit$max_calibration_residual, 0)
})
