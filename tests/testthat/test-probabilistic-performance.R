prob_fixture <- function(response, tests = list(seq_along(response)), partitions = NULL) {
  n <- length(response)
  d <- data.frame(x = seq_len(n + 2L), y = 0, response = c(response, rep(0, 2L)))
  if (is.null(partitions)) {
    partitions <- list(r1 = lapply(tests, function(i) list(train = n + 1:2, test = i)))
  }
  design <- validation_design(d, c("x", "y"), partitions = partitions, assessment = "bootstrap")
  list(data = d, design = design, context = prediction_context(design, "response"))
}

prob_record <- function(fixture, i, output = NULL, fit = "planned", effective = "planned",
                        input = "unchanged", failed = FALSE) {
  phase <- if (failed) list(test_prediction = prediction_phase("failed", error = "fixture error")) else list()
  new_prediction_record(fixture$context, fixture$design$splits$split_id[i],
    train = list(fit = fit, effective = effective),
    test = list(supplied = "planned", input = input, output = output), phases = phase)
}

prob_collection <- function(fixture, ...) {
  new_prediction_collection(fixture$context, list(...))
}

prob_weights <- function(fixture, mass) {
  d <- fixture$data
  target <- deployment_task(d, tail(d, 2), coords = c("x", "y"),
                            training = nrow(d) - 1:0)
  describe <- function(object) {
    attach_task_descriptors(object, "size", characterize_tasks(object, descriptor_training_size))
  }
  weight_uniform(describe(fixture$design), describe(target),
                 base_mass = rev(stats::setNames(mass, fixture$design$tasks$task_id)))
}

prob_interval <- function(level, lower, upper, type = "central") {
  data.frame(coverage = level, lower = lower, upper = upper, type = type)
}

prob_metric <- function(metric, level) list(metric = metric, probability = level)

prob_gaussian <- function(location = ".primary", scale = "sigma", parameter = "sd", unit = "m") {
  list(version = 1L, family = "gaussian", location = list(column = location, parameter = "mean"),
       scale = list(column = scale, parameter = parameter), unit = unit)
}

test_that("probabilistic metadata requires explicit typed and compatible declarations", {
  aux <- data.frame(mu = 1:2, sigma = c(1, NA_real_), l = 0:1, u = 2:3,
                    diagnostic = ordered(c("L", "H"), c("L", "H")))
  metadata <- list(probabilistic = prob_gaussian("mu"))
  metadata$probabilistic$support <- list(type = "point")
  metadata$auxiliary <- list(mu = list(unit = "m"), sigma = list(unit = "m"))
  result <- prediction_result(NA_real_[1:2], aux, metadata)
  expect_identical(result$auxiliary, aux)
  expect_identical(result$metadata, metadata)
  expect_null(prediction_semantics(1:2, aux, NULL))
  check <- function(name, value, message) {
    changed <- metadata
    changed$probabilistic[name] <- list(value)
    expect_error(prediction_result(c(1, 2), aux, changed), message)
  }
  check("version", 2L, "version")
  check("family", "normal", "supported")
  check("scale", NULL, "requires a predictive mean")
  check("location", list(column = "mu", parameter = "median"), "requires a predictive mean")
  check("scale", list(column = "missing", parameter = "sd"), "existing numeric")
  check("location", list(column = "diagnostic", parameter = "mean"), "existing numeric")
  check("quantiles", data.frame(probability = 1, column = "mu"), "unique levels")
  check("quantiles", data.frame(probability = c(.2, .4), column = "mu"), "one probability")
  check("intervals", prob_interval(0, "l", "u"), "unique levels")
  check("intervals", prob_interval(.8, "l", "l"), "distinct bounds")
  check("intervals", prob_interval(.8, "l", "u", "unknown"), "central.*nominal")
  check("intervals", rbind(prob_interval(.8, "l", "u"),
                            prob_interval(.7, "l", "u")), "incompatible quantile probabilities")
  check("intervals", rbind(prob_interval(.8, "l", "u"),
                            prob_interval(.8, "l", "u")), "unique levels")
  check("quantiles", data.frame(probability = .5, column = "sigma"), "scale column")
  check("unit", "s", "Incompatible declared response units")
  check("support", "area", "named list")
  expect_error(prediction_result(c("x", "y"), aux, list(probabilistic = prob_gaussian())),
               "numeric point prediction")
  metadata$probabilistic$scale$parameter <- "variance"
  expect_error(prediction_result(c(1, 2), aux, metadata), "squared response unit")
  metadata$auxiliary$sigma$unit <- "m^2"
  inferred <- metadata
  inferred$probabilistic$unit <- NULL
  inferred$auxiliary$mu$unit <- NULL
  expect_identical(prediction_semantics(c(1, 2), aux, inferred)$unit, "m")
  expect_s3_class(prediction_result(c(1, 2), aux, metadata), "sperrorestprediction")
  metadata$probabilistic$quantiles <- data.frame(probability = .1, column = "l")
  metadata$probabilistic$intervals <- prob_interval(.8, "l", "u")
  expect_s3_class(prediction_result(c(1, 2), aux, metadata), "sperrorestprediction")
})

test_that("weighted quantile and interval scores follow hand-calculated losses", {
  f <- prob_fixture(c(0, 2, 4, 8))
  a <- data.frame(q1 = c(0, 3, 3, 7), q2 = c(1, 5, 4, 10),
    l = c(-1, 1, 3, 5), u = c(1, 2, 5, 6), wide_l = c(-10, -8, -6, -2),
    wide_u = c(10, 12, 14, 18))
  semantics <- list(version = 1L, unit = "m",
    quantiles = data.frame(probability = c(.75, .25), column = c("q2", "q1")),
    intervals = rbind(prob_interval(.8, "l", "u"), prob_interval(.9, "wide_l", "wide_u"),
                      prob_interval(.95, "wide_l", "wide_u", "nominal")))
  out <- prediction_result(c(NA_real_, 2, 4, 8), a, list(probabilistic = semantics))
  r <- prob_collection(f, prob_record(f, 1, out))
  weights <- list(tilted = prob_weights(f, c(1, 1, 2, 4)), equal = prob_weights(f, rep(2, 4)))
  spec <- list(mae = "mae", p25 = prob_metric("pinball", .25), p75 = prob_metric("pinball", .75),
    q25 = prob_metric("quantile_coverage", .25), cover = prob_metric("interval_coverage", .8),
    width = prob_metric("interval_width", .8), central80 = prob_metric("interval_score", .8),
    central90 = prob_metric("interval_score", .9), nominal = prob_metric("interval_width", .95),
    invalid = prob_metric("interval_score", .95))
  result <- estimate_performance(r, spec, weights)
  expect_s3_class(result, "sperrorestperformance")
  table <- subset(result$estimates, solution == "tilted")
  expect_equal(table$estimate, c(NA, 2.25 / 8, 3 / 8, .25, .5, 11 / 8, 91 / 8, 20, 20, NA))
  expect_equal(table$nominal_probability, c(NA, .25, .75, .25, .8, .8, .8, .9, .95, .95))
  expect_equal(table$empirical_coverage, c(NA, .25, 1, .25, .5, .5, .5, 1, 1, NA))
  expect_identical(table$status[c(1, 10)], c("missing_mass", "missing_mass"))
  expect_equal(table$noncentral_interval_mass[10], 8)
  expect_identical(table$unit[c(2, 4, 7)], c("m", "1", "m"))
  expect_identical(table$interval_type[c(7, 9)], c("central", "nominal"))
  expect_equal(subset(result$estimates, solution == "unweighted" & metric == "cover")$estimate, .75)
  expect_equal(subset(result$estimates, solution == "equal" & metric == "cover")$estimate, .75)
  expect_equal(table$denominator[c(2, 7)], c(8, 8))
  expect_equal(table$metric_available_tasks[c(2, 7)], c(4, 4))
  expect_equal(table$auxiliary_available_mass[c(2, 7)], c(8, 8))
  expect_false(result$coverage$available[1])
  expect_true(result$probabilistic_coverage$central80$eligible[1])
  expect_equal(table$unavailable_value_mass[1], 1)
  expect_error(estimate_performance(r, "pinball"), "probability")
  expect_error(estimate_performance(r, list(p = prob_metric("pinball", 0))), "probability")
  expect_identical(estimate_performance(r, list(p = prob_metric("pinball", .61)),
    missing = "available")$estimates$status, "no_eligible_mass")
})

test_that("Gaussian CRPS, log density and standardized moments use declared parameters", {
  f <- prob_fixture(c(0, 2, 4, 8))
  aux <- data.frame(mu = c(0, 0, 6, 6), variance = c(1, 4, 4, 1))
  result <- prediction_result(rep(100, 4), aux,
    list(probabilistic = prob_gaussian("mu", "variance", "variance")))
  r <- prob_collection(f, prob_record(f, 1, result))
  metrics <- c("gaussian_nll", "gaussian_crps", "standardized_residual_mean",
               "standardized_residual_second_moment", "mae")
  w <- prob_weights(f, c(1, 1, 2, 4))
  observed <- estimate_performance(r, metrics, list(w = w))
  table <- subset(observed$estimates, solution == "w")
  # Integrate the defining CDF squared error independently of the closed form.
  crps_at <- function(z) {
    stats::integrate(function(t) stats::pnorm(t)^2, -Inf, z)$value +
      stats::integrate(function(t) stats::pnorm(t, lower.tail = FALSE)^2, z, Inf)$value
  }
  expected_crps <- (crps_at(0) + 6 * crps_at(1) + 4 * crps_at(2)) / 8
  expect_equal(table$estimate, c(log(2 * pi) / 2 + 3 / 8 * log(2) + 19 / 16,
                                 expected_crps, 7 / 8, 19 / 8, 94.75), tolerance = 1e-8)
  expect_equal(crps_at(0), (sqrt(2) - 1) / sqrt(pi), tolerance = 1e-8)
  expect_identical(table$unit, c("negative log density in m", "m", "1", "1", NA_character_))
  expect_identical(table$family, c(rep("gaussian", 4), NA_character_))
  expect_identical(observed$provenance$probabilistic$declarations[[1]], result$metadata$probabilistic)
  point_only <- estimate_performance(r, "mae", list(w = w))
  expect_null(point_only$probabilistic_coverage)
  expect_identical(point_only$provenance$collection_id, observed$provenance$collection_id)
  expect_false(identical(point_only$provenance$estimator_id, observed$provenance$estimator_id))
  alternate <- result
  alternate$metadata$probabilistic$support <- list(type = "point")
  other <- prob_collection(f, prob_record(f, 1, alternate))
  expect_false(identical(other$identity, r$identity))
})

test_that("row-wise invalidity, degenerate scales and failures retain usable outputs", {
  f <- prob_fixture(c(0, 2, 4, 8, NA, 10, 11, 12, 13), list(1:6, 7L, 8L, 9L))
  aux <- data.frame(q1 = c(-1, 3, NA, 7, 9, 10), q2 = c(1, 2, 5, NA, 8, 11),
    l = c(-1, 3, 3, NA, 7, 8), u = c(1, 2, 5, 9, 10, 12),
    mu = c(0, 2, 3, 6, 7, 9), var = c(NA, -1, 0, 1, 1, Inf))
  declaration <- c(prob_gaussian("mu", "var", "variance"),
    list(quantiles = data.frame(probability = c(.1, .9), column = c("q1", "q2")),
         intervals = prob_interval(.8, "l", "u")))
  out <- prediction_result(c(NA, 2, 4, 8, 5, 10), aux, list(probabilistic = declaration))
  r <- prob_collection(f, prob_record(f, 1, out), prob_record(f, 2, failed = TRUE),
                       prob_record(f, 3, 12))
  metrics <- list(mae = "mae", q1 = prob_metric("pinball", .1), q2 = prob_metric("pinball", .9),
                  interval = prob_metric("interval_coverage", .8),
                  crps = "gaussian_crps", nll = "gaussian_nll")
  strict <- estimate_performance(r, metrics)
  expect_identical(strict$estimates$status, rep("missing_mass", 6))
  available <- estimate_performance(r, metrics, missing = "available")
  detail <- available$probabilistic_coverage
  expect_identical(detail$q1$status, c("available", "crossed_quantile", "missing_auxiliary",
    "available", "crossed_quantile", "available", "failed", "not_declared", "unrecorded"))
  expect_identical(detail$q2$eligible[1:6], c(TRUE, FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_identical(detail$interval$status[c(2, 4, 5)],
                   c("reversed_interval", "missing_auxiliary", "unavailable_observation"))
  expect_identical(detail$crps$status[1:6], c("missing_auxiliary", "negative_scale",
    "available", "available", "unavailable_observation", "nonfinite_auxiliary"))
  expect_identical(detail$nll$status[3], "degenerate_scale")
  expect_true(detail$nll$available[3])
  expect_false(detail$nll$eligible[3])
  expect_true(all(available$estimates$unrecorded_mass == 1))
  expect_true(all(available$estimates$unreturned_mass == 1))
  expect_equal(available$estimates$denominator, c(5, 3, 3, 3, 2, 1))
  expect_equal(available$estimates$estimate[1], 0)
  expect_equal(available$estimates$degenerate_scale_mass[6], 1)
  expect_equal(available$estimates$auxiliary_invalid_mass[c(2, 4, 5)], c(2, 1, 2))
  expect_equal(available$estimates$auxiliary_absent_mass[2], 2)
  expect_equal(available$estimates$observation_excluded_mass[4], 1)
  expect_equal(estimate_performance(r, "gaussian_crps",
    tasks = r$expected_tasks$task_id[3])$estimates$estimate, 1)
  point <- estimate_performance(r, "mae", tasks = r$expected_tasks$task_id[2])
  expect_equal(point$estimates$estimate, 0)
})

test_that("Gaussian and interval numerical extremes do not prematurely overflow", {
  f <- prob_fixture(c(1e308, 0, 0))
  aux <- data.frame(mu = c(-1e308, 0, 0), sigma = c(1e-310, 1e-310, 1e308),
                    l = c(-1e308, 0, 0), u = c(1e308, 0, 0))
  out <- prediction_result(rep(0, 3), aux, list(probabilistic = c(prob_gaussian("mu"),
    list(intervals = prob_interval(.8, "l", "u")))))
  r <- prob_collection(f, prob_record(f, 1, out))
  metrics <- list(crps = "gaussian_crps", nll = "gaussian_nll",
                  z2 = "standardized_residual_second_moment", width = prob_metric("interval_width", .8))
  pooled <- estimate_performance(r, metrics)$estimates
  expect_equal(pooled$estimate[c(1, 4)] / 1e308,
               c((2 + (sqrt(2) - 1) / sqrt(pi)) / 3, 2 / 3), tolerance = 1e-12)
  expect_identical(pooled$status[2:3], c("overflow", "overflow"))
  single <- estimate_performance(r, metrics, tasks = r$expected_tasks$task_id[1])$estimates
  expect_true(all(is.infinite(single$estimate)))
  expect_identical(single$status, rep("overflow", 4))
  tiny <- estimate_performance(r, metrics, tasks = r$expected_tasks$task_id[2])$estimates
  expect_equal(tiny$estimate[2], log(2 * pi) / 2 + log(1e-310))
  expect_equal(tiny$estimate[3], 0)
  # A pointwise squared residual would overflow, yet its weighted mean is finite.
  expect_equal(probabilistic_gaussian_score("standardized_residual_second_moment",
    c(1e300, 0), c(0, 0), c(1, 1), c(1e-300, 1)) / 1e300, 1, tolerance = 1e-12)
})

test_that("probabilistic metrics retain repeated tasks and existing aggregation and compatibility", {
  f <- prob_fixture(c(0, 2, 4, 6), partitions = list(
    r1 = list(a = list(train = 5:6, test = c(1L, 1L, 2L))),
    r2 = list(b = list(train = 5:6, test = 3:4))))
  output <- function(q, col = "q", unit = "m") {
    auxiliary <- stats::setNames(data.frame(q), col)
    prediction_result(rep(NA_real_, length(q)), auxiliary, list(probabilistic = list(
      version = 1L, unit = unit, quantiles = data.frame(probability = .5, column = col))))
  }
  a <- prob_record(f, 1, output(c(0, -2, 0)), effective = NULL)
  b <- prob_record(f, 2, output(c(0, 0), "median"))
  r <- prob_collection(f, b, a)
  w <- list(w = prob_weights(f, c(1, 2, 1, 2, 4)))
  metric <- list(median = prob_metric("pinball", .5))
  expect_error(estimate_performance(r, metric, w), "confirmed effective")
  assumed <- estimate_performance(r, metric, w, compatibility = "assumed")
  expect_identical(assumed$provenance$solution_status["w"], c(w = "assumed"))
  expect_equal(assumed$estimates$estimate, c(7 / 5, 19 / 10))
  expect_identical(assumed$coverage$obs_id[1], assumed$coverage$obs_id[2])
  expect_false(identical(assumed$coverage$task_id[1], assumed$coverage$task_id[2]))
  by_split <- estimate_performance(r, metric, aggregation = "split")
  by_rep <- estimate_performance(r, metric, aggregation = "repetition")
  avg <- estimate_performance(r, metric, aggregation = "mass_repetition")
  expect_equal(by_split$estimates$estimate, c(2 / 3, 5 / 2))
  expect_equal(by_rep$estimates$estimate, by_split$estimates$estimate)
  expect_equal(avg$estimates$estimate, 7 / 5)
  expect_equal(avg$estimates$empirical_coverage, 1 / 5)
  expect_identical(avg$estimates$nominal_probability, .5)
  different <- prob_collection(f, a, prob_record(f, 2, output(c(0, 0), unit = "s")))
  expect_error(estimate_performance(different, metric), "Incompatible units")
  support <- output(c(0, 0))
  support$metadata$probabilistic$support <- list(type = "block", width = 2)
  expect_error(estimate_performance(prob_collection(f, a, prob_record(f, 2, support)), metric),
               "declared prediction support")
  transformed <- prob_collection(f, a, prob_record(f, 2, output(c(0, 0)), input = "transformed"))
  expect_error(estimate_performance(transformed, metric, w, compatibility = "assumed"), "transformed")

  spec <- list(version = "aux-v1", availability = "returned",
    eligible = function(data, args) is.finite(data$auxiliary$q),
    evaluate = function(data, mass, args) {
      list(estimate = sum(mass * data$auxiliary$q) / sum(mass), status = "ok")
    })
  custom <- estimate_performance(r, list(custom = spec), missing = "available")
  expect_equal(custom$estimates$estimate, -2 / 3)
  expect_equal(custom$estimates$denominator, 3)
  spec$availability <- NULL
  expect_identical(estimate_performance(r, list(custom = spec), missing = "available")$estimates$status,
                   "no_eligible_mass")
})

test_that("probabilistic estimation and declarations survive serialization and two workers", {
  previous <- future::plan("list")
  on.exit(future::plan(previous), add = TRUE)
  future::plan(future::multisession, workers = 2L)
  fixture <- prob_fixture(c(0, 2))
  result <- prediction_result(c(0, 0), data.frame(sigma = c(1, 2), band = factor(c("l", "u"))),
                              list(probabilistic = prob_gaussian()))
  records <- prob_collection(fixture, prob_record(fixture, 1, result))
  weights <- list(target = prob_weights(fixture, c(1, 3)))
  metrics <- c("gaussian_crps", "gaussian_nll")
  reference <- estimate_performance(records, metrics, weights)
  expect_identical(unserialize(serialize(reference, NULL)), reference)
  source <- getNamespaceInfo(asNamespace("sperrorest"), "path")
  if (!file.exists(file.path(source, "R", "probabilistic_scores.R"))) {
    source <- NULL
  }
  payload <- serialize(list(records, metrics, weights), NULL)
  work <- function(i) {
    if (!is.null(source)) {
      pkgload::load_all(source, quiet = TRUE)
    }
    input <- unserialize(payload)
    list(pid = Sys.getpid(), output = do.call(sperrorest::estimate_performance, input))
  }
  runs <- future.apply::future_lapply(1:2, work, future.seed = TRUE,
                                      future.globals = list(source = source, payload = payload))
  expect_length(unique(vapply(runs, `[[`, integer(1), "pid")), 2L)
  for (run in runs) {
    expect_identical(run$output, reference)
  }
})

