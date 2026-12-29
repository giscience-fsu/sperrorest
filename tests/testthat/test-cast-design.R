cast_grid <- function() expand.grid(x = seq(0, 30, 10), y = seq(0, 30, 10))

cast_target <- function(d, far = FALSE, ...) {
  p <- data.frame(x = c(5, 15, 25, 35) + 100 * far, y = 5)
  deployment_task(d, p, c("x", "y"), crs = 3857, ...)
}

test_that("CAST index translation preserves labelled folds, exclusions and multiplicity", {
  result <- list(indx_train = list(A = 3:6, B = c(6L, 3L, 6L, 1L)),
                 indx_test = list(B = c(5L, 2L, 5L), A = 1L),
                 indx_exclude = list(B = 4L, A = 2L))
  plan <- cast_partitions(result, 6L)
  expect_true(plan$replacement)
  expect_identical(plan$assessment, "custom")
  expect_true(is_exclusion_membership(plan$partitions[[1]]$A$train))
  expect_false(is_exclusion_membership(plan$partitions[[1]]$B$train))
  actual <- materialize_partition_plan(plan$partitions, 6L)[[1]]
  expect_identical(names(actual), c("A", "B"))
  expect_identical(actual$A, list(train = 3:6, test = 1L))
  expect_identical(actual$B, list(train = c(6L, 3L, 6L, 1L), test = c(5L, 2L, 5L)))
  expect_identical(plan$excluded, list(2L, 4L))
  result$indx_exclude$A <- 3L
  expect_error(cast_partitions(result, 6L), "exclusion indices disagree")
  result$indx_exclude <- NULL
  expect_identical(cast_partitions(result, 6L)$excluded, list(2L, 4L))
  result$indx_test$B <- 1L
  expect_error(cast_partitions(result, 6L), "Overlapping")
  result$indx_test <- list(B = 20L, A = 1L)
  expect_error(cast_partitions(result, 6L), "Invalid test")
  result$indx_test <- list(C = 2L, A = 1L)
  expect_error(cast_partitions(result, 6L), "mismatched fold labels")
})

test_that("missing CAST and future optimization status have explicit outcomes", {
  testthat::local_mocked_bindings(cast_namespace_available = function() FALSE)
  d <- cast_grid()
  expect_error(nndm_design(d, NULL, c("x", "y")), "optional package CAST.*nndm_design")
  expect_error(knndm_design(d, NULL, c("x", "y")), "optional package CAST.*knndm_design")
  expect_identical(cast_status("knndm", "2.0.0", list(q = 7L), character()),
                   "optimization_unverified")
  expect_identical(cast_status("knndm", "1.1.2", list(q = 7L), character()),
                   "optimization_unverified")
  expect_identical(cast_status("knndm", "2.0.0", list(q = "random CV"), character()),
                   "random_cv_fallback")
  expect_identical(cast_status("knndm", "1.0.3", list(),
                              "Gij <= Gj; a random CV assignment is returned"),
                   "random_cv_fallback")
})

test_that("CAST interoperability rejects ambiguous reference and target settings", {
  skip_if_not_installed("CAST", minimum_version = "1.0.3")
  d <- cast_grid()
  target <- cast_target(d)
  run <- function(p = target, ...) nndm_design(d, p, c("x", "y"), crs = 3857, ...)
  expect_error(run(p = cast_target(d, mass = c(1, 2, 1, 1))), "equal positive target masses")
  expect_error(run(p = cast_target(d, mass = c(1, 1, 0, 1))), "equal positive target masses")
  expect_error(run(p = cast_target(d, training = c(1:15, 15))), "containing every")
  expect_error(run(p = cast_target(d, training = list(a = 1:15, b = 2:16),
                                   context = c("a", "a", "b", "b"))), "one deployment")
  expect_error(run(cast_args = list(samplesize = 2L)), "cast_args.*may contain only")
  expect_error(run(cast_args = list(space = "feature")), "cast_args.*may contain only")
  expect_error(run(cast_args = list(phi = c(1, 2))), "scalar")
  expect_error(run(p = d), "deployment_task")
  expect_error(run(p = deployment_task(d, d[1:4, ], c("x", "y"), crs = 2263)),
               "Incompatible CRS")
  unknown <- deployment_task(d, d[1:4, ], c("x", "y"))
  expect_error(nndm_design(d, unknown, c("x", "y")), "known CRS")
  modified <- d
  modified$x[1] <- -1
  expect_error(run(cast_target(modified)), "Incompatible dataset coordinates")
  geographic <- deployment_task(d / 100, d[1:4, ] / 100, c("x", "y"), crs = 4326)
  expect_error(knndm_design(d / 100, geographic, c("x", "y"), crs = 4326,
    cast_args = list(k = 3, clustering = "kmeans")), "requires hierarchical")
})

test_that("NNDM memberships and diagnostic distances agree with direct CAST and arithmetic", {
  skip_if_not_installed("CAST", minimum_version = "1.0.3")
  d <- cast_grid()
  points <- data.frame(x = c(105, 115, 125, 135), y = 5)
  target <- deployment_task(d, points, c("x", "y"), crs = 3857, mass = rep(2, 4))
  target <- attach_task_descriptors(target, "near", characterize_tasks(target, descriptor_neighbours))
  a <- nndm_design(d, target, c("x", "y"), crs = 3857, cast_args = list(min_train = 0.6))
  direct <- CAST::nndm(sf::st_as_sf(d, coords = c("x", "y"), crs = 3857),
    predpoints = sf::st_as_sf(points, coords = c("x", "y"), crs = 3857), min_train = 0.6)
  folds <- replay_validation_design(a)$partitions[[1]]
  info <- a$diagnostics$cast
  train <- unname(lapply(folds, `[[`, "train"))
  flag <- info$splits$positional_train_names
  train[flag] <- lapply(train[flag], function(i) stats::setNames(i, as.character(i)))
  expect_identical(train, direct$indx_train)
  expect_identical(unname(lapply(folds, `[[`, "test")), direct$indx_test)
  expect_identical(unname(info$excluded), direct$indx_exclude)
  expect_true(any(info$splits$n_excluded > 0L))
  distances <- vapply(folds, function(fold) {
    t <- fold$test
    r <- fold$train
    min(sqrt((d$x[t] - d$x[r])^2 + (d$y[t] - d$y[r])^2))
  }, numeric(1))
  expect_equal(info$tasks$realized_m, unname(distances))
  # All target rows lie to the east of the grid, five metres off its
  # nearest horizontal grid line. The four equally weighted quantiles
  # each correspond to four validation distances.
  target_distance <- sqrt((points$x - 30)^2 + 5^2)
  expect_equal(info$target$distance_m, target_distance)
  expect_equal(info$wasserstein_m, mean(abs(sort(distances) - rep(target_distance, each = 4))))
  expect_identical(info$target_provenance$origin, "attached")
  expect_identical(a$identity$schema, 2L)
  expect_identical(a$provenance$recorded$cast$split_fingerprints, a$splits$fingerprint)
  expect_identical(unserialize(serialize(a, NULL)), a)
  expect_identical(attach_task_descriptors(a, "verified", a$descriptors$cast_nn)$descriptors$verified,
                   a$descriptors$cast_nn)
})

test_that("kNNDM preserves the seeded backend folds and distinguishes random fallback", {
  skip_if_not_installed("CAST", minimum_version = "1.0.3")
  d <- cast_grid()
  target <- cast_target(d)
  before <- RNGkind()
  original <- if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) .Random.seed else NULL
  run <- function(...) knndm_design(d, target, c("x", "y"), crs = 3857,
    cast_args = list(k = 3), seed = 12L, ...)
  expect_no_warning(a <- suppressMessages(run()))
  expect_identical(RNGkind(), before)
  after <- if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) .Random.seed else NULL
  expect_identical(after, original)
  d_sf <- sf::st_as_sf(d, coords = c("x", "y"), crs = 3857)
  p_sf <- sf::st_as_sf(as.data.frame(target$locations$xy), coords = c("x", "y"), crs = 3857)
  backend <- with_design_seed(12L, suppressMessages(CAST::knndm(d_sf, predpoints = p_sf, k = 3)))
  folds <- replay_validation_design(a)$partitions[[1]]
  expect_identical(lapply(folds, `[[`, "train"), backend$indx_train)
  expect_identical(lapply(folds, `[[`, "test"), backend$indx_test)
  expect_identical(suppressMessages(run())$tasks, a$tasks)
  expect_true(all(vapply(a$partitions[[1]], function(fold) is_exclusion_membership(fold$train),
                         logical(1))))
  if (as.character(utils::packageVersion("CAST")) %in% c("1.0.3", "1.1.2")) {
    expect_identical(a$diagnostics$cast$status, "random_cv_fallback")
    expect_match(a$diagnostics$cast$backend$conditions$messages, "random CV")
    expect_error(suppressMessages(run(allow_fallback = FALSE)), "random_cv_fallback")

    far <- cast_target(d, far = TRUE)
    p_far <- sf::st_as_sf(as.data.frame(far$locations$xy), coords = c("x", "y"), crs = 3857)
    backend_far <- with_design_seed(12L, CAST::knndm(d_sf, predpoints = p_far, k = 3))
    expect_no_warning(b <- knndm_design(d, far, c("x", "y"), crs = 3857,
      cast_args = list(k = 3), seed = 12L, allow_fallback = FALSE))
    folds_far <- replay_validation_design(b)$partitions[[1]]
    expect_identical(b$diagnostics$cast$status, "optimized")
    expect_identical(lapply(folds_far, `[[`, "train"), backend_far$indx_train)
    expect_identical(lapply(folds_far, `[[`, "test"), backend_far$indx_test)
  }
})

test_that("CAST uses supplied ID remapping and diagnoses geographic distances in metres", {
  skip_if_not_installed("CAST", minimum_version = "1.0.3")
  d <- data.frame(x = 0:3, y = 0, id = letters[1:4])
  p <- data.frame(x = c(0.5, 2.5), y = 0)
  target <- deployment_task(d[4:1, ], p, c("x", "y"), id = "id", crs = 4326)
  expect_error(nndm_design(d, target, c("x", "y"), id = "id", crs = 4326,
    cast_args = list(phi = 0)), "remapping|reorder|order", ignore.case = TRUE)
  a <- nndm_design(d, target, c("x", "y"), id = "id", crs = 4326, allow_reorder = TRUE,
    cast_args = list(phi = 0))
  info <- a$diagnostics$cast
  expect_identical(info$distance$method, "spherical great-circle")
  expect_identical(info$backend$backend_distance$sf_use_s2, sf::sf_use_s2())
  expect_equal(info$tasks$realized_m, rep(6371010 * pi / 180, 4))
  expect_equal(info$target$distance_m, rep(6371010 * pi / 360, 2))
})

test_that("CAST reports distinguish the requested method from the returned partitions", {
  skip_if_not_installed("sf")
  d <- cast_grid()
  target <- cast_target(d)
  # Hold the folds constant so the installed CAST version cannot decide
  # which provenance cases get exercised. Use the real design constructor
  # to sign each record, including the effective parameter list.
  backend <- function(tpoints, predpoints, dist_space, k = 2L, min_train = .5) {
    list(indx_train = list(9:16, 1:8), indx_test = list(1:8, 9:16), q = grouping)
  }
  testthat::local_mocked_bindings(load_cast_backend = function(method) {
    list(fun = backend, version = version, space_argument = "dist_space")
  })
  version <- "1.0.3"
  grouping <- 2L
  n <- nndm_design(d, target, c("x", "y"), crs = 3857)
  k <- knndm_design(d, target, c("x", "y"), crs = 3857)
  version <- "2.0.0"
  unknown <- knndm_design(d, target, c("x", "y"), crs = 3857)
  grouping <- "random CV"
  fallback <- knndm_design(d, target, c("x", "y"), crs = 3857)
  for (design in list(n, k, unknown, fallback)) {
    info <- report_validation_design(design, NULL)
    cast <- design$provenance$recorded$cast
    expect_identical(info$settings$method, cast$method)
    expect_identical(info$settings$status, cast$status)
    expect_identical(info$settings$effective, cast$effective)
    expect_identical(info$settings$seed, cast$seed)
  }
  expect_identical(report_validation_design(n, NULL)$label, "NNDM (backend-returned partitions)")
  expect_identical(report_validation_design(k, NULL)$label, "kNNDM")
  expect_identical(report_validation_design(unknown, NULL)$label, "kNNDM (optimization unverified)")
  expect_identical(report_validation_design(fallback, NULL)$label, "Random k-fold cross-validation")

  # Altering even one setting invalidates the recorded generation fingerprint.
  fallback$provenance$recorded$cast$effective$k <- 3L
  stale <- report_validation_design(fallback, NULL)
  expect_identical(stale$label, "CAST provenance unverified")
  expect_identical(stale$state, "unknown")
  expect_null(stale$settings)
})

test_that("a saved NNDM run supports reporting, export and reassessment without refitting", {
  skip_if_not_installed("CAST", minimum_version = "1.0.3")
  d <- cast_grid()
  d$z <- d$x + d$y
  plan <- nndm_design(d, cast_target(d, far = TRUE), c("x", "y"), crs = 3857,
                      cast_args = list(min_train = .6))
  model <- model_spec(function(data) mean(data$z), response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  run <- run_validation(plan, model, seed = 41L)
  before <- estimate_performance(run, "mse")
  testthat::local_mocked_bindings(execute_model_split = function(...) stop("unexpected fit"),
                                 load_cast_backend = function(...) stop("unexpected resampling"))
  saved <- unserialize(serialize(run, NULL))
  info <- reproducibility_report(saved)$scientific$validation
  expect_match(info$label, "^NNDM")
  expect_identical(info$settings$effective, plan$provenance$recorded$cast$effective)
  out <- export_validation(saved, tempfile(), assessment = before)
  archive <- readRDS(file.path(out, "evidence.rds"))
  expect_identical(archive$predictions, run$predictions)
  after <- estimate_performance(archive$predictions$model, "mse", archive$weights)
  expect_identical(after$estimates, before$models$model$estimates)
})
