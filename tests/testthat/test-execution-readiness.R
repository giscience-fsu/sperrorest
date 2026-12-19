readiness_fixture <- function() {
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, fid = 21:26, z = 2 * (1:6))
  parts <- list(list(list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2)))
  design <- validation_design(d, c("x", "y"), id = "id", partitions = parts)
  list(data = d, design = design, parts = parts)
}

readiness_size <- function(x) {
  attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
}

readiness_weights <- function(f) {
  target <- deployment_task(f$data, f$data[5:6, ], c("x", "y"), id = "id", newid = "id", training = 1:4)
  weight_uniform(readiness_size(f$design), readiness_size(target))
}

readiness_membership <- function(f) {
  stats::setNames(list(list(train = letters[1:4], test = letters[5:6], fit = "planned"),
                       list(train = letters[3:6], test = letters[1:2], fit = "planned")),
                  f$design$splits$split_id)
}

readiness_model <- function() model_spec(stats::lm, formula = z ~ x,
  fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))))

readiness_rehash <- function(run, model, record) {
  x <- run$predictions[[model]]
  record$record_id <- prediction_record_id(record)
  x$records[[record$split$split_id]] <- record
  ids <- unname(vapply(x$records, function(r) r$record_id, character(1)))
  x$identity <- design_fingerprint("prediction-collection", prediction_payload(list(
    version = 1L, x$source, x$expected_coverage_id, ids)))
  run$predictions[[model]] <- x
  run$id <- validation_run_id(run$manifest, run$predictions)
  run
}

test_that("a completed job must match its model, split, versions and assigned streams", {
  f <- readiness_fixture()
  spec <- readiness_model()
  plan <- validation_execution_plan(f$design, list(first = spec, second = spec),
                                    seed = 41L, training_predictions = TRUE)
  context <- validation_local_context(plan)
  split <- f$design$splits$split_id
  job <- validation_job(plan, context, "first", split[1])
  other <- validation_job(plan, context, "second", split[2])
  mutations <- list(
    function(r) { r$execution$spec_id <- "wrong"; r },
    function(r) { r$execution$adapter_id <- "wrong"; r },
    function(r) { r$execution$package_versions[["stats"]] <- "0.0.0"; r },
    function(r) { r$execution$r_version <- "0.0.0"; r },
    function(r) { r$realized$rng$fit <- other$record$realized$rng$fit; r },
    function(r) { r$realized$rng$test <- other$record$realized$rng$test; r },
    function(r) { r$realized$rng$train <- other$record$realized$rng$train; r },
    function(r) { r$realized$fit$settings$split_id <- split[2]; r },
    function(r) { r$realized$fit$settings$stream <- other$record$realized$rng$fit; r })
  for (change in mutations) {
    bad <- job
    bad$record <- change(job$record)
    bad$record$record_id <- prediction_record_id(bad$record)
    expect_error(assemble_validation_run(plan, list(bad)), "validation manifest")
  }
  expect_error(assemble_validation_run(plan, list(modifyList(job, list(split = split[2])))), "validation manifest")
  expect_error(assemble_validation_run(plan, list(modifyList(job, list(model = "second")))), "validation manifest")
  expect_error(assemble_validation_run(plan, list(modifyList(job, list(manifest_id = "other run")))), "validation manifest")
  expect_equal(estimate_performance(assemble_validation_run(plan, list(other, job)), "mae",
    missing = "available")$estimates$estimate, c(0, 0), tolerance = 1e-12)
})

test_that("run accessors share manifest and live registry correspondence checks", {
  f <- readiness_fixture()
  run <- run_validation(f$design, readiness_model(), seed = 41L)
  weights <- readiness_weights(f)
  check_all <- function(bad, pattern) {
    expect_error(check_task_compatibility(bad, weights), pattern)
    expect_error(realized_task_design(bad), pattern)
    expect_error(estimate_performance(bad, "mae"), pattern)
  }
  stale <- run
  stale$manifest$models$model$configuration$spec_id <- "wrong"
  check_all(stale, "run identity")
  stale$manifest$id <- validation_manifest_id(stale$manifest)
  stale$id <- validation_run_id(stale$manifest, stale$predictions)
  check_all(stale, "model, adapter or software")
  bad <- run
  bad$predictions$model$expected_tasks$obs_id[1] <- "a"
  check_all(bad, "expected task coverage")
  record <- run$predictions$model$records[[1]]
  record$batches$test$tasks$observed[1] <- -1
  forged <- readiness_rehash(run, "model", record)
  expect_error(check_task_compatibility(forged, weights), "verified registry")
  expect_error(realized_task_design(forged), "verified registry")
  failed <- estimate_performance(forged, "mae")
  expect_match(failed$status$model$error$message, "verified registry")
  expect_null(failed$estimates)
  # The standalone collection can check its keyed structure but has no
  # registry against which to test this deliberately altered observation.
  expect_equal(estimate_performance(forged$predictions$model, "mae")$estimates$estimate, 11/4)

  member <- readiness_membership(f)
  rows <- data.frame(f$design$tasks[c("task_id", "obs_id")], prediction = c(9, 12, 1, 4))
  imported <- import_predictions(f$design, rows, "z", member, inputs = "unchanged")
  expect_equal(estimate_performance(imported, "mae")$estimates$estimate, .5)
  imported$manifest$inputs <- "unknown"
  imported$manifest$id <- validation_manifest_id(imported$manifest)
  imported$id <- validation_run_id(imported$manifest, imported$predictions)
  check_all(imported, "Imported prediction record")
})

test_that("worker initialization verifies the transported context and replays its streams", {
  f <- readiness_fixture()
  plan <- validation_execution_plan(f$design, readiness_model(), seed = 41L)
  bad <- plan
  bad$models$model <- model_spec(stats::lm, formula = z ~ fid)
  expect_error(validation_local_context(bad), "Model specifications")
  bad <- plan
  bad$context$design$registry$attributes$z[1] <- -1
  expect_error(validation_local_context(bad), "Inconsistent design")
  bad <- plan
  bad$manifest$models$model$versions[["stats"]] <- "0.0.0"
  bad$manifest$id <- validation_manifest_id(bad$manifest)
  expect_error(validation_local_context(bad), "local package versions")
  bad <- plan
  bad$manifest$rng$states[[1]]$model$test <- bad$manifest$rng$states[[2]]$model$test
  bad$manifest$id <- validation_manifest_id(bad$manifest)
  expect_error(validation_local_context(bad), "Assigned streams")
  context <- validation_local_context(unserialize(serialize(plan, NULL)))
  expect_true(environmentIsLocked(context$split_lookup))
  expect_identical(context$identity, plan$manifest$source)

  # A verified context continues to use its original declarations even
  # if the dispatch-side object is modified after initialization.
  split <- f$design$splits$split_id[1]
  bad$manifest$id <- plan$manifest$id
  expect_identical(validation_job(bad, context, "model", split)$record,
                   validation_job(plan, context, "model", split)$record)
})

test_that("two external fitting-weight sources must agree in occurrence order", {
  f <- readiness_fixture()
  member <- readiness_membership(f)
  member[[1]]$fit <- c(3L, 1L, 2L)
  member[[1]]$fit_weights <- c(3, 0, 2)
  rows <- data.frame(f$design$tasks[c("task_id", "obs_id")], prediction = c(9, 12, 1, 4))
  ingest <- function(m, predictions = rows, archive = 0:5) {
    import_external_predictions(f$design, predictions, "z", m, NULL, "external", NULL, "unchanged",
                                list(), backend_weights = archive)
  }
  member[[1]]$fit_weights <- c(2, 0, 1)
  valid <- ingest(member)
  expect_equal(valid$predictions$external$records[[1]]$realized$fit$settings$weights$positive, 2)
  bad <- member
  bad[[1]]$fit_weights <- c(2, 1, 0)
  expect_error(ingest(bad), "disagree with the backend evidence")
  bad[[1]]$fit_weights <- c(2, -1, 1)
  expect_error(ingest(bad), "finite nonnegative")
  bad[[1]]$fit_weights <- c(2, 0)
  expect_error(ingest(bad), "supplied fitting order")
  expect_error(ingest(member, archive = c(NA_real_, 1:5)), "finite nonnegative")

  only <- member[1L]
  only[[1L]]$fit_weights <- rep(0, 3)
  expect_error(ingest(only, rows[1:2, ], numeric(6)), "All-zero fitting weights")
  only[[1L]]$fit_phase <- list(status = "failed", error = "No positive weights")
  only[[1L]]$prediction_phase <- list(status = "not_run")
  failed <- ingest(only, rows[integer(), ], numeric(6))
  expect_identical(failed$predictions$external$records[[1]]$phases$fit$status, "failed")
  expect_equal(failed$predictions$external$records[[1]]$realized$fit$settings$weights$positive, 0)
  expect_false(any(failed$predictions$external$coverage$returned))
  # Even without saved rows a reported prediction success conflicts with
  # an explicitly failed fit.
  only[[1L]]$fit_weights <- c(2, 0, 1)
  only[[1L]]$prediction_phase <- list(status = "success")
  expect_error(ingest(only, rows[integer(), ]), "failed or unexecuted fit")
})

test_that("unavailable predictions and unresolved zero weights cannot hide a known size change", {
  f <- readiness_fixture()
  member <- readiness_membership(f)
  member[[1]]$fit <- 1:3
  member[[1]]$fit_weights <- c(0, 1, 1)
  member[[1]]$prediction_phase <- list(status = "failed", error = "No saved predictions")
  member[[2]]$effective <- "planned"
  tasks <- f$design$tasks[3:4, c("task_id", "obs_id")]
  run <- import_predictions(f$design, transform(tasks, prediction = c(1, 1)), "z", member)
  weights <- readiness_weights(f)
  expect_identical(check_task_compatibility(run, weights, compatibility = "assumed")$status,
                   c("incompatible", "confirmed"))
  out <- estimate_performance(run, "mae", list(target = weights), missing = "available",
                              compatibility = "assumed")
  expect_match(out$weight_conditions$external$target, "deviating")
  expect_equal(out$estimates$estimate, 2)
  expect_equal(out$estimates$expected_mass, 4)
})

test_that("support-dependent weights verify the scenario used to produce them", {
  f <- readiness_fixture()
  w <- function(width) list(plot = list(prediction = data.frame(
    task_id = f$design$tasks$task_id, width = rep(width, nrow(f$design$tasks)))))
  f$design$support <- w(2)
  target <- deployment_task(f$data, f$data[5:6, ], c("x", "y"), id = "id", newid = "id", training = 1:4,
    prediction_support = data.frame(obs_id = letters[5:6], width = c(2, 2)))
  desc <- function(batch, reference_model) {
    values <- descriptor_training_size(batch)
    values$values$training_occurrences <- as.numeric(batch$support$prediction$width)
    values
  }
  attr(desc, "sperrorest_dependencies") <- "support"
  attach <- function(x, scenario = NULL) attach_task_descriptors(x, "support",
    characterize_tasks(x, desc, version = "width-v1", support_scenario = scenario))
  weights <- weight_uniform(attach(f$design, "plot"), attach(target))
  run <- run_validation(f$design, readiness_model(), seed = 41L)
  expect_true(all(check_task_compatibility(run, weights)$admissible))
  expect_error(estimate_performance(run$predictions$model, "mae", list(target = weights)), "confirmed")
  expect_equal(estimate_performance(run$predictions$model, "mae", list(target = weights),
    compatibility = "assumed")$estimates$estimate, c(0, 0), tolerance = 1e-12)

  realized <- realized_task_design(run)
  rebuilt <- weight_uniform(attach(realized, "plot"), attach(target))
  expect_true(all(check_task_compatibility(run, rebuilt)$admissible))
  changed <- run
  changed$design$support <- w(4)
  expect_true(all(check_task_compatibility(changed, weights, compatibility = "assumed")$status ==
                  "incompatible"))
  expect_match(estimate_performance(changed, "mae", list(w = rebuilt),
    compatibility = "assumed")$weight_conditions$model$w, "support scenarios")
})

test_that("generated and model seeds replay their assignments and caller uniforms", {
  f <- readiness_fixture()
  spec <- function(seed = NULL, retain = character()) model_spec(function(data) runif(1),
    response = "z", seed = seed, retain = retain,
    pred_fun = function(object, newdata) object + runif(nrow(newdata)))
  set.seed(53)
  expected <- runif(1)
  set.seed(53)
  run <- run_validation(f$design, spec())
  expect_identical(runif(1), expected)
  expect_identical(run$manifest$rng$source, "generated")
  replay <- run_validation(f$design, spec(retain = "model"), seed = run$manifest$rng$master_seed)
  expect_identical(run$predictions, replay$predictions)
  models <- list(a = spec(4), b = spec(6))
  expect_error(run_validation(f$design, models), "Model seeds disagree")
  expect_identical(run_validation(f$design, models, seed = 41L)$manifest$rng$master_seed, 41L)
  plan <- validation_execution_plan(f$design, spec(4))
  expect_identical(validation_local_context(plan)$job_manifest$rng$source, "model")

  # Box--Muller retains the second normal of a pair outside .Random.seed.
  # The ordinary seed guarantee must not be interpreted as restoring that draw.
  with_validation_rng({
    RNGkind(normal.kind = "Box-Muller")
    set.seed(53)
    first <- rnorm(1)
    cached <- rnorm(1)
    set.seed(53)
    expect_identical(rnorm(1), first)
    state <- .Random.seed
    expect_error(with_validation_rng({ rnorm(1); stop("split failure") },
      plan$manifest$rng$states[[1]]$model$fit), "split failure")
    expect_identical(.Random.seed, state)
    expect_identical(RNGkind()[[2L]], "Box-Muller")
    expect_false(identical(rnorm(1), cached))
  })
})

test_that("native and attribute caches retain row correspondence and isolate edits", {
  skip_if_not_installed("sf")
  skip_if_not_installed("sp")
  skip_if_not_installed("terra")
  f <- readiness_fixture()
  fields <- c("x", "y")
  d <- f$data
  inputs <- list(data.frame = d, sf = sf::st_as_sf(d, coords = fields, crs = 3857),
    sp = sp::SpatialPointsDataFrame(sp::SpatialPoints(as.matrix(d[fields]),
      proj4string = sp::CRS(SRS_string = "EPSG:3857")), data = d[setdiff(names(d), fields)]),
    terra = terra::vect(d, geom = fields, crs = "EPSG:3857"))
  for (kind in names(inputs)) {
    design <- validation_design(inputs[[kind]], if (kind == "data.frame") fields else NULL,
      id = "id", partitions = f$parts, crs = if (kind == "data.frame") 3857 else NULL)
    spec <- model_spec(function(data) {
      attributes <- model_attributes(data)
      stopifnot(all(attributes$fid <= 26))
      data$fid <- attributes$fid + 100
      mean(attributes$z)
    }, response = "z", model_data = "native", pred_data = "attributes",
    pred_fun = function(object, newdata) {
      stopifnot(is.data.frame(newdata), all(newdata$fid <= 26))
      rep(object, nrow(newdata))
    })
    plan <- validation_execution_plan(design, spec, seed = 41L)
    ctx <- validation_local_context(unserialize(serialize(plan, NULL)))
    jobs <- lapply(design$splits$split_id, function(split) validation_job(plan, ctx, "model", split))
    recorded <- assemble_validation_run(plan, jobs)$predictions$model
    expect_equal(prediction_table(recorded)$tasks$prediction, c(5, 5, 9, 9))
    expect_equal(as.numeric(ctx$input_cache$attributes$fid), 21:26)
    expect_equal(as.numeric(model_attributes(ctx$input_cache$native)$fid), 21:26)
    bad <- plan
    if (kind == "terra") {
      points <- registry_native(bad$context$design$registry)
      points$fid <- points$fid + 1
      bad$context$design$registry$native <- terra::wrap(points)
    } else {
      bad$context$design$registry$native$fid <- d$fid + 1
    }
    expect_error(validation_local_context(bad), "Native model attributes")
  }
})

test_that("retained stable labels detect a map swap when outcomes are tied", {
  skip_if_not_installed("tune")
  d <- readiness_fixture()$data
  d$z[1:2] <- 3
  split <- rsample::make_splits(list(analysis = 1:4, assessment = 5:6), d)
  set.seed(41)
  fit <- tune::fit_resamples(parsnip::set_engine(parsnip::linear_reg(), "lm"), z ~ x,
    resamples = rsample::manual_rset(list(split), "Fold1"),
    control = tune::control_resamples(save_pred = TRUE))
  map <- data.frame(row_id = seq_len(nrow(d)), obs_id = d$id)
  expect_s3_class(import_tidymodels(fit, d, map, "z", c("x", "y"), id = "id"), "sperrorestrun")
  map$obs_id[1:2] <- rev(map$obs_id[1:2])
  expect_error(import_tidymodels(fit, d, map, "z", c("x", "y"), id = "id"), "stable IDs")
})

test_that("a transformed eligibility-only descriptor can invalidate calibration reuse", {
  f <- readiness_fixture()
  d <- transform(f$data, band = factor(rep(c("a", "b"), 3)))
  d$fid[5] <- NA_integer_
  design <- validation_design(d, c("x", "y"), id = "id", partitions = f$parts,
                              predictors = c("band", "fid"))
  target <- deployment_task(d, d[1:2, ], c("x", "y"), id = "id", newid = "id",
                             training = 3:6, predictors = c("band", "fid"))
  describe <- function(x) {
    for (column in c("band", "fid")) {
      x <- attach_task_descriptors(x, column,
        characterize_tasks(x, descriptor_predictors, descriptor_args = list(columns = column)))
    }
    x
  }
  weights <- weight_calibration(describe(design), describe(target), features = c(band = "category"),
                                missing = "complete")
  expect_identical(weights$weights$eligible, c(FALSE, TRUE, TRUE, TRUE))
  spec <- model_spec(stats::lm, formula = z ~ x,
    preprocess = list(effect = "algorithm_only", apply = function(data, state, role, tasks) {
      if (role == "test") {
        data$fid[is.na(data$fid)] <- 99L
      }
      list(data = data, rows = seq_len(nrow(data)))
    }))
  run <- run_validation(design, spec, seed = 41L)
  result <- check_task_compatibility(run, weights, compatibility = "assumed")
  expect_true(any(result$status == "incompatible" & grepl("fid", result$reason)))
  out <- estimate_performance(run, "mae", list(target = weights), compatibility = "assumed")
  expect_match(out$weight_conditions$model$target, "Transformed descriptor predictors: fid")
})

test_that("legacy and explicit modern AUROC retain their documented event conventions", {
  binary <- performance_reference()$binary
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = binary$obs[c(1, 4, 1:4)])
  design <- validation_design(d, c("x", "y"), id = "id",
    partitions = list(list(train = 1:2, test = 3:6)))
  rows <- data.frame(design$tasks[c("task_id", "obs_id")], prediction = binary$score)
  member <- stats::setNames(list(list(train = letters[1:2], test = letters[3:6])),
                            design$splits$split_id)
  run <- import_predictions(design, rows, "z", member, metadata = list(
    kind = "probability", event_level = "case", class_levels = c("well", "case")))
  expect_equal(err_default(binary$obs, binary$score)$auroc, 1/8)
  expect_equal(estimate_performance(run, "auroc")$estimates$estimate, 7/8)
})
