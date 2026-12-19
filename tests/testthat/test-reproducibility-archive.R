archive_fixture <- function(path = NULL) {
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = (1:6)^2,
    band = factor(rep(c("a", "b"), 3)), private_marker = "TRAINING_DATA_ONLY")
  design <- validation_design(d, c("x", "y"), id = "id", predictors = "band",
    partitions = lapply(1:3, function(i) {
      test <- 2L * i + c(-1L, 0L)
      list(train = setdiff(1:6, test), test = test)
    }))
  model <- model_spec(function(data) 0, response = "z", retain = "model",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  run <- run_validation(design, model, seed = 41L, execution = if (!is.null(path)) {
    list(storage = list(path = path, jobs = 1L, implementation = "archive-fixture-v1"))
  })
  list(data = d, design = design, run = run)
}

archive_weights <- function(f) {
  target <- deployment_task(f$data, f$data[5:6, ], c("x", "y"),
    id = "id", predictors = "band", mass = c(1, 3))
  attach <- function(x) attach_task_descriptors(x, "band", characterize_tasks(
    x, descriptor_predictors, list(columns = "band")))
  list(target = weight_calibration(attach(f$design), attach(target)))
}

archive_sha <- function(file) digest::digest(file, algo = "sha256", file = TRUE, serialize = FALSE)

test_that("a compact weighted support archive can be reassessed in an independent R process", {
  f <- archive_fixture()
  w <- archive_weights(f)
  scenario <- list(target = "latent_reference", unit = "m", assumptions = "conditional_moments",
    measurement_error_variance = .1)
  a <- estimate_performance(f$run, "mse", w, support = scenario)
  expect_true("target" %in% a$estimates$solution)
  report <- reproducibility_report(f$run, w, a)
  expect_identical(report$status[["data_sources"]], "missing")
  expect_equal(report$coverage$expected, 6)
  expect_output(print(report), "Reproducibility evidence")
  out <- export_validation(f$run, tempfile(), w, a)
  files <- utils::read.csv(file.path(out, "checksums.csv"))
  expect_identical(unname(vapply(file.path(out, files$file), archive_sha, character(1))), files$sha256)
  expect_false(file.exists(file.path(out, "artifacts.rds")))
  expect_true(file.exists(file.path(out, "support-estimates.csv")))
  saved <- readRDS(file.path(out, "evidence.rds"))
  expect_false(any(c("observations", "run", "artifacts") %in% names(saved)))
  expect_identical(saved$predictions, f$run$predictions)
  source <- validation_worker_source()
  replay <- function(source, file, scenario) {
    if (source$source) pkgload::load_all(source$path, quiet = TRUE, helpers = FALSE) else {
      loadNamespace("sperrorest", lib.loc = dirname(source$path))
    }
    saved <- readRDS(file)
    list(pid = Sys.getpid(), assessment = sperrorest::estimate_performance(
      saved$predictions$model, "mse", saved$weights, support = scenario))
  }
  environment(replay) <- baseenv()
  file <- file.path(out, "evidence.rds")
  previous <- future::plan(future::multisession, workers = I(1L))
  on.exit(future::plan(previous), add = TRUE)
  answer <- future::value(future::future(replay(source, file, scenario),
    globals = list(replay = replay, source = source, file = file, scenario = scenario)))
  expect_false(identical(answer$pid, Sys.getpid()))
  expect_equal(answer$assessment$estimates, a$models$model$estimates)
  expect_equal(answer$assessment$support_adjusted$estimates, a$models$model$support_adjusted$estimates)
  full <- export_validation(f$run, tempfile(), w, a, include = c("design", "observations"))
  retained <- readRDS(file.path(full, "evidence.rds"))
  expect_identical(estimate_performance(retained$run, "mse", retained$weights, support = scenario), a)
  expect_error(reproducibility_report(f$run, assessment = a), "original named weight")
  modified <- a
  modified$models$model$estimates$estimate[1] <- -1
  expect_error(export_validation(f$run, tempfile(), w, modified), "fingerprint")
  writeLines("damage", file.path(out, "report.txt"))
  expect_false(identical(archive_sha(file.path(out, "report.txt")), files$sha256[files$file == "report.txt"]))
})

test_that("a historical snapshot binds exact scientific records and recorded implementation", {
  store <- tempfile()
  f <- archive_fixture(store)
  checkpoints <- sort(list.files(store, pattern = "\\.rds$"))
  id <- substr(checkpoints[2L], 10L, 73L)
  snapshot <- read_validation_run(store, id)
  expect_warning(a <- estimate_performance(snapshot, "mse", missing = "available"), "may be biased")
  r <- reproducibility_report(snapshot, assessment = a)
  expect_true(r$incomplete)
  expect_identical(r$implementation$implementation, "archive-fixture-v1")
  expect_identical(r$snapshot$snapshot_id, id)
  expect_equal(r$estimates$retained_mass, 2)
  expect_error(reproducibility_report(f$run, assessment = a), "does not match")
  out <- export_validation(snapshot, tempfile(), assessment = a, include = c("design", "observations"))
  saved <- readRDS(file.path(out, "evidence.rds"))
  expect_identical(saved$snapshot_id, id)
  expect_null(saved$run$design$registry$native)
  expect_null(saved$run$artifacts)
  expect_warning(replayed <- estimate_performance(saved$run, "mse", missing = "available"), "may be biased")
  expect_identical(replayed, a)
})

test_that("imports preserve declared provenance and export options are explicit", {
  f <- archive_fixture()
  f$design$provenance$declared$data_sources <- list(source = list(title = "Declared source"))
  tasks <- f$design$tasks
  members <- stats::setNames(lapply(1:3, function(i) {
    target <- tasks$obs_id[tasks$split_id == f$design$splits$split_id[i]]
    list(train = setdiff(f$data$id, target), test = target)
  }), f$design$splits$split_id)
  rows <- data.frame(tasks[c("task_id", "obs_id")], prediction = 0)
  run <- import_predictions(f$design, rows, "z", members,
    provenance = list(environment = list(R = "4.3.2")))
  report <- reproducibility_report(run)
  expect_identical(report$status[["original_environment"]], "declared")
  expect_identical(report$status[["data_sources"]], "declared")
  expect_null(report$rng)
  expect_error(export_validation(run, tempfile(), include = "design"), "requires observations")
  out <- export_validation(run, tempfile(), include = "observations")
  expect_identical(readRDS(file.path(out, "evidence.rds"))$observations$attributes$private_marker,
    f$data$private_marker)
  artifacts <- export_validation(f$run, tempfile(), include = c("design", "observations", "native", "artifacts"))
  expect_false(is.null(readRDS(file.path(artifacts, "evidence.rds"))$run$design$registry$native))
  expect_length(readRDS(file.path(artifacts, "artifacts.rds"))$models$model, 3)
  expect_error(export_validation(run, out), "already exists")
  path <- tempfile()
  testthat::local_mocked_bindings(publish_validation_file = function(...) stop("simulated publication failure"))
  expect_error(export_validation(run, path), "simulated publication failure")
  expect_false(file.exists(path))
  another <- tempfile()
  testthat::local_mocked_bindings(validation_transport = function(...) warning("simulated write warning"))
  expect_error(export_validation(run, another), "simulated write warning")
  expect_false(file.exists(another))
})