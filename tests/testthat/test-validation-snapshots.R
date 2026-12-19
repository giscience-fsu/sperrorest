snapshot_design <- function() {
  d <- data.frame(x = 1:10, y = 0, z = (1:10)^2)
  parts <- lapply(1:5, function(i) {
    test <- 2L * i + c(-1L, 0L)
    list(train = setdiff(1:10, test), test = test)
  })
  validation_design(d, c("x", "y"), partitions = parts)
}

snapshot_model <- function() {
  model_spec(function(data) stats::runif(1), response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
}

test_that("a budget stops dispatch without reducing the expected assessment mass", {
  d <- snapshot_design()
  model <- snapshot_model()
  path <- tempfile()
  options <- list(storage = list(path = path, jobs = 100L, implementation = "test-v1"),
                  budget = list(jobs = 2L))
  stopped <- sperrorest(design = d, models = model, seed = 41L, execution = options)
  expect_identical(stopped$storage$attempt$status, "budget_stopped")
  expect_identical(stopped$storage$attempt$reason, "jobs")
  expect_identical(stopped$storage$attempt$outstanding_jobs, 0L)
  expect_identical(stopped$storage$jobs$unstarted, c(FALSE, FALSE, TRUE, TRUE, TRUE))
  expect_equal(stopped$storage$coverage$expected_mass, 10)
  expect_equal(stopped$storage$coverage$primary_available_mass, 4)
  expect_identical(read_validation_run(path)$storage, stopped$storage)
  expect_true(is.na(estimate_performance(stopped, "mae")$estimates$estimate))
  expect_warning(assessed <- estimate_performance(stopped, "mae", missing = "available"),
                 "may be biased")
  tasks <- prediction_table(stopped$predictions$model)$tasks
  expect_equal(assessed$estimates$estimate, mean(abs(tasks$prediction[1:4] - (1:4)^2)))
  expect_equal(assessed$estimates$expected_mass, 10)
  expect_equal(assessed$estimates$retained_mass, 4)
  expect_output(print(stopped), "budget_stopped")

  options$storage$resume <- TRUE
  options$budget <- list(jobs = 1L)
  later <- run_validation(d, model, execution = options)
  expect_equal(later$storage$coverage$primary_available_mass, 6)
  expect_equal(later$storage$attempt$dispatched_jobs, 1)
  expect_identical(read_validation_run(path, stopped$storage$snapshot_id)$storage, stopped$storage)
  options$budget <- NULL
  full <- run_validation(d, model, execution = options)
  reference <- run_validation(d, model, seed = 41L)
  expect_identical(full$id, reference$id)
  expect_identical(full$predictions, reference$predictions)
  expect_identical(read_validation_run(path)$id, full$id)

  empty <- run_validation(d, model, execution = list(budget = list(jobs = 0)))
  expect_identical(empty$scheduling$attempt$status, "budget_stopped")
  expect_length(empty$predictions$model$records, 0L)
  expect_error(run_validation(d, model, execution = list(budget = list(jobs = 1.5))),
               "nonnegative integer")
  expect_error(run_validation(d, model, execution = list(budget = list(seconds = Inf))),
               "finite nonnegative")
})

test_that("parallel dispatch truncates batches and a soft deadline drains outstanding results", {
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  d <- snapshot_design()
  model <- snapshot_model()
  path <- tempfile()
  capped <- run_validation(d, model, seed = 41L, execution = list(backend = "future", batch_size = 2L,
    budget = list(jobs = 3L)))
  expect_identical(capped$scheduling$backend, "future")
  expect_equal(vapply(capped$scheduling$batches, function(x) x$jobs, numeric(1)), c(2, 1))
  expect_equal(length(capped$predictions$model$records), 3L)

  clock <- 10
  testthat::local_mocked_bindings(validation_dispatch_clock = function() clock)
  hook <- function(event) {
    if (event$type == "batch_dispatched" && event$batch == 2L) {
      clock <<- 16
    }
  }
  stopped <- run_validation(d, model, seed = 41L, execution = list(backend = "future", batch_size = 1L,
    budget = list(seconds = 5), storage = list(path = path, jobs = 100L),
    logging = "summary", hook = hook))
  expect_identical(stopped$storage$attempt$reason, "seconds")
  expect_equal(stopped$storage$attempt$elapsed_seconds, 6)
  expect_equal(stopped$storage$attempt$dispatched_jobs, 2)
  expect_equal(stopped$storage$coverage$primary_available_mass, 4)
  expect_length(stopped$scheduling$batches, 2L)
  expect_true(all(vapply(stopped$scheduling$batches, function(x) {
    identical(x$worker$bootstrap_s >= 0, TRUE)
  }, logical(1))))
  expect_identical(read_validation_run(path)$predictions, stopped$predictions)
  expect_identical(stopped$predictions$model$records, capped$predictions$model$records[1:2])
})

test_that("another R process reads a stable prefix with writer ownership still held", {
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  path <- tempfile()
  source <- validation_worker_source()
  # Pass a base closure so pkgload can explicitly initialize the checkout.
  inspect <- function(path, source) {
    if (source$source) {
      pkgload::load_all(source$path, quiet = TRUE, helpers = FALSE)
    } else {
      loadNamespace("sperrorest", lib.loc = dirname(source$path))
    }
    location <- normalizePath(getNamespaceInfo(asNamespace("sperrorest"), "path"), winslash = "/")
    run <- sperrorest::read_validation_run(path)
    list(pid = Sys.getpid(), path = location, version = as.character(getNamespaceVersion("sperrorest")),
      owned = dir.exists(file.path(path, ".writer")), storage = run$storage,
      score = sperrorest::estimate_performance(run, "mae")$estimates$estimate)
  }
  environment(inspect) <- baseenv()
  prefix <- NULL
  hook <- function(event) {
    if (event$type == "record_accepted" && is.null(prefix)) {
      job <- future::future(inspect(path, source),
        globals = list(inspect = inspect, path = path, source = source), seed = TRUE)
      prefix <<- future::value(job)
    }
  }
  full <- run_validation(snapshot_design(), snapshot_model(), seed = 82L,
    execution = list(logging = "detailed", hook = hook, storage = list(path = path, jobs = 1L)))
  expect_length(full$operations$hook_conditions, 0)
  expect_false(identical(prefix$pid, Sys.getpid()))
  expect_identical(prefix$path, source$path)
  expect_identical(prefix$version, source$version)
  expect_true(prefix$owned)
  expect_identical(prefix$storage$attempt$status, "open")
  expect_true(all(is.na(prefix$storage$jobs$unstarted)))
  expect_equal(prefix$storage$coverage$primary_available_mass, 2)
  expect_true(is.na(prefix$score))
  expect_identical(read_validation_run(path, prefix$storage$snapshot_id)$storage, prefix$storage)
  writeLines("unfinished", file.path(path, ".writing-orphan"))
  expect_identical(read_validation_run(path)$id, full$id)
  final <- sort(list.files(path, pattern = "\\.rds$", full.names = TRUE))
  writeLines("damaged", tail(final, 1L))
  expect_error(read_validation_run(path), "checksum mismatch")
  expect_identical(read_validation_run(path, prefix$storage$snapshot_id)$storage, prefix$storage)
  expect_error(read_validation_run(path, paste(rep("a", 64), collapse = "")), "does not select")
})

test_that("historical snapshots distinguish accepted, reviewed, quarantined and replaced records", {
  d <- snapshot_design()
  model <- snapshot_model()
  path <- tempfile()
  plan <- validation_execution_plan(d, model, seed = 11L)
  collector <- new_validation_collector(plan)
  collector$operations <- new_validation_operations(plan$manifest)
  log <- collector$operations
  log$parent <- register_validation_environment(log,
    validation_environment(c("future", "parallel", plan$dependencies),
      validation_spatial_packages(d$registry), role = "parent"))
  opts <- list(path = path, jobs = 1L, implementation = "test-v1")
  store <- open_validation_store(collector, validation_storage_options(opts))
  job <- validation_job(plan, validation_local_context(plan, transported = FALSE),
    "model", d$splits$split_id[1L])
  receive_validation_job(collector, "1", list(job = job))
  accepted <- read_validation_run(path)
  review <- list(key = "1", record_id = job$record$record_id)
  write_validation_chunk(store, "review", review)
  reviewed <- read_validation_run(path)
  write_validation_chunk(store, "resolution", c(review, list(action = "quarantine")))
  quarantined <- read_validation_run(path)
  release_validation_writer(store$lock)

  opts$resume <- TRUE
  expect_error(run_validation(d, model, execution = list(storage = opts)), "Explicit retry required")
  opts$retry <- list(model = job$split)
  retried <- run_validation(d, model, execution = list(storage = opts, budget = list(jobs = 1L)))
  # The manifest's first key is the retry and is eligible for this attempt.
  expect_identical(retried$storage$jobs$state[1L], "success")
  expect_identical(retried$storage$jobs$record_id[1L], accepted$storage$jobs$record_id[1L])
  expect_identical(reviewed$storage$jobs$state[1L], "unresolved_review")
  expect_identical(quarantined$storage$jobs$state[1L], "quarantined")
  expect_true(is.na(reviewed$storage$jobs$record_id[1L]))
  for (snapshot in list(accepted, reviewed, quarantined)) {
    expect_identical(read_validation_run(path, snapshot$storage$snapshot_id)$storage, snapshot$storage)
  }
})

test_that("durable terminal and scientific phase statuses stay distinct", {
  d <- snapshot_design()
  model <- model_spec(function(data) {
    if (!1L %in% data$x) stop("fit failed")
    1
  }, response = "z", pred_fun = function(object, newdata) {
    if (3L %in% newdata$x) stop("prediction failed")
    rep(object, nrow(newdata))
  })
  path <- tempfile()
  opts <- list(path = path, jobs = 1L, implementation = "test-v1")
  hook <- function(event) {
    if (event$type == "record_accepted") {
      stop(structure(list(message = "stop test", call = NULL), class = c("interrupt", "condition")))
    }
  }
  result <- tryCatch(run_validation(d, model, seed = 1L, execution = list(storage = opts,
    logging = "detailed", hook = hook)), interrupt = identity)
  expect_s3_class(result, "interrupt")
  interrupted <- read_validation_run(path)
  expect_identical(interrupted$storage$attempt$status, "interrupted")
  expect_identical(interrupted$storage$jobs$state[1:2], c("fit_failed", "unreturned"))
  expect_true(is.na(interrupted$storage$attempt$outstanding_jobs))
  opts$resume <- TRUE
  resumed <- run_validation(d, model, execution = list(storage = opts))
  expect_identical(resumed$storage$jobs$state[1:3], c("fit_failed", "prediction_failed", "success"))
  expect_identical(resumed$storage$attempt$status, "complete")
})

test_that("a reported infrastructure error closes an attempt without inventing results", {
  d <- snapshot_design()
  model <- snapshot_model()
  path <- tempfile()
  testthat::local_mocked_bindings(validation_local_context = function(...) {
    stop("simulated context failure")
  })
  expect_error(run_validation(d, model, execution = list(storage = list(path = path))),
               "simulated context failure")
  result <- read_validation_run(path)
  expect_identical(result$storage$attempt$status, "computationally_failed")
  expect_equal(result$storage$attempt$dispatched_jobs, 0)
  expect_true(all(result$storage$jobs$state == "unreturned"))
  expect_equal(result$storage$coverage$expected_mass, 10)
})
