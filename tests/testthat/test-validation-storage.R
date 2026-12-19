storage_design <- function() {
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = (1:6)^2)
  parts <- lapply(1:3, function(i) {
    test <- 2L * i + c(-1L, 0L)
    list(train = setdiff(1:6, test), test = test)
  })
  validation_design(d, c("x", "y"), id = "id", partitions = parts)
}

storage_model <- function(retain = character()) {
  model_spec(function(data) 0, response = "z", retain = retain,
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
}

storage_files <- function(path) sort(list.files(path, pattern = "\\.rds$", full.names = TRUE))

test_that("a published prefix preserves coverage and completion flushes the tail", {
  design <- storage_design()
  path <- tempfile()
  counts <- list()
  hook <- function(event) {
    if (event$type == "record_accepted") {
      read <- read_validation_store(path)
      counts[[length(counts) + 1L]] <<- read
    }
  }
  ordinary <- run_validation(design, storage_model(), seed = 41L)
  persisted <- sperrorest(design = design, models = storage_model(), seed = 41L,
    execution = list(logging = "detailed", hook = hook, storage = list(path = path, jobs = 2L)))
  restored <- read_validation_store(path)
  expect_length(persisted$operations$hook_conditions, 0L)
  expect_equal(vapply(counts, function(x) sum(x$predictions$model$coverage$recorded), numeric(1)), c(0, 4, 4))
  expect_identical(counts[[2L]]$storage$status, "partial")
  expect_warning(partial <- estimate_performance(counts[[2L]], "mae", missing = "available")$estimates,
                 "may be biased")
  expect_equal(c(partial$estimate, partial$expected_mass, partial$retained_mass), c(7.5, 6, 4))
  expect_true(is.na(estimate_performance(counts[[2L]], "mae")$estimates$estimate))
  expect_identical(restored$id, ordinary$id)
  expect_identical(restored$predictions, persisted$predictions)
  expect_identical(restored$operations, persisted$operations)
  expect_identical(restored$storage, persisted$storage)
  expect_length(storage_files(path), 4L)
  expect_equal(estimate_performance(restored, "mae")$estimates$estimate, 91 / 6)
  expect_false("storage" %in% names(ordinary))
  expect_error(run_validation(design, storage_model(), seed = 42L,
    execution = list(storage = list(path = path))), "Use a new path")
  expect_error(run_validation(design, storage_model(), execution = list(storage = list(path = tempfile(), jobs = 0))),
    "positive integer")
})

test_that("elapsed publication supports multisession and explicitly requested artifacts", {
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  design <- storage_design()
  p <- tempfile()
  m <- storage_model("model")
  run <- run_validation(design, m, seed = 41L, execution = list(backend = "future", batch_size = 1L,
    storage = list(path = p, seconds = 0)))
  restored <- read_validation_store(p)
  expect_identical(run$scheduling$backend, "future")
  expect_identical(run$id, run_validation(design, m, seed = 41L)$id)
  expect_length(storage_files(p), 5L)
  expect_identical(restored$predictions, run$predictions)
  expect_identical(restored$operations, run$operations)
  expect_identical(restored$artifacts, run$artifacts)
  expect_true(all(vapply(restored$artifacts$model, function(a) identical(a$model, 0), logical(1))))
  expect_length(Filter(function(x) x$role == "worker", restored$operations$processes), 2L)
})

working_storage <- function(path, jobs = 1L) {
  plan <- validation_execution_plan(storage_design(), storage_model(), seed = 11L)
  out <- new_validation_collector(plan)
  out$operations <- new_validation_operations(plan$manifest)
  out$store <- open_validation_store(out, validation_storage_options(list(path = path, jobs = jobs)))
  context <- validation_local_context(plan, transported = FALSE)
  made <- lapply(plan$context$design$splits$split_id, function(split) validation_job(plan, context, "model", split))
  list(collector = out, jobs = made)
}

test_that("the reader ignores unfinished files and detects checksum and record mismatch", {
  path <- tempfile()
  setup <- working_storage(path)
  collector <- setup$collector
  receive_validation_job(collector, "1", list(job = setup$jobs[[1L]]))
  writeLines("unfinished", file.path(path, ".writing-elsewhere"))
  partial <- read_validation_store(path)
  expect_equal(sum(partial$predictions$model$coverage$recorded), 2L)
  files <- storage_files(path)
  bytes <- readBin(files[2L], "raw", n = file.size(files[2L]))
  writeBin(c(bytes, as.raw(1L)), files[2L])
  expect_error(read_validation_store(path), "checksum mismatch")

  forged <- working_storage(tempfile())
  value <- forged$jobs[[1L]][c("record", "phases", "artifacts", "instance")]
  value$record$record_id <- "modified"
  write_validation_chunk(forged$collector$store, "records", list(jobs = list("1" = value),
    environments = list(), processes = list()))
  expect_error(read_validation_store(forged$collector$store$path), "modified prediction split record")
})

test_that("a contradictory published return is excluded and identical returns keep one record", {
  path <- tempfile()
  setup <- working_storage(path)
  collector <- setup$collector
  first <- setup$jobs[[1L]]
  receive_validation_job(collector, "1", list(job = first))
  receive_validation_job(collector, "1", list(job = first))
  expect_equal(sum(read_validation_store(path)$predictions$model$coverage$recorded), 2L)
  wrong <- first
  wrong$record$realized$fit$settings$backend$test_evidence <- 3
  wrong$record$record_id <- prediction_record_id(wrong$record)
  receive_validation_job(collector, "1", list(job = wrong))
  receive_validation_job(collector, "2", list(job = setup$jobs[[2L]]))
  read <- read_validation_store(path)
  expect_identical(read$scheduling$failures[["1"]]$stage, "contradictory_return")
  expect_identical(read$scheduling$duplicate_returns, 1L)
  expect_identical(read$id, finish_validation_run(collector)$id)
  expect_equal(sum(read$predictions$model$coverage$recorded), 2L)
})

test_that("publication errors escape receipt handling and preserve valid prefixes", {
  path <- tempfile()
  setup <- working_storage(path)
  collector <- setup$collector
  first <- setup$jobs[[1L]]
  receive_validation_job(collector, "1", list(job = first))
  other <- setup$jobs[[2L]]
  receive_validation_job(collector, "2", list(job = other))
  old <- storage_files(path)

  original <- write_validation_chunk
  testthat::local_mocked_bindings(write_validation_chunk = function(store, kind, value) {
    if (kind == "resolution") {
      validation_publication_error("simulated rename failure")
    }
    original(store, kind, value)
  })
  wrong <- first
  wrong$record$realized$fit$settings$backend$test_evidence <- 3
  wrong$record$record_id <- prediction_record_id(wrong$record)
  expect_error(receive_validation_job(collector, "1", list(job = wrong)),
    "simulated rename failure", class = "sperrorest_publication_error")
  expect_true(all(old %in% storage_files(path)))
  partial <- read_validation_store(path)
  expect_identical(partial$scheduling$failures[["1"]]$stage, "publication_review_pending")
  expect_identical(partial$predictions$model$records[[1L]], other$record)
  expect_identical(partial$storage$status, "partial")
})

test_that("one directory grants publication to one writer", {
  path <- tempfile()
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  marker <- function(path) dir.create(path, showWarnings = FALSE)
  first <- future::future(marker(path))
  second <- future::future(marker(path))
  expect_equal(sum(future::value(first), future::value(second)), 1L)
  expect_error(run_validation(storage_design(), storage_model(),
    execution = list(storage = list(path = path))), "Use a new path")
})

test_that("a published run retains both record schemas without normalizing them", {
  d <- data.frame(x = seq_len(24), y = 0, z = seq_len(24))
  design <- validation_design(d, c("x", "y"), partitions = list(
    list(train = 1:22, test = 23:24), list(train = 2:24, test = 1L)))
  prepare <- function(data, tasks) {
    slots <- seq_len(nrow(tasks))
    if (1L %in% data$x) {
      slots <- slots[-2L]
    }
    list(data = data[slots, , drop = FALSE], rows = slots)
  }
  spec <- model_spec(function(data) mean(data$z), response = "z", prepare = prepare,
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))),
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  path <- tempfile()
  run <- run_validation(design, spec, seed = 41L, execution = list(storage = list(path = path)))
  read <- read_validation_store(path)
  records <- read$predictions$model$records
  expect_identical(unname(vapply(records, "[[", integer(1), "version")), c(2L, 1L))
  expect_identical(records, run$predictions$model$records)
  expected <- abs(c(23, 24, 1) - rep(c(mean((1:22)[-2L]), mean(2:24)), c(2, 1)))
  expect_equal(estimate_performance(read, "mae")$estimates$estimate, mean(expected))
})

test_that("the private store reader preserves imported record identity", {
  design <- storage_design()
  splits <- design$splits$split_id
  parts <- lapply(seq_along(splits), function(i) {
    fold <- planned_fold(design, i)
    list(train = design$registry$obs_id[fold$train], test = design$registry$obs_id[fold$test])
  })
  rows <- data.frame(design$tasks[c("task_id", "obs_id")], prediction = 1)
  imported <- import_predictions(design, rows, "z", stats::setNames(parts, splits))
  collector <- new_validation_collector(list(context = prediction_context(design, "z"),
    manifest = imported$manifest, models = list(external = NULL)))
  collector$operations <- new_validation_operations(imported$manifest)
  collector$operations$attempt_id <- imported$attempt_id
  path <- tempfile()
  collector$store <- open_validation_store(collector, validation_storage_options(list(path = path)))
  for (i in seq_along(splits)) {
    record <- imported$predictions$external$records[[i]]
    expect_identical(accept_validation_job(collector, list(manifest_id = imported$manifest$id,
      model = "external", split = splits[i], record = record, phases = record$phases,
      artifacts = list(), instance = NULL)), "accepted")
  }
  flush_validation_store(collector, force = TRUE)
  read <- read_validation_store(path)
  expect_identical(read$id, imported$id)
  expect_identical(read$predictions, imported$predictions)
  expect_equal(estimate_performance(read, "mae")$estimates$estimate, 85 / 6)
})
