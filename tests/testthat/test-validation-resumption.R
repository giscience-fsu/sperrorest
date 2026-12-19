resume_design <- function() {
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = (1:6)^2)
  parts <- lapply(1:3, function(i) {
    test <- 2L * i + c(-1L, 0L)
    list(train = setdiff(1:6, test), test = test)
  })
  validation_design(d, c("x", "y"), id = "id", partitions = parts)
}

resume_options <- function(path, resume = FALSE, ..., implementation = "analysis-revision-1") {
  list(path = path, resume = resume, implementation = implementation, ...)
}

resume_files <- function(path) sort(list.files(path, pattern = "\\.rds$", full.names = TRUE))

resume_stop <- function(event) {
  if (event$type == "record_accepted") {
    stop(structure(list(message = "test interruption", call = NULL), class = c("interrupt", "condition")))
  }
}

test_that("a resumed attempt executes only unpublished jobs with their original RNG states", {
  d <- resume_design()
  fits <- 0L
  model <- model_spec(function(data) {
    fits <<- fits + 1L
    stats::runif(1)
  }, response = "z", retain = "model", pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  set.seed(69L)
  rng <- .Random.seed
  path <- tempfile()
  stopped <- tryCatch(run_validation(d, model, seed = 41L, execution = list(logging = "detailed",
    hook = resume_stop, storage = resume_options(path, jobs = 1L))), interrupt = identity)
  expect_s3_class(stopped, "interrupt")
  expect_false(dir.exists(file.path(path, ".writer")))
  first <- read_validation_store(path)
  expect_equal(sum(first$predictions$model$coverage$recorded), 2)
  expected <- lapply(first$manifest$rng$states[d$splits$split_id], function(split) {
    with_validation_rng(stats::runif(1), split$model$fit)
  })
  continued <- sperrorest(design = d, models = model, execution = list(logging = "summary",
    storage = resume_options(path, resume = TRUE, jobs = 90L, seconds = 0)))
  expect_identical(fits, 3L)
  expect_equal(continued$scheduling$dispatched_jobs, 2)
  expect_false(identical(continued$attempt_id, first$attempt_id))
  expect_identical(continued$manifest, first$manifest)
  expect_identical(continued$predictions$model$records[1L], first$predictions$model$records)
  replayed <- read_validation_store(path)
  expect_identical(replayed$operations, continued$operations)
  values <- function(run) prediction_table(run$predictions$model)$tasks$prediction
  expect_identical(values(replayed), rep(unlist(expected, use.names = FALSE), each = 2))
  expect_equal(estimate_performance(replayed, "mae")$estimates$estimate,
               mean(abs(d$registry$attributes$z - values(replayed))))
  expect_identical(.Random.seed, rng)

  again <- run_validation(d, model, execution = list(storage = resume_options(path, resume = TRUE)))
  expect_identical(fits, 3L)
  expect_equal(again$scheduling$dispatched_jobs, 0)
  expect_identical(again$id, continued$id)
  expect_identical(read_validation_store(path)$predictions, continued$predictions)
})

test_that("changing the worker count and batching preserves mixed records and artifacts", {
  d <- data.frame(x = seq_len(24), y = 0, z = seq_len(24))
  design <- validation_design(d, c("x", "y"), partitions = list(
    list(train = 1:22, test = 23:24), list(train = 2:24, test = 1L),
    list(train = 3:24, test = 2L)))
  prepare <- function(data, tasks) {
    slots <- seq_len(nrow(tasks))
    if (1L %in% data$x) {
      slots <- slots[-2L]
    }
    list(data = data[slots, , drop = FALSE], rows = slots)
  }
  spec <- model_spec(function(data) stats::rnorm(1), response = "z", prepare = prepare,
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))),
    retain = "model", pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  baseline <- run_validation(design, spec, seed = 32L)
  path <- tempfile()
  tryCatch(run_validation(design, spec, seed = 32L, execution = list(logging = "detailed",
    hook = resume_stop, storage = resume_options(path, jobs = 1L))), interrupt = identity)
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  mixed <- run_validation(design, spec, execution = list(backend = "future", batch_size = 1L,
    storage = resume_options(path, resume = TRUE)))
  expect_identical(mixed$scheduling$backend, "future")
  expect_equal(mixed$scheduling$dispatched_jobs, 2)
  expect_identical(mixed$id, baseline$id)
  versions <- vapply(mixed$predictions$model$records, "[[", integer(1), "version")
  expect_identical(unname(versions), c(2L, 1L, 1L))
  expect_identical(read_validation_store(path)$artifacts, baseline$artifacts)
})

test_that("resume rejects changed designs, scientific settings and implementation evidence", {
  d <- resume_design()
  model <- model_spec(function(data) 0, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  path <- tempfile()
  run_validation(d, model, seed = 13L, execution = list(storage = resume_options(path,
    resources = list(inputs = "release-1"))))
  files <- resume_files(path)
  undeclared <- tempfile()
  kept <- run_validation(d, model, seed = 13L, execution = list(storage = list(path = undeclared)))
  expect_identical(read_validation_store(undeclared)$id, kept$id)
  expect_error(run_validation(d, model, execution = list(storage = resume_options(undeclared, resume = TRUE))),
    "requires an implementation declaration recorded at creation")
  resume <- function(design = d, spec = model, implementation = "analysis-revision-1",
                     resource = "release-1", seed = NULL) {
    run_validation(design, spec, seed = seed, execution = list(storage = resume_options(
      path, resume = TRUE, implementation = implementation, resources = list(inputs = resource))))
  }
  changed <- d
  changed$registry$attributes$z[1L] <- 99
  expect_error(resume(design = changed), "Supplied design")
  expect_error(resume(seed = 99L), "scientific execution settings")
  expect_error(resume(implementation = "revision-2"), "Implementation or external resource")
  expect_error(resume(resource = "release-2"), "Implementation or external resource")
  changed_model <- model_spec(function(data) 1, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  expect_error(resume(spec = changed_model), "Callable implementation")
  changed_response <- model_spec(function(data) 0, response = "x",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  expect_error(resume(spec = changed_response), "common assessment response")
  original <- validation_package_environment
  testthat::local_mocked_bindings(validation_package_environment = function(package) {
    value <- original(package)
    if (package == "stats") {
      value$content$built <- "contradictory build"
    }
    value
  })
  expect_error(resume(), "versions or builds")
  expect_identical(resume_files(path), files)
  expect_false(dir.exists(file.path(path, ".writer")))
})

test_that("explicit retry supersedes a failed fit and retains earlier attempts", {
  d <- resume_design()
  fault <- TRUE
  fits <- 0L
  model <- model_spec(function(data) {
    fits <<- fits + 1L
    if (fault && !1L %in% data$x) {
      stop("transient test fault")
    }
    stats::runif(1)
  }, response = "z", pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  path <- tempfile()
  first <- run_validation(d, model, seed = 77L, execution = list(storage = resume_options(path)))
  target <- names(first$predictions$model$records)[1L]
  expect_identical(first$predictions$model$records[[target]]$phases$fit$status, "failed")
  hashes <- tools::md5sum(resume_files(path))
  fault <- FALSE
  unchanged <- run_validation(d, model, execution = list(storage = resume_options(path, resume = TRUE)))
  expect_equal(unchanged$scheduling$dispatched_jobs, 0)
  expect_identical(unchanged$id, first$id)
  expect_identical(fits, 3L)
  expect_error(run_validation(d, model, execution = list(storage = resume_options(path, resume = TRUE,
    retry = list(model = d$splits$split_id[2L])))), "Explicit retry requires")
  retried <- run_validation(d, model, execution = list(storage = resume_options(path, resume = TRUE,
     retry = list(model = target))))
  expect_identical(fits, 4L)
  expect_equal(retried$scheduling$dispatched_jobs, 1)
  expect_identical(tools::md5sum(names(hashes)), hashes)
  baseline <- run_validation(d, model, seed = 77L)
  expect_identical(retried$predictions, baseline$predictions)
  expect_identical(retried$id, read_validation_store(path)$id)
  expect_length(read_validation_store(path)$predictions$model$records, 3L)
})

test_that("reviews and quarantines require explicit replacement authorization", {
  # The staged publications model a writer that died without a terminal footer.
  testthat::local_mocked_bindings(publish_validation_terminal = function(...) invisible(NULL))
  design <- resume_design()
  model <- model_spec(function(data) 0, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  for (resolved in c(FALSE, TRUE)) {
    path <- tempfile()
    tryCatch(run_validation(design, model, seed = 23L, execution = list(logging = "detailed",
      hook = resume_stop, storage = resume_options(path, jobs = 1L))), interrupt = identity)
    prefix <- read_validation_store(path, recover = TRUE)
    lock <- validation_writer_lock(path)
    store <- validation_store_writer(resume_options(path))
    store$sequence <- prefix$sequence
    store$checksum <- prefix$checksum
    review <- list(key = "1", record_id = prefix$collector$completed[["1"]]$record$record_id)
    write_validation_chunk(store, "review", review)
    if (resolved) {
      write_validation_chunk(store, "resolution", c(review, list(action = "quarantine")))
    }
    release_validation_writer(lock)
    expect_false(any(read_validation_store(path)$predictions$model$coverage$available))
    expect_error(run_validation(design, model, execution = list(storage = resume_options(path, resume = TRUE))),
      "Explicit retry required")
    result <- run_validation(design, model, execution = list(storage = resume_options(path, resume = TRUE,
      retry = list(model = design$splits$split_id[1L]))))
    expect_true(all(result$predictions$model$coverage$available))
    expect_identical(read_validation_store(path)$predictions, result$predictions)
  }
})

test_that("existing writer claims require explicit abandoned-writer intervention", {
  d <- resume_design()
  model <- model_spec(function(data) 0, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  path <- tempfile()
  run <- run_validation(d, model, seed = 23L, execution = list(storage = resume_options(path)))
  lock <- validation_writer_lock(path)
  expect_error(validation_writer_lock(path), "Cannot acquire")
  expect_error(run_validation(d, model, execution = list(storage = resume_options(path, resume = TRUE))),
    "Cannot acquire")
  # Simulate the analyst confirming out of band that the writer is gone.
  expect_true(file.rename(lock, file.path(path, ".abandoned-writer")))
  again <- run_validation(d, model, execution = list(storage = resume_options(path, resume = TRUE)))
  expect_identical(again$id, run$id)
  expect_false(dir.exists(lock))
  expect_true(dir.exists(file.path(path, ".abandoned-writer")))
})

test_that("failure on either side of rename recovers only the published prefix", {
  design <- resume_design()
  model <- model_spec(function(data) 0, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  baseline <- run_validation(design, model, seed = 42L)
  original <- publish_validation_file
  stage <- NULL
  after <- FALSE
  testthat::local_mocked_bindings(publish_validation_file = function(temporary, destination) {
    if (!is.null(stage) && startsWith(basename(destination), stage)) {
      if (after) {
        original(temporary, destination)
      }
      stop("injected publication failure")
    }
    original(temporary, destination)
  })

  for (target in c("00000000", "00000001")) {
    for (after in c(FALSE, TRUE)) {
      stage <- target
      path <- tempfile()
      expect_error(run_validation(design, model, seed = 42L,
        execution = list(storage = resume_options(path, jobs = 1L))), "injected publication failure")
      expect_false(dir.exists(file.path(path, ".writer")))
      stage <- NULL
      writeLines("incomplete", file.path(path, ".writing-orphan"))
      if (target == "00000000" && !after) {
        expect_error(run_validation(design, model,
          execution = list(storage = resume_options(path, resume = TRUE))), "No published validation manifest")
      } else {
        expected <- if (after && target == "00000001") 2L else 3L
        resumed <- run_validation(design, model,
          execution = list(storage = resume_options(path, resume = TRUE)))
        expect_equal(resumed$scheduling$dispatched_jobs, expected)
        expect_identical(resumed$id, baseline$id)
      }
      expect_true(file.exists(file.path(path, ".writing-orphan")))
    }
  }
})

test_that("corrupt and missing chunks cannot be resumed", {
  design <- resume_design()
  model <- model_spec(function(data) 0, response = "z",
    pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  for (missing in c(FALSE, TRUE)) {
    path <- tempfile()
    run_validation(design, model, seed = 42L, execution = list(storage = resume_options(path, jobs = 1L)))
    file <- sort(list.files(path, pattern = "\\.rds$", full.names = TRUE))[2L]
    if (missing) {
      unlink(file)
    } else {
      writeLines("corrupt", file)
    }
    expect_error(run_validation(design, model,
      execution = list(storage = resume_options(path, resume = TRUE))),
      if (missing) "checkpoint sequence" else "checksum mismatch")
    expect_false(dir.exists(file.path(path, ".writer")))
  }
})
