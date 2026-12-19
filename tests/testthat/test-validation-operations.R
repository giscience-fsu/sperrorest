operations_fixture <- function() {
  d <- data.frame(x = seq_len(8), y = 0, z = 2 * seq_len(8), id = letters[1:8])
  parts <- lapply(1:4, function(i) {
    test <- c(2 * i - 1L, 2 * i)
    list(train = setdiff(seq_len(8), test), test = test)
  })
  validation_design(d, c("x", "y"), id = "id", partitions = parts)
}

operation_types <- function(run) vapply(run$operations$events, "[[", character(1), "type")

test_that("logging and parent hooks preserve controlled scientific evidence", {
  d <- operations_fixture()
  m <- model_spec(function(data) stats::runif(1), response = "z",
    pred_fun = function(object, newdata) object + stats::runif(nrow(newdata)))
  set.seed(438)
  state <- .Random.seed
  base <- run_validation(d, m, seed = 41L)
  records_seen <- character()
  hook <- function(event) {
    stats::runif(4)
    if (event$type == "record_accepted") {
      records_seen <<- c(records_seen, event$record_id)
      if (length(records_seen) == 1L) {
        warning("user hook warning")
        stop("user hook error")
      }
    }
    event$record_id <- "irrelevant return value"
    event
  }
  summary <- run_validation(d, m, seed = 41L, execution = list(logging = "summary"))
  detailed <- run_validation(d, m, seed = 41L, execution = list(logging = "detailed", hook = hook,
    declarations = list(source_revision = "declared-example", source_dirty = TRUE)))
  expect_identical(.Random.seed, state)
  expect_length(base$operations$events, 0)
  expect_identical(operation_types(summary), c("run_initialized", "context_initialized", "run_completed"))
  expect_identical(detailed$id, base$id)
  expect_identical(detailed$manifest, base$manifest)
  expect_identical(detailed$predictions, base$predictions)
  expect_identical(records_seen, unname(vapply(base$predictions$model$records, "[[", character(1), "record_id")))
  condition <- detailed$operations$hook_conditions[[1L]]$phase
  expect_identical(condition$error$message, "user hook error")
  expect_identical(condition$warnings[[1L]]$message, "user hook warning")
  ops <- detailed$operations
  expect_identical(ops$attempt_id, detailed$attempt_id)
  expect_identical(ops$environments[[1L]]$declarations$source_dirty, TRUE)
  expect_true(all(vapply(ops$events, function(event) identical(event$manifest_id, base$manifest$id), logical(1))))
  expect_identical(unserialize(serialize(ops, NULL)), ops)
  target <- deployment_task(data.frame(x = 1:8, y = 0), data.frame(x = 1:2, y = 0),
    coords = c("x", "y"))
  attach_size <- function(x) attach_task_descriptors(x, "size", characterize_tasks(x, descriptor_training_size))
  weights <- weight_uniform(attach_size(d), attach_size(target))
  expect_identical(estimate_performance(detailed, "mae", list(target = weights), compatibility = "assumed"),
    estimate_performance(base, "mae", list(target = weights), compatibility = "assumed"))
  expect_error(run_validation(d, m, execution = list(logging = "all")), "Choose validation logging")
})

test_that("environment identity excludes process paths and distinguishes package builds", {
  log <- new_validation_operations(list(id = "manifest"))
  missing <- validation_package_environment("aPackageThatDoesNotExist")
  expect_identical(missing$content$built, NA_character_)
  expect_identical(missing$path, NA_character_)
  a <- validation_environment("parallel", role = "parent")
  b <- a
  b$process$id <- "different-worker"
  b$process$pid <- 1234L
  b$process$paths$packages[] <- "different checkout and library paths"
  c <- b
  c$process$id <- "new-build"
  c$content$packages$parallel$built <- "R 4.4.0; x86_64-w64-mingw32; different build"
  c$id <- validation_environment_id(c$content)
  for (snapshot in list(a, b, c)) {
    register_validation_environment(log, snapshot)
  }
  ops <- validation_operations_snapshot(log)
  expect_length(ops$environments, 2L)
  expect_length(ops$processes, 3L)
  expect_identical(ops$processes[[a$process$id]]$environment_id,
    ops$processes[[b$process$id]]$environment_id)
  expect_false(identical(c$id, a$id))
  expect_identical(a$content$spatial$status, "not_applicable")
})

test_that("parallel phase evidence becomes visible to parent hooks at batch receipt", {
  d <- operations_fixture()
  fit <- function(data) {
    if (!1L %in% data$x) {
      stop("intentional learner failure")
    }
    4
  }
  environment(fit) <- baseenv()
  m <- model_spec(fit, response = "z", pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  serial <- run_validation(d, m, seed = 41L)
  previous <- future::plan(future::multisession, workers = 2L)
  on.exit(future::plan(previous), add = TRUE)
  parent <- Sys.getpid()
  pids <- integer()
  visible <- run_validation(d, m, seed = 41L, execution = list(backend = "future", batch_size = 1L,
    logging = "detailed", hook = function(event) pids <<- c(pids, Sys.getpid())))
  ops <- visible$operations
  events <- ops$events
  types <- operation_types(visible)
  expect_identical(visible$id, serial$id)
  expect_true(length(pids) > 0L && all(pids == parent))
  expect_equal(sum(types == "batch_received"), 4L)
  received <- Filter(function(x) x$type == "batch_received", events)
  jobs <- Filter(function(x) x$type == "job_completed", events)
  phases <- Filter(function(x) x$type == "phase_finished" && x$status == "failed", events)
  for (job in jobs) {
    expect_true(job$sequence > received[[which(vapply(received, function(x) x$batch == job$batch, logical(1)))]]$sequence)
  }
  expect_length(phases, 1L)
  expect_null(phases[[1L]]$occurred_at)
  expect_s3_class(phases[[1L]]$received_at, "POSIXct")
  failure <- visible$predictions$model$records[[phases[[1L]]$split]]
  expect_identical(failure$record_id, phases[[1L]]$record_id)
  expect_identical(failure$phases$fit$error$message, "intentional learner failure")
  workers <- Filter(function(x) x$role == "worker", ops$processes)
  expect_length(workers, 2L)
  expect_length(unique(vapply(workers, "[[", character(1), "environment_id")), 1L)
  expect_equal(sum(vapply(visible$scheduling$batches, function(x) !x$worker$cache_reused, logical(1))), 2L)
  expect_true(all(vapply(visible$attempts$model, function(x) x$process %in% names(workers), logical(1))))
})

test_that("interruption leaves operational evidence without assembling interim estimates", {
  d <- operations_fixture()
  m <- model_spec(stats::lm, formula = z ~ x)
  touched <- 0L
  original <- validation_job_result
  testthat::local_mocked_bindings(validation_job_result = function(...) {
    touched <<- touched + 1L
    if (touched == 2L) {
      stop(structure(list(message = "test interrupt", call = NULL), class = c("interrupt", "condition")))
    }
    original(...)
  })
  interrupted <- tryCatch(run_validation(d, m, seed = 22L, execution = list(logging = "detailed")),
                          interrupt = identity)
  expect_s3_class(interrupted, "interrupt")
  expect_identical(interrupted$validation_coverage$accepted, 1L)
  expect_identical(tail(interrupted$validation_operations$events, 1)[[1L]]$type, "run_interrupted")
})

test_that("external declarations remain separate from the import process environment", {
  d <- operations_fixture()
  splits <- d$splits$split_id
  parts <- lapply(seq_along(splits), function(i) {
    fold <- planned_fold(d, i)
    list(train = d$registry$obs_id[fold$train], test = d$registry$obs_id[fold$test])
  })
  rows <- data.frame(d$tasks[c("task_id", "obs_id")], prediction = 1)
  declaration <- list(environment = list(R = "externally archived version"))
  run <- import_predictions(d, rows, "z", stats::setNames(parts, splits), provenance = declaration)
  ops <- run$operations
  expect_identical(ops$original_environment, "declared")
  expect_identical(run$manifest$models$external$declaration, declaration)
  expect_identical(ops$processes[[ops$parent]]$role, "import")
  expect_identical(ops$environments[[1L]]$runtime$R, as.character(getRversion()))
  expect_null(ops$rng_manifest_id)
})
