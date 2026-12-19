monitor_fixture <- function(path) {
  d <- data.frame(x = 1:6, y = 0, z = 2 * (1:6), band = rep(c("a", "b"), 3))
  parts <- lapply(1:3, function(i) {
    test <- 2L * i + c(-1L, 0L)
    list(train = setdiff(1:6, test), test = test)
  })
  design <- validation_design(d, c("x", "y"), partitions = parts, predictors = "band")
  target <- deployment_task(d, d, c("x", "y"), predictors = "band")
  describe <- function(x) {
    attach_task_descriptors(x, "band", characterize_tasks(x, descriptor_predictors, list(columns = "band")))
  }
  design <- describe(design)
  weights <- weight_uniform(design, describe(target),
    base_mass = stats::setNames(1:6, design$tasks$task_id))
  effective <- function(model, data, tasks) list(effective = seq_len(nrow(tasks)))
  models <- list(zero = model_spec(function(data) 0, response = "z", fit_evidence = effective,
    pred_fun = function(object, newdata) rep(object, nrow(newdata))),
    one = model_spec(function(data) 1, response = "z", fit_evidence = effective,
      pred_fun = function(object, newdata) {
        if (5L %in% newdata$x) {
          stop("Test prediction failure")
        }
        rep(object, nrow(newdata))
      }))
  opts <- list(path = path, jobs = 1L, implementation = "monitor-fixture-v1")
  list(design = design, models = models, weights = list(tilted = weights), options = opts)
}

test_that("monitor displays one verified assessment per selected snapshot and selection", {
  skip_if_not_installed("shiny", "1.5.0")
  skip_if_not_installed("ggplot2")
  path <- tempfile("validation-monitor-")
  f <- monitor_fixture(path)
  partial <- run_validation(f$design, f$models, seed = 41L,
    execution = list(storage = f$options, budget = list(jobs = 2L)))
  reader <- read_validation_run
  estimator <- estimate_performance
  reads <- assessments <- 0L
  local_mocked_bindings(
    read_validation_run = function(...) {
      reads <<- reads + 1L
      reader(...)
    },
    estimate_performance = function(...) {
      assessments <<- assessments + 1L
      estimator(...)
    })
  app <- monitor_validation(path, f$weights, refresh = 2)
  shiny::testServer(app, {
    session$setInputs(metric = "rmse", solution = "unweighted", population = "model")
    expect_identical(snapshot()$storage$snapshot_id, partial$storage$snapshot_id)
    expect_equal(progress()[1L, c("Published", "Unreturned")], data.frame(Published = 2, Unreturned = 4))
    expect_equal(sum(scores()$retained_mass), 4)
    expect_equal(sum(scores()$expected_mass), 12)
    expect_match(as.character(output$publication$html), "budget_stopped")
    expect_match(output$assessment_notice, "may be biased")
    expect_match(output$scores, "Retained mass")
    expect_match(output$chart$src, "^data:image/png")
    expect_equal(c(reads, assessments), c(1L, 1L))
    writeLines("unfinished", file.path(path, ".writing-orphan"))
    session$elapse(2000)
    expect_equal(c(reads, assessments), c(1L, 1L))

    full <- run_validation(f$design, f$models, seed = 41L,
      execution = list(storage = c(f$options, list(resume = TRUE))))
    files <- validation_checkpoint_files(path)
    stamps <- file.info(files)$mtime
    session$elapse(2000)
    expect_identical(snapshot()$storage$snapshot_id, full$storage$snapshot_id)
    index <- match(c("Overall", "one", "zero"), progress()$Model)
    expect_equal(progress()$Successful[index], c(5, 2, 3))
    expect_equal(progress()$Failed[index], c(1, 1, 0))
    expect_equal(scores()$retained_mass[match(c("one", "zero"), scores()$model)], c(4, 6))
    expect_equal(c(reads, assessments), c(2L, 2L))

    session$setInputs(metric = "mae")
    expect_equal(scores()$estimate[match(c("one", "zero"), scores()$model)], c(4, 7))
    session$setInputs(metric = "rmse", solution = "tilted")
    score <- scores()
    expect_equal(score$retained_mass[match(c("one", "zero"), score$model)], c(10, 21))
    expect_equal(score$estimate[score$model == "one"], sqrt(sum((1:4) * (2 * (1:4) - 1)^2) / 10))
    session$setInputs(population = "common")
    score <- scores()
    expect_equal(score$retained_mass, rep(10, 2))
    expect_equal(score$comparison_excluded_mass, rep(11, 2))
    expect_equal(score$estimate[score$model == "zero"], sqrt(sum((1:4) * (2 * (1:4))^2) / 10))
    expect_identical(file.info(files)$mtime, stamps)
    expect_identical(validation_checkpoint_files(path), files)

    assessments_before <- assessments
    broken <- file.path(path, sprintf("%08d-%s.rds", length(files), paste(rep("0", 64), collapse = "")))
    writeLines("bad checkpoint", broken)
    session$elapse(2000)
    expect_match(read_error(), "checksum mismatch")
    expect_match(as.character(output$publication$html), "Stale snapshot")
    expect_identical(snapshot()$storage$snapshot_id, full$storage$snapshot_id)
    expect_identical(scores(), score)
    expect_equal(assessments, assessments_before)
    session$elapse(2000)
    expect_equal(reads, 3)
    unlink(broken)
    session$elapse(2000)
    expect_null(read_error())
    expect_equal(c(reads, assessments), c(4L, assessments_before))
    session$setInputs(verify = 1L)
    expect_equal(c(reads, assessments), c(5L, assessments_before))

    latest <- tail(files, 1L)
    backup <- paste0(latest, ".hidden")
    expect_true(file.rename(latest, backup))
    session$elapse(2000)
    expect_match(read_error(), "previously verified checkpoint is missing")
    expect_identical(snapshot()$storage$snapshot_id, full$storage$snapshot_id)
    expect_true(file.rename(backup, latest))
  })
})

test_that("published progress respects unavailable and reviewed job states", {
  jobs <- data.frame(model = rep(c("one", "two"), each = 3),
    state = c("success", "fit_failed", "quarantined", "unresolved_review", "prediction_failed", "unreturned"),
    record_id = c("a", "b", NA, NA, "c", NA))
  got <- monitor_progress(jobs)
  expect_equal(got[1, 2:8], data.frame(Intended = 6, Published = 3,
    Successful = 1, Failed = 2, Quarantined = 1, "Unresolved review" = 1, Unreturned = 1,
    check.names = FALSE))
  expect_equal(got$Published[-1], c(2, 1))
})

test_that("monitor can wait for initial publication and explain missing common tasks", {
  skip_if_not_installed("shiny", "1.5.0")
  skip_if_not_installed("ggplot2")
  path <- tempfile("waiting-monitor-")
  dir.create(path)
  expect_error(monitor_validation(path, refresh = Inf), "finite positive")
  expect_error(monitor_validation(path, weights = list(unweighted = 1)), "reserved")
  shiny::testServer(monitor_validation(path), {
    session$flushReact()
    expect_match(as.character(output$publication$html), "No verified snapshot")
    expect_null(snapshot())
  })
  f <- monitor_fixture(path <- tempfile("validation-monitor-"))
  run_validation(f$design, f$models, seed = 41L,
    execution = list(storage = f$options, budget = list(jobs = 1L)))
  shiny::testServer(monitor_validation(path), {
    session$setInputs(metric = "rmse", solution = "unweighted", population = "common")
    expect_match(output$assessment_notice, "No common eligible")
    expect_null(scores())
  })
})
