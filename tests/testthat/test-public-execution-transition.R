transition_fixture <- function() {
  data <- data.frame(x = 1:8, y = 0, z = (1:8)^2, group = rep(c("a", "b"), 4))
  partitions <- list(list(list(train = 1:4, test = 5:8), list(train = 5:8, test = 1:4)))
  design <- validation_design(data, c("x", "y"), partitions = partitions, predictors = "group")
  list(data = data, partitions = partitions, design = design)
}

test_that("legacy dispatch preserves positional, partial and forwarded arguments", {
  f <- transition_fixture()
  sample <- function(data, coords, parts) {
    stopifnot(identical(coords, c("x", "y")), nrow(data) == 8L)
    parts
  }
  fit <- function(formula, data, offset) {
    stopifnot("fid" %in% names(data), offset == 1)
    stats::lm(formula, data)
  }
  pred <- function(object, newdata, noise) stats::predict(object, newdata) + stats::runif(nrow(newdata)) * noise
  train <- function(data, param) {
    stopifnot(identical(param, "train"), "fid" %in% names(data))
    data
  }
  test <- function(data, param) {
    stopifnot(identical(param, "test"), "fid" %in% names(data))
    data
  }
  invoke <- function(fun, named = FALSE) {
    set.seed(87)
    result <- if (named) {
      fun(form = z ~ x, dat = f$data, model_f = fit, model_a = list(offset = 1),
          pred_f = pred, pred_a = list(noise = .5), smp_f = sample,
          smp_a = list(parts = f$partitions), train_f = train, train_p = "train",
          test_f = test, test_p = "test", progress = FALSE, mode_rep = "loop", mode_fold = "loop")
    } else {
      fun(z ~ x, f$data, c("x", "y"), fit, list(offset = 1), pred, list(noise = .5),
          sample, list(parts = f$partitions), train, "train", test, "test",
          progress = FALSE, mode_rep = "loop", mode_fold = "loop")
    }
    list(result = result, state = .Random.seed)
  }
  via <- function(...) sperrorest(...)
  ref <- invoke(sperrorest_legacy)
  expect_identical(suppressMessages(invoke(sperrorest)), ref)
  expect_identical(suppressMessages(invoke(via, named = TRUE)), ref)
  old <- options(warnPartialMatchArgs = TRUE)
  on.exit(options(old), add = TRUE)
  collect <- function(fun) {
    warnings <- character()
    withCallingHandlers(suppressMessages(invoke(fun, named = TRUE)), warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    })
    warnings
  }
  expect_length(collect(sperrorest_legacy), 12L)
  expect_identical(collect(sperrorest), collect(sperrorest_legacy))
  expect_identical(names(ref$result), c("error_rep", "error_fold", "represampling",
                                       "importance", "benchmark", "package_version"))
  expect_error(suppressMessages(sperrorest(z ~ x, f$data)), "'model_fun' is a required argument")
  expect_error(suppressMessages(sperrorest(z ~ x, f$data, model_fun = NULL)), "is.function")
})

test_that("legacy announcements are suppressible, once per session and RNG-neutral", {
  f <- transition_fixture()
  state <- environment(legacy_transition_notice)
  shown <- state$shown
  state$shown <- FALSE
  old <- options(sperrorest.legacy_message = FALSE)
  on.exit({ state$shown <- shown; options(old) }, add = TRUE)
  legacy_call <- function(fun) {
    fun(z ~ x, f$data, model_fun = stats::lm,
        smp_fun = function(data, coords) f$partitions,
        progress = FALSE, mode_rep = "loop", mode_fold = "loop")
  }
  expect_no_message(ref <- legacy_call(sperrorest))
  expect_false(state$shown)
  options(sperrorest.legacy_message = TRUE)
  expect_no_message(legacy_call(sperrorest_legacy))
  expect_false(state$shown)
  set.seed(17)
  rng <- .Random.seed
  announced <- 0L
  got <- withCallingHandlers(legacy_call(sperrorest), message = function(cnd) {
    if (grepl("legacy interface", conditionMessage(cnd), fixed = TRUE)) {
      announced <<- announced + 1L
      stats::runif(3)
      invokeRestart("muffleMessage")
    }
  })
  expect_identical(got, ref)
  expect_identical(.Random.seed, rng)
  expect_identical(announced, 1L)
  expect_no_message(legacy_call(sperrorest))
})

test_that("modern dispatch requires exact named arguments and reuses the explicit runner", {
  f <- transition_fixture()
  one <- model_spec(stats::lm, formula = z ~ x)
  models <- list(linear = one, mean = model_spec(stats::lm, formula = z ~ 1))
  set.seed(12)
  rng <- .Random.seed
  direct <- run_validation(f$design, models, seed = 41)
  wrapped <- sperrorest(models = models, design = f$design, seed = 41, response = NULL)
  expect_identical(names(wrapped$predictions), names(models))
  expect_identical(wrapped$id, direct$id)
  expect_identical(wrapped$predictions, direct$predictions)
  expect_identical(.Random.seed, rng)
  expect_identical(estimate_performance(wrapped, "rmse")$estimates,
                   estimate_performance(direct, "rmse")$estimates)
  expect_equal(estimate_performance(wrapped, "rmse")$estimates$estimate[1L], sqrt(337))
  via <- function(...) sperrorest(...)
  expect_identical(names(via(design = f$design, models = one, seed = 41)$predictions), "model")
  expect_error(sperrorest(design = f$design), "requires named")
  expect_error(sperrorest(design = f$design, models = NULL), "non-NULL")
  expect_error(sperrorest(design = NULL, models = one), "non-NULL")
  expect_error(sperrorest(design = f$design, models = ), "requires named")
  expect_error(sperrorest(des = f$design, models = one), "exact names")
  expect_error(sperrorest(design = f$design, model = one), "multiple formal arguments")
  expect_error(sperrorest(design = f$design, models = one, pred_fun = NULL), "Do not mix")
  expect_error(sperrorest(design = f$design, models = one, smp_args = NULL), "Do not mix")
  expect_error(sperrorest(z ~ x, f$data, seed = NULL), "Do not mix")
  expect_error(suppressMessages(sperrorest(f$design, one)), "'model_fun' is a required argument")
})

test_that("wrapped runs support compatible precomputed and post-hoc weights and concise inspection", {
  f <- transition_fixture()
  count <- 0L
  fit <- function(formula, data) {
    count <<- count + 1L
    stats::lm(formula, data)
  }
  model <- model_spec(fit, formula = z ~ x,
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))))
  describe <- function(x) attach_task_descriptors(x, "group",
    characterize_tasks(x, descriptor_predictors, descriptor_args = list(columns = "group")))
  target <- function(mass) describe(deployment_task(f$data, f$data[1:2, ],
    coords = c("x", "y"), predictors = "group", mass = mass))
  planned <- weight_calibration(describe(f$design), target(c(1, 1)))
  run <- sperrorest(design = f$design, models = model, seed = 23)
  updated <- weight_calibration(describe(run$design), target(c(1, 3)))
  expect_identical(unique(check_task_compatibility(run, updated)$status), "confirmed")
  weights <- list(planned = planned, updated = updated)
  result <- estimate_performance(unserialize(serialize(run, NULL)), "rmse", weights)
  expect_identical(result$estimates$solution, c("unweighted", "planned", "updated"))
  expect_equal(result$estimates$estimate[1:2], rep(sqrt(337), 2))
  expect_identical(count, 2L)
  expect_output(print(run), "primary_available")
  expect_output(print(run$design), "8 expected held-out tasks")
  expect_output(print(result), "retained_mass")
  expect_output(print(result), "confirmed")
  expect_output(print(result$models$model), "expected_mass")
  expect_false(any(grepl(run$id, capture.output(print(run)), fixed = TRUE)))
})

test_that("declared source metadata travels without changing scientific identities", {
  f <- transition_fixture()
  sources <- list(observations = list(title = "Optional declaration", provider = "Example",
    identifier = "doi:10.example/input", version = "1", checksum = "sha256:supplied"),
    conditions = list(url = "https://example.org/data", acquired = "2026-12-08",
      licence = "See provider", preprocessing = "prepare.R"))
  design <- validation_design(f$data, c("x", "y"), partitions = f$partitions,
    predictors = "group", source_provenance = sources)
  expect_identical(design$identity, f$design$identity)
  expect_identical(design$provenance$declared$data_sources, sources)
  target <- deployment_task(f$data, f$data[1:2, ], coords = c("x", "y"),
                            predictors = "group")
  declared <- deployment_task(f$data, f$data[1:2, ], coords = c("x", "y"),
                              predictors = "group", source_provenance = sources)
  expect_identical(declared$identity, target$identity)
  expect_identical(declared$provenance$declared$data_sources, sources)
  spec <- model_spec(stats::lm, formula = z ~ x,
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(tasks))))
  run <- sperrorest(design = design, models = spec, seed = 16)
  expect_identical(run$id, run_validation(f$design, spec, seed = 16)$id)
  expect_identical(realized_task_design(run)$provenance$declared$data_sources, sources)
  expect_identical(unserialize(serialize(run, NULL))$design$provenance$declared$data_sources, sources)
  expect_error(validation_design(f$data, partitions = f$partitions,
    source_provenance = list(source = list(license = "unknown field"))), "source provenance", ignore.case = TRUE)
  expect_error(validation_design(f$data, partitions = f$partitions, source_prov = sources), "exact name")
})

test_that("optional mlr3 specifications use modern dispatch", {
  skip_if_not_installed("mlr3", "1.2.0")
  skip_if_not_installed("mlr3learners")
  f <- transition_fixture()
  models <- list(native = model_spec(stats::lm, formula = z ~ x, predictors = "x"),
                 external = model_spec_mlr3(mlr3::lrn("regr.lm"), "z", predictors = "x"))
  run <- sperrorest(design = f$design, models = models, seed = 71)
  expect_equal(estimate_performance(run, "rmse")$estimates$estimate, rep(sqrt(337), 2))
})
