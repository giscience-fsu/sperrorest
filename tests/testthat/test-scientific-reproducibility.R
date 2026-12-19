science_fixture <- function() {
  d <- data.frame(id = sprintf("private-case-%02d", 1:8), x = 1:8, y = 0,
    z = c(2, 1, 3, 5, 6, 9, 8, 14), band = factor(rep(c("a", "b"), 4L)))
  plan <- buffered_lmo_design(d, coords = c("x", "y"), id = "id", crs = 3857,
    groups = list(c(1L, 3L), c(2L, 4L), c(5L, 7L), c(6L, 8L)), repetition = 2L,
    buffer_m = 0, predictors = "band")
  target <- deployment_task(d, d[c(1, 3, 7, 8), ], coords = c("x", "y"),
    id = "id", crs = 3857, predictors = "band")
  attach <- function(x) attach_task_descriptors(x, "band", characterize_tasks(
    x, descriptor_predictors, list(columns = "band"), predictors = "band"))
  plan <- attach(plan)
  target <- attach(target)
  keys <- plan$tasks$task_id
  base <- ifelse(plan$tasks$obs_id == d$id[1L], 0, 1)
  uniform <- weight_uniform(plan, target, base_mass = stats::setNames(base, keys))
  fitted <- model_spec(lm, formula = z ~ band, predictors = "band",
    fit_evidence = function(model, data, tasks) list(effective = seq_len(nrow(data))))
  alternate <- model_spec(function(data) mean(data$z), response = "z",
    predictors = "band", pred_fun = function(object, newdata) rep(object, nrow(newdata)))
  list(d = d, plan = plan, target = target, models = list(linear = fitted, mean = alternate),
       weights = list(target = uniform))
}

test_that("a scientific report reuses verified assessments and derives case mass independently", {
  skip_if_not_installed("sf")
  f <- science_fixture()
  r <- run_validation(f$plan, f$models, seed = 41L)
  support <- list(target = "assessment_support", unit = "mg/kg", assumptions = "conditional_moments",
    measurement_error_variance = .05, support_difference = .1, assessment_support = list(type = "block"))
  a <- estimate_performance(r, c("mse", "pearson"), f$weights, support = support)
  b <- estimate_performance(r, list(demo = list(version = "square-v1",
    evaluate = function(observed, prediction, weights, ...) sum(weights * (prediction - observed)^2))),
    f$weights)
  description <- list(title = "Meuse | <review> \u00e9", creators = list(list(name = "Example Analyst")),
    design = list(label = "Grouped held-out design"), prediction_problem = list(response_unit = "mg/kg"),
    metrics = list(demo = list(label = "Example square error", definition = "Normalized squared error",
      unit = "Squared mg/kg", implementation = "square-v1")))
  fit <- fit_model(f$models$linear, f$d, id = "id", seed = 41L)
  pred <- predict(fit, f$d[c(4L, 1L), ], id = "id")
  testthat::local_mocked_bindings(execute_model_split = function(...) stop("unexpected fit"),
                                 performance_estimates = function(...) stop("unexpected estimate"))
  q <- reproducibility_report(r, f$weights, list(primary = a, custom = b), description,
                             final_fit = fit, deployment = pred)
  s <- q$scientific
  expect_identical(s$study$state, "declared")
  expect_equal(s$validation$repetitions, 2)
  expect_equal(s$validation$test_folds, 8)
  expect_equal(s$validation$distinct_validation_cases, 8)
  expect_equal(s$validation$planned_tasks, 16)
  expect_identical(s$models$linear$training$effective_state, "recorded")
  expect_identical(s$models$mean$training$effective_state, "unknown")
  expect_identical(s$models$linear$training$supplied_predictors, "band")
  expect_equal(s$models$linear$training$distinct_training_sets, 4)
  expect_equal(s$models$linear$training$distinct_supplied_cases, 8)
  expect_equal(s$final_fit$supplied_cases, 8)
  expect_equal(s$deployment_predictions$available_rows, 2)
  d <- prediction_table(r, model = "linear")$tasks
  w <- f$weights$target$weights
  probability <- w$mass[match(d$task_id, w$task_id)]
  probability <- probability / sum(probability)
  concentration <- s$weighting$linear$target$concentration
  by_case <- tapply(probability, d$obs_id, sum)
  expect_equal(concentration$eligible_cases, 8)
  expect_equal(concentration$positive_cases, 7)
  expect_equal(concentration$eligible_tasks, 16)
  expect_equal(concentration$positive_tasks, 14)
  expect_equal(concentration$task_kish_ess, 1 / sum(probability^2))
  expect_equal(concentration$case_kish_ess, 1 / sum(by_case^2))
  expect_equal(concentration$maximum_case_mass_share, max(by_case))
  mse <- sum(probability * (d$prediction - d$observed)^2)
  row <- Filter(function(x) x$model == "linear" && x$solution == "target" && x$metric == "mse",
                s$assessments$primary$estimates)[[1L]]
  expect_equal(row$estimate, mse)
  row <- Filter(function(x) x$model == "linear" && x$solution == "target" && x$metric == "mse",
                s$assessments$primary$adjusted_estimates)[[1L]]
  expect_equal(row$estimate, mse - .05 - .1)
  expect_equal(s$assessments$primary$models$linear$support$tier, 2)
  expect_identical(s$assessments$custom$models$linear$metrics$demo$definition, "Normalized squared error")
  expect_identical(s$assessments$custom$models$linear$metrics$demo$version, "square-v1")
  expect_error(reproducibility_report(r, final_fit = fit_model(model_spec(lm, formula = z ~ x), f$d)),
               "different learning procedure")
  altered <- pred
  altered$provenance$fit_id <- "wrong"
  expect_error(reproducibility_report(r, final_fit = fit, deployment = altered), "do not match")
  expect_error(reproducibility_report(r, deployment = pred), "corresponding final_fit")
})

test_that("research declarations, UTC attempts and portable output preserve scientific identities", {
  d <- data.frame(id = letters[1:12], x = 1:12, z = (1:12)^2)
  v <- validation_design(d, id = "id", smp_fun = partition_cv, smp_args = list(nfold = 3, seed1 = 41L))
  m <- model_spec(lm, formula = z ~ x)
  clean <- run_validation(v, m, seed = 41L)
  path <- tempfile()
  sensitive <- "Open C:/Users/local-account/My Private Folder"
  interrupted <- run_validation(v, m, seed = 41L, execution = list(
    storage = list(path = path, jobs = 1L, implementation = "scientific-report-fixture"),
    budget = list(jobs = 1L), research = list(title = "Case study", description = sensitive)))
  resumed <- run_validation(v, m, execution = list(
    storage = list(path = path, implementation = "scientific-report-fixture", resume = TRUE),
    research = list(keywords = "verification")))
  expect_identical(resumed$id, clean$id)
  expect_identical(resumed$manifest, clean$manifest)
  expect_identical(resumed$predictions, clean$predictions)
  expect_true(reproducibility_report(interrupted)$scientific$validation$incomplete)
  expect_error(reproducibility_report(resumed, metadata = list(title = "Correction")), "Conflicting")
  expect_error(reproducibility_report(resumed, metadata = list(username = "local-account")), "Unknown")
  final <- reproducibility_report(resumed, metadata = list(title = "New | <Title> \u00e9"),
                                 replace_metadata = TRUE)
  expect_identical(resumed$operations$research$title, "Case study")
  expect_identical(final$scientific$study$keywords, "verification")
  attempts <- final$scientific$computation$attempts
  expect_identical(vapply(attempts, "[[", character(1), "status"), c("budget_stopped", "complete"))
  expect_true(all(vapply(attempts, function(a) grepl("T.*Z$", a$started_at) &&
                          grepl("T.*Z$", a$finished_at), logical(1))))
  expect_identical(final$scientific$validation$label, "Random k-fold cross-validation")
  expect_identical(final$scientific$study$description, "[redacted]")
  expect_null(report_attempt(list(), list())$started_at)
  j <- tempfile()
  k <- tempfile()
  md <- tempfile()
  write_reproducibility_report(final, j, "json")
  write_reproducibility_report(final, k, "json")
  write_reproducibility_report(final, md, "markdown")
  bytes <- readBin(j, "raw", n = file.size(j))
  expect_identical(bytes, readBin(k, "raw", n = file.size(k)))
  p <- jsonlite::fromJSON(j, simplifyVector = FALSE)
  expect_identical(p$schema_version, 1L)
  expect_identical(p$generated_at, final$scientific$generated_at)
  expect_identical(p$evidence$run_id, clean$id)
  expect_identical(p$study$title, enc2utf8("New | <Title> \u00e9"))
  expect_false(any(grepl("local-account|sperrorest-run-|\"pid\"", readLines(j, encoding = "UTF-8"))))
  expect_true(any(grepl("New &#124; &lt;Title&gt;", readLines(md, encoding = "UTF-8"), fixed = TRUE)))
  expect_error(write_reproducibility_report(final, md), "already exists")
  x <- final$scientific
  x$validation$numeric_probe <- c(1 + .Machine$double.eps, 1.234567890123456e-300, NA_real_)
  x <- report_data(x)
  file <- tempfile()
  write_scientific_report(x, file, "json")
  y <- jsonlite::fromJSON(file)
  expect_identical(y$validation$numeric_probe, x$validation$numeric_probe)

  # A singleton predictor remains an array. A scalar response remains scalar.
  model <- names(x$models)[1L]
  x$study$keywords <- character()
  x$models[[model]]$supplied_settings$predictors <- "x"
  x$models[[model]]$training$supplied_predictors <- c("x", "y")
  write_scientific_report(x, file, "json")
  shaped <- jsonlite::read_json(file)
  expect_identical(shaped$study$keywords, list())
  expect_identical(shaped$models[[model]]$supplied_settings$predictors, list("x"))
  expect_identical(shaped$models[[model]]$training$supplied_predictors, list("x", "y"))
  expect_identical(shaped$prediction_problem$response, x$prediction_problem$response)
  expect_named(shaped$models, names(x$models))
})

test_that("archive sidecars are checked and relocated evidence remains reassessable", {
  d <- data.frame(id = letters[1:8], x = 1:8, z = (1:8)^2)
  v <- validation_design(d, id = "id", smp_fun = partition_cv, smp_args = list(nfold = 2, seed1 = 41L))
  m <- model_spec(lm, formula = z ~ x)
  r <- run_validation(v, m, seed = 41L)
  a <- estimate_performance(r, "rmse")
  b <- estimate_performance(r, "mae")
  f <- fit_model(m, d, seed = 41L)
  p <- predict(f, d)
  out <- export_validation(r, tempfile(), assessment = list(main = a, supplement = b),
                          final_fit = f, deployment = p)
  moved <- tempfile()
  expect_true(file.rename(out, moved))
  checks <- read.csv(file.path(moved, "checksums.csv"))
  expect_true(all(c("report.json", "report.md", "report.txt", "assessment-1-estimates.csv",
                    "assessment-2-estimates.csv") %in% checks$file))
  expect_false(any(c("final-fit.rds", "deployment-predictions.rds") %in% checks$file))
  sha <- function(f) digest::digest(f, "sha256", file = TRUE, serialize = FALSE)
  expect_identical(unname(vapply(file.path(moved, checks$file), sha, character(1))), checks$sha256)
  saved <- readRDS(file.path(moved, "evidence.rds"))
  expect_identical(saved$version, 1L)
  expect_equal(estimate_performance(saved$predictions$model, "rmse")$estimates, a$models$model$estimates)
  evidence <- jsonlite::fromJSON(file.path(moved, "report.json"), simplifyVector = FALSE)
  expect_true(grepl("Z$", evidence$evidence$exported_at))
  writeLines("changed", file.path(moved, "report.md"))
  expect_false(identical(sha(file.path(moved, "report.md")), checks$sha256[checks$file == "report.md"]))
  full <- export_validation(r, tempfile(), final_fit = f, deployment = p, include = c("final_fit", "deployment"))
  expect_equal(predict(readRDS(file.path(full, "final-fit.rds")), d)$prediction, p$prediction)
  expect_equal(readRDS(file.path(full, "deployment-predictions.rds"))$rows, p$rows)
})

test_that("imported runs preserve unknown original software and timestamp evidence", {
  d <- data.frame(id = letters[1:4], x = 1:4, z = c(1, 2, 4, 8))
  v <- validation_design(d, id = "id", partitions = list(list(train = 1:2, test = 3:4)))
  rows <- data.frame(v$tasks[c("task_id", "obs_id")], prediction = c(4, 7))
  membership <- stats::setNames(list(list(train = d$id[1:2], test = d$id[3:4])), v$splits$split_id)
  r <- import_predictions(v, rows, "z", membership)
  a <- estimate_performance(r, "rmse")
  s <- reproducibility_report(r, assessment = a)$scientific
  expect_identical(s$computation$original[[1L]]$state, "unknown")
  expect_identical(s$computation$prediction_import[[1L]]$state, "recorded")
  expect_identical(s$computation$rng$state, "not_applicable")
  expect_null(s$computation$attempts)
  expect_identical(s$assessments$primary$execution_environment$state, "recorded")
  expect_equal(s$assessments$primary$estimates[[1L]]$estimate, sqrt(.5))
})
