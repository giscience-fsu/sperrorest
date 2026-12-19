final_ecosystem_data <- function() {
  data.frame(site = sprintf("train-%02d", 1:24), block = rep(1:4, each = 6),
    x = rep(1:6, 4) + rep(c(0, 4, 8, 12), each = 6), a = rep(c(0, 2, 1, 0), each = 6),
    z = rep(c(0, 1, 1, 2, 7, 5), 4) + rep(c(1, 2, 6, 15), each = 6))
}

test_that("a fresh mlr3 tuning graph sees the full eligible training population", {
  for (p in c("mlr3", "mlr3tuning", "mlr3pipelines", "mlr3filters", "rpart")) {
    skip_if_not_installed(p)
  }
  d <- final_ecosystem_data()
  graph <- mlr3pipelines::po("filter", filter = mlr3filters::flt("correlation"),
                            filter.nfeat = 1L)
  tree <- mlr3::lrn("regr.rpart", cp = 0, xval = 0L, maxdepth = paradox::to_tune(1L, 2L))
  graph <- mlr3pipelines::`%>>%`(mlr3pipelines::`%>>%`(mlr3pipelines::po("scale"), graph), tree)
  learner <- mlr3tuning::auto_tuner(
    tuner = mlr3tuning::tnr("grid_search", resolution = 2L),
    learner = mlr3pipelines::GraphLearner$new(graph), resampling = mlr3::rsmp("cv", folds = 3L),
    measure = mlr3::msr("regr.rmse"), terminator = mlr3tuning::trm("evals", n_evals = 2L),
    store_tuning_instance = TRUE)
  spec <- model_spec_mlr3(learner, "z", c("x", "a"), packages = "mlr3filters",
                         retain = c("tuning", "diagnostics"))
  fit <- fit_model(spec, d, id = "site", seed = 41L)
  expect_null(learner$model)
  expect_null(spec$learner$model)
  expect_identical(fit$artifacts$diagnostics$training_rows$obs_id, d$site)
  objective <- fit$artifacts$tuning$objective
  expect_identical(objective$task$row_ids, seq_len(nrow(d)))
  inner <- objective$resampling
  for (fold in seq_len(inner$iters)) {
    training <- inner$train_set(fold)
    assessment <- inner$test_set(fold)
    expect_length(intersect(training, assessment), 0)
    expect_setequal(c(training, assessment), seq_len(nrow(d)))
  }
  expect_true(length(fit$provenance$fit$settings$realized$selected_parameters) > 0)
  expect_identical(fit$provenance$fit$settings$backend$number_rows, nrow(d))
  grid <- data.frame(site = c("target-2", "target-1"), x = c(14, 3), a = c(2, 0))
  returned <- predict(fit, transform(grid, z = -200), id = "site")
  expect_identical(returned$rows$id, grid$site)
  expect_equal(returned$prediction,
               fit$model$learner$predict_newdata(grid[c("x", "a")])$response)
})

test_that("a caret wrapper builds its inner folds and preprocessing on full training data", {
  skip_if_not_installed("caret")
  skip_if_not_installed("rpart")
  d <- final_ecosystem_data()
  spec <- model_spec(function(data) {
    assess <- split(seq_len(nrow(data)), data$block)
    inner <- lapply(assess, function(rows) setdiff(seq_len(nrow(data)), rows))
    caret::train(data[c("x", "a")], data$z, method = "rpart",
      tuneGrid = data.frame(cp = c(.01, .20)), preProcess = "center",
      trControl = caret::trainControl(method = "cv", index = inner, indexOut = assess,
        allowParallel = FALSE, summaryFunction = function(data, lev = NULL, model = NULL) {
          c(RMSE = sqrt(mean((data$obs - data$pred)^2)))
        }))
  }, pred_fun = function(object, newdata) stats::predict(object, newdata[c("x", "a")]),
  response = "z", packages = c("caret", "rpart"))
  fit <- fit_model(spec, d, id = "site", seed = 41L)
  expect_equal(unname(fit$model$preProcess$mean), unname(colMeans(d[c("x", "a")])))
  expect_identical(fit$model$control$indexOut, split(seq_len(nrow(d)), d$block))
  expect_true(all(vapply(seq_along(fit$model$control$index), function(i) {
    a <- fit$model$control$index[[i]]
    b <- fit$model$control$indexOut[[i]]
    !length(intersect(a, b)) && setequal(c(a, b), seq_len(nrow(d)))
  }, logical(1))))
  grid <- data.frame(x = c(5, 15), a = c(1, 2))
  expect_equal(predict(fit, grid)$prediction, predict(fit$model, grid))
})

test_that("a tidymodels wrapper re-estimates recipes within inner and final training data", {
  for (p in c("tune", "rsample", "workflows", "parsnip", "recipes", "yardstick", "rpart")) {
    skip_if_not_installed(p)
  }
  d <- final_ecosystem_data()
  extract_center <- function(fit) unname(workflows::extract_recipe(fit, estimated = TRUE)$steps[[1L]]$means)
  spec <- model_spec(function(data) {
    inner <- rsample::group_vfold_cv(data, group = block, v = 4L)
    recipe <- recipes::step_center(recipes::recipe(z ~ x + a, data = data), x)
    tree <- parsnip::set_engine(parsnip::decision_tree(cost_complexity = tune::tune(),
      min_n = 3L, mode = "regression"), "rpart")
    workflow <- workflows::add_recipe(workflows::add_model(workflows::workflow(), tree), recipe)
    tuning <- tune::tune_grid(workflow, inner, grid = data.frame(cost_complexity = c(.01, .20)),
      metrics = yardstick::metric_set(yardstick::rmse),
      control = tune::control_grid(extract = extract_center, allow_par = FALSE))
    selected <- tune::select_best(tuning, metric = "rmse")
    list(model = workflows::fit(tune::finalize_workflow(workflow, selected), data),
         inner = inner, tuning = tuning)
  }, pred_fun = function(object, newdata) predict(object$model, new_data = newdata)$.pred,
  response = "z", packages = c("tune", "rsample", "workflows", "parsnip", "recipes", "yardstick", "rpart"))
  fit <- fit_model(spec, d, id = "site", seed = 41L)
  expect_equal(extract_center(fit$model$model), mean(d$x))
  inner <- fit$model$inner
  for (split in inner$splits) {
    a <- rsample::analysis(split)
    b <- rsample::assessment(split)
    expect_length(intersect(a$block, b$block), 0)
    expect_setequal(c(a$site, b$site), d$site)
  }
  centers <- vapply(inner$splits, function(s) mean(rsample::analysis(s)$x), numeric(1L))
  records <- tune::collect_extracts(fit$model$tuning)
  expect_equal(unlist(records$.extracts, use.names = FALSE), centers[match(records$id, inner$id)])
  grid <- data.frame(x = c(15, 5), a = c(2, 1))
  expect_equal(predict(fit, grid)$prediction, predict(fit$model$model, new_data = grid)$.pred)
})
