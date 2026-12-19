# Run against the local package with pkgload::load_all(export_all = FALSE).
# These checks mirror the learner and design settings in the three tutorials.
# Retention is enabled here only to check backend row correspondence.

local({
  library(sperrorest)
  data("meuse", package = "sp", envir = environment())
  meuse$site <- rownames(meuse)
  design <- validation_design(meuse, c("x", "y"), id = "site", crs = 28992,
    smp_fun = partition_kmeans, smp_args = list(nfold = 3L, seed1 = 41L))

  library(mlr3)
  library(mlr3pipelines)
  graph <- po("filter", filter = mlr3filters::flt("correlation"), filter.nfeat = 2L) %>>%
    lrn("regr.rpart", cp = 0, xval = 0L, maxdepth = paradox::to_tune(2L, 4L))
  learner <- mlr3tuning::auto_tuner(
    tuner = mlr3tuning::tnr("grid_search", resolution = 2L),
    learner = GraphLearner$new(graph), resampling = rsmp("cv", folds = 3L),
    measure = msr("regr.rmse"), terminator = mlr3tuning::trm("evals", n_evals = 2L),
    store_tuning_instance = TRUE)
  spec <- model_spec_mlr3(learner, response = "zinc", predictors = c("dist", "elev", "x"),
    packages = "mlr3filters", retain = c("tuning", "diagnostics"))
  run <- run_validation(design, spec, seed = 41L)

  check_inner <- function(train, test, expected) {
    for (i in seq_along(test)) {
      stopifnot(length(intersect(train[[i]], test[[i]])) == 0L,
                setequal(c(train[[i]], test[[i]]), expected))
    }
  }

  outer <- split_membership(design)
  audit <- run$artifacts$model
  stopifnot(length(audit) == length(unique(outer$split_id)))
  for (split_id in names(audit)) {
    item <- audit[[split_id]]
    objective <- item$tuning$objective
    rows <- item$diagnostics$training_rows
    ids <- function(i) rows$obs_id[match(i, rows$backend_id)]
    cv <- objective$resampling
    train <- lapply(seq_len(cv$iters), function(i) ids(cv$train_set(i)))
    test <- lapply(seq_len(cv$iters), function(i) ids(cv$test_set(i)))
    allowed <- outer$obs_id[outer$split_id == split_id & outer$role == "train"]
    held_out <- outer$obs_id[outer$split_id == split_id & outer$role == "test"]
    stopifnot(setequal(ids(objective$task$row_ids), allowed),
              length(intersect(unlist(test), held_out)) == 0L)
    check_inner(train, test, allowed)
  }
  estimate_performance(run, "rmse")$estimates[c("estimate", "retained_mass")]

  message("mlr3 tutorial nesting verified")
})

local({
  library(sperrorest)
  data("meuse", package = "sp", envir = environment())
  meuse$site <- rownames(meuse)
  design <- validation_design(meuse, c("x", "y"), id = "site", crs = 28992,
    smp_fun = partition_kmeans, smp_args = list(nfold = 3L, seed1 = 41L))

  inner_test <- function(data) {
    west <- head(order(data$x), nrow(data) %/% 2L)
    list(west = west, east = setdiff(seq_len(nrow(data)), west))
  }

  fields <- c("dist", "elev", "ffreq")
  spec <- model_spec(function(data) {
    test <- inner_test(data)
    train <- setNames(rev(test), names(test))
    caret::train(data[fields], data$zinc, method = "rpart", metric = "RMSE",
      tuneGrid = data.frame(cp = c(.001, .03, .10)),
      trControl = caret::trainControl(method = "cv", index = train, indexOut = test,
                                     allowParallel = FALSE))
  }, response = "zinc", packages = c("caret", "rpart"),
  pred_fun = function(object, newdata) stats::predict(object, newdata[fields]),
  fit_evidence = function(model, data, tasks) {
    ids <- function(i) tasks$obs_id[i]
    list(settings = list(chosen = model$bestTune),
         artifacts = list(tuning = list(train = lapply(model$control$index, ids),
                                        test = lapply(model$control$indexOut, ids))))
  }, retain = "tuning")

  run <- run_validation(design, spec, seed = 41L)

  check_inner <- function(train, test, expected) {
    for (i in seq_along(test)) {
      stopifnot(length(intersect(train[[i]], test[[i]])) == 0L,
                setequal(c(train[[i]], test[[i]]), expected))
    }
  }

  outer <- split_membership(design)
  audit <- run$artifacts$model
  stopifnot(length(audit) == length(unique(outer$split_id)))
  for (split_id in names(audit)) {
    inner <- audit[[split_id]]$tuning
    allowed <- outer$obs_id[outer$split_id == split_id & outer$role == "train"]
    held_out <- outer$obs_id[outer$split_id == split_id & outer$role == "test"]
    check_inner(inner$train, inner$test, allowed)
    stopifnot(length(intersect(unlist(inner$test), held_out)) == 0L)
  }
  estimate_performance(run, "rmse")$estimates[c("estimate", "retained_mass")]

  message("caret tutorial nesting verified")
})

local({
  library(sperrorest)
  data("meuse", package = "sp", envir = environment())
  meuse$site <- rownames(meuse)
  design <- validation_design(meuse, c("x", "y"), id = "site", crs = 28992,
    smp_fun = partition_kmeans, smp_args = list(nfold = 3L, seed1 = 41L))

  inner_test <- function(data) {
    west <- head(order(data$x), nrow(data) %/% 2L)
    list(west = west, east = setdiff(seq_len(nrow(data)), west))
  }

  spec <- model_spec(function(data) {
    data$local_row <- seq_len(nrow(data))
    test <- inner_test(data)
    splits <- Map(function(train, assess) {
      rsample::make_splits(list(analysis = train, assessment = assess), data)
    }, rev(test), test)
    resamples <- rsample::manual_rset(splits, names(test))

    recipe <- recipes::recipe(zinc ~ dist + elev, data = data)
    recipe <- recipes::step_log(recipe, dist, offset = .01)
    recipe <- recipes::step_normalize(recipe, recipes::all_predictors())
    learner <- parsnip::linear_reg(penalty = tune::tune(), mixture = 0)
    learner <- parsnip::set_engine(learner, "glmnet")
    workflow <- workflows::add_recipe(workflows::add_model(workflows::workflow(), learner),
                                       recipe)
    tuning <- tune::tune_grid(workflow, resamples, grid = data.frame(penalty = c(.1, 1, 10)),
      metrics = yardstick::metric_set(yardstick::rmse),
      control = tune::control_grid(allow_par = FALSE))
    best <- tune::select_best(tuning, metric = "rmse")
    fit <- workflows::fit(tune::finalize_workflow(workflow, best), data = data)
    list(fit = fit, best = best$penalty, splits = resamples$splits)
  }, response = "zinc", packages = c("rsample", "workflows", "recipes",
    "parsnip", "tune", "yardstick", "glmnet"),
  pred_fun = function(object, newdata) stats::predict(object$fit, new_data = newdata)$.pred,
  fit_evidence = function(model, data, tasks) {
    ids <- function(split, extract) tasks$obs_id[extract(split)$local_row]
    fitted_recipe <- workflows::extract_recipe(model$fit, estimated = TRUE)
    stopifnot(isTRUE(all.equal(fitted_recipe$steps[[2L]]$means[["dist"]],
                              mean(log(data$dist + .01)))))
    list(settings = list(penalty = model$best),
         artifacts = list(tuning = list(train = lapply(model$splits, ids, rsample::analysis),
                                        test = lapply(model$splits, ids, rsample::assessment))))
  }, retain = "tuning")

  run <- run_validation(design, spec, seed = 41L)

  check_inner <- function(train, test, expected) {
    for (i in seq_along(test)) {
      stopifnot(length(intersect(train[[i]], test[[i]])) == 0L,
                setequal(c(train[[i]], test[[i]]), expected))
    }
  }

  outer <- split_membership(design)
  audit <- run$artifacts$model
  stopifnot(length(audit) == length(unique(outer$split_id)))
  for (split_id in names(audit)) {
    inner <- audit[[split_id]]$tuning
    allowed <- outer$obs_id[outer$split_id == split_id & outer$role == "train"]
    held_out <- outer$obs_id[outer$split_id == split_id & outer$role == "test"]
    check_inner(inner$train, inner$test, allowed)
    stopifnot(length(intersect(unlist(inner$test), held_out)) == 0L)
  }
  estimate_performance(run, "rmse")$estimates[c("estimate", "retained_mass")]

  message("tidymodels tutorial nesting verified")
})
