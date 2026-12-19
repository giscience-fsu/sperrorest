test_that("a nonspatial formula procedure yields a keyed full-data fit", {
  d <- data.frame(site = letters[8:1], y = c(2, 1, 5, 3, 5, 6, 8, 11), x = 1:8)
  spec <- model_spec(stats::lm, formula = y ~ x)
  fit <- fit_model(spec, d, id = "site", seed = 41L)
  expect_s3_class(fit, "sperrorest_fitted_model")
  expect_equal(coef(fit$model), coef(lm(y ~ x, d)))
  expect_identical(fit$training$id, d$site)
  expect_true(all(fit$training$supplied))
  expect_true(all(is.na(fit$training$effective)))
  expect_identical(fit$provenance$effective_status, "unknown")
  expect_identical(fit$provenance$procedure$spec_id, spec$provenance$spec_id)
  expect_true(all(c("sperrorest", "stats") %in% names(fit$provenance$environment$content$packages)))
  expect_true(fit$provenance$completed >= fit$provenance$started)

  grid <- data.frame(site = c("b", "h", "new"), x = c(7.5, 2, 12))
  pred <- predict(fit, grid, id = "site")
  expect_s3_class(pred, "sperrorestprediction")
  expect_s3_class(pred, "sperrorest_deployment_prediction")
  expect_identical(pred$rows$id, grid$site)
  expect_true(all(pred$rows$available))
  expect_equal(unname(pred$prediction), unname(stats::predict(lm(y ~ x, d), grid)))
  expect_identical(fit$provenance$fit_id, pred$provenance$fit_id)
  expect_identical(predict(fit, transform(grid, y = Inf), id = "site")$provenance$prediction_id,
                   pred$provenance$prediction_id)
  expect_false(identical(predict(fit, grid[3:1, ], id = "site")$provenance$input_id,
                         pred$provenance$input_id))

  design <- validation_design(d, id = "site", partitions = list(list(train = 1:6, test = 7:8)))
  cv <- run_validation(design, spec, seed = 41L)
  record <- cv$predictions$model$records[[1L]]
  expect_identical(record$execution$spec_id, fit$provenance$procedure$spec_id)
  expect_false(identical(record$realized$rng$fit, fit$provenance$rng$state))
  expect_false(identical(record$realized$fit$id, fit$provenance$fit_id))
  expect_equal(prediction_table(cv)$tasks$prediction, unname(predict(lm(y ~ x, d[1:6, ]), d[7:8, ])))
  expect_error(fit_model(cv$manifest$models, d), "executable")
  expect_error(fit_model(list(model_fun = lm), d), "executable")
  expect_error(fit_model(spec, d, response = "x"), "disagree")
  expect_error(fit_model(spec, d, seed = Inf), "seed")
  expect_error(predict(fit, grid, type = "terms"), "Configure prediction arguments")
  expect_error(predict(fit, grid[1, "site", drop = FALSE]), "Missing required deployment")
  expect_error(predict(fit, transform(grid, x = as.character(x))), "predictor type")
  expect_error(predict(fit, transform(grid, site = "duplicate"), id = "site"), "unique")
  expect_error(predict(fit, transform(grid, y = 1), id = "y"), "separate from response")
  expect_identical(run_validation(design, spec, seed = 41L)$predictions$model$identity,
                   cv$predictions$model$identity)
})

test_that("final fits share preparation, fit weights and confirmed occurrence evidence", {
  d <- data.frame(site = as.character(1:6), x = c(2, 4, 5, 9, 17, 23),
                  z = c(1, NA, 5, 7, 9, 18), case_mass = c(2, 1, 3, 4, 5, 1))
  retained <- c(6, 5, 3, 1)
  spec <- model_spec(stats::lm, formula = z ~ x,
    prepare = function(data, tasks) {
      rows <- rev(which(!is.na(data$z) & data$x != 9))
      list(data = data[rows, ], rows = rows)
    },
    preprocess = list(fit = function(data, tasks) mean(data$x),
      apply = function(data, state, role, tasks) {
        if (role == "test") stopifnot(!"z" %in% names(data))
        list(data = transform(data, x = x - state), rows = seq_len(nrow(data)))
      }),
    fit_weights = function(data, tasks) {
      rev(stats::setNames(data$case_mass, tasks$task_id))
    },
    fit_evidence = function(model, data, tasks) {
      list(effective = seq_len(nrow(data)), settings = list(n = stats::nobs(model)))
    })
  fit <- fit_model(spec, d, id = "site", seed = 73)
  expect_identical(fit$provenance$supplied_order, d$site[retained])
  expect_identical(fit$provenance$effective_order, d$site[retained])
  expect_identical(fit$training$supplied, seq_len(6L) %in% retained)
  expect_identical(fit$training$supplied, fit$training$effective)
  expect_equal(fit$state, mean(d$x[retained]))
  expect_equal(fit$provenance$fit$settings$weights$total, sum(d$case_mass[retained]))
  expect_equal(fit$provenance$fit$settings$realized$n, length(retained))
  grid <- data.frame(x = c(7, 3, 11), z = 99)
  exact <- predict(lm(z ~ x, d[retained, ], weights = case_mass), grid)
  expect_equal(unname(predict(fit, grid)$prediction), unname(exact))

  plain <- fit_model(model_spec(lm, formula = z ~ x), d, seed = 41)
  expect_true(all(plain$training$supplied))
  expect_equal(nobs(plain$model), 5L)
  expect_true(all(is.na(plain$training$effective)))
  expect_null(plain$provenance$fit$settings$weights)
  expect_error(fit_model(spec, d, weights = rep(1, nrow(d))), "unused argument")
})

test_that("deployment maps filtered and keyed results and retains probabilistic declarations", {
  d <- data.frame(x = 1:5, z = 2:6)
  spec <- model_spec(function(data) list(offset = mean(data$z - data$x)), response = "z",
    predictors = "x", preprocess = list(apply = function(data, state, role, tasks) {
      rows <- if (role == "test") rev(which(data$x > 0)) else seq_len(nrow(data))
      list(data = data[rows, , drop = FALSE], rows = rows)
    }), pred_fun = function(object, newdata, prediction_keys) {
      stopifnot(!"z" %in% names(newdata))
      mu <- rev(newdata$x + object$offset)
      prediction_result(mu, data.frame(lo = mu - 2, hi = mu + 2, sd = 1),
        list(task_id = rev(prediction_keys), probabilistic = list(version = 1L,
          family = "gaussian", location = list(column = ".primary", parameter = "mean"),
          scale = list(column = "sd", parameter = "sd"),
          quantiles = data.frame(probability = c(.1, .9), column = c("lo", "hi")),
          intervals = data.frame(coverage = .8, lower = "lo", upper = "hi", type = "central"))))
    })
  fit <- fit_model(spec, d, seed = 10)
  grid <- data.frame(x = c(3, 0, 7), key = c("three", "zero", "seven"), z = 999)
  pred <- predict(fit, grid, id = "key")
  expect_equal(pred$prediction, c(4, NA, 8))
  expect_equal(pred$auxiliary$lo, c(2, NA, 6))
  expect_equal(pred$auxiliary$hi, c(6, NA, 10))
  expect_identical(pred$rows$supplied, c(TRUE, FALSE, TRUE))
  expect_identical(pred$rows$available, pred$rows$supplied)
  expect_identical(pred$metadata$probabilistic$family, "gaussian")
  expect_equal(pred$metadata$probabilistic$intervals$coverage, .8)
  expect_equal(pred$metadata$probabilistic$quantiles$probability, c(.1, .9))
  unavailable <- predict(fit, transform(grid, x = 0), id = "key")
  expect_false(any(unavailable$rows$supplied | unavailable$rows$available))
  expect_null(unavailable$provenance$output_schema)

  d$outcome <- factor(c("well", "ill", "well", "ill", "well"), levels = c("well", "ill"))
  prob_spec <- function(levels) model_spec(function(data) list(center = mean(data$x)),
    response = "outcome", predictors = "x", pred_fun = function(object, newdata) {
      p <- stats::plogis(newdata$x - object$center)
      prediction_result(p, metadata = list(kind = "probability", event_level = "ill",
                                           class_levels = levels))
    })
  prob <- predict(fit_model(prob_spec(levels(d$outcome)), d, seed = 8), data.frame(x = c(0, 4)))
  expect_equal(prob$prediction, plogis(c(0, 4) - 3))
  expect_identical(prob$metadata$event_level, "ill")
  expect_error(predict(fit_model(prob_spec(rev(levels(d$outcome))), d), data.frame(x = 4)),
               "class levels")
})

test_that("deployment rejects incompatible factor and geometry inputs and backend failures", {
  d <- data.frame(x = c(1, 2, 4, 5), z = c(1, 4, 3, 7), g = factor(rep(c("a", "b"), 2)))
  fit <- fit_model(model_spec(lm, formula = z ~ g + x), d, seed = 41)
  expect_error(predict(fit, data.frame(x = 2, g = factor("other"))), "factor levels")
  expect_error(predict(fit, data.frame(x = 2, g = "a")), "predictor type")
  expect_equal(unname(predict(fit, d[2, ])$prediction),
               unname(predict(lm(z ~ g + x, d), d[2, ])))
  failing <- fit_model(model_spec(lm, formula = z ~ x, pred_fun = function(object, newdata) {
    stop("learner failed")
  }), d)
  expect_error(predict(failing, d), "learner failed")
  short <- fit_model(model_spec(lm, formula = z ~ x, pred_fun = function(object, newdata) 1), d)
  expect_error(predict(short, d), "Prediction length")
  empty <- fit_model(model_spec(lm, formula = z ~ x, pred_fun = function(object, newdata) {
    rep(NA_real_, nrow(newdata))
  }), d)
  expect_true(all(predict(empty, d)$rows$supplied))
  expect_false(any(predict(empty, d)$rows$available))
  skip_if_not_installed("sf")
  d$east <- d$x + 120000
  d$north <- 450000
  space <- sf::st_as_sf(d, coords = c("east", "north"), crs = 28992)
  spec <- model_spec(function(data) {
    stopifnot(inherits(data, "sf"))
    list(intercept = mean(data$z - data$x))
  }, pred_fun = function(object, newdata) {
    stopifnot(inherits(newdata, "sf"), !("z" %in% names(newdata)))
    object$intercept + newdata$x
  }, response = "z", predictors = "x", model_data = "native")
  native <- fit_model(spec, space, seed = 41)
  expect_equal(predict(native, space[4:1, ])$prediction, rev(d$x) + mean(d$z - d$x))
  expect_error(predict(native, sf::st_transform(space, 4326)), "equivalent known CRS")
  expect_error(predict(native, sf::st_drop_geometry(space)), "fitted point class")
})

test_that("fit and prediction seeds are scoped, replayable, and local to the call", {
  d <- data.frame(y = 3:6, x = 1:4)
  spec <- model_spec(function(data) list(draw = runif(1)), response = "y", seed = 73,
    pred_fun = function(object, newdata) object$draw + runif(nrow(newdata)))
  set.seed(123)
  previous <- .Random.seed
  kinds <- RNGkind()
  a <- fit_model(spec, d)
  b <- fit_model(spec, d, seed = 73)
  expect_identical(a$model, b$model)
  expect_identical(a$provenance$fit_id, b$provenance$fit_id)
  expect_identical(a$provenance$rng$source, "specification")
  expect_false(identical(a$provenance$fit_id, fit_model(spec, d, seed = 74)$provenance$fit_id))
  p <- predict(a, d)
  expect_identical(p$prediction, predict(b, d)$prediction)
  expect_identical(p$provenance$rng$source, "fit_substream")
  q <- predict(a, d, seed = 41)
  expect_identical(q$prediction, predict(a, d, seed = 41)$prediction)
  expect_false(identical(q$provenance$prediction_id, p$provenance$prediction_id))
  expect_identical(q$provenance$procedure_id, p$provenance$procedure_id)
  expect_identical(.Random.seed, previous)
  expect_identical(RNGkind(), kinds)
  imported_only <- structure(list(provenance = a$provenance$procedure), class = "sperrorest_model_spec")
  expect_error(fit_model(imported_only, d), "executable")
})

test_that("a transformed response preserves its declared scale and reports warnings", {
  d <- data.frame(x = 1:4, z = c(5, 6, 9, 15))
  spec <- model_spec(stats::lm, formula = log(z) ~ x, response_scale = "log concentration",
    pred_fun = function(object, newdata) {
      warning("callback evidence")
      stats::predict(object, newdata)
    })
  fit <- fit_model(spec, d, seed = 41L)
  expect_null(fit$response$schema$labels)
  expect_warning(p <- predict(fit, d), "callback evidence")
  expect_equal(p$prediction, stats::predict(stats::lm(log(z) ~ x, d), d))
  expect_identical(p$metadata$response_scale, "log concentration")
  expect_identical(p$provenance$phases$predict$warnings[[1L]]$message, "callback evidence")
})
