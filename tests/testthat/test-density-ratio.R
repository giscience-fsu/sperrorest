ratio_fixture <- function(prefix, values, mass = rep(1, nrow(values)), obs = NULL) {
  key <- paste0(prefix, seq_len(nrow(values)))
  task <- data.frame(task_id = key)
  if (!is.null(obs)) {
    task$obs_id <- obs
  }
  list(values = cbind(task["task_id"], values), tasks = task, mass = stats::setNames(mass, key),
       columns = data.frame(column = names(values), definition = names(values),
                            unit = "1", missing = "NA"),
       definition = "Independent density-ratio fixture")
}

ratio_adapter_fixture <- function(predict, fit = NULL) {
  if (is.null(fit)) {
    fit <- function(x, domain, weights, priors, settings, seed, schema) {
      list(converged = TRUE, effective_priors = priors, model = settings)
    }
  }
  list(name = "test adapter", version = "1", fit = fit, predict = predict)
}

test_that("cross-fitted logistic odds agree with independent weighted glm fits", {
  v <- ratio_fixture("v", data.frame(x = seq(-2, 1, length.out = 30)), rep(1:3, 10))
  d <- ratio_fixture("d", data.frame(x = seq(-1, 2, length.out = 30)), rep(2:1, 15))
  priors <- c(validation = .7, deployment = .3)
  fit <- weight_density_ratio(v, d, priors = priors, folds = 3L, seed = 41L)
  expect_identical(fit$status, "success")
  tasks <- fit$details$partitions
  data <- data.frame(x = c(v$values$x, d$values$x), domain = tasks$domain)
  scores <- numeric(nrow(data))
  for (fold in unique(tasks$fold)) {
    train <- tasks$fold != fold
    mass <- tasks$reference_probability[train]
    domain <- data$domain[train]
    mass <- mass / ave(mass, domain, FUN = sum) * priors[domain + 1L]
    model <- glm(domain ~ x, data = data[train, ], weights = mass * sum(train),
                 family = quasibinomial())
    scores[!train] <- predict(model, data[!train, ], type = "response")
  }
  expect_equal(fit$details$predictions$probability_deployment, scores, tolerance = 1e-8)
  valid <- tasks$domain == 0L
  ratios <- (scores[valid] / (1 - scores[valid])) * priors[[1L]] / priors[[2L]]
  q <- ratios * tasks$reference_probability[valid]
  expect_equal(fit$weights$probability, q / sum(q), tolerance = 1e-8)
})

test_that("categorical logistic density ratios correct priors and preserve masses", {
  x <- data.frame(cover = c("A", "B"))
  v <- ratio_fixture("v", x, c(3, 1))
  d <- ratio_fixture("d", x)
  v$mass <- rev(v$mass)
  v$values <- v$values[2:1, ]
  v2 <- weight_density_ratio(v, d, estimation = "apparent")
  priors <- c(validation = .8, deployment = .2)
  r <- weight_density_ratio(v, d, estimation = "apparent", priors = priors)
  expect_s3_class(r, "sperrorestweights")
  expect_identical(r$status, "success")
  expect_equal(r$details$predictions$probability_deployment[1:2], c(1 / 7, 1 / 3), tolerance = 1e-7)
  expect_equal(r$details$predictions$ratio[1:2], c(2 / 3, 2), tolerance = 1e-7)
  expect_equal(r$weights$multiplier, v2$weights$multiplier, tolerance = 1e-7)
  expect_equal(r$weights$mass, c(2, 2), tolerance = 1e-7)
  expect_equal(sum(r$weights$base_mass * r$weights$multiplier), 4)
  expect_equal(tail(r$weight_summary$kish_ess, 1), 2)
  expect_equal(r$fit$folds$validation_prior, .8)
  scored <- v2$details$probability_diagnostics
  expect_identical(scored$estimation, "apparent")
  expect_equal(scored$auc_deployment_above_validation, .625)
  e <- c(.4, 2 / 3)
  expect_equal(scored$brier, (sum(c(.75, .25) * e^2) + mean((1 - e)^2)) / 2)
  expect_equal(scored$log_loss, -(sum(c(.75, .25) * log1p(-e)) + mean(log(e))) / 2)
  expect_equal(sum(v2$details$reliability$mass), 1)
  expect_equal(sum(with(v2$details$reliability, mass * deployment_fraction)), .5)
  v$mass <- v$mass * 100
  d$mass <- d$mass * .002
  expect_equal(weight_density_ratio(v, d, estimation = "apparent")$weights$multiplier,
               v2$weights$multiplier)
})

test_that("continuous ratios match a known tilt and ordinal levels remain indicators", {
  x <- data.frame(x = -1:1, grade = ordered(rep("medium", 3), c("low", "medium", "high")),
                  redundant = -1:1)
  v <- ratio_fixture("v", x)
  d <- ratio_fixture("d", x, c(1, 2, 4))
  r <- weight_density_ratio(v, d, estimation = "apparent", keep_models = TRUE)
  expect_identical(r$status, "success")
  expect_equal(r$weights$multiplier, c(3, 6, 12) / 7, tolerance = 1e-6)
  expect_true(r$fit$folds$rank_deficient)
  expect_identical(r$details$preprocessing[[1]]$support$grade, "medium")
  expect_length(attr(r, "fitted_models"), 1)
  r0 <- weight_density_ratio(v, d, estimation = "apparent")
  expect_identical(r$provenance$result_id, r0$provenance$result_id)
  expect_identical(r, unserialize(serialize(r, NULL)))
  expect_eq <- weight_density_ratio(v, ratio_fixture("d", x), estimation = "apparent")
  expect_equal(expect_eq$weights$multiplier, rep(1, 3))

  x$grade <- ordered(c("medium", "low", "high"), c("low", "medium", "high", "unused"))
  a <- weight_density_ratio(ratio_fixture("v", x["grade"]),
                            ratio_fixture("d", x["grade"], c(1, 2, 4)), estimation = "apparent")
  expect_equal(a$weights$probability, c(1, 2, 4) / 7, tolerance = 1e-6)
  expect_identical(a$details$preprocessing[[1]]$schema$level, c("medium", "high"))
})

test_that("cross-fitting groups repeated and shared observations and estimates fold-local scaling", {
  x <- data.frame(x = rep(c(-3, -1, 1, 3), each = 2L))
  v <- ratio_fixture("v", x, rep(c(1, 2, 3, 4), each = 2), rep(letters[1:4], each = 2))
  d <- ratio_fixture("d", x, rep(c(4, 2, 1, 2), each = 2), rep(letters[1:4], each = 2))
  grp <- list(validation = stats::setNames(v$tasks$obs_id, v$tasks$task_id),
              deployment = stats::setNames(d$tasks$obs_id, d$tasks$task_id))
  priors <- c(validation = .25, deployment = .75)
  r <- weight_density_ratio(v, d, folds = 4, groups = grp, priors = priors, seed = 41)
  expect_identical(r$status, "success")
  expect_identical(r, weight_density_ratio(v, d, folds = 4, groups = grp, priors = priors, seed = 41))
  task <- r$details$partitions
  expect_true(all(vapply(split(task$fold, task$obs_id), function(f) length(unique(f)) == 1L, logical(1))))
  expect_identical(r$details$grouping$supplied_domains, names(grp))
  expect_false(r$details$grouping$verified_joint_identity)
  expect_equal(r$fit$folds$validation_prior, rep(.25, 4))
  expect_equal(r$fit$folds$deployment_prior, rep(.75, 4))
  expect_equal(r$fit$folds$n_train, rep(12, 4))
  z <- c(x$x, x$x)
  for (k in 1:4) {
    a <- task$fold != k & task$domain == 0L
    b <- task$fold != k & task$domain == 1L
    expected <- .25 * sum(z[a] * task$reference_probability[a]) / sum(task$reference_probability[a]) +
      .75 * sum(z[b] * task$reference_probability[b]) / sum(task$reference_probability[b])
    s <- r$details$preprocessing[[k]]$scaling
    expect_equal(s$origin + s$offset * s$unit, expected)
  }
  expect_true(all(r$fit$folds$validation_fit_mass < 1))
  expect_false(isTRUE(all.equal(r$weights$multiplier, weight_density_ratio(v, d,
    estimation = "apparent", priors = priors)$weights$multiplier)))
  own <- weight_density_ratio(v, d, folds = 4, seed = 41)$details$partitions
  expect_true(all(vapply(split(own$fold, own$group), function(f) length(unique(f)) == 1L, logical(1))))
  expect_equal(length(unique(own$group)), 8)
})

test_that("fold unseen levels and empirical target support are explicit", {
  x <- data.frame(f = c("a", "a", "b", "b"))
  v <- ratio_fixture("v", x)
  d <- ratio_fixture("d", x)
  group <- c("a", "a", "b", "b")
  r <- weight_density_ratio(v, d, folds = 2, groups = list(
    validation = stats::setNames(group, v$tasks$task_id),
    deployment = stats::setNames(group, d$tasks$task_id)))
  expect_identical(r$status, "prediction_unavailable")
  expect_equal(sum(r$fit$folds$unseen_categories), 8)
  expect_equal(r$details$probability_diagnostics$deployment_scored_fraction, 0)
  expect_true(all(is.na(r$weights$mass)))
  # Prediction backend can deliberately smooth over empirical lack of support.
  constant <- ratio_adapter_fixture(function(model, x, keys) stats::setNames(rep(.5, length(keys)), keys))
  d$values$f[4] <- "c"
  d$mass[4] <- 3
  a <- weight_density_ratio(v, d, classifier = constant, estimation = "apparent")
  expect_identical(a$status, "success")
  expect_equal(a$details$overlap$target_outside_any_probability, .5)
  expect_equal(a$details$overlap$target_outside_any_mass, 3)
  expect_identical(a$details$overlap$target_outside_task_ids, "d4")
})

test_that("custom fits expose actual priors and keyed predictions are verified", {
  v <- ratio_fixture("v", data.frame(x = 1:3))
  d <- ratio_fixture("d", data.frame(x = 1:3))
  fit <- function(x, domain, weights, priors, settings, seed, schema) {
    stopifnot(all(weights > 0), abs(sum(weights[domain == 1L]) - priors[["deployment"]]) < 1e-12)
    list(converged = TRUE, effective_priors = c(validation = .8, deployment = .2),
         model = NULL)
  }
  adapter <- ratio_adapter_fixture(function(model, x, keys) {
    rev(stats::setNames(ifelse(grepl("2$", keys), .4, .2), keys))
  }, fit)
  r <- weight_density_ratio(v, d, estimation = "apparent", classifier = adapter)
  expect_equal(r$details$predictions$ratio[1:3], c(1, 8 / 3, 1))
  expect_equal(r$fit$folds$validation_prior, .8)
  expect_equal(r$details$predictions$evaluation_probability[1:3], c(.5, 8 / 11, .5))
  expect_identical(r$settings$classifier$source, "declared")
  for (bad in list(function(model, x, keys) rep(.5, length(keys)),
                   function(model, x, keys) stats::setNames(rep(1.1, length(keys)), keys),
                   function(model, x, keys) stats::setNames(rep(.5, length(keys)), rev(seq_along(keys))))) {
    out <- weight_density_ratio(v, d, estimation = "apparent", classifier = ratio_adapter_fixture(bad))
    expect_identical(out$status, "prediction_unavailable")
    expect_match(out$fit$folds$message, "supplied keys")
  }
  errored <- adapter
  errored$fit <- function(...) stop("custom error")
  failed <- weight_density_ratio(v, d, estimation = "apparent", classifier = errored)
  expect_identical(failed$status, "fit_error")
  expect_match(failed$fit$folds$message, "custom error")
  expect_error(diagnose_shift(v, d, weights = list(failed = failed)), "Only successful")
})

test_that("zero, infinite and bounded ratios remain distinguishable", {
  v <- ratio_fixture("v", data.frame(x = 1:2))
  d <- ratio_fixture("d", data.frame(x = 1:2))
  extreme <- function(upper) ratio_adapter_fixture(function(model, x, keys) {
    stats::setNames(ifelse(keys == "validation:v1", 0,
                          ifelse(keys == "validation:v2", upper, .5)), keys)
  })
  zero <- weight_density_ratio(v, d, classifier = extreme(.5), estimation = "apparent")
  expect_identical(zero$status, "success")
  expect_equal(zero$weights$probability, c(0, 1))
  expect_identical(zero$details$predictions$ratio_status[1:2], c("zero", "finite"))
  inf <- weight_density_ratio(v, d, classifier = extreme(1), estimation = "apparent")
  expect_identical(inf$status, "infinite_ratio")
  expect_equal(inf$details$predictions$ratio[1:2], c(0, Inf))
  expect_equal(inf$details$probability_diagnostics$log_loss, Inf)
  clipped <- weight_density_ratio(v, d, classifier = extreme(1), estimation = "apparent",
                                  probability_bounds = c(.01, .9))
  expect_identical(clipped$status, "success")
  expect_equal(clipped$weights$probability, c(1, 891) / 892)
  expect_identical(clipped$details$validation_ratios$bounded, c(TRUE, TRUE))
  expect_equal(clipped$details$bounded_base_mass, 2)
  expect_identical(clipped$details$probability_diagnostics, inf$details$probability_diagnostics)

  fit <- function(...) list(model = NULL, converged = TRUE,
                            effective_priors = c(validation = 1, deployment = 1e-310))
  huge <- ratio_adapter_fixture(function(model, x, keys) stats::setNames(rep(.9, length(keys)), keys),
                                fit)
  stable <- weight_density_ratio(v, d, classifier = huge, estimation = "apparent")
  expect_identical(stable$status, "success")
  expect_equal(stable$weights$multiplier, c(1, 1))
  expect_true(all(stable$details$predictions$ratio_status == "overflow"))
  expect_true(is.finite(stable$details$probability_diagnostics$log_loss))
})

test_that("unpenalized separation and nonconvergence are invalid weight solutions", {
  v <- ratio_fixture("v", data.frame(x = 1:3))
  d <- ratio_fixture("d", data.frame(x = 4:6))
  full <- weight_density_ratio(v, d, estimation = "apparent")
  expect_identical(full$status, "separation")
  expect_true(full$fit$folds$separation_signal)
  quasi <- weight_density_ratio(v, ratio_fixture("d", data.frame(x = 3:5)), estimation = "apparent")
  expect_identical(quasi$status, "separation")
  partial <- weight_density_ratio(v, ratio_fixture("d", data.frame(x = 1:3), c(1, 1, 10)),
                                  estimation = "apparent", classifier_args = list(maxit = 1L))
  expect_identical(partial$status, "nonconverged")
  expect_true(all(is.na(partial$weights$multiplier)))
})

test_that("selected features reuse M4 eligibility and combine with other solutions", {
  v <- ratio_fixture("v", data.frame(x = c(1, 2, 2, 1), z = c(1, 2, 3, NA)), c(3, 1, 0, 2))
  d <- ratio_fixture("d", data.frame(x = 1:2, z = 1:2))
  before <- diagnose_shift(v, d, missing = "complete")
  r <- weight_density_ratio(before, features = "x", estimation = "apparent")
  expect_identical(r$status, "success")
  expect_identical(r$settings$features, "x")
  expect_equal(r$weights$multiplier, c(2 / 3, 2, 0, 0), tolerance = 1e-6)
  expect_equal(r$mass_summary$excluded_mass, c(2, 0))
  expect_true(all(is.na(r$details$predictions$probability_deployment[3:4])))
  cal <- weight_calibration(before, features = c(x = "quantile"), breaks = list(x = 1))
  shift <- diagnose_shift(v, d, missing = "complete", weights = list(
    ratio = r, calibration = cal, uniform = weight_uniform(before)))
  expect_equal(shift$marginal$ks[shift$marginal$solution == "ratio"], c(0, 0), tolerance = 1e-6)
  expect_equal(shift$marginal$ks[shift$marginal$solution == "calibration"], c(0, 0))
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_true(inherits(plot_weights(shift, solutions = "ratio"), "ggplot"))
  }
  expect_identical(weight_density_ratio(shift, features = "x", estimation = "apparent"), r)
  expect_error(weight_density_ratio(before, features = "unknown"), "Unknown")
  expect_error(weight_density_ratio(v, d, missing = "complete", classifier = "ranger"), "sampling")
})

test_that("glmnet optimizes the case-weighted likelihood for ridge, elastic net and lasso", {
  x <- matrix(rep(-1:1, 8), ncol = 1)
  domain <- rep(0:1, each = 12)
  counts <- c(rep(c(4, 2, 1), 4), rep(c(2, 2, 3), 4))
  priors <- c(validation = .5, deployment = .5)
  keys <- paste0("key", seq_len(nrow(x)))
  v <- ratio_fixture("v", data.frame(x = -1:1))
  d <- ratio_fixture("d", data.frame(x = -1:1))
  if (!requireNamespace("glmnet", quietly = TRUE)) {
    expect_error(weight_density_ratio(v, d, classifier = "glmnet"), "optional package")
  } else {
    for (alpha in c(0, .5, 1)) {
      pars <- list(alpha = alpha, lambda = .02, maxit = 100000L, thresh = 1e-10)
      weighted <- ratio_fit_glmnet(x, domain, counts / sum(counts), priors, pars, 1, NULL)
      rows <- rep(seq_len(nrow(x)), counts)
      expanded <- ratio_fit_glmnet(x[rows, , drop = FALSE], domain[rows],
                                   rep(1 / length(rows), length(rows)), priors, pars, 1, NULL)
      expect_true(weighted$converged)
      expect_equal(ratio_predict_glmnet(weighted$model, x, keys),
                   ratio_predict_glmnet(expanded$model, x, keys), tolerance = 1e-7)
    }
    out <- weight_density_ratio(v, d, classifier = "glmnet", estimation = "apparent",
                                classifier_args = list(lambda = .01))
    expect_identical(out$status, "success")
    expect_equal(out$weights$multiplier, rep(1, 3))
  }
})

test_that("glmnet conditions penalty selection on grouped outer training data", {
  skip_if_not_installed("glmnet")
  withr::local_seed(217)
  v <- ratio_fixture("v", data.frame(x = rnorm(60)), rep(1:3, 20),
                     rep(paste0("v", 1:30), each = 2))
  d <- ratio_fixture("d", data.frame(x = rnorm(60, .75)), rep(1:4, 15),
                     rep(paste0("d", 1:30), each = 2))
  rng <- .Random.seed
  run <- weight_density_ratio(v, d, classifier = "glmnet", folds = 4, seed = 41)
  expect_identical(.Random.seed, rng)
  expect_identical(run$status, "success")
  expect_equal(run$weights, weight_density_ratio(v, d, classifier = "glmnet",
    folds = 4, seed = 41)$weights)
  task <- run$details$partitions
  for (i in seq_len(nrow(run$fit$folds))) {
    k <- run$fit$folds$fold[i]
    evidence <- run$fit$backend[[i]]
    train <- which(task$fold != k & task$reference_probability > 0)
    test <- which(task$fold == k & task$reference_probability > 0)
    expect_identical(names(evidence$inner_foldid), task$key[train])
    groups <- split(evidence$inner_foldid, task$group[train])
    expect_true(all(lengths(lapply(groups, unique)) == 1L))
    expect_true(all(abs(as.matrix(evidence$inner_training_priors) - .5) < .02))
    z <- c(v$values$x, d$values$x)
    domain <- task$domain[train]
    p <- task$reference_probability[train]
    p <- p / (2 * ave(p, domain, FUN = sum))
    centre <- sum(p * z[train])
    scale <- sqrt(sum(p * (z[train] - centre)^2))
    matrix_at <- function(rows) cbind((z[rows] - centre) / scale, 0)
    independent <- glmnet::cv.glmnet(matrix_at(train), domain, weights = p,
      alpha = 0, family = "binomial", foldid = unname(evidence$inner_foldid),
      standardize = FALSE, type.measure = "deviance")
    expect_equal(evidence$realized_lambda, independent$lambda.1se)
    direct <- drop(predict(independent, matrix_at(test), type = "response", s = "lambda.1se"))
    expect_equal(run$details$predictions$probability_deployment[test], direct)
  }
  fixed <- weight_density_ratio(v, d, classifier = "glmnet",
    classifier_args = list(lambda = .01), folds = 4, seed = 41)
  expect_identical(fixed$status, "success")
  expect_true(all(vapply(fixed$fit$backend, function(x) {
    identical(x$tuning, "fixed") && identical(x$realized_lambda, .01) &&
      is.null(x$inner_foldid)
  }, logical(1))))
  expect_error(ratio_inner_folds(c("v", "v", "d1", "d2"), c(0L, 0L, 1L, 1L),
    rep(.25, 4), 3L, 41L), "lacks one domain")
})

test_that("GAM smooth selection and the explicit fixed penalty are distinct", {
  skip_if_not_installed("mgcv")
  x <- data.frame(x = seq(-2, 2, length.out = 31))
  v <- ratio_fixture("v", x)
  d <- ratio_fixture("d", x, 1 + x$x^2)
  selected <- weight_density_ratio(v, d, classifier = "gam", estimation = "apparent")
  fixed <- weight_density_ratio(v, d, classifier = "gam", estimation = "apparent",
    classifier_args = list(sp = 1, select = FALSE))
  expect_identical(selected$status, "success")
  expect_identical(selected$fit$backend[[1]]$reml_status, "full convergence")
  expect_length(selected$fit$backend[[1]]$realized_sp, 2L)
  expect_identical(fixed$status, "success")
  expect_equal(fixed$fit$backend[[1]]$realized_sp, 1)
  expect_error(weight_density_ratio(v, d, classifier = "gam",
    classifier_args = list(sp = 1, select = TRUE)), "sp = NULL")
})

test_that("GAM honors likelihood weights and estimates nonlinear terms", {
  x <- data.frame(cover = c("A", "B"))
  v <- ratio_fixture("v", x, c(3, 1))
  d <- ratio_fixture("d", x)
  if (!requireNamespace("mgcv", quietly = TRUE)) {
    expect_error(weight_density_ratio(v, d, classifier = "gam"), "optional package")
  } else {
    r <- weight_density_ratio(v, d, classifier = "gam", estimation = "apparent")
    expect_identical(r$status, "success")
    expect_equal(r$details$predictions$ratio[1:2], c(2 / 3, 2), tolerance = 1e-6)
    x <- data.frame(x = -3:3)
    a <- ratio_fixture("v", x)
    b <- ratio_fixture("d", x, c(4, 2, 1, 1, 1, 2, 4))
    nonlinear <- weight_density_ratio(a, b, classifier = "gam", estimation = "apparent",
                                      classifier_args = list(sp = .01))
    expect_identical(nonlinear$status, "success")
    expect_identical(nonlinear$fit$backend[[1]]$smooth, "x")
    expect_gt(nonlinear$weights$multiplier[1L], nonlinear$weights$multiplier[4L])
  }
})

test_that("optional classifiers report an unavailable backend at selection", {
  choose <- ratio_backend_settings
  mask <- new.env(parent = environment(choose))
  mask$requireNamespace <- function(package, quietly) package == "stats"
  environment(choose) <- mask
  columns <- data.frame(column = "x", type = "continuous")
  expect_error(choose("glmnet", list(), columns), "optional package 'glmnet'")
  expect_error(choose("gam", list(), columns), "optional package 'mgcv'")
  expect_identical(choose("logistic", list(), columns)$provenance$package, "stats")
})
