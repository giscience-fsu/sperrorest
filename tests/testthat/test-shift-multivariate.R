multi_tasks <- function(x, y, prefix, mass = rep(1, length(x)), obs = seq_along(x)) {
  id <- paste0(prefix, seq_along(x))
  list(values = data.frame(task_id = id, x, y),
       columns = data.frame(column = c("x", "y"), definition = c("X", "Y"),
                            unit = "1", missing = "NA"),
       tasks = data.frame(task_id = id, obs_id = as.character(obs)),
       definition = "Multivariate test",
       mass = stats::setNames(mass, id))
}

test_that("opposing dependence gives positive exact energy despite identical marginals", {
  a <- multi_tasks(rep(c(-1, 1), each = 2), rep(c(-1, 1), each = 2), "v")
  b <- multi_tasks(a$values$x, -a$values$y, "d")
  r <- diagnose_shift(a, b)
  expect_equal(r$marginal$ks, c(0, 0))
  fit <- diagnose_shift_multivariate(r, c("x", "y"), block_size = 1L)
  expect_equal(fit$energy$cross, 2)
  expect_equal(fit$energy$within_validation, sqrt(2))
  expect_equal(fit$energy$energy, 4 - 2 * sqrt(2))
  expect_equal(diagnose_shift_multivariate(r, c("x", "y"), block_size = 3L)$energy, fit$energy)
  expect_equal(diagnose_shift_multivariate(diagnose_shift(a, a), c("x", "y"))$energy$energy, 0)
  expect_error(diagnose_shift_multivariate(r, c("x", "y"), block_size = 1025L), "block_size")
  expect_identical(unserialize(serialize(fit, NULL)), fit)
})

test_that("weighted energy aligns exactly under fixed scaling and handles constants", {
  a <- multi_tasks(c(0, 2), c(0, 0), "v", c(3, 1))
  b <- multi_tasks(c(0, 2), c(0, 0), "d")
  r <- diagnose_shift(a, b, weights = list(aligned = c(v1 = 1, v2 = 3)))
  fit <- diagnose_shift_multivariate(r, c("x", "y"), c("energy", "pca"), scales = c(y = 1, x = 1))
  expect_equal(fit$energy$energy, c(.25, 0))
  expect_equal(fit$energy$within_validation, c(.75, 1))
  expect_identical(unname(fit$provenance$common_scaling$active), c(TRUE, FALSE))
  expect_identical(fit$pca$status, "one_axis")
  constant <- multi_tasks(c(1, 1), c(3, 3), "v")
  degenerate <- diagnose_shift_multivariate(diagnose_shift(constant, constant),
    c("x", "y"), c("energy", "pca"))
  expect_equal(degenerate$energy$energy, 0)
  expect_identical(degenerate$pca$status, "constant")
  expect_equal(nrow(degenerate$pca$coordinates), 4L)
})

test_that("grouped cross-fitting is reproducible and uses only fold training preprocessing", {
  x <- c(0, 0, 1, 1, 2, 2, 4, 4)
  y <- c(1, 1, 2, 2, 1, 1, 5, 5)
  obs <- rep(1:4, each = 2)
  a <- multi_tasks(x, y, "v", obs = obs)
  b <- multi_tasks(x, y, "d", obs = obs)
  r <- diagnose_shift(a, b, weights = list(alternative = stats::setNames(c(rep(1, 6), 4, 4),
                                                                          a$values$task_id)))
  groups <- list(validation = stats::setNames(as.character(obs), a$values$task_id),
                 deployment = stats::setNames(as.character(obs), b$values$task_id))
  run <- function() diagnose_shift_multivariate(r, c("x", "y"), "classifier",
    classifier = "both", folds = 4, groups = groups, seed = 12L)
  result <- run()
  fit <- result$classifier$Validation
  expect_identical(result, run())
  expect_true(all(lengths(lapply(split(fit$partitions$fold, fit$partitions$group), unique)) == 1L))
  expect_equal(fit$predictions$base$probability_deployment, rep(.5, 16))
  fixed <- subset(fit$statistics, strategy == "fixed")
  expect_equal(fixed$auc_deployment_above_validation, rep(.5, 2))
  expect_equal(fixed$brier, rep(.25, 2))
  expect_false(identical(fit$fits$base$scaling, fit$fits$refits$alternative$scaling))
  for (i in seq_along(fit$fits$base$scaling)) {
    s <- fit$fits$base$scaling[[i]]
    test <- fit$partitions$fold[1:8] == fit$fits$base$folds$fold[i]
    expect_equal(s$origin + s$offset * s$unit, c(mean(x[!test]), mean(y[!test])))
  }
  no_map <- diagnose_shift_multivariate(r, c("x", "y"), "classifier", folds = 3)$classifier$Validation
  groups_default <- no_map$partitions$group
  expect_equal(length(unique(groups_default)), 8)
  expect_true(all(lengths(lapply(split(no_map$partitions$fold, groups_default), unique)) == 1L))
})

test_that("classifier scores use weighted ties and faults retain missing coverage", {
  score <- c(.1, .6, .6, .8)
  domain <- c(0L, 0L, 1L, 1L)
  mass <- c(.75, .25, .6, .4)
  result <- shift_domain_scores(score, domain, mass)
  expect_equal(result$auc_deployment_above_validation, .75 + .25 * (.6 / 2 + .4))
  expect_equal(result$brier, (.75 * .1^2 + .25 * .6^2 + .6 * .4^2 + .4 * .2^2) / 2)
  score[4] <- NA
  missing <- shift_domain_scores(score, domain, mass)
  expect_equal(missing$deployment_scored_fraction, .6)
  expect_true(is.na(missing$brier))
  x <- cbind(x = c(-4, -3, -2, -1, 1, 2, 3, 4), y = 0)
  domain <- rep(c(0L, 1L), each = 4)
  partition <- rep(1:2, 4)
  mass <- rep(.25, 8)
  run <- function(adapter) shift_fit_domain(x, domain, mass, partition, NULL, adapter)
  separated <- run(shift_domain_logistic)
  expect_true(all(separated$folds$separation_signal | separated$folds$status == "nonconverged"))
  failed <- run(function(...) stop("Synthetic adapter failure"))
  expect_true(all(failed$folds$status == "fit_error"))
  expect_true(all(is.na(failed$scores)))
  short <- run(function(a, b, d, w) shift_domain_logistic(a, b, d, w, stats::glm.control(maxit = 1)))
  expect_true(all(short$folds$status == "nonconverged"))
  expect_true(all(is.na(short$scores)))
})

test_that("matching verified location registries create joint evaluation groups", {
  d <- data.frame(x = 1:6, y = 0, id = letters[1:6], a = 1:6, b = c(1, 0, 1, 0, 1, 0))
  v <- validation_design(d, c("x", "y"), id = "id", predictors = c("a", "b"),
    partitions = list(f1 = list(train = 4:6, test = 1:3), f2 = list(train = 1:3, test = 4:6)))
  p <- deployment_task(d, d, c("x", "y"), id = "id", newid = "id", predictors = c("a", "b"))
  add <- function(o) attach_task_descriptors(o, "variables", characterize_tasks(
    o, descriptor_predictors, list(columns = c("a", "b"))))
  r <- diagnose_shift(add(v), add(p))
  f <- diagnose_shift_multivariate(r, c("a", "b"), "classifier", folds = 3)$classifier$Validation
  expect_true(f$grouping$verified_joint_identity)
  expect_equal(length(unique(f$partitions$group)), 6)
  expect_true(all(lengths(lapply(split(f$partitions$fold, f$partitions$obs_id), unique)) == 1L))
})

test_that("common PCA fits a single reference with one copy of deployment", {
  a <- multi_tasks(c(0, 0, 2, 2), c(0, 2, 0, 2), "v")
  b <- multi_tasks(a$values$x + 2, a$values$y, "u")
  target <- multi_tasks(a$values$x + 4, a$values$y, "d")
  r <- list(A = diagnose_shift(a, target), B = diagnose_shift(b, target))
  fit <- diagnose_shift_multivariate(r, c("x", "y"), "pca", scales = c(x = 1, y = 1))
  expect_equal(fit$provenance$reference, c("validation:A" = .25, "validation:B" = .25,
                                         deployment = .5))
  s <- fit$provenance$common_scaling
  expect_equal(s$origin + s$offset * s$unit, c(3.5, 1))
  coords <- fit$pca$coordinates
  expect_equal(nrow(coords), 12)
  expect_equal(sum(coords$domain == "deployment"), 4)
  expect_equal(sum(fit$pca$explained_fraction), 1)
  expected <- sweep(as.matrix(target$values[c("x", "y")]), 2, c(3.5, 1)) %*% fit$pca$loadings
  expect_equal(unname(as.matrix(coords[coords$domain == "deployment", c("PC1", "PC2")])),
               unname(expected))
  expect_identical(fit, unserialize(serialize(fit, NULL)))
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    plot <- plot_shift_pca(fit)
    expect_s3_class(plot, "ggplot")
    expect_equal(length(unique(plot$data$series)), 3)
    expect_true(length(ggplot2::ggplot_build(plot)$data) > 0)
  }
})
