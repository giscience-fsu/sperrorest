test_that("exported functions retain their legacy arguments and defaults", {
  baseline <- new.env(parent = baseenv())
  sys.source(test_path("fixtures", "public-signatures.R"), envir = baseline)
  for (name in ls(baseline)) {
    expect_identical(formals(getExportedValue("sperrorest", name)),
                     formals(baseline[[name]]), info = name)
  }
})

test_that("default result and summary preserve fold and pooled metric semantics", {
  ref <- performance_reference()
  d <- ref$regression
  result <- sperrorest(obs ~ 1, d, model_fun = stats::lm,
                       pred_fun = function(object, newdata) newdata$pred,
                       smp_fun = partition_factor, smp_args = list(fac = "fold"),
                       progress = FALSE)
  expect_identical(class(result), "sperrorest")
  expect_identical(names(result), c("error_rep", "error_fold", "represampling",
                                   "importance", "benchmark", "package_version"))
  expect_identical(class(result$error_rep), "sperrorestreperror")
  expect_identical(class(result$error_fold), "sperroresterror")
  expect_identical(class(result$package_version), "sperrorestpackageversion")
  expect_null(result$importance)
  expect_null(result$benchmark)
  metrics <- c("bias", "stddev", "rmse", "mad", "median", "iqr", "count")
  expect_identical(names(result$error_rep),
                   c(paste0("train_", metrics), paste0("test_", metrics)))
  expect_identical(names(result$error_fold[[1]][[1]]$test), metrics)
  expect_equal(result$error_rep$test_count, 4)
  expect_equal(result$error_rep$test_bias, 1)
  expect_equal(result$error_rep$test_rmse, sqrt(ref$mse))

  whole <- summary(result)
  expect_identical(names(whole), c("error_rep", "error_fold", "represampling",
                                   "importance", "benchmark", "packageVersion"))
  expect_identical(names(whole$error_fold), c("mean", "sd", "median", "IQR"))
  expect_equal(finite_summary_mean(whole$error_fold, "test.rmse"), sqrt(8 / 3) / 2)
  expect_equal(finite_summary_mean(whole$error_rep, "test_rmse"), sqrt(2))
  folds <- summary(result$error_fold, level = 2)[[1]]
  expect_equal(folds$test.count, c(1, 3))
  expect_equal(folds$test.rmse, c(0, sqrt(8 / 3)))
})

test_that("binary scores and labels preserve event and metric conventions", {
  ref <- performance_reference()
  d <- ref$binary
  # ROCR's ordering agrees with the declared event for these labels.
  ordered_labels <- d$obs
  levels(ordered_labels) <- c("absent", "present")
  scores <- err_default(ordered_labels, d$score)
  expect_identical(names(scores), c("auroc", "error", "accuracy", "sensitivity",
    "specificity", "fpr70", "fpr80", "fpr90", "tpr80", "tpr90", "tpr95",
    "events", "count"))
  expect_equal(scores$auroc, ref$auc)
  expect_equal(scores$sensitivity, 1)
  expect_equal(scores$specificity, 0.5)
  labels <- factor(c("well", "case", "case", "case"), levels = c("case", "well"))
  classes <- err_default(d$obs, labels)
  expect_identical(names(classes), c("error", "accuracy", "sensitivity",
    "specificity", "ppv", "npv", "kappa", "events", "count"))
  expect_equal(classes$accuracy, 3 / 4)
  expect_equal(classes$ppv, 2 / 3)
  expect_equal(classes$events, 2)
})

test_that("hand-calculated weighted references agree with direct arithmetic", {
  ref <- performance_reference()
  d <- ref$regression
  expect_equal(sum(d$mass * (d$obs - d$pred)^2) / sum(d$mass), ref$weighted_mse)
  b <- ref$binary
  pos <- b[b$obs == "case", ]
  neg <- b[b$obs == "well", ]
  pairs <- outer(pos$score, neg$score, "-")
  credit <- (pairs > 0) + 0.5 * (pairs == 0)
  pair_mass <- outer(pos$mass, neg$mass)
  expect_equal(sum(credit * pair_mass) / sum(pair_mass), ref$weighted_auc)
})
