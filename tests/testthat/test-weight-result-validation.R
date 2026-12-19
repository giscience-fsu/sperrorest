semantic_weight_fixture <- function(prefix, mass, values = c("low", "high")) {
  keys <- paste0(prefix, seq_along(values))
  list(values = data.frame(task_id = keys, level = values),
       columns = data.frame(column = "level", definition = "Level", unit = "1", missing = "NA"),
       mass = stats::setNames(mass, keys), definition = "Weight validation fixture")
}

test_that("a matching result fingerprint is insufficient for reusable weights", {
  v <- semantic_weight_fixture("v", c(3, 1))
  d <- semantic_weight_fixture("d", c(1, 1))
  w <- weight_uniform(v, d)
  reseal <- function(x) {
    x$provenance$result_id <- weight_result_id(x)
    x
  }

  inconsistent <- w
  inconsistent$weights$mass <- c(2, 2)
  inconsistent$weights$probability <- c(.5, .5)
  inconsistent <- reseal(inconsistent)
  expect_error(diagnose_shift(v, d, weights = list(bad = inconsistent)), "masses or normalization")
  expect_error(regularize_weights(inconsistent, lambda = .3), "masses or normalization")

  shifted <- w
  shifted$deployment$mass <- c(2, 1)
  shifted$deployment$probability <- c(2, 1) / 3
  shifted$normalization$target <- 3
  expect_error(diagnose_shift(v, d, weights = list(bad = reseal(shifted))), "incompatible.*input")

  missing_key <- w
  missing_key$weights <- missing_key$weights[1L, , drop = FALSE]
  missing_key$weights$probability <- 1
  missing_key$normalization$base <- missing_key$normalization$estimation <- 3
  expect_error(diagnose_shift(v, d, weights = list(bad = reseal(missing_key))), "task IDs")

  excluded <- w
  excluded$weights$eligible[2L] <- FALSE
  expect_error(diagnose_shift(v, d, weights = list(bad = reseal(excluded))), "masses or normalization")
  failed_fit <- w
  failed_fit$fit$status <- "failed"
  expect_error(diagnose_shift(v, d, weights = list(bad = reseal(failed_fit))), "fit status")

  rounded <- w
  rounded$weights$probability <- rounded$weights$probability + c(1, -1) * .Machine$double.eps
  rounded$normalization$estimation <- 4 * (1 + .Machine$double.eps)
  expect_equal(diagnose_shift(v, d, weights = list(rounded = reseal(rounded)))$marginal$
                 total_variation, c(.25, .25))
})

test_that("subnormal masses cannot silently round away density-ratio alignment", {
  tiny <- .Machine$double.xmin * .Machine$double.eps
  skip_if(tiny == 0, "subnormal doubles unavailable")
  v <- semantic_weight_fixture("v", rep(tiny, 2))
  d <- semantic_weight_fixture("d", c(13, 7))
  # The ordinary logistic fit estimates q = (.65, .35) on these two levels.
  # Raw masses rounded to the nearest positive subnormal would give q = (.5, .5).
  w <- weight_density_ratio(v, d, estimation = "apparent")
  expect_identical(w$status, "numerical_failure")
  expect_true(all(is.na(w$weights$mass)))
  scaled <- weight_density_ratio(semantic_weight_fixture("v", c(1, 1)), d,
                                 estimation = "apparent")
  expect_identical(scaled$status, "success")
  expect_equal(scaled$weights$probability, c(.65, .35), tolerance = 1e-7)
})

test_that("malformed classifier fit flags cannot bypass failure checks", {
  v <- semantic_weight_fixture("v", c(3, 1))
  d <- semantic_weight_fixture("d", c(1, 1))
  adapter <- list(name = "Flag example", version = "1",
    fit = function(x, domain, weights, priors, settings, seed, schema) {
      list(model = NULL, converged = TRUE, separated = settings$separated,
           effective_priors = priors)
    },
    predict = function(model, x, keys) stats::setNames(rep(.5, length(keys)), keys))
  for (flag in list("TRUE", NA, c(FALSE, TRUE))) {
    w <- weight_density_ratio(v, d, classifier = adapter, estimation = "apparent",
                              classifier_args = list(separated = flag))
    expect_identical(w$status, "fit_error")
    expect_match(w$fit$folds$message, "separated.*logical")
  }
})
