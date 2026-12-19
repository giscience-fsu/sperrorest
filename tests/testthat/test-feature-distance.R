feature_fixture <- function() {
  data.frame(x = c(0, 0, 3, 10), y = 0, site = letters[1:4],
             height = c(0, 0, 6, 6), width = c(0, 4, 8, 8), constant = 7,
             habitat = factor(c("novel", "wet", "dry", "wet"),
                              levels = c("wet", "dry", "novel", "unused")),
             grade = ordered(c("mid", "high", "low", "mid"),
                             levels = c("low", "mid", "high", "unused")),
             stringsAsFactors = FALSE)
}

feature_target <- function(data, training, query = data[1, ], predictors = setdiff(
  names(data), c("x", "y", "site"))) {
  deployment_task(data, query, c("x", "y"), "site", newid = "site",
                  training = training, predictors = predictors)
}

test_that("standardized Euclidean ranks use known scales and retain occurrences", {
  d <- feature_fixture()
  target <- feature_target(d, c("d", "a", "c", "b", "c"))
  result <- characterize_tasks(target, descriptor_feature_distance, list(
    columns = c("height", "width"), scales = list(height = 3, width = 4),
    ranks = c(3, 1, 2, 4, 5), exclude_self = TRUE))
  expect_identical(names(result$values), c("task_id", paste0("seuclidean_nn_", c(3, 1, 2, 4, 5))))
  expect_equal(as.numeric(result$values[1, -1]), c(sqrt(8), 1, sqrt(8), sqrt(8), NA))
  expect_identical(result$columns$unit, rep("1", 5))
  prep <- result$provenance$recorded$preprocessing[[1]]$settings
  expect_identical(prep$source, "external")
  expect_equal(prep$variables$scale, c(3, 4))
  same_features <- feature_target(d, "d", query = d[3, ])
  zero <- characterize_tasks(same_features, descriptor_feature_distance,
                             list(columns = c("height", "width"), scales = list(height = 3, width = 4)))
  expect_equal(zero$values$seuclidean_nn_1, 0)
  large <- transform(d, height = c(-1e308, 1e308, 6, 6))
  finite <- characterize_tasks(feature_target(large, 2), descriptor_feature_distance,
                               list(columns = "height", scales = list(height = 1e308)))
  expect_equal(finite$values$seuclidean_nn_1, 2)
})

test_that("reference training scales include repeated draws and omit constants", {
  d <- feature_fixture()
  target <- feature_target(d, c(2, 2, 3), query = transform(d[1, ], height = 3))
  result <- characterize_tasks(target, descriptor_feature_distance,
                               list(columns = c("height", "constant"), ranks = 1:3))
  prep <- result$provenance$recorded$preprocessing[[1]]$settings
  expect_identical(prep$source, "training")
  expect_equal(prep$variables$scale, c(sqrt(12), 0))
  expect_identical(prep$variables$active, c(TRUE, FALSE))
  expect_equal(as.numeric(result$values[1, -1]), rep(3 / sqrt(12), 3))
  none <- characterize_tasks(target, descriptor_feature_distance, list(columns = "constant"))
  expect_true(is.na(none$values$seuclidean_nn_1))
  query <- transform(d[1, ], height = NA_real_, constant = 8)
  missing <- characterize_tasks(feature_target(d, 2:3, query), descriptor_feature_distance,
    list(columns = c("height", "constant"), scales = list(height = 3, constant = 1)))
  expect_true(is.na(missing$values$seuclidean_nn_1))
})

test_that("Gower averages mixed contributions and defines missing and novel labels", {
  d <- feature_fixture()
  p <- d[1, ]
  p$height <- 3
  target <- feature_target(d, 2:4, p)
  x <- characterize_tasks(target, descriptor_feature_distance, list(
    columns = c("height", "habitat", "grade", "constant"), method = "gower", ranks = 1:4))
  # All nominal comparisons mismatch. Grade differences are 1/3, 1/3 and zero.
  expect_equal(as.numeric(x$values[1, -1]), c(1.5 / 3, (1.5 + 1 / 3) / 3,
                                             (1.5 + 1 / 3) / 3, NA))
  expect_identical(x$provenance$recorded$preprocessing[[1]]$settings$ordinal_levels$grade,
                   c("low", "mid", "high", "unused"))
  p$height <- 30
  p$habitat[] <- NA
  p$grade[] <- NA
  outside <- characterize_tasks(feature_target(d, 2:4, p), descriptor_feature_distance,
    list(columns = c("height", "habitat", "grade"), method = "gower", ranks = 1:3))
  expect_equal(as.numeric(outside$values[1, -1]), c(1, 1, 1))
  p$height <- NA_real_
  all_missing <- characterize_tasks(feature_target(d, 2:4, p), descriptor_feature_distance,
    list(columns = c("height", "habitat", "grade"), method = "gower"))
  expect_true(is.na(all_missing$values$gower_nn_1))
  p$grade <- ordered("mid", levels = c("mid", "high", "low"))
  expect_error(characterize_tasks(feature_target(d, 2:4, p), descriptor_feature_distance,
                                 list(columns = "grade", method = "gower")), "same declared levels")
  p$habitat <- "truly new label"
  new <- characterize_tasks(feature_target(d, 2:4, p), descriptor_feature_distance,
                            list(columns = "habitat", method = "gower"))
  expect_equal(new$values$gower_nn_1, 1)
})

test_that("common scales, fitted scales and predictor choices have distinct provenance", {
  d <- feature_fixture()
  p <- d[1:2, ]
  p$height <- c(3, 3)
  target <- deployment_task(d, p, c("x", "y"), training = list(wide = 2:3, narrow = c(2, 2, 2)),
                           context = c("wide", "narrow"), predictors = c("height", "width"))
  common <- characterize_tasks(target, descriptor_feature_distance,
                               list(columns = "height", scales = list(height = 3)))
  fitted <- characterize_tasks(target, descriptor_feature_distance, list(columns = "height"))
  expect_equal(common$values$seuclidean_nn_1, c(1, 1))
  expect_equal(fitted$values$seuclidean_nn_1, c(1 / sqrt(2), NA))
  expect_identical(common$provenance$recorded$definition$predictors, "height")
  expect_false(identical(common$provenance$verified$descriptor_id, fitted$provenance$verified$descriptor_id))
  alternate <- characterize_tasks(target, descriptor_feature_distance,
                                  list(columns = "width", scales = list(width = 3)))
  expect_false(identical(common$provenance$verified$descriptor_id, alternate$provenance$verified$descriptor_id))
  restored <- unserialize(serialize(fitted, NULL))
  expect_identical(attach_task_descriptors(target, "feature", restored)$descriptors$feature, fitted)
  restored$provenance$recorded$preprocessing[[1]]$settings$variables$scale <- 99
  expect_error(attach_task_descriptors(target, "feature", restored), "modified")
  expect_error(characterize_tasks(target, descriptor_feature_distance,
                                 list(columns = "height", scales = list(width = 3))), "Scales")
  expect_error(characterize_tasks(target, descriptor_feature_distance, list(columns = "x")), "declared")
})

test_that("feature calculations and definitions agree across validation and deployment", {
  d <- feature_fixture()
  fields <- c("height", "habitat", "grade")
  v <- validation_design(d, c("x", "y"), id = "site", predictors = fields,
                         partitions = list(A = list(train = 2:4, test = 1)))
  p <- feature_target(d, 2:4, predictors = fields)
  settings <- list(columns = fields, method = "gower", ranks = 1:3, scales = list(height = 10))
  a <- characterize_tasks(v, descriptor_feature_distance, settings)
  b <- characterize_tasks(p, descriptor_feature_distance, settings)
  expect_identical(a$values[-1], b$values[-1])
  expect_identical(a$columns, b$columns)
  expect_identical(a$provenance$verified$descriptor_id, b$provenance$verified$descriptor_id)
  expect_identical(a$provenance$recorded$preprocessing[[1]]$settings,
                   b$provenance$recorded$preprocessing[[1]]$settings)
  expect_error(characterize_tasks(v, descriptor_feature_distance, list(columns = "habitat")),
               "continuous predictors")
})
