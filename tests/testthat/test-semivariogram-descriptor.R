semivariance_fixture <- function() {
  data.frame(x = c(0, 0, 3, 6), y = c(0, 0, 4, 8), site = letters[1:4],
             stringsAsFactors = FALSE)
}

test_that("exponential semivariance distinguishes exact zero and the nugget limit", {
  expected <- c(0, 1 + 2 * (1 - exp(-1e-10)), 1 + 2 * (1 - exp(-1)),
                1 + 2 * (1 - exp(-2)))
  expect_equal(exponential_semivariance(c(0, 5e-10, 5, 10), 5, 2, 1), expected)
  expect_identical(exponential_semivariance(c(0, 5), 5, 0, 1), c(0, 1))
})

test_that("semivariogram ranks retain coincident and repeated eligible occurrences", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- semivariance_fixture()
  t <- deployment_task(d, d[1, ], c("x", "y"), "site", 3857, newid = "site",
                       training = c(1, 4, 2, 3, 3))
  args <- list(k = c(3, 1, 4, 5), scale = 5, partial_sill = 2, nugget = 1,
               exclude_self = TRUE)
  x <- characterize_tasks(t, descriptor_semivariogram, args)
  gamma5 <- 1 + 2 * (1 - exp(-1))
  gamma10 <- 1 + 2 * (1 - exp(-2))
  expect_identical(names(x$values), c("task_id", "semivariance_k3", "semivariance_k1",
                                     "semivariance_k4", "semivariance_k5"))
  expect_equal(as.numeric(x$values[1, -1]), c(2 * gamma5 / 3, 0, (2 * gamma5 + gamma10) / 4, NA))
  args$normalize <- TRUE
  normalized <- characterize_tasks(t, descriptor_semivariogram, args)
  expect_equal(as.numeric(normalized$values[1, -1]), as.numeric(x$values[1, -1]) / 3)
  expect_identical(normalized$columns$unit, rep("1", 4))
  expect_equal(normalized$provenance$recorded$definition$semivariogram$total_sill, 3)
  expect_false(identical(x$provenance$verified$descriptor_id,
                         normalized$provenance$verified$descriptor_id))
})

test_that("invalid parameters and custom outputs fail explicitly", {
  for (scale in list(0, -1, Inf, NA)) {
    expect_error(prepare_semivariogram(scale = scale, partial_sill = 1), "scale")
  }
  expect_error(prepare_semivariogram(scale = 1, partial_sill = -1), "partial_sill")
  expect_error(prepare_semivariogram(scale = 1, partial_sill = 1, nugget = -1), "nugget")
  expect_error(prepare_semivariogram(scale = 1, partial_sill = 0, normalize = TRUE),
               "positive finite total sill")
  expect_error(prepare_semivariogram(scale = 1, partial_sill = 1e308, nugget = 1e308),
               "Total sill must be finite")
  expect_error(prepare_semivariogram(identity, normalize = TRUE), "total sill")
  for (output in list(1, c(0, -1), c(0, Inf), c(1, 1), c(0, NA), c(0i, 1i))) {
    model <- prepare_semivariogram(function(lag) output)
    expect_error(evaluate_reference_semivariance(c(0, 5), model), "one finite nonnegative")
  }
})

test_that("a declared custom reference is reusable across domains and serialization", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- semivariance_fixture()
  v <- validation_design(d, c("x", "y"), crs = 3857,
                         partitions = list(A = list(train = 2:4, test = 1)))
  p <- deployment_task(d, d[1, ], c("x", "y"), crs = 3857, training = 2:4)
  settings <- list(k = 1:3, normalize = TRUE, total_sill = 10)
  fun <- function(lag) pmin(lag, 10)
  run <- function(object, label) characterize_tasks(object, descriptor_semivariogram, settings,
    reference_model = fun, reference_provenance = list(reference_version = label))
  a <- run(v, "linear-v1")
  b <- run(p, "linear-v1")
  expect_equal(as.numeric(a$values[1, -1]), c(0, 1 / 4, 1 / 2))
  expect_identical(a$values[-1], b$values[-1])
  expect_identical(a$columns, b$columns)
  expect_identical(a$provenance$verified$descriptor_id, b$provenance$verified$descriptor_id)
  expect_identical(a$provenance$recorded$definition$semivariogram$kind, "declared_function")
  expect_false(identical(run(v, "linear-v2")$provenance$verified$descriptor_id,
                         a$provenance$verified$descriptor_id))
  restored <- unserialize(serialize(a, NULL))
  expect_identical(attach_task_descriptors(v, "semivariance", restored)$descriptors$semivariance, a)
  expect_error(characterize_tasks(v, descriptor_semivariogram, reference_model = fun),
               "reference_provenance")
})

test_that("geographic semivariance uses metre-valued spherical lags", {
  skip_if_not_installed("sf")
  skip_if_not_installed("s2")
  d <- data.frame(x = c(179, -179), y = 0)
  t <- deployment_task(d, d[1, ], c("x", "y"), crs = 4326, training = 2)
  x <- characterize_tasks(t, descriptor_semivariogram,
                          list(scale = 6371010 * pi / 90, partial_sill = 2))
  expect_equal(x$values$semivariance_k1, 2 * (1 - exp(-1)))
})
