test_that("the Zermatt BTS and Meuse endpoints match the reference examples", {
  # Pinned companion CSVs, example_brenning_2005_bts and example_meuse_logzinc_lm_100m.
  bts <- support_adjust_performance("r2_cor", .451, .05, 4.19,
    support_difference = .762890520325107)
  expect_equal(bts$adjusted, .559558406789322, tolerance = 1e-12)
  expect_equal(bts$variance$latent_to_observed_ratio, .805992715912862, tolerance = 1e-12)
  expect_equal(support_adjust_performance("rmse", 1.81659021245849, .05,
    support_difference = .762890520325107)$adjusted, 1.57705722143329, tolerance = 1e-12)

  zn <- support_adjust_performance("r2_pred", .654428106158455, 0,
    .521112260099211, assessment_variance = .420068456681385)
  expect_equal(zn$adjusted, .811845079173239, tolerance = 1e-12)
  cd <- support_adjust_performance("mse", .658342215439615^2, 0,
    support_difference = .637089814771771)
  expect_equal(cd$candidate, -.203675342141831, tolerance = 1e-12)
  expect_identical(cd$status, "non_informative")
  expect_true(is.na(cd$adjusted))
})

test_that("an archived simulation replicate yields the reference adjustments", {
  # sc002_q010_rb02_micro-moderate_r230_block_targeted, replicate 1.
  expect_equal(support_adjust_performance("correlation", .338543370772831,
    .111111111111111, 1.11111111111111)$adjusted, .356856046131008, tolerance = 1e-12)
  expect_equal(support_adjust_performance("r2_cor", .114611613894231,
    .111111111111111, 1.11111111111111,
    assessment_variance = .505555046040223)$adjusted, .251893910777273, tolerance = 1e-12)
  expect_equal(support_adjust_performance("rmse", 1.03206132384941,
    .111111111111111, support_difference = .494444953959777)$adjusted,
    .677934002034798, tolerance = 1e-12)
})

test_that("identical support and zero error leave each raw metric intact", {
  values <- c(correlation = -.6, r2_cor = .36, r2_pred = -.5, mse = 3, rmse = sqrt(3))
  for (metric in names(values)) {
    value <- values[[metric]]
    no_error <- support_adjust_performance(metric, value, 0, 2)
    same_support <- support_adjust_performance(metric, value, 0, 2, assessment_variance = 2)
    expect_identical(no_error$adjusted, value)
    expect_identical(same_support$adjusted, value)
    expect_identical(same_support$target, "assessment_support")
  }
  expect_equal(support_adjust_performance("r2_pred", -.5, .25, 2,
    assessment_variance = 1)$adjusted, -1)
  expect_equal(support_adjust_performance("rmse", 1, .25,
    support_difference = .75)$adjusted, 0)
})

test_that("undefined and non-informative scenarios are distinguished", {
  singular <- support_adjust_performance("correlation", .4, 1, 1)
  expect_identical(singular$reason, "zero_variance_denominator")
  expect_true(is.na(singular$adjusted))
  expect_equal(support_adjust_performance("mse", 2, 1, 1)$adjusted, 1)
  bad_r <- support_adjust_performance("correlation", -.8, .75, 1)
  expect_identical(bad_r$status, "non_informative")
  expect_equal(bad_r$candidate, -1.6)
  expect_true(is.na(bad_r$adjusted))
  expect_identical(support_adjust_performance("rmse", .5, .5)$reason, "negative_corrected_mse")
  expect_identical(support_adjust_performance("r2_pred", .5, 0, 2,
    assessment_variance = 0)$status, "undefined")
  expect_identical(support_adjust_performance("mse", 1, 0, 1,
    assessment_variance = 2)$reason, "incompatible_support_variances")
  expect_identical(support_adjust_performance("rmse", 1e200, .5)$status, "numerical_failure")
})

test_that("invalid metrics and insufficient inputs are rejected", {
  expect_error(support_adjust_performance("mae", 1, 0), "supported metric")
  expect_error(support_adjust_performance("r2_pred", .5, .2), "observation_variance")
  expect_error(support_adjust_performance("r2_cor", 1.1, 0, 1), "estimate")
  expect_error(support_adjust_performance("r2_cor", NA_real_, 0, 1), "estimate")
  expect_error(support_adjust_performance("mse", 1, -1), "measurement_error_variance")
  expect_error(support_adjust_performance("mse", 1, .5, 2, 1, .5), "not both")
  expect_error(spherical_support_variance(0, 1, 1), "positive")
  expect_error(spherical_support_variance(1, 1, 1, true_nugget = -1), "true_nugget")
})

test_that("spherical square integration matches a polar-coordinate calculation", {
  # For cutoff a <= 1 on a unit square, the nonzero integrand occupies a
  # quarter disk. Integrate the triangular lag density times the spherical
  # polynomial over radius and angle independently.
  for (a in c(1e-6, .25, 1)) {
    expected <- a^2 * (pi / 5 - a / 3 + 3 * a^2 / 70)
    value <- spherical_support_variance(1, 2, a, .4)
    expect_equal(value$assessment_variance / (2 * expected), 1, tolerance = 1e-8)
    expect_equal(value$reference_variance, 2.4)
    expect_equal(value$support_difference, 2.4 - 2 * expected)
  }
  expect_equal(spherical_support_variance(100, 1, 200)$assessment_variance,
               spherical_support_variance(1, 1, 2)$assessment_variance)
  expect_equal(spherical_support_variance(1, 0, 1, .4)$assessment_variance, 0)
  expect_equal(spherical_support_variance(1, 1, 1e100)$assessment_variance, 1)
  # Reference linear disk formula with spherical practical range.
  ratio <- 1 / (2 * sqrt(pi))
  expected <- 1 - 128 / (45 * pi) * (1.5 * ratio - .5 * ratio^3)
  expect_equal(spherical_support_variance(100, 1, 200, .4, "linear_disk")$assessment_variance,
               expected)
})
