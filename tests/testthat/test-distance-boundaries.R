test_that("legacy distance selects nearest candidates before reducing query rows", {
  query <- data.frame(e = c(6, 0, 3, 3), n = c(8, 0, 4, 4))
  reference <- data.frame(e = c(0, 6), n = c(0, 0))
  nearest <- dataset_distance(query, reference, "e", "n", fun = NULL)
  expect_equal(nearest, c(8, 0, 5, 5))
  expect_equal(dataset_distance(query, reference, "e", "n"), 4.5)
  expect_equal(dataset_distance(query, reference, "e", "n", fun = range),
               c(0, 8))

  query$n[2] <- NA_real_
  expect_equal(dataset_distance(query, reference, "e", "n", fun = NULL),
               c(8, NA, 5, 5))
  expect_equal(dataset_distance(query, reference, "e", "n", na.rm = TRUE), 6)
})

test_that("disc radius and buffer use separate inclusive and strict boundaries", {
  d <- data.frame(x = c(0, 3, 6, 7, 20), y = c(0, 4, 0, 0, 0))
  partition <- partition_disc(d, radius = 5, buffer = 1)
  # From center 1, distances are 0, 5, 6, 7, 20.
  expect_identical(partition[[1]][["1"]]$test, 1:2)
  expect_identical(partition[[1]][["1"]]$train, 4:5)
})

test_that("the planar service returns individual pairs in caller order", {
  expect_equal(planar_pair_distance(c(3, 0, 3), c(4, 0, 4),
                                    c(3, 3, 0), c(0, 4, 0)),
               c(4, 5, 5))
  expect_equal(planar_pair_distance(c(3, 0, 3), c(4, 0, 4), 0, 0),
               c(5, 0, 5))
  expect_equal(planar_pair_distance(numeric(), numeric(), 0, 0), numeric())
})
