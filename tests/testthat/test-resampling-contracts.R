test_that("partition labels, fold order and exact memberships survive conversion", {
  group <- factor(c("west", "east", "west"), levels = c("east", "west"))
  r <- partition_factor(data.frame(group), fac = "group", repetition = c(9, 3))
  expect_identical(class(r), "represampling")
  expect_identical(names(r), c("9", "3"))
  expect_identical(class(r[[1]]), "resampling")
  expect_identical(names(r[[1]]), c("east", "west"))
  expect_identical(r[[1]]$east, list(train = c(1L, 3L), test = 2L))
  expect_identical(r[[1]]$west, list(train = 2L, test = c(1L, 3L)))
  expect_identical(r[[2]], r[[1]])
  fold <- list(train = c(3L, 1L, 3L), test = c(1L, 2L, 1L))
  custom <- as.represampling(list(trial = list(B = fold)))
  expect_identical(custom$trial$B, fold)
  expect_identical(as.represampling(custom), custom)
})

test_that("bootstrap preserves sampled occurrences and out-of-bag membership", {
  d <- data.frame(x = 1:3)
  # More draws than observations guarantees duplicates in both samples.
  r <- represampling_bootstrap(d, nboot = 8, seed1 = 10)[[1]][[1]]
  set.seed(11) # The sampler uses seed1 + repetition.
  train <- sample(3L, 8L, replace = TRUE)
  test <- sample(3L, 8L, replace = TRUE)
  expect_identical(r, list(train = train, test = test))
  expect_true(length(intersect(train, test)) > 0L)
  oob <- represampling_bootstrap(d, nboot = 2, seed1 = 10, oob = TRUE)[[1]][[1]]
  expect_identical(oob$test, setdiff(seq_len(nrow(d)), oob$train))
})

test_that("a zero-distance LOO buffer excludes all coincident training points", {
  d <- data.frame(x = c(0, 0, 1), y = 0)
  folds <- partition_loo(d)[[1]]
  expect_identical(names(folds), c("1", "2", "3"))
  expect_identical(folds[[1]], list(train = 3L, test = 1L))
  expect_identical(folds[[2]], list(train = 3L, test = 2L))
  expect_identical(folds[[3]], list(train = 1:2, test = 3L))
})
