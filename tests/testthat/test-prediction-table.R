test_that("public inspection retains unrecorded tasks and supports model and role selection", {
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0, z = (1:6)^2)
  design <- validation_design(d, c("x", "y"), id = "id",
    partitions = list(list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2)))
  spec <- model_spec(stats::lm, formula = z ~ x)
  stopped <- run_validation(design, list(linear = spec, second = spec), seed = 41L,
    execution = list(budget = list(jobs = 1L)))
  expect_error(prediction_table(stopped), "Select one model")
  view <- prediction_table(stopped, model = "linear")
  expect_identical(view$tasks$model, rep("linear", 4L))
  expect_identical(view$tasks$obs_id, c("e", "f", "a", "b"))
  expect_identical(view$tasks$recorded, c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(view$tasks$status, c("available", "available", "unrecorded", "unrecorded"))
  expected <- predict(lm(z ~ x, d[1:4, ]), d[5:6, ])
  expect_equal(unname(view$tasks$prediction), c(unname(expected), NA, NA))
  expect_true(all(is.na(prediction_table(stopped, model = "second")$tasks$prediction)))
  expect_equal(nrow(prediction_table(stopped, "train", model = "linear")$tasks), 0L)
  expect_error(prediction_table(stopped, model = "linear", tasks = "bogus"), "known task IDs")
  subset <- prediction_table(stopped, model = "linear", tasks = view$tasks$task_id[c(4L, 2L)])
  expect_identical(subset$tasks$obs_id, c("f", "b"))
  full <- run_validation(design, spec, seed = 41L, training_predictions = TRUE)
  training <- prediction_table(full, "train")
  expect_identical(training$tasks$obs_id, letters[c(1:4, 3:6)])
  expect_identical(training$tasks$occurrence, rep(1:4, 2L))
  key <- training$tasks$task_id[6]
  expect_identical(prediction_table(full, "train", tasks = key)$tasks$task_id, key)
})

test_that("public imported rows separate missing returns and retain typed auxiliary values", {
  d <- data.frame(id = letters[1:6], x = 1:6, y = 0,
    z = factor(c("well", "case", "well", "case", "well", "case"), c("well", "case")))
  design <- validation_design(d, c("x", "y"), id = "id", assessment = "bootstrap",
    partitions = list(list(train = c(1L, 1L, 2:4), test = c(5L, 5L, 6L))))
  heldout <- split_membership(design, roles = "test")
  rows <- data.frame(heldout[c("task_id", "obs_id")][2:1, ],
    prediction = factor(c(NA, "well"), levels(d$z)),
    quality = ordered(c("L", "H"), c("L", "H")))
  members <- stats::setNames(list(list(train = letters[c(1L, 1L, 2:4)],
    test = letters[c(5L, 5L, 6L)])), unique(heldout$split_id))
  run <- import_predictions(design, rows, "z", members)
  view <- prediction_table(run)
  expect_identical(view$tasks$occurrence, 1:3)
  expect_identical(view$tasks$task_id, heldout$task_id)
  expect_identical(view$tasks$status, c("available", "missing_value", "not_returned"))
  expect_identical(view$tasks$returned, c(TRUE, TRUE, FALSE))
  expect_identical(view$tasks$prediction, factor(c("well", NA, NA), levels(d$z)))
  expect_identical(view$auxiliary$quality, ordered(c("H", "L", NA), c("L", "H")))
  expect_identical(prediction_table(run, tasks = heldout$task_id[2])$auxiliary$quality,
    ordered("L", c("L", "H")))
  collection <- run$predictions$external
  expect_true(all(is.na(prediction_table(collection)$tasks$model)))
  collection$coverage$returned[3] <- TRUE
  expect_error(prediction_table(collection), "coverage is inconsistent")
})
