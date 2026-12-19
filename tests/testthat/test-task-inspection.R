test_that("split inspection preserves repetition labels and every ordered draw", {
  d <- data.frame(id = letters[1:5], x = 1:5, y = 0)
  design <- validation_design(d, c("x", "y"), id = "id", assessment = "bootstrap",
    partitions = list(first = list(A = list(train = c(3L, 3L, 1L), test = c(2L, 2L))),
      second = list(A = list(train = c(5L, 1L, 2L), test = 4L))))
  heldout <- split_membership(design, roles = "test")
  expect_identical(heldout$obs_id, c("b", "b", "d"))
  expect_true(!anyDuplicated(heldout$task_id))
  selected <- split_membership(design, heldout$split_id[c(3L, 1L)], c("test", "train"))
  expect_identical(selected$repetition_label, rep(c("second", "first"), c(4, 5)))
  expect_identical(selected$split_label, rep("A", 9L))
  expect_identical(selected$occurrence, c(1L, 1:3, 1:2, 1:3))
  expect_identical(selected$registry_row, c(4L, 5L, 1L, 2L, 2L, 2L, 3L, 3L, 1L))
  expect_identical(match(selected$obs_id, rev(d$id)), c(2L, 1L, 5L, 4L, 4L, 4L, 3L, 3L, 5L))
  expect_identical(selected$task_id[selected$role == "test"], heldout$task_id[c(3L, 1L, 2L)])
  expect_true(all(is.na(selected$task_id[selected$role == "train"])))
  expect_identical(selected, split_membership(design, 2:1, c("test", "train")))
  expect_error(split_membership(design, "A"), "Unknown split ID")
  expect_error(split_membership(design, c(1L, 1L)), "distinct splits")
  expect_error(split_membership(design, 1.5), "integer positions")
  expect_error(split_membership(design, roles = "assessment"), "unique roles")
})

test_that("selected compact splits expand only the requested training draws", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- data.frame(id = letters[1:8], x = 10 * (1:8), y = 0)
  design <- buffered_loo_design(d, c("x", "y"), id = "id", crs = 3857, buffer_m = 10)
  materialize <- training_positions
  calls <- 0L
  local_mocked_bindings(training_positions = function(train, n) {
    calls <<- calls + 1L
    materialize(train, n)
  })
  heldout <- split_membership(design, roles = "test")
  expect_identical(heldout$registry_row, 1:8)
  expect_identical(calls, 0L)
  expect_identical(split_membership(design, 2L)$registry_row, c(4:8, 2L))
  expect_identical(calls, 1L)
})

test_that("descriptor inspection lists stored metadata and preserves duplicate names", {
  d <- data.frame(x = 1:4, y = 0, zone = ordered(c("L", "H", "L", "H"), c("L", "H")))
  design <- validation_design(d, c("x", "y"), partitions = list(list(train = 1:2, test = 3:4)),
    predictors = "zone")
  target <- deployment_task(d, d[3:4, ], c("x", "y"), training = 1:2, predictors = "zone")
  expect_equal(nrow(task_descriptor_columns(design)), 0L)
  describe <- function(object) {
    result <- characterize_tasks(object, descriptor_predictors, list(columns = "zone"))
    object <- attach_task_descriptors(object, "land", result)
    attach_task_descriptors(object, "copy", result)
  }
  design <- describe(design)
  target <- describe(target)
  out <- task_descriptor_columns(design)
  expect_identical(out, task_descriptor_columns(target))
  expect_identical(out$attachment, c("land", "copy"))
  expect_identical(out$column, rep("zone", 2L))
  expect_identical(out$value_class, rep("ordered/factor", 2L))
  expect_identical(out$definition, rep("Prediction-location predictor zone", 2L))
  expect_identical(out$unit, rep(NA_character_, 2L))
  expect_identical(out$missing, rep("Missing values preserved from the input", 2L))
  expect_identical(weight_calibration(design, target, descriptors = out$attachment[1])$status, "success")
  expect_error(task_descriptor_columns(d), "validation_design")
})
