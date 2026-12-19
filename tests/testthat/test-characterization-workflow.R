test_that("attachments form reusable compatible task tables across both domains", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- data.frame(x = c(0, 5, 10, 15, 20, 25), y = 0, height = c(0, 1, 2, 3, 4, NA),
                  cover = factor(rep(c("dry", "wet"), 3)))
  fields <- c("height", "cover")
  design <- validation_design(d, c("x", "y"), crs = 3857, predictors = fields,
    partitions = list(A = list(train = 4:6, test = 1:3),
                      B = list(train = c(3, 5, 6), test = c(1, 2, 4))))
  target <- deployment_task(d, d[1:4, ], c("x", "y"), crs = 3857,
    predictors = fields, training = list(A = 4:6, B = c(3, 5, 6)),
    context = c("A", "B", "A", "B"), mass = c(1, 2, 0, 1))
  definitions <- list(distance = list(descriptor_neighbours, list(ranks = 1L)),
    density = list(descriptor_local_density, list(radii = 10)),
    feature = list(descriptor_feature_distance, list(columns = fields, method = "gower",
                                                    scales = list(height = 4))),
    semivariance = list(descriptor_semivariogram, list(k = 2L, scale = 5, partial_sill = 1)),
    predictor = list(descriptor_predictors, list(columns = "cover")))
  calculate <- function(object) {
    for (name in names(definitions)) {
      definition <- definitions[[name]]
      result <- characterize_tasks(object, definition[[1L]], definition[[2L]])
      expect_identical(result$values$task_id, object$tasks$task_id)
      object <- attach_task_descriptors(object, name, result)
    }
    object
  }
  described_design <- calculate(design)
  described_target <- calculate(target)
  expect_identical(described_design$identity, design$identity)
  expect_identical(described_target$identity, target$identity)
  expect_identical(described_target$tasks$mass, c(1, 2, 0, 1))
  for (name in names(definitions)) {
    a <- described_design$descriptors[[name]]
    b <- described_target$descriptors[[name]]
    expect_identical(a$columns, b$columns)
    expect_identical(a$provenance$verified$descriptor_id, b$provenance$verified$descriptor_id)
    expect_false(identical(a$provenance$verified$result_id, b$provenance$verified$result_id))
  }

  task_table <- function(object) {
    out <- data.frame(task_id = object$tasks$task_id, stringsAsFactors = FALSE)
    for (result in object$descriptors) {
      values <- result$values
      fields <- setdiff(names(values), "task_id")
      out[fields] <- values[match(out$task_id, values$task_id), fields, drop = FALSE]
    }
    out
  }
  a <- task_table(described_design)
  b <- task_table(described_target)
  expect_identical(names(a), names(b))
  expect_equal(b$nn_1_m, c(15, 5, 5, 5))
  expect_equal(b$count_r1, c(0, 1, 2, 3))
  expect_identical(b$cover, d$cover[1:4])
  expect_identical(a[1, -1], b[1, -1])
  expect_identical(task_table(unserialize(serialize(described_target, NULL))), b)
  expect_error(attach_task_descriptors(target, "foreign",
    described_design$descriptors$distance), "Incompatible")
})
