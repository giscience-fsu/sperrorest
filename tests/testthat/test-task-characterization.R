task_example <- function() {
  data.frame(x = c(0, 0, 3, 6), y = c(0, 0, 4, 8), site = LETTERS[1:4],
             height = c(10, NA_real_, 12, 13), habitat = factor(c("wet", NA, "dry", "wet")),
             grade = ordered(c("low", "high", "high", "low"), levels = c("low", "high")),
             response = c(101, 102, 103, 104), stringsAsFactors = FALSE)
}

test_that("deployment tasks retain context memberships, ordering and mass", {
  d <- task_example()
  p <- d[c(3, 1, 2), setdiff(names(d), "response")]
  contexts <- list(small = c("B", "B", "D"), full = c("A", "B", "C", "D"))
  labels <- c("small", "full", "small")
  a <- deployment_task(d, p, c("x", "y"), "site", newid = "site",
                       training = contexts, context = labels)
  b <- deployment_task(d, p, c("x", "y"), "site", newid = "site",
                       training = rev(contexts), context = labels, mass = c(2, 0, 1))
  expect_s3_class(a, "sperrorestdeployment")
  expect_identical(a$tasks$obs_id, c("C", "A", "B"))
  expect_identical(a$tasks$mass, rep(1, 3))
  expect_identical(b$tasks$mass, c(2, 0, 1))
  expect_identical(a$tasks$task_id, b$tasks$task_id)
  expect_equal(length(unique(a$tasks$task_id)), 3L)
  expect_false(identical(a$identity$target_id, b$identity$target_id))
  expect_identical(b$membership$train$small, c(2L, 2L, 4L))
  size <- characterize_tasks(b, descriptor_training_size)$values
  expect_identical(size$task_id, a$tasks$task_id)
  expect_equal(size$training_occurrences, c(3, 4, 3))
  expect_equal(size$training_unique, c(2, 4, 2))
  expect_identical(characterize_tasks(a, descriptor_training_size),
                   characterize_tasks(b, descriptor_training_size))
  changed <- deployment_task(d, p, c("x", "y"), "site", newid = "site",
                             training = contexts, context = rev(c("full", "small", "small")))
  expect_false(identical(changed$identity$deployment_id, a$identity$deployment_id))
  expect_false("response" %in% names(b$locations$attributes))
})

test_that("deployment inputs reject invalid masses, contexts and coordinates", {
  d <- task_example()
  p <- d[1:2, ]
  for (mass in list(0, c(0, 0), c(NA, 1), c(-1, 2), c(1, Inf), c(TRUE, FALSE),
                    c(1e308, 1e308))) {
    expect_error(deployment_task(d, p, c("x", "y"), mass = mass), "target masses")
  }
  expect_error(deployment_task(d, p, c("x", "y"), training = integer()), "nonempty")
  expect_error(deployment_task(d, p, c("x", "y"), training = c(1, 10)), "positions")
  expect_error(deployment_task(d, p, c("x", "y"), training = c("A", "B")), "supplied")
  expect_error(deployment_task(d, p, c("x", "y"), training = list(first = 1, second = 2)),
               "one training context")
  expect_error(deployment_task(d, p, c("x", "y"), predictors = "absent"), "Predictors")
  expect_error(deployment_task(d, transform(p, y = NA_real_), c("x", "y")), "finite XY")
  expect_error(deployment_task(d, p, c("x", "y"),
                               prediction_support = data.frame(obs_id = "bad")), "support")
  skip_if_not_installed("sf")
  expect_error(deployment_task(d, p, c("x", "y"), crs = 3857, newcrs = 4326),
               "Incompatible.*CRS")
  p <- sf::st_as_sf(p, coords = c("x", "y"), crs = 3857)
  expect_error(deployment_task(d, p, c("x", "y")), "Incompatible.*CRS")
})

test_that("domains share descriptor column definitions and typed predictors", {
  d <- task_example()
  predictors <- c("height", "habitat", "grade")
  v <- validation_design(d, c("x", "y"), "site", predictors = predictors,
                         partitions = list(fold = list(train = 3:4, test = 1:2)))
  p <- deployment_task(d, d[1:2, c(predictors, "x", "y", "site")], c("x", "y"),
                       "site", newid = "site", training = 3:4, predictors = predictors)
  for (f in list(descriptor_predictors, descriptor_training_size)) {
    args <- if (identical(f, descriptor_predictors)) list(columns = predictors) else list()
    a <- characterize_tasks(v, f, args)
    b <- characterize_tasks(p, f, args)
    expect_identical(a$columns, b$columns)
    expect_identical(a$values[-1], b$values[-1])
    expect_identical(a$provenance$verified$descriptor_id, b$provenance$verified$descriptor_id)
    expect_identical(a$provenance$verified$source$membership_kind, "planned")
    expect_identical(b$provenance$verified$source$membership_kind, "specified")
  }
  x <- characterize_tasks(v, descriptor_predictors, list(columns = predictors))$values
  expect_identical(x$height, d$height[1:2])
  expect_identical(x$habitat, d$habitat[1:2])
  expect_identical(x$grade, d$grade[1:2])
  expect_error(characterize_tasks(v, descriptor_predictors, list(columns = "response")),
               "declared predictor")
  expect_error(characterize_tasks(v, descriptor_training_size, predictors = "response"),
               "Only predictors declared")
})

test_that("nearest neighbours preserve coincident points and repeated references", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- task_example()
  p <- deployment_task(d, d[1, ], c("x", "y"), "site", 3857, newid = "site",
                       training = c("A", "C", "B", "B", "D"))
  spec <- list(ranks = c(1L, 3L, 4L, 5L), exclude_self = TRUE)
  x <- characterize_tasks(p, descriptor_neighbours, spec)
  expect_identical(names(x$values), c("task_id", "nn_1_m", "nn_3_m", "nn_4_m", "nn_5_m"))
  expect_equal(as.numeric(x$values[1, -1]), c(0, 5, 10, NA_real_))
  expect_identical(x$columns$unit, rep("m", 4))
  v <- validation_design(d, c("x", "y"), "site", 3857, assessment = "bootstrap",
                         partitions = list(A = list(train = c(1, 3, 2, 2, 4), test = 1)))
  expect_identical(characterize_tasks(v, descriptor_neighbours, spec)$values[-1],
                   x$values[-1])
  unknown <- deployment_task(d, d[1, ], c("x", "y"))
  expect_error(characterize_tasks(unknown, descriptor_neighbours), "known CRS")
  generated <- deployment_task(d, d[1, ], c("x", "y"), crs = 3857)
  expect_error(characterize_tasks(generated, descriptor_neighbours, list(exclude_self = TRUE)),
               "Identity exclusion")
})

test_that("custom batches are scoped to predictors and return keyed multidimensional values", {
  d <- task_example()
  parts <- list(outer = list(A = list(train = c(4, 3), test = c(1, 2)),
                             B = list(train = c(2, 1), test = c(3, 4))))
  v <- validation_design(d, c("x", "y"), "site", partitions = parts, predictors = "height")
  calls <- list()
  custom <- function(batch, reference_model, offset = 0) {
    calls[[length(calls) + 1L]] <<- list(names(batch$prediction$attributes),
      names(batch$reference$attributes), batch$reference_positions,
      "native" %in% names(batch$reference), batch$membership_kind)
    i <- rev(seq_len(nrow(batch$tasks)))
    values <- data.frame(task_id = batch$tasks$task_id[i],
                         scaled = batch$prediction$attributes$height[i] + offset + reference_model,
                         label = rep("example", length(i)))
    columns <- data.frame(column = c("scaled", "label"), definition = c("Shifted height", "Label"),
                          unit = c("m", NA_character_), missing = "Preserve missing inputs")
    list(values = values, columns = columns)
  }
  a <- characterize_tasks(v, custom, list(offset = 2), version = "fixture-v1",
                          reference_model = 3, reference_provenance = list(source = "fixed"))
  expect_identical(calls, list(list("height", "height", c(4, 3), FALSE, "planned"),
                               list("height", "height", c(2, 1), FALSE, "planned")))
  expect_identical(a$values$task_id, v$tasks$task_id)
  expect_equal(a$values$scaled, c(15, NA, 17, 18))
  expect_equal(a$values$label, rep("example", 4))
  expect_identical(a$provenance$recorded$definition$implementation$kind, "custom")
  expect_identical(a$provenance$declared$reference$source, "fixed")
  expect_equal(length(a$provenance$verified$source$reference_ids), 2)
  expect_error(characterize_tasks(v, custom, reference_model = 3), "reference_provenance")
  bad <- function(batch, reference_model) list(values = data.frame(task_id = "alien"),
                                               columns = data.frame())
  expect_error(characterize_tasks(v, bad), "one row per supplied task_id")
  inconsistent <- function(batch, reference_model) {
    value <- descriptor_training_size(batch)
    if (batch$reference_positions[1] == 2) {
      value$values$training_unique <- as.double(value$values$training_unique)
    }
    value
  }
  expect_error(characterize_tasks(v, inconsistent), "types and definitions")
})

test_that("descriptor attachments validate source, settings, support and values", {
  d <- task_example()
  a <- deployment_task(d, d[1:2, ], c("x", "y"), newid = "site", predictors = c("height", "grade"))
  b <- deployment_task(d, d[1:2, ], c("x", "y"), newid = "site", predictors = c("height", "grade"),
                       prediction_support = data.frame(obs_id = "A", diameter = 2))
  x <- characterize_tasks(a, descriptor_predictors, list(columns = "height"))
  y <- characterize_tasks(a, descriptor_predictors, list(columns = "grade"))
  expect_false(identical(x$provenance$verified$descriptor_id, y$provenance$verified$descriptor_id))
  expect_identical(a$tasks$task_id, b$tasks$task_id)
  expect_false(identical(a$identity$support_id, b$identity$support_id))
  attached <- attach_task_descriptors(a, "height", x)
  expect_identical(attached$identity, a$identity)
  expect_identical(attached$descriptors$height, x)
  expect_error(attach_task_descriptors(b, "height", x), "Incompatible")
  changed <- x
  changed$values$height[1] <- 100
  expect_error(attach_task_descriptors(a, "height", changed), "modified")
  changed <- x
  changed$provenance$recorded$definition$settings$columns <- "grade"
  expect_error(attach_task_descriptors(a, "height", changed), "modified")
  parts <- list(A = list(train = 3:4, test = 1:2))
  v <- validation_design(d, c("x", "y"), "site", partitions = parts)
  v1 <- characterize_tasks(v, descriptor_training_size)
  supports <- list(plot = list(measurement = data.frame(obs_id = "C", width = 8),
                               prediction = data.frame(task_id = v$tasks$task_id[1], width = 2)))
  v2 <- validation_design(d, c("x", "y"), "site", partitions = parts, support = supports)
  expect_identical(v$identity, v2$identity)
  custom <- function(batch, reference_model) {
    expect_identical(batch$support$measurement$obs_id, "C")
    expect_identical(batch$support$prediction$task_id, batch$tasks$task_id[1])
    descriptor_training_size(batch)
  }
  s <- characterize_tasks(v2, custom, support_scenario = "plot")
  expect_equal(s$values, v1$values)
  expect_error(attach_task_descriptors(v, "plot", s), "Unknown validation support")
})

test_that("spatial representations and verified ID remapping preserve descriptor values", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  d <- task_example()
  parts <- list(A = list(train = c(4, 3), test = c(1, 2)))
  v <- validation_design(d, c("x", "y"), "site", 3857, partitions = parts)
  p <- sf::st_as_sf(d, coords = c("x", "y"), crs = 3857)
  spatial <- validation_design(p, id = "site", partitions = parts)
  a <- characterize_tasks(v, descriptor_neighbours, list(ranks = 1:2))
  expect_identical(a, characterize_tasks(spatial, descriptor_neighbours, list(ranks = 1:2)))
  target <- deployment_task(d, d[1:2, ], c("x", "y"), "site", 3857, training = c(4, 3))
  target_sf <- deployment_task(p, p[1:2, ], id = "site", training = c("D", "C"))
  expect_identical(characterize_tasks(target, descriptor_neighbours),
                   characterize_tasks(target_sf, descriptor_neighbours))

  reordered <- d[c(4, 2, 3, 1), ]
  registry <- observation_registry(reordered, c("x", "y"), "site", 3857)
  replayed <- replay_validation_design(v, registry, allow_reorder = TRUE)
  expect_identical(replayed$partitions[[1]]$A$test, c(4L, 2L))
  mapped <- validation_design(reordered, c("x", "y"), "site", 3857,
                              partitions = replayed$partitions)
  expect_identical(a$values[-1], characterize_tasks(mapped, descriptor_neighbours,
                                                     list(ranks = 1:2))$values[-1])
})
