external_fixture <- function(repeats = 1L) {
  d <- data.frame(id = letters[1:6], x = c(0, 2, 4, 6, 7, 9), y = 0,
    z = c(0, 0, 0, 0, 2, 4), group = factor(rep(c("a", "b"), 3)))
  design <- validation_design(d, c("x", "y"), id = "id",
    partitions = rep(list(list(fold = list(train = 1:4, test = 5:6))), repeats),
    predictors = "group", source_provenance = list(source = list(title = "External fixture")))
  fields <- c("task_id", "obs_id")
  rows <- data.frame(design$tasks[fields], prediction = rep(0, 2 * repeats),
                     observed = rep(c(2, 4), repeats))
  members <- stats::setNames(rep(list(list(train = letters[1:4], test = letters[5:6],
                                            fit = "planned")), repeats), design$splits$split_id)
  list(data = d, design = design, rows = rows, members = members)
}

test_that("generic imports verify keyed observations while preserving typed output and provenance", {
  f <- external_fixture(2)
  f$rows$sd <- c(1, 2, 1, 2)
  f$rows$zone <- ordered(rep(c("near", "far"), 2), c("far", "near"))
  meta <- list(response_scale = "original", primary_unit = "m",
    probabilistic = list(version = 1L, family = "gaussian", unit = "m",
      location = list(column = ".primary", parameter = "mean"),
      scale = list(column = "sd", parameter = "sd")))
  declared <- list(framework = "Example", version = "9", rng = list(seed = 41L),
                   environment = list(R = "4.3.2"))
  run <- import_predictions(f$design, f$rows[c(4, 2, 1, 3), ], "z", f$members,
                            metadata = meta, provenance = declared)
  expect_s3_class(run, "sperrorestrun")
  expect_identical(run$manifest$origin, "imported")
  expect_null(run$manifest$rng)
  expect_identical(run$manifest$models$external$declaration, declared)
  expect_identical(run$manifest$import_environment$R, as.character(getRversion()))
  expect_identical(run$design$provenance$declared$data_sources$source$title, "External fixture")
  expect_identical(run$predictions$external$records[[1]]$phases$fit$status, "unknown")
  expect_identical(run$predictions$external$records[[1]]$phases$test_prediction$status, "unknown")
  expect_null(run$predictions$external$records[[1]]$membership$train$effective)
  table <- prediction_table(run$predictions$external)
  expect_identical(table$tasks$task_id, f$rows$task_id)
  expect_identical(table$auxiliary$zone, f$rows$zone)
  expect_equal(estimate_performance(run, c("mae", "gaussian_nll"))$estimates$estimate,
               c(3, log(2 * pi) / 2 + log(2) / 2 + 2))
  direct <- import_predictions(f$design, f$rows, "z", f$members, metadata = meta,
                               provenance = declared)
  expect_identical(run$id, direct$id)
  restored <- unserialize(serialize(run, NULL))
  expect_identical(restored$predictions, direct$predictions)
  expect_output(print(restored), "Imported validation run")

  wrong <- f$rows
  wrong$observed[1] <- 9
  expect_error(import_predictions(f$design, wrong, "z", f$members), "observed responses")
  wrong <- f$rows
  wrong$obs_id[1] <- "f"
  expect_error(import_predictions(f$design, wrong, "z", f$members), "disagrees")
  wrong$task_id[1] <- "unexpected"
  expect_error(import_predictions(f$design, wrong, "z", f$members), "Unexpected prediction task")
  expect_error(import_predictions(f$design, f$rows[c(1, 1), ], "z", f$members), "unique")
  expect_error(import_predictions(f$design, f$rows, "z", f$members[1]), "cover every")
  expect_error(import_predictions(f$design, f$rows, "z", f$members,
    metadata = list(response_scale = "logarithmic")), "original recorded response")
  f$members[[2]]$train <- rev(f$members[[2]]$train)
  expect_error(import_predictions(f$design, f$rows, "z", f$members), "ordered train or test")
})

test_that("backend maps bind explicitly ordered repeated slots and reject ambiguity", {
  f <- external_fixture()
  d <- f$data[c(6, 2, 3, 5, 1, 4), ]
  pos <- match(f$data$id, d$id)
  train <- c(2, 1, 2, 4)
  test <- c(6, 5, 6)
  design <- validation_design(d, c("x", "y"), id = "id", assessment = "bootstrap",
    partitions = list(list(train = pos[train], test = pos[test])))
  map <- data.frame(row_id = 101:106, obs_id = f$data$id)
  membership <- stats::setNames(list(list(train = map$row_id[train], test = map$row_id[test])),
                                design$splits$split_id)
  rows <- data.frame(task_id = design$tasks$task_id, row_id = map$row_id[test],
                     prediction = c(4, 2, 1), observed = f$data$z[test])
  run <- import_predictions(design, rows[3:1, ], "z", membership, row_map = map[6:1, ])
  tasks <- prediction_table(run$predictions$external)$tasks
  expect_identical(tasks$obs_id, c("f", "e", "f"))
  expect_identical(tasks$occurrence, 1:3)
  expect_equal(estimate_performance(run, "mae")$estimates$estimate, 1)
  expect_error(import_predictions(design, rows, "z", membership, row_map = map[c(1:5, 5), ]),
               "one-to-one")
  rows$row_id[1] <- 104
  expect_error(import_predictions(design, rows, "z", membership, row_map = map), "disagrees")
})

test_that("sparse imports retain separate requested, returned and failed states", {
  f <- external_fixture(4)
  f$members[[2]]$prediction_phase <- list(status = "failed", error = "learner failed",
                                          warnings = list("retained warning"))
  f$members[[3]]$fit <- NULL
  f$members[[3]]$fit_phase <- f$members[[3]]$prediction_phase <- list(status = "not_run")
  f$rows$prediction[2] <- NA_real_
  f$rows$prediction[4] <- 1
  run <- import_predictions(f$design, f$rows[c(4, 2, 1), ], "z",
    replace(f$members[1:3], 2, list(within(f$members[[2]], prediction_phase <- NULL))))
  # A split can independently have a returned numeric value and an absent row.
  available <- estimate_performance(run, "mae", missing = "available")
  expect_identical(available$models$external$coverage$status,
    c("available", "missing_value", "not_returned", "available",
      "not_run", "not_run", "unrecorded", "unrecorded"))
  expect_equal(available$estimates$estimate, 2.5)
  expect_equal(available$estimates$expected_mass, 8)
  expect_equal(available$estimates$retained_mass, 2)
  expect_equal(available$estimates$unreturned_mass, 1)
  expect_equal(available$estimates$unavailable_value_mass, 1)
  expect_equal(available$estimates$unrecorded_mass, 2)
  expect_true(is.na(estimate_performance(run, "mae")$estimates$estimate))

  failed <- import_predictions(f$design, f$rows[1:2, ], "z", f$members[1:3])
  phase <- failed$predictions$external$records[[2]]$phases$test_prediction
  expect_identical(phase$status, "failed")
  expect_identical(phase$error$message, "learner failed")
  expect_identical(phase$warnings[[1]]$message, "retained warning")
  expect_error(import_predictions(f$design, f$rows[1:3, ], "z", f$members[1:3]),
               "phase status disagrees")
  bad <- run$predictions$external$records[[2L]]
  bad$batches$test$output$prediction[1] <- 50
  bad$record_id <- prediction_record_id(bad)
  expect_error(new_prediction_collection(prediction_context(f$design, "z"),
    list(bad)), "outside returned occurrences")
})

test_that("imported models reuse compatible weights and reconstruct declared effective subsets", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  f <- external_fixture()
  d <- f$data
  design <- validation_design(d, c("x", "y"), id = "id", crs = 3857,
    partitions = f$design$partitions, predictors = "group")
  f$rows$task_id <- design$tasks$task_id
  names(f$members) <- design$splits$split_id
  describe <- function(x) attach_task_descriptors(x, "distance",
    characterize_tasks(x, descriptor_neighbours, predictors = character()))
  target <- function(train, mass) describe(deployment_task(d, d[5:6, ], c("x", "y"),
    id = "id", newid = "id", crs = 3857, training = train, mass = mass))
  planned <- weight_calibration(describe(design), target(1:4, c(1, 1)),
                                features = c(nn_1_m = "moment"))
  run <- import_predictions(design, f$rows, "z", f$members, inputs = "unchanged")
  expect_identical(check_task_compatibility(run, planned)$status, "assumed")
  expect_false(check_task_compatibility(run, planned)$admissible)
  expect_equal(estimate_performance(run, "mae", list(planned = planned),
    compatibility = "assumed")$estimates$estimate, c(3, 3))

  full <- f$members
  full[[1]]$effective <- "planned"
  confirmed <- import_predictions(design, f$rows, "z", full, inputs = "unchanged")
  expect_identical(check_task_compatibility(confirmed, planned)$status, "confirmed")
  full[[1]]$effective <- NULL
  full[[1]]$fit_weights <- c(1, 1, 1, 0)
  zero <- import_predictions(design, f$rows, "z", full, inputs = "unchanged")
  expect_identical(check_task_compatibility(zero, planned, compatibility = "assumed")$status,
                   "unresolved")
  full[[1]]$effective <- 1:3
  changed <- import_predictions(design, f$rows, "z", full, inputs = "unchanged")
  expect_identical(check_task_compatibility(changed, planned, compatibility = "assumed")$status,
                   "incompatible")
  realized <- describe(realized_task_design(changed, predictors = character()))
  expect_equal(realized$descriptors$distance$values$nn_1_m, c(3, 5))
  alt <- weight_calibration(realized, target(1:3, c(1, 3)), features = c(nn_1_m = "moment"))
  res <- estimate_performance(changed, "mae", list(planned = planned, updated = alt,
                                                shrunk = regularize_weights(alt, lambda = .5)))
  expect_equal(res$estimates$estimate, c(3, 3.5, 3.25))
  expect_named(res$weight_conditions$external, "planned")
  expect_identical(res$run_id, changed$id)
  expect_false(identical(res$models$external$provenance$estimator_id,
                        estimate_performance(changed, "mae")$models$external$provenance$estimator_id))
  altered <- import_predictions(design, f$rows, "z", full, inputs = "changed")
  expect_error(realized_task_design(altered), "backend changed")
})

test_that("generic import checks binary response semantics and compact ordered membership", {
  d <- data.frame(id = letters[1:4], x = 1:4, y = 0,
    z = factor(c("well", "case", "well", "case"), levels = c("well", "case")))
  registry <- observation_registry(d, c("x", "y"), id = "id")
  design <- new_validation_design(registry, partitions = compact_loo_partitions(registry))
  i <- 4L
  row <- data.frame(design$tasks[i, c("task_id", "obs_id")], prediction = .75)
  members <- stats::setNames(list(list(train = list(exclude = "d"), test = "d",
                                       fit = "planned")), design$splits$split_id[i])
  expect_error(import_predictions(design, row, "z", members), "explicit event orientation")
  run <- import_predictions(design, row, "z", members, metadata = list(kind = "probability",
    class_levels = levels(d$z), event_level = "case"))
  expect_s3_class(run$design$partitions, "sperrorestcompact")
  expect_identical(run$predictions$external$records[[1]]$membership$train$fit, "planned")
  expect_equal(estimate_performance(run, "brier", missing = "available")$estimates$estimate, .25^2)
  row$prediction <- factor("case", levels = levels(d$z))
  labels <- import_predictions(design, row, "z", members)
  expect_identical(prediction_table(labels, tasks = row$task_id)$tasks$prediction, row$prediction)
})
