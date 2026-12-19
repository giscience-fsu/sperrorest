compact_fixture <- function() {
  d <- data.frame(x = c(0, 0, 3, 5, 10), y = 0, id = letters[1:5], height = 11:15)
  observation_registry(d, c("x", "y"), "id")
}

test_that("compact LOO and buffered LOO materialize exact ordered memberships", {
  r <- compact_fixture()
  ordinary <- new_validation_design(r, compact_loo_partitions(r))
  buffered <- new_validation_design(r, compact_loo_partitions(r, buffer = 3))
  expect_identical(ordinary$partitions[[1]][[1]]$train, exclusion_membership(1:2))
  expect_equal(ordinary$splits$n_train, c(3, 3, 4, 4, 4))
  expect_identical(buffered$partitions[[1]][[1]]$train, exclusion_membership(1:3))
  expect_identical(buffered$partitions[[1]][[3]]$train, exclusion_membership(1:4))
  expect_equal(buffered$splits$n_train, c(2, 2, 1, 3, 4))
  membership <- split_membership(buffered, buffered$splits$split_id[3])
  expect_identical(membership$role, c("train", "test"))
  expect_identical(membership$registry_row, c(5L, 3L))
  expect_identical(replay_validation_design(ordinary)$partitions,
                   partition_loo(registry_native(r)))
  expect_identical(replay_validation_design(buffered)$partitions,
                   partition_loo(registry_native(r), buffer = 3))
})

test_that("schema 2 preserves identities across LMO forms and keeps ordered exceptions", {
  r <- compact_fixture()
  parts <- list(rep = list(group = list(train = 1:3, test = c(5L, 4L)),
                           reversed = list(train = 5:3, test = 1:2)))
  policy <- design_membership_policy("heldout", NULL, NULL)
  small <- compact_explicit_plan(parts, 5L, policy)
  expect_true(is_exclusion_membership(small[[1]]$group$train))
  expect_identical(small[[1]]$reversed$train, 5:3)
  a <- new_validation_design(r, parts, membership_schema = 2L)
  b <- new_validation_design(r, small)
  legacy <- new_validation_design(r, parts)
  expect_identical(a$identity, b$identity)
  expect_identical(a$splits, b$splits)
  expect_identical(a$tasks, b$tasks)
  expect_identical(replay_validation_design(a), replay_validation_design(b))
  expect_identical(legacy$identity$schema, 1L)
  expect_false(identical(legacy$identity$design_id, a$identity$design_id))
  expect_true(validate_validation_design(legacy))
  boot <- list(B = list(train = c(4L, 2L, 4L), test = c(1L, 1L)))
  mixed <- compact_explicit_plan(boot, 5L, design_membership_policy("bootstrap", NULL, NULL))
  d <- new_validation_design(r, mixed, assessment = "bootstrap")
  expect_identical(replay_validation_design(d)$partitions[[1]]$B, boot$B)
  expect_equal(characterize_tasks(d, descriptor_training_size)$values$training_unique, c(2, 2))
})

test_that("compact exclusions are validated and remapping preserves original order", {
  r <- compact_fixture()
  plan <- function(x, test = 1L) {
    compact_partition_plan(list(rep = list(A = list(train = exclusion_membership(x), test = test))))
  }
  for (excluded in list(c(2L, 1L), c(1L, 1L), NA_integer_, 0L, 6L, 1.5)) {
    expect_error(new_validation_design(r, plan(excluded)), "sorted unique")
  }
  expect_error(new_validation_design(r, plan(1:5)), "Empty train")
  expect_error(new_validation_design(r, plan(2L)), "Overlapping")
  expect_error(new_validation_design(r, plan(1L), membership_schema = 1L), "schema 2")
  a <- new_validation_design(r, plan(c(1L, 3L), c(3L, 1L)))
  observed <- registry_native(r)[c(5, 3, 4, 2, 1), ]
  updated <- observation_registry(observed, c("x", "y"), "id")
  replay <- replay_validation_design(a, updated, allow_reorder = TRUE)
  expect_identical(replay$partitions[[1]]$A$train, c(4L, 3L, 1L))
  expect_identical(replay$partitions[[1]]$A$test, c(2L, 5L))
  corrupted <- a
  corrupted$partitions[[1]]$A$train <- exclusion_membership(c(1L, 3L, 4L))
  expect_error(validate_validation_design(corrupted), "Inconsistent design identity")
})

test_that("ordinary compact fingerprinting and sample size never expand training draws", {
  r <- compact_fixture()
  # Trace a single internal expansion point across controlled operations.
  verify <- function() {
    namespace <- asNamespace("sperrorest")
    trace("training_positions", tracer = quote(stop("Unexpected expansion")), where = namespace,
          print = FALSE)
    on.exit(untrace("training_positions", where = namespace), add = TRUE)
    a <- new_validation_design(r, compact_loo_partitions(r))
    expect_true(validate_validation_design(a))
    expect_equal(characterize_tasks(a, descriptor_training_size)$values$training_occurrences,
                 c(3, 3, 4, 4, 4))
    source <- characterization_source(a, NULL)
    expect_true(all(vapply(source$batches, function(x) is_exclusion_membership(x$train),
                           logical(1))))
  }
  verify()
})

test_that("all seven descriptors and custom batches agree across schema-2 storage", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  r <- compact_fixture()
  d <- registry_native(r)
  r <- observation_registry(d, c("x", "y"), "id", 3857)
  b <- validation_design(d, c("x", "y"), "id", 3857, predictors = "height",
                         partitions = compact_loo_partitions(r, buffer = 1))
  a <- new_validation_design(r, replay_validation_design(b)$partitions, membership_schema = 2L)
  a$predictors <- "height"
  definitions <- list(
    list(descriptor_neighbours, list(ranks = 1:2)),
    list(descriptor_training_size, list()),
    list(descriptor_predictors, list(columns = "height")),
    list(descriptor_local_density, list(radii = c(1, 5))),
    list(descriptor_angular_coverage, list(k = 1:2)),
    list(descriptor_feature_distance, list(columns = "height", ranks = 1:2)),
    list(descriptor_semivariogram, list(scale = 5, partial_sill = 1, k = 1:2)))
  for (spec in definitions) {
    x <- characterize_tasks(a, spec[[1]], spec[[2]])
    y <- characterize_tasks(b, spec[[1]], spec[[2]])
    expect_identical(x, y)
    expect_identical(attach_task_descriptors(b, "verified", x)$descriptors$verified, x)
  }
  custom <- function(batch, reference_model) {
    expect_equal(batch$reference$obs_id, r$obs_id[batch$reference_positions])
    expect_equal(batch$reference$attributes$height, r$attributes$height[batch$reference_positions])
    descriptor_training_size(batch)
  }
  expect_identical(characterize_tasks(a, custom), characterize_tasks(b, custom))
  restored <- unserialize(serialize(b, NULL))
  expect_true(validate_validation_design(restored))
  expect_identical(restored, b)
})
