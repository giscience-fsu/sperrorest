design_fixture <- function() {
  data.frame(x = 1:6, y = 11:16, site = letters[1:6],
             response = c(1, NA, 3, 5, 7, NaN),
             group = factor(c("A", "B", "A", "B", "A", "B"), levels = c("B", "A", "C")),
             stringsAsFactors = FALSE)
}

design_registry <- function(data = design_fixture(), id = "site", crs = NULL) {
  observation_registry(data, c("x", "y"), id, crs)
}

test_that("a repeated k-fold design reuses the sampler's realized plan", {
  d <- design_fixture()
  r <- design_registry(d)
  args <- list(nfold = 3, repetition = c(7, 2), seed1 = 18)
  partitions <- do.call(partition_cv, c(list(data = d), args))
  by_sampler <- new_validation_design(r, smp_fun = partition_cv, smp_args = args)
  by_plan <- new_validation_design(r, partitions)
  expect_s3_class(by_sampler, "sperrorestdesign")
  expect_true(validate_validation_design(by_sampler))
  expect_identical(by_sampler$partitions, partitions)
  expect_identical(by_sampler$identity, by_plan$identity)
  expect_identical(by_sampler$tasks, by_plan$tasks)
  expect_identical(by_sampler$repetitions$label, c("7", "2"))
  expect_identical(by_sampler$splits$label, rep(c("1", "2", "3"), 2))
  expect_equal(length(unique(by_sampler$tasks$task_id)), 12)
  expect_equal(as.integer(table(by_sampler$tasks$obs_id)), rep(2L, 6))
  expect_identical(by_sampler$provenance$recorded$partition_source, "sampler")
  expect_identical(by_plan$provenance$recorded$partition_source, "realized")
  expect_false("site" %in% names(by_sampler$registry$attributes))
})

test_that("LOO split access preserves explicit memberships and stable keys", {
  r <- design_registry()
  design <- new_validation_design(r, smp_fun = partition_loo)
  expect_equal(nrow(design$splits), 6L)
  expect_identical(design$tasks$obs_id, letters[1:6])
  for (i in seq_len(6)) {
    membership <- split_membership(design, design$splits$split_id[i])
    expect_identical(membership$registry_row[membership$role == "train"], setdiff(seq_len(6), i))
    held_out <- membership[membership$role == "test", ]
    expect_identical(held_out$registry_row, i)
    expect_identical(held_out$task_id, design$tasks$task_id[i])
  }
  expect_error(split_membership(design, "unknown"), "Unknown split")
  expect_identical(replay_validation_design(design)$partitions, design$partitions)
})

test_that("user plans retain labels, annotation, repeated draws and legal overlap", {
  r <- design_registry()
  split <- list(train = c(3, 1, 3), test = c(1, 4, 1), distance = 25)
  partitions <- list(last = list(train = split, test = split), first = list(A = split))
  boot <- new_validation_design(r, partitions, assessment = "bootstrap")
  expect_identical(names(boot$partitions), c("last", "first"))
  expect_identical(names(boot$partitions[[1]]), c("train", "test"))
  expect_identical(boot$partitions[[1]]$train, split)
  expect_identical(boot$tasks$obs_id, rep(c("a", "d", "a"), 3))
  expect_equal(nrow(unique(boot$tasks["task_id"])), 9)
  expect_equal(length(unique(boot$splits$fingerprint)), 1L)
  expect_equal(length(unique(boot$splits$split_id)), 3L)
  expect_error(new_validation_design(r, partitions), "replacement")
  expect_error(new_validation_design(r, partitions, assessment = "bootstrap",
                                     allow_overlap = FALSE), "Overlapping")
  custom <- new_validation_design(r, list(A = list(train = 1:2, test = 2:3)),
                                  assessment = "custom", allow_overlap = TRUE)
  expect_true(validate_validation_design(custom))
  expect_error(new_validation_design(r, list(A = split), allow_overlap = TRUE),
               "Held-out")
})

test_that("invalid partitions and inconsistent records fail strict validation", {
  r <- design_registry()
  for (bad in list(0, -1, 0.5, 7, NA_real_, Inf, TRUE, "1", c(1, 1))) {
    expect_error(new_validation_design(r, list(A = list(train = bad, test = 3L))),
                 "indices|replacement")
  }
  expect_error(new_validation_design(r, list(A = list(train = integer(), test = 1))),
               "Empty train")
  expect_error(new_validation_design(r, list(A = list(train = 1, test = integer()))),
               "Empty test")
  expect_error(new_validation_design(r, list(A = list(train = 1:3, test = 3:4))),
               "Overlapping")
  expect_error(new_validation_design(r, list(list())), "Invalid repetition")
  expect_error(new_validation_design(r, list(R = list(A = list(train = 1)))),
               "train and test")
  expect_error(new_validation_design(subset_registry(r, c(1, 1)), list()), "partitions")
  expect_error(new_validation_design(subset_registry(r, c(1, 1)),
                                     list(A = list(train = 1, test = 2))), "unique")
  expect_error(new_validation_design(r, smp_fun = partition_cv,
                                     smp_args = list(coords = "x")), "smp_args")
  design <- new_validation_design(r, list(A = list(train = 1:2, test = 3:4)))
  changed <- design
  changed$tasks$obs_id[1] <- "b"
  expect_error(validate_validation_design(changed), "Inconsistent design tasks")
  changed <- design
  changed$partitions[[1]][[1]]$train <- c(2L, 1L)
  expect_error(validate_validation_design(changed), "Inconsistent design identity")
  expect_true(validate.resampling(list(A = list(train = -1, test = 999.5))))
})

test_that("replay verifies explicit ID remapping and every retained data field", {
  d <- design_fixture()
  original <- design_registry(d)
  design <- new_validation_design(original,
    list(draw = list(train = c(2, 1, 2), test = c(4, 4, 3))), assessment = "bootstrap")
  order <- c(4, 1, 6, 2, 3, 5)
  reordered <- design_registry(d[order, ])
  expect_false(identical(dataset_fingerprint(reordered), design$identity$dataset_id))
  expect_error(replay_validation_design(design, reordered), "Remapping")
  replay <- replay_validation_design(design, reordered, allow_reorder = TRUE)
  expect_identical(replay$compatibility$match, "remapped")
  expect_identical(replay$partitions[[1]]$draw$train, c(4L, 2L, 4L))
  expect_identical(replay$partitions[[1]]$draw$test, c(1L, 1L, 5L))
  expect_identical(reordered$obs_id[replay$partitions[[1]]$draw$test], design$tasks$obs_id)
  changed <- reordered
  changed$obs_id[1] <- "unknown"
  expect_error(replay_validation_design(design, changed, TRUE), "ID sets")
  changed <- reordered
  changed$attributes$response[1] <- 99
  expect_error(replay_validation_design(design, changed, TRUE), "attributes")
  changed <- original
  changed$xy[1, 1] <- 99
  expect_error(replay_validation_design(design, changed), "coordinates")
  generated <- new_validation_design(design_registry(d, NULL), design$partitions,
                                     assessment = "bootstrap")
  expect_error(replay_validation_design(generated, design_registry(d[order, ], NULL),
                                        TRUE), "coordinates")
  expect_error(replay_validation_design(design, design_registry(d, NULL)), "ID policies")
})

test_that("content fingerprints are deterministic and sensitive to relevant changes", {
  # Fixed SHA-256 reference for the schema-1 XDR payload without its header.
  expect_identical(design_fingerprint("test", list(c("x", "y"), 1:8)),
                   "19f68e6c564dfecd26438b188d0a18858930993cc99fcbc3823fd2ff4ea75b26")
  d <- design_fixture()
  first <- design_registry(d, NULL)
  second <- design_registry(d, NULL)
  expect_false(identical(first$id_scope, second$id_scope))
  expect_identical(dataset_fingerprint(first), dataset_fingerprint(second))
  d$date <- as.Date("2000-01-01") + seq_len(nrow(d))
  d$time <- as.POSIXct("2020-01-01", tz = "UTC") + seq_len(nrow(d))
  d$label <- rep(intToUtf8(233), nrow(d))
  original <- design_registry(d)
  baseline <- dataset_fingerprint(original)
  changes <- list(transform(d, response = replace(response, 2, NaN)),
                  transform(d, group = factor(group, levels = rev(levels(group)))),
                  transform(d, group = ordered(group)),
                  transform(d, x = x + 1),
                  transform(d, label = paste0(label, "a")),
                  transform(d, site = toupper(site)))
  for (changed in changes) {
    expect_false(identical(dataset_fingerprint(design_registry(changed)), baseline))
  }
  d$count <- 1:6
  integer_id <- dataset_fingerprint(design_registry(d))
  d$count <- as.double(d$count)
  expect_false(identical(dataset_fingerprint(design_registry(d)), integer_id))
  d$unsupported <- as.list(1:6)
  expect_error(dataset_fingerprint(design_registry(d)), "Unsupported attribute.*unsupported")

  parts <- list(A = list(train = 1:3, test = 4:6))
  plan <- new_validation_design(original, parts)
  other_policy <- new_validation_design(original, parts, assessment = "bootstrap")
  expect_false(identical(plan$identity$design_id, other_policy$identity$design_id))
  expect_identical(plan$splits$fingerprint, other_policy$splits$fingerprint)
  names(parts) <- "B"
  renamed <- new_validation_design(original, parts)
  expect_false(identical(plan$identity$design_id, renamed$identity$design_id))
  expect_identical(plan$splits$fingerprint, renamed$splits$fingerprint)
})

test_that("support scenarios and downstream results can coexist with raw identity", {
  r <- design_registry()
  parts <- list(A = list(train = 1:3, test = 4:6))
  original <- new_validation_design(r, parts)
  support <- list(plot = list(measurement = data.frame(obs_id = "a", radius = 3),
                              prediction = data.frame(task_id = original$tasks$task_id[1],
                                                      radius = 10)))
  augmented <- new_validation_design(r, parts, support = support,
                                     declarations = list(source = "provided by user"))
  augmented$weights$example <- c(2, 1, 2)
  augmented$descriptors$example <- data.frame(task_id = original$tasks$task_id,
                                              class = c("A", "B", "C"), rate = 1:3)
  expect_true(validate_validation_design(augmented))
  expect_identical(augmented$identity, original$identity)
  expect_identical(augmented$tasks, original$tasks)
  expect_identical(augmented$registry, original$registry)
  augmented$support$plot$measurement$obs_id <- "unknown"
  expect_error(validate_validation_design(augmented), "known obs_id")
})

test_that("compatible spatial views replay with the same coordinates and CRS", {
  skip_if_not_installed("sf")
  d <- design_fixture()
  r <- design_registry(d, crs = 3857)
  p <- sf::st_as_sf(d, coords = c("x", "y"), crs = 3857)
  spatial <- observation_registry(p, id = "site")
  design <- new_validation_design(r, smp_fun = partition_loo)
  expect_identical(dataset_fingerprint(r), dataset_fingerprint(spatial))
  expect_identical(replay_validation_design(design, spatial)$partitions, design$partitions)
  expect_identical(new_validation_design(spatial, smp_fun = partition_loo)$identity,
                   design$identity)
  alternate <- sub("WGS 84 / Pseudo-Mercator", "Alternative name", r$crs$wkt,
                   fixed = TRUE)
  equivalent <- design_registry(d, crs = alternate)
  expect_false(identical(dataset_fingerprint(equivalent), dataset_fingerprint(r)))
  expect_identical(replay_validation_design(design, equivalent)$compatibility$match,
                   "compatible")
  expect_error(replay_validation_design(design, design_registry(d, crs = 4326)), "CRS")
  expect_error(replay_validation_design(design, design_registry(d)), "CRS")
  expect_identical(registry_compatibility(design_registry(d),
    observation_registry(sf::st_set_crs(p, NA), id = "site"))$match, "exact")
})
