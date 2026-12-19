test_that("a serialized plan retains its keys and ordered partitions", {
  d <- data.frame(x = 1:4, y = 2:5, id = letters[1:4])
  r <- observation_registry(d, c("x", "y"), "id")
  design <- new_validation_design(r, list(B = list(train = c(4, 3), test = c(2, 1))))
  path <- tempfile(fileext = ".rds")
  write_and_load <- function() {
    on.exit(unlink(path))
    saveRDS(design, path)
    readRDS(path)
  }
  restored <- write_and_load()
  expect_identical(restored, design)
  expect_true(validate_validation_design(restored))
  expect_identical(replay_validation_design(restored, r)$partitions, design$partitions)
})

test_that("independent multisession workers reconstruct and transport design identities", {
  verify_workers <- function() {
    previous <- future::plan("list")
    on.exit(future::plan(previous), add = TRUE)
    future::plan(future::multisession, workers = 2L)
    d <- data.frame(x = 1:4, y = 2:5, value = factor(c("yes", "no", "yes", NA)),
                    label = rep(intToUtf8(233), 4), stringsAsFactors = FALSE)
    r <- observation_registry(d, c("x", "y"))
    base_design <- new_validation_design(r, smp_fun = partition_loo)
    transport <- base_design
    if (requireNamespace("terra", quietly = TRUE) && requireNamespace("sf", quietly = TRUE)) {
      points <- terra::vect(d, geom = c("x", "y"), crs = "EPSG:3857")
      transport <- new_validation_design(observation_registry(points), base_design$partitions)
      expect_true(inherits(transport$registry$native, "PackedSpatVector"))
    }

    compact <- new_validation_design(transport$registry, compact_loo_partitions(transport$registry))
    size <- characterize_tasks(compact, descriptor_training_size)
    shift_validation <- attach_task_descriptors(compact, "size", size)
    shift_target <- deployment_task(d, d[1:2, ], c("x", "y"))
    shift_target <- attach_task_descriptors(shift_target, "size",
      characterize_tasks(shift_target, descriptor_training_size))
    expected_shift <- diagnose_shift(shift_validation, shift_target)
    shift_fields <- c("training_occurrences", "training_unique")
    expected_joint <- diagnose_shift_multivariate(expected_shift, shift_fields, c("energy", "pca"))
    external <- function(prefix, mass) {
      keys <- paste0(prefix, seq_along(mass))
      list(values = data.frame(task_id = keys, x = rep_len(1:2, length(keys))),
           columns = data.frame(column = "x", definition = "Numeric fixture",
                                unit = "1", missing = "NA"),
           definition = "Worker calibration fixture", mass = stats::setNames(mass, keys))
    }
    weight_validation <- external("v", c(4, 1))
    weight_target <- external("t", c(1, 3))
    expected_weights <- weight_calibration(weight_validation, weight_target, features = c(x = "moment"))
    expect_identical(expected_weights$status, "success")
    expect_equal(expected_weights$weights$probability, c(.25, .75))
    ratio_v <- external("v", c(4, 1, 4, 1))
    ratio_d <- external("t", c(1, 3, 1, 3))
    blocks <- rep(c("a", "b"), each = 2L)
    ratio_args <- list(validation = ratio_v, deployment = ratio_d, folds = 2L, seed = 4L,
      groups = list(validation = stats::setNames(blocks, ratio_v$values$task_id),
                    deployment = stats::setNames(blocks, ratio_d$values$task_id)))
    expected_ratio <- do.call(weight_density_ratio, ratio_args)
    expect_identical(expected_ratio$status, "success")
    expect_equal(expected_ratio$weights$probability, c(1, 3, 1, 3) / 8, tolerance = 1e-7)
    expected_regularized <- regularize_weights(expected_weights, "ess", min_ess = 1.8)
    expect_identical(expected_regularized$status, "success")
    expect_equal(expected_regularized$details$regularization$achieved_ess, 1.8)
    buffered <- NULL
    grouped <- NULL
    matched <- NULL
    if (requireNamespace("sf", quietly = TRUE) && requireNamespace("units", quietly = TRUE)) {
      buffered <- target_buffered_loo_design(d, data.frame(distance_m = sqrt(8), mass = 1),
        coords = c("x", "y"), crs = 3857, target_provenance = "Diagonal grid", min_train = 1L)
      grouped <- target_buffered_lmo_design(d, data.frame(distance_m = sqrt(2), mass = 1),
        coords = c("x", "y"), crs = 3857, groups = list(1:2, 3:4),
        target_provenance = "Diagonal grid", min_train = 2L)
      if (requireNamespace("CAST", quietly = TRUE) && utils::packageVersion("CAST") >= "1.0.3") {
        target <- deployment_task(d, d[1:2, ], coords = c("x", "y"), crs = 3857)
        matched <- nndm_design(d, target, coords = c("x", "y"), crs = 3857,
                              cast_args = list(phi = 0))
      }
    }
    package_path <- getNamespaceInfo(asNamespace("sperrorest"), "path")
    source_path <- NULL
    if (file.exists(file.path(package_path, "R", "design-validation.R"))) {
      source_path <- package_path
    }
    run_worker <- function(data, transport, compact, buffered, grouped, matched, source_path,
                           shift_validation, shift_target, weight_validation, weight_target,
                           weight_transport, ratio_args, ratio_transport, regularized_transport) {
      if (!is.null(source_path)) {
        pkgload::load_all(source_path, quiet = TRUE)
      }
      ns <- asNamespace("sperrorest")
      independent <- ns$new_validation_design(
        ns$observation_registry(data, c("x", "y")), smp_fun = ns$partition_loo
      )
      descriptor_training_size <- ns$descriptor_training_size
      replay <- ns$replay_validation_design(transport)
      native <- ns$registry_native(transport$registry)
      buffered_nn <- NULL
      grouped_nn <- NULL
      matched_nn <- NULL
      if (!is.null(buffered)) {
        stopifnot(ns$validate_validation_design(buffered))
        buffered_nn <- ns$characterize_tasks(buffered, ns$descriptor_neighbours)
        stopifnot(ns$validate_validation_design(grouped))
        grouped_nn <- ns$characterize_tasks(grouped, ns$descriptor_neighbours)
      }
      if (!is.null(matched)) {
        stopifnot(ns$validate_validation_design(matched))
        matched_nn <- ns$characterize_tasks(matched, ns$descriptor_neighbours)
      }
      list(pid = Sys.getpid(), scope = independent$registry$id_scope,
           identity = independent$identity, tasks = independent$tasks,
           partitions = replay$partitions, transport = transport,
           compact = compact, compact_size = ns$characterize_tasks(compact, descriptor_training_size),
           materialized = ns$replay_validation_design(compact)$partitions,
           native_rows = nrow(native), native_value = as.character(native$value),
           buffered = buffered, buffered_nn = buffered_nn, grouped = grouped, grouped_nn = grouped_nn,
           matched = matched, matched_nn = matched_nn,
           weights = ns$weight_calibration(weight_validation, weight_target,
                                          features = c(x = "moment")),
           ratio = do.call(ns$weight_density_ratio, ratio_args),
           regularized = ns$regularize_weights(weight_transport, "ess", min_ess = 1.8),
           ratio_shift = ns$diagnose_shift(ratio_args$validation, ratio_args$deployment,
                                          weights = list(ratio = ratio_transport)),
           weighted = ns$diagnose_shift(weight_validation, weight_target,
                                        weights = list(calibrated = weight_transport,
                                                       regularized = regularized_transport)),
           shift = ns$diagnose_shift(shift_validation, shift_target),
           joint = ns$diagnose_shift_multivariate(ns$diagnose_shift(shift_validation, shift_target),
             c("training_occurrences", "training_unique"), c("energy", "pca")))
    }
    result <- future.apply::future_lapply(1:2, function(i) {
      run_worker(d, transport, compact, buffered, grouped, matched, source_path,
                 shift_validation, shift_target, weight_validation, weight_target,
                 expected_weights, ratio_args, expected_ratio, expected_regularized)
    }, future.seed = TRUE, future.globals = list(run_worker = run_worker,
      d = d, transport = transport, compact = compact, buffered = buffered, grouped = grouped,
      matched = matched, source_path = source_path, shift_validation = shift_validation,
      shift_target = shift_target, weight_validation = weight_validation,
      weight_target = weight_target, expected_weights = expected_weights, ratio_args = ratio_args,
      expected_ratio = expected_ratio, expected_regularized = expected_regularized))
    pids <- vapply(result, function(x) x$pid, integer(1))
    expect_equal(length(unique(pids)), 2L)
    expect_false(Sys.getpid() %in% pids)
    for (worker in result) {
      expect_false(identical(worker$scope, r$id_scope))
      expect_identical(worker$identity, base_design$identity)
      expect_identical(worker$tasks, base_design$tasks)
      expect_identical(worker$partitions, transport$partitions)
      expect_identical(worker$transport$identity, transport$identity)
      expect_true(validate_validation_design(worker$transport))
      expect_identical(worker$compact$identity, compact$identity)
      expect_true(inherits(worker$compact$partitions, "sperrorestcompact"))
      expect_identical(worker$compact_size, size)
      expect_identical(worker$shift, expected_shift)
      expect_identical(worker$joint, expected_joint)
      expect_identical(worker$weights, expected_weights)
      expect_identical(worker$ratio, expected_ratio)
      expect_identical(worker$regularized, expected_regularized)
      expect_identical(worker$weighted$provenance$weight_solution_ids$calibrated,
                       expected_weights$provenance$result_id)
      expect_identical(worker$ratio_shift$provenance$weight_solution_ids$ratio,
                       expected_ratio$provenance$result_id)
      expect_identical(worker$weighted$provenance$weight_solution_ids$regularized,
                       expected_regularized$provenance$result_id)
      expect_identical(worker$materialized, transport$partitions)
      expect_equal(worker$native_rows, nrow(d))
      expect_identical(worker$native_value, as.character(d$value))
      if (!is.null(buffered)) {
        expect_identical(worker$buffered, buffered)
        expect_equal(worker$buffered_nn$values$nn_1_m, rep(sqrt(c(8, 2)), each = nrow(d)))
        expect_identical(worker$buffered_nn$provenance$verified,
                         buffered$descriptors$buffered_loo_nn$provenance$verified)
        expect_identical(worker$grouped, grouped)
        expect_equal(worker$grouped_nn$values$nn_1_m, sqrt(c(8, 2, 2, 8)))
        expect_identical(worker$grouped_nn$provenance$verified,
                         grouped$descriptors$buffered_lmo_nn$provenance$verified)
      }
      if (!is.null(matched)) {
        expect_identical(worker$matched, matched)
        expect_equal(worker$matched_nn$values$nn_1_m, rep(sqrt(2), nrow(d)))
        expect_identical(worker$matched_nn$provenance$verified,
                         matched$descriptors$cast_nn$provenance$verified)
      }
    }
  }
  verify_workers()
})
