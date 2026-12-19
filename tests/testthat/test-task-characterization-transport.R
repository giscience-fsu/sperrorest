test_that("serialized validation and deployment tasks characterize on Windows workers", {
  skip_if_not_installed("sf")
  skip_if_not_installed("units")
  verify <- function() {
    previous <- future::plan("list")
    on.exit(future::plan(previous), add = TRUE)
    future::plan(future::multisession, workers = 2L)
    d <- data.frame(x = c(0, 3, 6), y = c(0, 4, 8), height = c(0, 6, 12))
    design <- validation_design(d, c("x", "y"), crs = 3857, smp_fun = partition_loo,
                                predictors = "height")
    p <- sf::st_as_sf(d, coords = c("x", "y"), crs = 3857)
    if (requireNamespace("terra", quietly = TRUE)) {
      p <- terra::vect(p)
    }
    target <- deployment_task(p, p[1:2, ], training = 2:3, predictors = "height")
    objects <- unserialize(serialize(list(design, target), NULL))
    calculate <- function(objects, source_path = NULL) {
      if (!is.null(source_path)) {
        pkgload::load_all(source_path, quiet = TRUE)
      }
      ns <- asNamespace("sperrorest")
      lapply(objects, function(o) {
        list(neighbours = ns$characterize_tasks(o, ns$descriptor_neighbours, list(ranks = 1:2)),
             density = ns$characterize_tasks(o, ns$descriptor_local_density, list(radii = c(5, 10))),
             angular = ns$characterize_tasks(o, ns$descriptor_angular_coverage, list(k = 1:2)),
             feature = ns$characterize_tasks(o, ns$descriptor_feature_distance,
                                             list(columns = "height", scales = list(height = 6))),
             semivariance = ns$characterize_tasks(o, ns$descriptor_semivariogram,
                 list(k = 1:2, scale = 5, partial_sill = 1, nugget = 1)))
      })
    }
    expected <- calculate(objects)
    expect_equal(expected[[2]]$neighbours$values$nn_1_m, c(5, 0))
    expect_equal(expected[[2]]$neighbours$values$nn_2_m, c(10, 5))
    expect_equal(expected[[2]]$density$values$count_r1, c(1, 2))
    expect_equal(expected[[2]]$angular$values$max_gap_k2_deg, c(360, NA))
    expect_equal(expected[[2]]$feature$values$seuclidean_nn_1, c(1, 0))
    expect_equal(expected[[2]]$semivariance$values$semivariance_k1, c(2 - exp(-1), 0))
    package_path <- getNamespaceInfo(asNamespace("sperrorest"), "path")
    source_path <- NULL
    if (file.exists(file.path(package_path, "R", "characterize_tasks.R"))) {
      source_path <- package_path
    }
    runs <- future.apply::future_lapply(1:2, function(i) {
      list(pid = Sys.getpid(), results = calculate(objects, source_path))
    }, future.seed = TRUE, future.globals = list(calculate = calculate,
      objects = objects, source_path = source_path))
    pids <- vapply(runs, function(x) x$pid, integer(1))
    expect_equal(length(unique(pids)), 2L)
    expect_false(Sys.getpid() %in% pids)
    for (run in runs) {
      expect_identical(run$results, expected)
    }
  }
  verify()
})
