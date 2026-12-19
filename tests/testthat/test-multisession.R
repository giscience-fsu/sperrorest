test_that("two multisession workers reproduce sequential fold and repetition results", {
  # Keep the caller's future plan even if a fit or expectation fails.
  compare_modes <- function() {
    previous <- future::plan("list")
    on.exit(future::plan(previous), add = TRUE)
    future::plan(future::multisession, workers = 2L)
    expect_equal(future::nbrOfWorkers(), 2L)

    d <- data.frame(x = 1:18, y = rep(c(0, 3, 1, 2, 5, 2), 3))
    assess <- function(rep_mode, fold_mode, worker_dir = NULL) {
      sperrorest(y ~ x, d, smp_args = list(repetition = 2, nfold = 3, seed1 = 71),
        model_fun = function(formula, data, worker_dir) {
          if (!is.null(worker_dir)) {
            # One marker per actual fitter, safe across worker processes.
            file.create(file.path(worker_dir, as.character(Sys.getpid())))
          }
          stats::lm(formula, data)
        },
        model_args = list(worker_dir = worker_dir), mode_rep = rep_mode,
        mode_fold = fold_mode, progress = FALSE)
    }
    reference <- assess("sequential", "sequential")
    expect_length(reference$error_rep$test_rmse, 2L)
    expect_true(all(is.finite(reference$error_rep$test_rmse)))
    fold_rmse <- summary(reference$error_fold, level = 1)$test.rmse
    expect_length(fold_rmse, 6L)
    expect_true(all(is.finite(fold_rmse)))
    modes <- list(c("future", "sequential"), c("sequential", "future"),
                  c("loop", "loop"))
    root <- tempfile("sperrorest-workers-")
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    for (mode in modes) {
      marker_dir <- NULL
      if ("future" %in% mode) {
        marker_dir <- file.path(root, paste(mode, collapse = "-"))
        dir.create(marker_dir)
      }
      actual <- assess(mode[1], mode[2], marker_dir)
      if (!is.null(marker_dir)) {
        pids <- list.files(marker_dir)
        expect_length(pids, 2L)
        expect_false(as.character(Sys.getpid()) %in% pids)
      }
      expect_identical(actual$represampling, reference$represampling)
      expect_equal(actual$error_rep, reference$error_rep)
      expect_equal(actual$error_fold, reference$error_fold)
    }
  }
  compare_modes()
})
