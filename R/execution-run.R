# Validation execution. Orchestrate validation jobs, RNG allocation,
# scheduling, acceptance and optional publication. A scientific job is one
# model and one split.

#' Run a reusable validation design
#'
#' @param design A [validation_design()] object. Existing task descriptors
#'   attached to the design remain accessible in the result.
#' @param models A [model_spec()] or [model_spec_mlr3()] object, or a uniquely
#'   named list of specifications. A single specification uses entry "model".
#' @param response The common assessment response. A unique nonmissing
#'   response declared in the specifications supplies the default.
#' @param seed A master seed from 0 to 2147483647. An explicit run seed overrides
#'   specification seeds. Otherwise the supplied specification seeds must
#'   agree. With neither, a master seed is generated and recorded.
#' @param training_predictions Keep optional training predictions. They are
#'   generated for supplied fitting occurrences, using their original
#'   predictors and prediction-time preprocessing. They can require
#'   quadratic storage in leave-one-out validation.
#' @param common_random_numbers Start each model's stages at matching states
#'   within a split. The default assigns distinct substreams to each entry.
#' @param execution Optional settings for parallel processing, persistent
#'   storage, logging and dispatch budgets. Omit for an ordinary sequential
#'   validation experiment. See the sections below for examples and the
#'   complete settings reference.
#'
#' @details First create a [validation_design()] and one or more
#'   [model_spec()] objects. Run the experiment, inspect held-out predictions
#'   with [prediction_table()], and calculate scores with
#'   [estimate_performance()]. You can change metrics or compatible assessment
#'   weights without repeating model fitting.
#'
#' @section Parallel execution:
#'   For Windows and other platforms, configure `future::plan()` with
#'   `future::multisession` and a modest number of workers, then opt in via
#'   `execution = list(backend = "future")`. The runner leaves the plan and
#'   its workers under the caller's control. Use small batches for expensive
#'   fits of uneven duration and larger batches to amortize transport on
#'   cheap fits. The parent collects completed batches while other batches
#'   run, then verifies each job in the batch individually. Batch size and
#'   worker count leave scientific job identities and assigned RNG unchanged.
#'   Scheduling batches are operational units.
#'
#'   Each worker verifies and caches one exact run context at a time in its
#'   own process, including any unpacked spatial representation. The same
#'   serialized plan can travel with successive batches. Use callback
#'   arguments, package namespaces or serializable lexical state for
#'   dependencies. Callbacks that mutate shared state, read dynamic globals
#'   or depend on process-local resources need special care. Source-loaded
#'   workers need access to the same checkout and `pkgload`. All workers
#'   need the relevant namespaces and versions used in the manifest.
#'
#'   Fit and prediction errors are represented by split records. A future
#'   that cannot return its batch leaves those jobs unreturned. Previously
#'   accepted records remain available. Contradictory verified returns leave
#'   the affected job unresolved. Strict and available-case assessments
#'   account for missing prediction mass using the same rules in both
#'   backends.
#'
#'   Outer workers share machine resources with learner threads, inner
#'   resampling and BLAS threads. Set those controls with the relevant
#'   packages to suit your machine. Controlled R RNG assignments apply under
#'   both backends. Independent backend RNG, opaque callback state and
#'   multithreaded numerical reductions can affect reproducibility even
#'   with identical seeds.
#'
#' @section Operational evidence:
#'   `run$operations` contains versioned event records and shared computational
#'   environments. Summary logging retains run, context and batch events.
#'   Detailed logging also retains completed job, phase and record acceptance
#'   evidence. Inspect scientific conditions through the keyed split records
#'   and operational failures through `run$scheduling$failures`. Events
#'   reference the associated records or conditions by key.
#'
#'   An informational hook receives the selected events in the parent R
#'   process. With logging set to `"none"`, a supplied hook receives summary
#'   events while the runner retains no event history. Hook return values
#'   are discarded. Hook errors and warnings are available separately in
#'   `run$operations$hook_conditions`. Hooks preserve R RNG state within
#'   the runner's documented limitations. Arbitrary external side effects
#'   of hooks can still affect later computations.
#'
#'   Parent event sequence reflects observation order. Worker evidence is
#'   available after batch receipt. Job completion can carry a worker
#'   timestamp, while phase events may carry only the parent's receipt
#'   timestamp. Timestamps from different processes can reflect clock
#'   differences. An R interruption can carry operational evidence as
#'   `validation_operations` and counts as `validation_coverage` on the
#'   condition. Process termination can prevent evidence from being returned.
#'
#'   Capture occurs once per parent or verified worker context and covers
#'   selected R, package, package build, numerical and spatial settings.
#'   Process IDs and diagnostic package/library paths are separate from
#'   deduplicated environment content. Missing fields are unavailable.
#'   Use declarations to identify source revisions and settings beyond local
#'   introspection. Matching captured content does not establish binary or
#'   numerical equivalence. Scientific fingerprints exclude these additional
#'   operational fields (Schlögl et al., 2026).
#'
#' @section Persistent storage:
#'   Create a new store in an existing writable parent directory, or
#'   explicitly resume a verified store. A writer must acquire exclusive
#'   ownership before publishing. The parent seals verified results in
#'   independently checksummed chunks and flushes
#'   pending results on normal completion. Result publication groups are
#'   independent of future scheduling batches. The time threshold is
#'   evaluated when handling results, including failed results.
#'
#'   Publication uses a closed temporary file and a same-directory rename.
#'   Use a local filesystem with exclusive directory creation and rename
#'   visibility for completed files. Network and synchronized filesystems
#'   may expose different behavior. Publication has no explicit guarantee
#'   of durability after power loss. A publication error stops execution
#'   and earlier completed chunks remain in the store.
#'
#'   The result's `storage` field identifies the completed snapshot.
#'   A stored review makes an earlier record unavailable pending the
#'   disposition of a verified duplicate return. A contradictory return
#'   excludes the record from subsequent snapshots. Requested artifacts
#'   must be serializable across processes.
#'
#' @section Resumption:
#'   Resumption retains the complete original manifest and RNG states. If
#'   supplied, `seed` must match the stored master seed. Repeat the original
#'   nondefault `training_predictions` and `common_random_numbers` settings.
#'   The backend, number of workers, scheduling batch size, logging and
#'   publication thresholds can vary. Each invocation has a separate
#'   operational attempt. The original implementation declaration attests
#'   to opaque callbacks, captured variables and resources. The runner
#'   compares visible callable syntax, package versions and available builds,
#'   runtime and numerical library evidence. Matching evidence does not
#'   establish complete implementation identity.
#'
#'   A resumed attempt executes unreturned jobs and retains published
#'   successes and recorded model failures. Use `retry = list(model = split_id)`
#'   to select a failed fit, failed test prediction or quarantined result.
#'   Unresolved reviews and quarantines require explicit selection.
#'   A verified retry supersedes its earlier result when it is published.
#'   Earlier attempts stay in the immutable chain. A run with a completion
#'   footer can still have missing results, and stores created without
#'   resumption evidence remain readable.
#'
#'   A writer interrupted by process termination can leave a `.writer`
#'   directory. Verify exclusive access out of band and move the abandoned
#'   marker aside before retrying. Time and PID metadata do not authorize
#'   takeover. A store with no published manifest requires a new path.
#'   Use [read_validation_run()] to open the latest or a selected historical
#'   publication prefix in an independent R session.
#'
#' @section Dispatch budgets:
#'   Budgets apply per invocation, including resumed attempts. The elapsed
#'   timer starts when the scheduler has selected eligible jobs, after plan
#'   verification, recovery and manifest publication. It includes local
#'   context or future payload preparation, time spent in jobs, collection,
#'   checkpoint publication and hooks during dispatch. A job limit truncates
#'   the dispatch queue before batching. Every attempted submission counts.
#'   The scheduler checks the time limit before each job or batch submission.
#'   It collects work already dispatched and flushes accepted results, so
#'   the elapsed limit is a soft dispatch deadline. The intended assessment
#'   population and assigned RNG streams remain intact. See
#'   [read_validation_run()] for coverage and selection-bias considerations.
#'
#' @section Assessment:
#'   Use [estimate_performance()] with the run or a single prediction
#'   collection. Assessment weights remain separate from fitting weights.
#'   Ordinary execution needs no task characterization. For deployment-oriented
#'   assessment, characterize the shared design and a deployment scenario or
#'   reuse compatible existing weights (Brenning and Suesse, 2026).
#'
#' @section Execution settings (complete reference):
#'   The optional `execution` list accepts `backend` (`"sequential"` or
#'   `"future"`) and an optional positive integer `batch_size`. The default
#'   is sequential, regardless of the active [future::plan()]. The future
#'   backend uses the caller's plan and worker count. With one available
#'   worker or one requested job, execution is local. For the future backend
#'   the default batch size is about one quarter of the jobs per worker,
#'   rounded up and limited to 1 through 16 jobs. Use `logging = "none"`
#'   (default), `"summary"` or `"detailed"` to choose retained operational
#'   events. Supply `hook` as an optional function of one event and
#'   `declarations` as an optional named list of serializable computational
#'   settings, external resource versions or source revision declarations.
#'   To publish verified records incrementally, supply
#'   `storage = list(path = "new-directory")`. Optional `jobs` and `seconds`
#'   thresholds default to 100 accepted jobs and 60 elapsed seconds.
#'   Either threshold can trigger publication at a result boundary.
#'   A value of zero seconds publishes at every available result boundary.
#'   Supply an `implementation` identity string at creation if you expect
#'   to resume later. An optional named list `resources` can pin external
#'   resource versions. To resume, supply the original design and models and
#'   use the same path, implementation and resources with `resume = TRUE`.
#'   An optional `retry` named list maps model entries to selected split IDs.
#'   Use `budget = list(jobs = ..., seconds = ...)` to bound dispatch in this
#'   attempt. Supply either nonnegative finite limit or both. `jobs` must be
#'   an integer count. A zero limit prevents new dispatch.
#'
#' @section Record storage and random-number details:
#'   The runner retains raw predictions and phase-specific
#'   conditions whether or not a subsequent assessment succeeds. Model
#'   specifications control optional artifact retention. Artifacts are separate
#'   from records. Missing returned values, removed prediction inputs, failed
#'   calls and absent records have distinct coverage or status.
#'
#'   Split records may store ordered occurrence subsets as exclusions from
#'   the split's planned membership. Confirmed effective membership can
#'   refer to the supplied fitting rows in the same order. Storage preserves
#'   order, repeated observations and the distinction between confirmed,
#'   empty and unknown membership. Earlier serialized records remain readable
#'   with their original fingerprints. New records requiring compact storage
#'   use a versioned fingerprint.
#'
#'   Split streams and model substreams are assigned before fitting. Separate
#'   fit, test and training prediction states isolate optional work. The runner
#'   restores the caller's RNG kinds and the value or absence of `.Random.seed`
#'   on exit. Hidden state such as a cached Box--Muller normal draw can be
#'   lost. External backends can have independent randomness.
#'   An unchanged complete manifest preserves assignments on retry, reordering
#'   or dispatch of a subset. Changing the complete manifest can change the
#'   assignments. Entry names identify positions
#'   within an execution manifest. Configuration fingerprints can leave
#'   callback implementations or external state unverified.
#'
#' @return A versioned sperrorestrun list. It contains the shared design,
#'   execution manifest, named prediction collections, split phases,
#'   optional artifacts, a result identity and a separate operational attempt ID.
#'   The `scheduling` component reports the backend, batch timings and any
#'   operational failures separately from scientific records.
#' @seealso [prediction_table()], [read_validation_run()], [estimate_performance()], [characterize_tasks()], [deployment_task()],
#'   [weight_calibration()]
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' L'Ecuyer, P., Simard, R., Chen, E. J., and Kelton, W. D. (2002).
#' An object-oriented random-number package with many long streams and
#' substreams. Operations Research, 50(6), 1073-1075.
#' \doi{10.1287/opre.50.6.1073.358}
#'
#' Schlögl, M., Waltersdorfer, L., Regner, P., Siposova, A., and Brenning, A.
#' (2026). Overcoming barriers to reproducibility in geoscientific data
#' analysis: Challenges and practical implementation strategies.
#' Environmental Modelling & Software, 200, 106962.
#' \doi{10.1016/j.envsoft.2026.106962}
#' [Supplementary checklist](https://rexthor.gitlab.io/reproducibility-in-geosciences/checklist.html)
#' @examples
#' d <- data.frame(x = 1:6, y = 0, z = c(2, 4, 6, 8, 10, 12))
#' design <- validation_design(d, c("x", "y"), partitions = list(list(
#'   list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2))))
#' models <- list(linear = model_spec(stats::lm, formula = z ~ x),
#'                mean = model_spec(stats::lm, formula = z ~ 1))
#' run <- run_validation(design, models, seed = 41)
#' estimate_performance(run, "mae")$estimates
#' logged <- run_validation(design, models, seed = 41, execution = list(logging = "summary"))
#' vapply(logged$operations$events, function(event) event$type, character(1))
#' stopifnot(identical(run$id, logged$id))
#'
#' if (interactive()) {
#'   local({
#'     previous <- future::plan(future::multisession, workers = 2L)
#'     on.exit(future::plan(previous))
#'     parallel_run <- run_validation(design, models, seed = 41,
#'       execution = list(backend = "future", batch_size = 1L))
#'     stopifnot(identical(run$id, parallel_run$id))
#'   })
#' }
#' @section Research declarations:
#' Supply `execution$research` as a list in the format documented by
#' [reproducibility_report()]. Declarations are stored outside the scientific
#' run identity. Resume accepts new nonconflicting fields. Correct conflicting
#' text explicitly when generating a report.
#' @export
run_validation <- function(design, models, response = NULL, seed = NULL,
                           training_predictions = FALSE, common_random_numbers = FALSE,
                           execution = NULL) {
  execution <- validation_execution_options(execution)
  with_validation_rng({
    if (isTRUE(execution$storage$resume)) {
      return(resume_validation(design, models, response, seed, training_predictions,
                               common_random_numbers, execution))
    }
    plan <- validation_execution_plan(design, models, response, seed,
                                      training_predictions, common_random_numbers)
    dispatch_validation(plan, execution)
  })
}

# Verify the design and model specifications, allocate RNG streams and
# assemble the scientific job declarations before dispatch.
validation_execution_plan <- function(design, models, response = NULL, seed = NULL,
                                      training_predictions = FALSE, common_random_numbers = FALSE,
                                      original = NULL, verified_context = NULL) {
  for (flag in list(training_predictions, common_random_numbers)) {
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
      stop("Training prediction and common-random-numbers options must be TRUE or FALSE.")
    }
  }
  if (inherits(models, "sperrorest_model_spec")) {
    models <- list(model = models)
  }
  if (!is.list(models) || !length(models) || length(names(models)) != length(models)) {
    stop("Supply a model specification or a uniquely named list of specifications.")
  }
  shift_keys(names(models), "Model entries")
  for (spec in models) {
    verify_model_spec(spec)
  }
  declarations <- unique(unlist(lapply(models, function(spec) spec$response), use.names = FALSE))
  if (is.null(response) && !is.null(original)) {
    response <- original$source$response
  }
  if (is.null(response) && length(declarations) == 1L) {
    response <- declarations
  }
  if (!prediction_label(response) || any(declarations != response)) {
    stop("Supply one common assessment response consistent with all model declarations.")
  }
  context <- if (is.null(verified_context)) prediction_context(design, response) else verified_context
  registry <- design$registry
  fields <- names(registry$attributes)
  declared <- lapply(models, function(spec) c(model_outcome_columns(spec, context), spec$predictors))
  if (!all(unlist(declared, use.names = FALSE) %in% fields)) {
    # The assessment registry separates identifiers and coordinate columns.
    # User columns retained in the native model view can still be predictors.
    fields <- names(model_attributes(registry_native(registry)))
  }
  check_validation_model_columns(models, context, fields)
  dependencies <- unique(unlist(lapply(models, function(spec) spec$packages), use.names = FALSE))
  for (package in dependencies) {
    loadNamespace(package)
  }
  entries <- validation_manifest_models(models)
  if (is.null(original)) {
    rng <- validation_rng_manifest(design$splits$split_id, models, seed, common_random_numbers)
    manifest <- list(version = 1L, source = context$identity, models = entries, rng = rng,
                     training_predictions = training_predictions)
    manifest$id <- validation_manifest_id(manifest)
  } else {
    if (!identical(response, original$source$response) || !identical(entries, original$models) ||
        !identical(training_predictions, original$training_predictions) ||
        !identical(common_random_numbers, original$rng$common_random_numbers) ||
        (!is.null(seed) && (!performance_numeric(seed) || length(seed) != 1L ||
                           !isTRUE(seed == original$rng$master_seed)))) {
      stop("Model configurations, software or scientific execution settings disagree with the original manifest.")
    }
    verify_validation_rng(original$rng, design$splits$split_id, models)
    manifest <- original
  }
  list(context = context, models = models, manifest = manifest, dependencies = dependencies)
}

# Construct a local session cache from the transportable packed plan. Keep
# native pointers outside the plan and out of the assembled run.
validation_local_context <- function(plan, transported = TRUE) {
  context <- if (transported) verify_transported_validation_plan(plan) else plan$context
  registry <- context$design$registry
  native <- registry_native(registry)
  context$input_cache <- c(model_registry_view(native, registry, seq_along(registry$obs_id)),
                           list(native = native))
  check_validation_model_columns(plan$models, context, names(context$input_cache$attributes))
  context$split_lookup <- validation_split_lookup(context$design$splits$split_id)
  context$adapters <- lapply(plan$models, model_adapter)
  context$job_manifest <- plan$manifest
  context$job_models <- plan$models
  context
}

# Verify the declared outcome and predictor selections against the registry
# before dispatching any model fit.
check_validation_model_columns <- function(models, context, fields) {
  for (spec in models) {
    outcomes <- model_outcome_columns(spec, context)
    if (!all(outcomes %in% fields)) {
      stop("The training model view does not contain its declared outcome columns.")
    }
    if (!all(spec$predictors %in% setdiff(fields, outcomes))) {
      stop("Declared predictors must be present user columns distinct from the outcomes.")
    }
  }
}

# Run the specified model and split under the recorded job streams and return
# a keyed record with optional artifacts.
validation_job <- function(plan, context, model, split) {
  manifest <- context$job_manifest
  if (!identical(manifest$id, plan$manifest$id) ||
      !prediction_label(model) || !model %in% names(context$job_models)) {
    stop("Job does not match the validation model manifest.")
  }
  spec <- context$job_models[[model]]
  prediction_split_position(context, split)
  context$job_rng <- manifest$rng$states[[split]][[model]]
  context$job_versions <- manifest$models[[model]]$versions
  # The entry labels isolate models whose partial canonical configurations
  # coincide. Retention and operational dispatch are separate from raw data.
  entry <- list(model_entry = model)
  result <- execute_model_split(spec, context, split, context$adapters[[model]],
                                 manifest$training_predictions, entry)
  c(list(model = model, split = split, manifest_id = manifest$id), result)
}

# Combine prediction collection identities in stable model-key order,
# independently of job arrival order.
validation_run_id <- function(manifest, predictions) {
  keys <- sort(enc2utf8(names(predictions)), method = "radix")
  ids <- vapply(predictions[keys], function(x) x$identity, character(1))
  design_fingerprint("validation-run", prediction_payload(list(1L, manifest$id, ids)))
}

# Print a short validation-run summary: expected held-out tasks, execution or
# snapshot status, and model-specific prediction coverage.
#' @rdname run_validation
#' @param x A run to print.
#' @param ... Additional arguments passed to table printing.
#' @export
print.sperrorestrun <- function(x, ...) {
  label <- if (identical(x$manifest$origin, "imported")) "Imported validation run |" else "Validation run |"
  cat(label, nrow(x$design$splits), "splits |",
      nrow(x$design$tasks), "expected held-out tasks per model\n")
  status <- x$scheduling$attempt$status
  if (!is.null(x$storage)) {
    cat("Snapshot", x$storage$checkpoint, substr(x$storage$snapshot_id, 1L, 12L),
        "| Attempt:", x$storage$attempt$status, "\n")
    print(table(x$storage$jobs$state))
  } else if (!is.null(status) && status != "complete") {
    cat("Attempt:", status, "\n")
  }
  rows <- lapply(names(x$predictions), function(model) {
    collection <- x$predictions[[model]]
    phases <- collection$records
    # Count whether the selected recorded model phase failed when listing run
    # coverage.
    failed <- function(phase) sum(vapply(phases, function(record) {
      identical(record$phases[[phase]]$status, "failed")
    }, logical(1)))
    data.frame(model = model, splits_recorded = length(phases),
      tasks_recorded = sum(collection$coverage$recorded),
      returned = sum(collection$coverage$returned),
      primary_available = sum(collection$coverage$available),
      fit_failed = failed("fit"), test_failed = failed("test_prediction"),
      unverified_configuration = length(x$manifest$models[[model]]$configuration$unverified) > 0L)
  })
  print_summary_rows(do.call(rbind, rows), ...)
  invisible(x)
}
