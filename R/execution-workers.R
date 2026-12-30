# Validation execution. Transport executable plans to workers, reuse verified
# worker-local state and return batches of scientific jobs to the parent.

.validation_worker_cache <- new.env(parent = emptyenv())

# Describe the active package path and version so workers can load the same
# implementation.
validation_worker_source <- function() {
  ns <- asNamespace("sperrorest")
  path <- normalizePath(getNamespaceInfo(ns, "path"), winslash = "/")
  list(path = path, version = as.character(getNamespaceVersion("sperrorest")),
       source = file.exists(file.path(path, "R", "run_validation.R")))
}

# Use future's static discovery for declared callbacks. Their lexical
# environments travel with the plan. Only statically found global bindings
# need explicit transport into a separate process.
validation_worker_globals <- function(models) {
  globals <- list()
  packages <- character()
  # Discover globals required by declared model callbacks for transport to
  # fresh worker processes.
  scan <- function(x) {
    if (is.function(x)) {
      scope <- new.env(parent = baseenv())
      scope$.sperrorest_callback <- x
      found <- future::getGlobalsAndPackages(quote(.sperrorest_callback()), envir = scope)
      packages <<- union(packages, found$packages)
      for (name in setdiff(names(found$globals), c(".sperrorest_callback", ".Random.seed"))) {
        if (exists(name, .GlobalEnv, inherits = FALSE) &&
            identical(found$globals[[name]], get(name, .GlobalEnv, inherits = FALSE))) {
          globals[name] <<- found$globals[name]
        }
      }
    } else if (is.list(x) && !is.object(x)) {
      lapply(x, scan)
    }
    invisible(NULL)
  }
  for (model in models) {
    scan(unclass(model)[c("model_fun", "pred_fun", "prepare", "preprocess", "fit_weights",
                         "fit_evidence", "model_args", "pred_args", "learner_factory", "factory_args")])
  }
  list(values = globals, packages = setdiff(packages, "sperrorest"))
}

# Serialize plan data and explicitly replace the supported data.table internal
# pointer with a portable reference marker.
validation_transport <- function(object, connection = NULL) {
  table_reference <- NULL
  serialize(object, connection, refhook = function(x) {
    if (typeof(x) == "externalptr" && isNamespaceLoaded("data.table")) {
      if (is.null(table_reference)) {
        make_table <- getExportedValue("data.table", "data.table")
        table_reference <<- attr(make_table(reference = 0L), ".internal.selfref", exact = TRUE)
      }
      # mlr3 prototypes contain data.tables. Replace only the recognized
      # bookkeeping reference, including its protected process-local pointer.
      if (identical(x, table_reference)) {
        return("data.table-self-reference")
      }
    }
    if (typeof(x) %in% c("externalptr", "weakref")) {
      stop("A live external reference cannot be transported for validation.")
    }
    NULL
  })
}

# Rehydrate a transported plan and reject unknown serialized pointer markers.
validation_untransport <- function(bytes) {
  unserialize(bytes, refhook = function(key) {
    if (!identical(key, "data.table-self-reference")) {
      stop("Unknown reference in the validation transport payload.")
    }
    # data.table can recreate this internal reference from its ordinary data.
    NULL
  })
}

# Package the checked plan, callback globals and identity needed to construct
# a reusable worker-local state.
validation_worker_payload <- function(plan, monitor = NULL) {
  globals <- validation_worker_globals(plan$models)
  bytes <- tryCatch(validation_transport(list(plan = plan, globals = globals$values)),
    error = function(e) {
      # Inspect individual specifications only after a failed shared check.
      # Keep the original error for references in the design or other inputs.
      for (key in names(plan$models)) {
        model <- plan$models[key]
        problem <- tryCatch({
          validation_transport(list(model, validation_worker_globals(model)$values))
          NULL
        }, error = identity)
        if (inherits(problem, "error")) {
          hint <- if (inherits(model[[1L]], "sperrorest_mlr3_spec") &&
              is.null(model[[1L]]$learner_factory)) {
            " For a nonportable mlr3 learner, use learner_factory to construct it in each fit."
          }
          stop("Cannot transport model '", key, "' or its globals: ", conditionMessage(problem), hint)
        }
      }
      stop(e)
    })
  list(bytes = bytes,
       packages = globals$packages, token = tempfile("sperrorest-worker-context-"),
       manifest_id = plan$manifest$id, source = validation_worker_source(), monitor = monitor)
}

# This bootstrap closure is passed with a base environment so even a
# source-loaded plan cannot load the wrong namespace during transport.
validation_worker_entry <- function(batch, payload) {
  tryCatch({
    started <- proc.time()[["elapsed"]]
    path <- payload$source$path
    # Find the active package namespace path so worker setup can detect
    # loading from a different installed or source package.
    loaded_path <- function() {
      if (isNamespaceLoaded("sperrorest")) {
        normalizePath(getNamespaceInfo(asNamespace("sperrorest"), "path"), winslash = "/")
      }
    }
    if (is.null(loaded_path())) {
      if (payload$source$source) {
        pkgload::load_all(path, quiet = TRUE, helpers = FALSE)
      } else {
        loadNamespace("sperrorest", lib.loc = dirname(path))
      }
    }
    if (!identical(loaded_path(), path) ||
        !identical(as.character(getNamespaceVersion("sperrorest")), payload$source$version)) {
      stop("Worker sperrorest namespace path or version differs from the parent.")
    }
    bootstrap <- proc.time()[["elapsed"]] - started
    result <- get("validation_worker_batch", asNamespace("sperrorest"))(batch, payload)
    result$worker$bootstrap_s <- bootstrap
    result
  }, error = function(e) list(error = list(message = conditionMessage(e), classes = class(e))))
}

# Reuse worker-local state only when the transport token and scientific plan
# identities agree.
validation_worker_context <- function(payload) {
  cache <- .validation_worker_cache
  hit <- identical(cache$token, payload$token) &&
    identical(cache$manifest_id, payload$manifest_id) && identical(cache$bytes, payload$bytes)
  elapsed <- 0
  if (!hit) {
    started <- proc.time()[["elapsed"]]
    bundle <- validation_untransport(payload$bytes)
    if (!identical(bundle$plan$manifest$id, payload$manifest_id)) {
      stop("Worker payload disagrees with the dispatched manifest.")
    }
    context <- validation_local_context(bundle$plan)
    monitor <- payload$monitor
    cache$environment <- if (!is.null(monitor)) {
      validation_environment(monitor$packages, monitor$spatial, monitor$declarations, "worker")
    }
    if (!is.null(monitor$resume_environment) &&
        !identical(validation_resume_environment(cache$environment$content), monitor$resume_environment)) {
      error <- simpleError("Worker runtime or package build differs from verified resumption evidence.")
      class(error) <- c("sperrorest_resume_incompatible", class(error))
      stop(error)
    }
    cache$context <- context
    cache$plan <- bundle$plan
    cache$globals <- bundle$globals
    cache$token <- payload$token
    cache$manifest_id <- payload$manifest_id
    cache$bytes <- payload$bytes
    elapsed <- proc.time()[["elapsed"]] - started
  }
  list(plan = cache$plan, context = cache$context, globals = cache$globals,
       reused = hit, initialization_s = elapsed, environment = cache$environment)
}

# Obtain the verified worker state, execute the requested batch, and return
# separate job outcomes and process information.
validation_worker_batch <- function(batch, payload) {
  worker <- validation_worker_context(payload)
  context_at <- if (!is.null(payload$monitor)) Sys.time()
  process <- worker$environment$process$id
  registration <- if (!is.null(process) && !process %in% payload$known_processes) worker$environment
  globals <- worker$globals
  if (length(globals)) {
    present <- names(globals)[vapply(names(globals), exists, logical(1), envir = .GlobalEnv,
                                    inherits = FALSE)]
    prior <- mget(present, envir = .GlobalEnv, inherits = FALSE)
    on.exit({
      names_to_remove <- intersect(setdiff(names(globals), present), ls(.GlobalEnv, all.names = TRUE))
      rm(list = names_to_remove, envir = .GlobalEnv)
      list2env(prior, envir = .GlobalEnv)
    })
    list2env(globals, envir = .GlobalEnv)
  }
  started <- proc.time()[["elapsed"]]
  results <- lapply(seq_len(nrow(batch)), function(i) {
    outcome <- validation_job_result(worker$plan, worker$context, batch$model[i], batch$split[i],
                                     isTRUE(payload$monitor$detailed))
    if (length(outcome$job$artifacts)) {
      # Keep optional artifacts outside the scientific result on the wire.
      # An artifact with process-local state cannot invalidate a prediction.
      artifacts <- tryCatch(validation_transport(outcome$job$artifacts), error = identity)
      outcome$job$artifacts <- list()
      if (inherits(artifacts, "error")) {
        outcome$artifact_error <- prediction_phase("failed", error = artifacts)$error
      } else {
        outcome$artifacts <- artifacts
      }
    }
    outcome
  })
  list(results = stats::setNames(results, batch$key),
       registration = registration,
       worker = list(pid = Sys.getpid(), cache_reused = worker$reused, process_id = process,
                     context_at = context_at,
                     initialization_s = worker$initialization_s,
                     execution_s = proc.time()[["elapsed"]] - started))
}
