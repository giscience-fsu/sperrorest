# Validation execution. Assign repeatable RNG streams to model and split jobs
# independently of the worker schedule and restore caller state where
# required.

# Save existence as well as value. Setting RNG kinds can create a seed.
with_validation_rng <- function(expr, state = NULL) {
  had_seed <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  seed <- if (had_seed) get(".Random.seed", .GlobalEnv, inherits = FALSE)
  kinds <- RNGkind()
  on.exit({
    if (!identical(RNGkind(), kinds)) {
      suppressWarnings(do.call(RNGkind, as.list(kinds)))
    }
    if (had_seed) {
      assign(".Random.seed", seed, .GlobalEnv)
    } else if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  })
  if (!is.null(state)) {
    assign(".Random.seed", state, .GlobalEnv)
  }
  force(expr)
}

# Record the seed source and allocate streams to the model-and-split jobs
# according to the requested sharing policy.
validation_rng_manifest <- function(splits, models, seed, common_random_numbers) {
  source <- "run"
  if (is.null(seed)) {
    seeds <- unique(unlist(lapply(models, function(x) x$seed), use.names = FALSE))
    if (length(seeds) > 1L) {
      stop("Model seeds disagree. Supply an explicit run seed.")
    }
    if (length(seeds)) {
      seed <- seeds
      source <- "model"
    } else {
      source <- "generated"
    }
  }
  if (!is.null(seed) && (!performance_numeric(seed) || length(seed) != 1L ||
      !is.finite(seed) || seed < 0 || seed > .Machine$integer.max || seed != floor(seed))) {
    stop("Supply a finite integer master seed in [0, 2147483647].")
  }
  with_validation_rng({
    kinds <- c("L'Ecuyer-CMRG", "Inversion", "Rejection")
    if (is.null(seed)) {
      set.seed(NULL, kind = kinds[1L], normal.kind = kinds[2L], sample.kind = kinds[3L])
      seed <- sample.int(.Machine$integer.max, 1L)
    }
    set.seed(as.integer(seed), kind = kinds[1L], normal.kind = kinds[2L], sample.kind = kinds[3L])
    stream <- get(".Random.seed", .GlobalEnv, inherits = FALSE)
    # Assign states by canonical scientific keys before scheduling. Resume
    # and worker batching reuse this assignment instead of consuming streams.
    keys <- sort(enc2utf8(splits), method = "radix")
    entries <- sort(enc2utf8(names(models)), method = "radix")
    # Advance only within the assigned split stream. Jobs receive three
    # substreams so optional training predictions cannot perturb test draws.
    assignments <- lapply(keys, function(split) {
      state <- stream
      jobs <- lapply(entries, function(entry) {
        fit <- state
        test <- parallel::nextRNGSubStream(fit)
        train <- parallel::nextRNGSubStream(test)
        if (!common_random_numbers) {
          state <<- parallel::nextRNGSubStream(train)
        }
        list(fit = fit, test = test, train = train)
      })
      stream <<- parallel::nextRNGStream(stream)
      stats::setNames(jobs, entries)
    })
    list(version = 1L, master_seed = as.integer(seed), source = source,
         kinds = kinds, r_version = as.character(getRversion()),
         common_random_numbers = common_random_numbers,
         states = stats::setNames(assignments, keys),
         backend_randomness = "Only randomness mediated through the assigned R state is controlled.")
  })
}

# Recreate assignments once at transport ingestion. For an automatically
# generated seed, replay the recorded integer without generating another.
verify_validation_rng <- function(rng, splits, models) {
  if (!prediction_label(rng$source) || !rng$source %in% c("run", "model", "generated") ||
      is.null(rng$master_seed) || !is.logical(rng$common_random_numbers) ||
      length(rng$common_random_numbers) != 1L || is.na(rng$common_random_numbers)) {
    stop("Invalid validation RNG manifest.")
  }
  source <- rng$source
  has_model_seed <- any(vapply(models, function(spec) length(spec$seed) > 0L, logical(1)))
  if (source == "generated" && has_model_seed) {
    stop("Generated master seed disagrees with the model seed declarations.")
  }
  seed <- if (source != "model") rng$master_seed
  if (source == "model" && !has_model_seed) {
    stop("Model master seed requires a specification seed.")
  }
  expected <- validation_rng_manifest(splits, models, seed, rng$common_random_numbers)
  if (source == "generated") {
    expected$source <- source
  }
  if (!identical(rng, expected)) {
    stop("Assigned streams or runtime disagree with the validation RNG manifest.")
  }
  invisible(TRUE)
}
