# Compatibility functions. Distinguish established callback-style sperrorest
# calls from modern validation designs and model specifications.

# Route design-and-specification calls to modern validation and keep the
# original callback interface available.
#' @rdname sperrorest
#' @export
sperrorest <- function(formula,
                       data,
                       coords = c("x", "y"),
                       model_fun,
                       model_args = list(),
                       pred_fun = NULL,
                       pred_args = list(),
                       smp_fun = partition_cv,
                       smp_args = list(),
                       train_fun = NULL,
                       train_param = NULL,
                       test_fun = NULL,
                       test_param = NULL,
                       err_fun = err_default,
                       imp_variables = NULL,
                       imp_permutations = 1000,
                       imp_sample_from = c("test", "train", "all"),
                       importance = !is.null(imp_variables),
                       distance = FALSE,
                       do_gc = 1,
                       progress = "all",
                       benchmark = FALSE,
                       mode_rep = c("future", "sequential", "loop"),
                       mode_fold = c("sequential", "future", "loop"),
                       verbose = 0,
                       ...,
                       design = NULL,
                       models = NULL,
                       response = NULL,
                       seed = NULL,
                       training_predictions = FALSE,
                       common_random_numbers = FALSE,
                       execution = NULL) {
  # The entry call already emitted any requested partial-match warnings.
  call <- suppressWarnings(match.call(expand.dots = FALSE))
  if (length(call[["..."]])) {
    stop("Unused arguments. Use exact names for modern arguments such as 'design' and 'models'.",
         call. = FALSE)
  }
  supplied <- names(as.list(call)[-1L])
  modern <- c("design", "models", "response", "seed", "training_predictions",
              "common_random_numbers", "execution")
  if (any(supplied %in% modern)) {
    if (any(!supplied %in% modern)) {
      stop("Do not mix legacy and modern execution arguments. Use run_validation() or sperrorest_legacy().",
           call. = FALSE)
    }
    if (!all(c("design", "models") %in% supplied) || is.null(design) || is.null(models)) {
      stop("Modern execution requires named, non-NULL 'design' and 'models' arguments.", call. = FALSE)
    }
    return(run_validation(design, models, response, seed, training_predictions,
                          common_random_numbers, execution))
  }

  legacy_transition_notice()
  # Replay matched arguments in the caller's environment. Omitted legacy
  # arguments keep their original promises, defaults and missing() behavior.
  call[[1L]] <- quote(sperrorest::sperrorest_legacy)
  eval(call, parent.frame())
}

# Create a session-local function that emits the legacy transition message at
# most once, honoring the option that disables it.
legacy_transition_notice <- local({
  shown <- FALSE
  function() {
    if (!shown && isTRUE(getOption("sperrorest.legacy_message", TRUE))) {
      shown <<- TRUE
      with_validation_rng(message(
        "sperrorest() is using the legacy interface. For new analyses use run_validation(); ",
        "to retain this interface explicitly use sperrorest_legacy(). ",
        "Set options(sperrorest.legacy_message = FALSE) to silence this message."
      ))
    }
  }
})
