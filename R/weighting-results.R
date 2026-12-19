# Assessment weighting. Record assessment multipliers and normalized task
# masses with compatibility information and task- and site-level
# concentration.

# Identify the tasks, descriptors and masses used to compute weights. Exclude diagnostic-only
# settings and alternatives so a solution can be reused with other solutions.
weight_input_id <- function(input) {
  provenance <- input$provenance
  # The resolved dependency view is sealed by the weight result ID.
  # The scientific definition, eligibility and realized bridge already
  # distinguish inputs here, and the legacy planned input ID stays valid.
  for (side in c("validation", "deployment")) {
    provenance[[side]] <- lapply(provenance[[side]], function(x) {
      x$dependencies <- NULL
      x
    })
  }
  design_fingerprint("weight-input", descriptor_payload(list(
    version = 1L, provenance, input$columns, input$categories,
    input$validation_tasks, input$deployment_tasks, input$validation, input$deployment,
    input$base_mass, input$target_mass, input$validation_eligible, input$deployment_eligible
  )))
}

# Verify a reusable prepared descriptor input or assemble aligned validation
# and deployment data for one solution.
weight_intake <- function(validation, deployment, descriptors, base_mass, missing) {
  if (!is.null(deployment) || !is.list(validation) ||
      is.null(validation$provenance$weight_input_id)) {
    return(prepare_shift_inputs(validation, deployment, descriptors, base_mass, missing = missing))
  }
  if (!is.null(descriptors) || !is.null(base_mass) ||
      (!is.null(missing) && !identical(missing, validation$provenance$missing))) {
    stop("Use the descriptor, base mass and eligibility settings of the supplied diagnostic.")
  }
  a <- validation$masses$validation
  a <- a[a$solution == "base", , drop = FALSE]
  b <- validation$masses$deployment
  x <- validation$values$validation
  y <- validation$values$deployment
  keys_a <- validation$tasks$validation$task_id
  keys_b <- validation$tasks$deployment$task_id
  if (!identical(a$task_id, keys_a) || !identical(x$task_id, keys_a) ||
      !identical(b$task_id, keys_b) || !identical(y$task_id, keys_b)) {
    stop("Incompatible task order in the supplied diagnostic.")
  }
  provenance <- validation$provenance
  expected <- provenance$weight_input_id
  difficulty <- provenance$difficulty
  if (!is.null(difficulty) && (!is.character(difficulty$columns) ||
      !all(difficulty$columns %in% validation$columns$column) ||
      !identical(difficulty$id, design_fingerprint("calibration-difficulty",
                                                  list(expected, difficulty$columns))))) {
    stop("The supplied diagnostic has stale descriptor difficulty metadata.")
  }
  provenance[c("version", "reference_scales", "diagnostic_id", "weight_input_id",
               "weight_solution_ids", "difficulty")] <- NULL
  input <- list(validation = x[-1L], deployment = y[-1L],
                validation_tasks = validation$tasks$validation,
                deployment_tasks = validation$tasks$deployment,
                columns = validation$columns, categories = validation$levels,
                validation_eligible = a$eligible, deployment_eligible = b$eligible,
                base_mass = a$base_mass, target_mass = b$mass, provenance = provenance,
                difficulty_columns = difficulty$columns)
  if (!identical(expected, weight_input_id(input))) {
    stop("The supplied diagnostic has stale weighting inputs.")
  }
  input
}

# Zero ineligible task mass before normalizing each domain and report whether
# both retain positive mass.
weight_probabilities <- function(input) {
  p <- replace(input$base_mass, !input$validation_eligible, 0)
  t <- replace(input$target_mass, !input$deployment_eligible, 0)
  valid <- sum(p) > 0 && sum(t) > 0
  p <- shift_probability(p)
  t <- shift_probability(t)
  list(p = p, t = t, valid = valid,
       representable = valid && !any(p == 0 & input$base_mass > 0 & input$validation_eligible) &&
         !any(t == 0 & input$target_mass > 0 & input$deployment_eligible))
}

# Hash the result body separately from any retained classifier models.
weight_result_id <- function(result) {
  fields <- unclass(result)
  attr(fields, "fitted_models") <- NULL
  fields$provenance$result_id <- NULL
  design_fingerprint("task-weights", descriptor_payload(fields))
}

# Check mathematical validity separately from the result fingerprint. Pass
# the current intake at a reuse boundary to verify both keyed domains.
verify_weight_masses <- function(a, b, input = NULL) {
  shift_keys(a$task_id, "Validation weights")
  shift_keys(b$task_id, "Deployment weights")
  base <- check_buffer_masses(a$base_mass, nrow(a), "Validation base mass")
  target <- check_buffer_masses(b$mass, nrow(b), "Deployment target mass")
  # Check that an eligibility field has one nonmissing logical value per task.
  mask_ok <- function(z, n) {
    is.logical(z) && is.null(dim(z)) && length(z) == n && !anyNA(z)
  }
  if (!mask_ok(a$eligible, nrow(a)) || !mask_ok(b$eligible, nrow(b))) {
    stop("Task-weight result has incompatible task eligibility.")
  }
  eligible_base <- replace(base, !a$eligible, 0)
  eligible_target <- replace(target, !b$eligible, 0)
  w <- a$multiplier
  mass <- a$mass
  tolerance <- 1e-12
  # Check that a mass or multiplier field has one finite nonnegative numerical
  # value per task.
  vector_ok <- function(z, n = nrow(a)) {
    is.numeric(z) && !is.object(z) && is.null(dim(z)) &&
      length(z) == n && all(is.finite(z) & z >= 0)
  }
  # Check that probabilities agree with normalized masses and retain precisely
  # the same positive-mass support.
  probability_ok <- function(q, m) {
    expected <- shift_probability(m)
    vector_ok(q, length(m)) && identical(q > 0, m > 0) && identical(expected > 0, m > 0) &&
      abs(sum(q) - 1) <= tolerance &&
      sum(abs(expected - q)) <= tolerance
  }
  # Report a weight-solution inconsistency without treating malformed masses
  # as a recoverable empty population.
  invalid <- function() stop("Task-weight result has incompatible masses or normalization.")
  if (!vector_ok(w) || !vector_ok(mass) || any(w[!a$eligible] != 0) ||
      sum(eligible_base) <= 0 || sum(eligible_target) <= 0 ||
      sum(mass) <= 0 || !is.finite(sum(mass)) ||
      any(mass == 0 & eligible_base > 0 & w > 0) ||
      !identical(eligible_base * w, mass) ||
      !probability_ok(a$probability, mass) ||
      !probability_ok(b$probability, eligible_target)) {
    invalid()
  }
  p <- shift_probability(eligible_base)
  t <- shift_probability(eligible_target)
  scaled <- p * w
  # A product can round to a different positive subnormal number. Check
  # the normalized distribution as well as mean-one multiplier scaling.
  if (any(eligible_base > 0 & p == 0) || any(eligible_target > 0 & t == 0) ||
      abs(sum(mass) / sum(eligible_base) - 1) > tolerance ||
      sum(abs(scaled - a$probability)) > tolerance) {
    invalid()
  }
  if (!is.null(input)) {
    vi <- match(input$validation_tasks$task_id, a$task_id)
    di <- match(input$deployment_tasks$task_id, b$task_id)
    if (length(vi) != nrow(a) || length(di) != nrow(b) || anyNA(vi) || anyNA(di)) {
      stop("Task-weight result must cover exactly the task IDs in both input domains.")
    }
    if (!identical(base[vi], input$base_mass) || !identical(target[di], input$target_mass) ||
        !identical(a$eligible[vi], input$validation_eligible) ||
        !identical(b$eligible[di], input$deployment_eligible)) {
      stop("Task-weight result has incompatible masses or eligibility for the current inputs.")
    }
  }
  list(validation_eligible = a$eligible, deployment_eligible = b$eligible,
       base_mass = base, target_mass = target,
       validation_tasks = a["task_id"], deployment_tasks = b["task_id"])
}

# This constructor is shared across methods. A failure keeps its diagnostics
# but has no usable multipliers, probabilities or final estimation masses.
new_task_weights <- function(input, method, settings, fit, multiplier = NULL,
                             features = NULL, residuals = NULL, feature_id = NULL,
                             details = NULL, provenance = NULL) {
  valid <- input$validation_eligible
  target <- input$deployment_eligible
  p <- replace(input$base_mass, !valid, 0)
  t <- replace(input$target_mass, !target, 0)
  tasks <- data.frame(task_id = input$validation_tasks$task_id,
                     base_mass = input$base_mass, eligible = valid)
  deployment <- data.frame(task_id = input$deployment_tasks$task_id,
    mass = input$target_mass, probability = shift_probability(t), eligible = target)
  tasks$multiplier <- tasks$mass <- tasks$probability <- rep(NA_real_, length(p))
  if (identical(fit$status, "success")) {
    problem <- tryCatch({
      tasks$multiplier <- multiplier
      tasks$mass <- p * multiplier
      tasks$probability <- shift_probability(tasks$mass)
      verify_weight_masses(tasks, deployment)
      NULL
    }, error = conditionMessage)
    if (!is.null(problem)) {
      fit$status <- "numerical_failure"
      fit$message <- paste("The estimation masses or relative multipliers are invalid.", problem)
      tasks$multiplier <- tasks$mass <- tasks$probability <- rep(NA_real_, length(p))
    }
  }
  success <- identical(fit$status, "success")
  tasks <- tasks[c("task_id", "base_mass", "multiplier", "mass", "probability", "eligible")]
  raw_mass <- data.frame(mass = tasks$base_mass, eligible = valid)
  mass_summary <- rbind(shift_mass_summary(raw_mass, "validation"),
                        shift_mass_summary(deployment, "deployment"))
  summary <- NULL
  obs_id <- input$validation_tasks$obs_id
  if (!is.null(obs_id)) {
    obs_id <- as.character(obs_id)
  }
  if (success) {
    summary <- rbind(
      cbind(solution = "base", rbind(shift_weight_summary(rep(1, length(p)), valid, "multiplier", obs_id),
                                     shift_weight_summary(p, valid, "final_mass", obs_id))),
      cbind(solution = method, rbind(shift_weight_summary(multiplier, valid, "multiplier", obs_id),
                                     shift_weight_summary(tasks$mass, valid, "final_mass", obs_id))))
  }
  if (is.null(provenance)) {
    provenance <- list(version = 1L, input_id = weight_input_id(input), source = input$provenance,
                       columns = input$columns, levels = input$categories, feature_id = feature_id)
  }
  result <- list(method = method, status = fit$status, weights = tasks, deployment = deployment,
    mass_summary = mass_summary, normalization = list(base = sum(p), target = sum(t),
      estimation = if (success) sum(tasks$mass) else NA_real_), settings = settings, fit = fit,
    features = features, residuals = residuals, weight_summary = summary,
    provenance = provenance)
  if (!is.null(details)) {
    result$details <- details
  }
  if (!is.null(obs_id)) {
    result$observation_ids <- stats::setNames(obs_id, tasks$task_id)
  }
  result$provenance$result_id <- weight_result_id(result)
  structure(result, class = "sperrorestweights")
}

# Verify the stored task IDs, masses, normalization and identity before
# accepting a supplied weight result.
verify_weight_solution <- function(result, input_id = NULL, input = NULL) {
  if (!inherits(result, "sperrorestweights") || !is.list(result)) {
    stop("Supply a sperrorestweights result.")
  }
  if (!identical(result$status, "success")) {
    stop("Only successful task-weight results can supply alignment weights (status: ",
         result$status, ").")
  }
  if (!is.null(input_id) && !identical(result$provenance$input_id, input_id)) {
    stop("Task-weight result is incompatible with the current weighting inputs.")
  }
  if (!identical(result$provenance$result_id, weight_result_id(result))) {
    stop("Task-weight result fingerprint is stale.")
  }
  if (!identical(result$fit$status, result$status)) {
    stop("Task-weight result has an inconsistent fit status.")
  }
  a <- result$weights
  b <- result$deployment
  verified <- verify_weight_masses(a, b, input)
  ids <- result$observation_ids
  if (!is.null(ids)) {
    if (!is.character(ids) || length(ids) != nrow(a) ||
        !setequal(names(ids), a$task_id)) {
      stop("Task-weight observation identities do not match the expected held-out task keys.")
    }
    ids <- ids[a$task_id]
  }
  if (!is.null(input)) {
    expected <- input$validation_tasks$obs_id
    if (!is.null(expected)) {
      expected <- as.character(expected[match(a$task_id, input$validation_tasks$task_id)])
    }
    if (!is.null(ids) && !identical(unname(ids), expected)) {
      stop("Task-weight result has incompatible observation identities.")
    }
    ids <- expected
  }
  verified$validation_tasks$obs_id <- unname(ids)
  totals <- list(base = sum(a$base_mass[a$eligible]), target = sum(b$mass[b$eligible]),
                 estimation = sum(a$mass))
  recorded <- result$normalization
  if (!is.list(recorded) || !identical(names(recorded), names(totals)) ||
      !all(vapply(seq_along(totals), function(i) {
        x <- recorded[[i]]
        is.numeric(x) && length(x) == 1L && is.finite(x) &&
          x > 0 && abs(x / totals[[i]] - 1) <= 1e-12
      }, logical(1)))) {
    stop("Task-weight result has incompatible recorded normalization totals.")
  }
  invisible(verified)
}

# Retrieve verified multipliers keyed by task ID for reordering at the point
# of use.
weight_solution_multiplier <- function(result, input_id, input) {
  verify_weight_solution(result, input_id, input)
  stats::setNames(result$weights$multiplier, result$weights$task_id)[input$validation_tasks$task_id]
}
