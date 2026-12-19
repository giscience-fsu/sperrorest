# Assessment weighting. Solve calibration constraints with explicit mass
# limits, convergence checks and diagnostics for infeasible targets.

# Solve on normalized validation and deployment probabilities. Their row
# positions refer to different task populations. Indicator expectations are
# probability masses and moment expectations use the fitted affine scale.

# Return convergence, discrepancy and feasibility diagnostics in the same form
# for successful and failed solutions.
calibration_fit_status <- function(status, message, iterations = 0L,
                                   max_residual = NA_real_, unsupported_target = NA_real_) {
  list(status = status, message = message, iterations = iterations,
       max_residual = max_residual, unsupported_target = unsupported_target)
}

# Remove only support known to have zero probability in every feasible
# solution. Repeat because one reduction can place another margin on a face.
calibration_support <- function(features, p, t) {
  support <- which(p > 0)
  first <- TRUE
  repeat {
    if (!length(support)) {
      return(list(fit = calibration_fit_status("infeasible_constraints",
        "Exact zero-mass and boundary constraints leave no validation support.")))
    }
    keep <- rep(TRUE, length(support))
    unsupported <- rep(FALSE, length(t))
    outside <- character()
    unavailable <- list()
    for (field in names(features)) {
      f <- features[[field]]
      values <- f$x[support]
      if (f$kind == "moment") {
        bounds <- range(values)
        if (f$goal < bounds[1L] || f$goal > bounds[2L]) {
          outside <- c(outside, field)
        } else if (f$goal %in% bounds) {
          keep <- keep & values == f$goal
        }
      } else {
        absent <- which(f$goal > 0 & !seq_along(f$goal) %in% values)
        if (length(absent)) {
          unavailable[[field]] <- cbind(f$metadata[absent, , drop = FALSE],
                                       target_probability = f$goal[absent])
          unsupported <- unsupported | f$y %in% absent
        }
        keep <- keep & f$goal[values] > 0
      }
    }
    if (length(unavailable) || length(outside)) {
      status <- if (!first) "infeasible_constraints" else if (length(unavailable)) {
        "unsupported_target"
      } else {
        "infeasible_moment"
      }
      fit <- calibration_fit_status(status,
        "Positive target cells or target moments are unsupported by the feasible validation base.",
        unsupported_target = if (length(unavailable)) sum(t[unsupported]) else NA_real_)
      fit$unsupported_features <- do.call(rbind, unavailable)
      fit$outside_moments <- outside
      return(list(fit = fit))
    }
    if (all(keep)) {
      return(list(support = support))
    }
    support <- support[keep]
    first <- FALSE
  }
}

# Evaluate the logarithm of a sum of exponentials after subtracting the
# largest term to avoid overflow.
calibration_logsum <- function(x) {
  largest <- max(x)
  largest + log(sum(exp(x - largest)))
}

# Normalize nonzero masses represented on the log scale during the entropy
# solver.
calibration_logprob <- function(x) x - calibration_logsum(x)

# Identical indicator columns impose identical equations once forced zeros
# have been removed. Detect contradictory target shares without forming a
# dense constraint matrix or attempting a general feasibility certification.
calibration_conflicting_cells <- function(features, steps, tolerance) {
  seen <- new.env(parent = emptyenv())
  for (field in names(steps)) {
    step <- steps[[field]]
    if (step$kind == "moment") {
      next
    }
    f <- features[[field]]
    cells <- which(f$goal > 0)
    for (i in seq_along(cells)) {
      key <- design_fingerprint("calibration-cell", unname(step$groups[[i]]))
      cell <- cells[i]
      current <- cbind(f$metadata[cell, , drop = FALSE], target_probability = f$goal[cell])
      previous <- seen[[key]]
      if (!is.null(previous) && abs(current$target_probability - previous$target_probability) >
          2 * tolerance) {
        return(rbind(previous, current))
      }
      seen[[key]] <- current
    }
  }
  NULL
}

# Each update is a relative-entropy projection (Csiszár, 1975,
# doi:10.1214/aop/1176996454). The indicator case gives the IPF cell ratio
# (Fienberg, 1970, doi:10.1214/aoms/1177696968).
calibration_update <- function(step, log_q) {
  if (step$kind != "moment") {
    for (i in seq_along(step$groups)) {
      rows <- step$groups[[i]]
      log_q[rows] <- log_q[rows] + step$log_target[i] - calibration_logsum(log_q[rows])
    }
    return(calibration_logprob(log_q))
  }

  # An exact one-coordinate minimization of the entropy dual. This root
  # is bracketed because support reduction has removed boundary moments.
  z <- step$direction
  # Evaluate the mean of the constraint coordinate under an exponentially
  # tilted mass distribution for the scalar root search.
  score <- function(a) sum(z * exp(calibration_logprob(log_q + a * z)))
  at_zero <- score(0)
  if (at_zero == 0) {
    return(log_q)
  }
  endpoint <- if (at_zero > 0) -1 else 1
  value <- score(endpoint)
  while (sign(value) == sign(at_zero) && abs(endpoint) < 2^50) {
    endpoint <- 2 * endpoint
    value <- score(endpoint)
  }
  if (sign(value) == sign(at_zero)) {
    return(NULL)
  }
  root <- stats::uniroot(score, sort(c(0, endpoint)), tol = 1e-12)$root
  calibration_logprob(log_q + root * z)
}

# Check support before iterating the entropy projection and return residuals
# even when the requested constraints are infeasible.
solve_calibration <- function(features, p, t, tolerance, max_iterations) {
  if (!length(features)) {
    return(list(probability = p, forced_zero = integer(),
      fit = calibration_fit_status("success", "No balance constraints were selected.",
                                   max_residual = 0)))
  }
  reduced <- calibration_support(features, p, t)
  if (is.null(reduced$support)) {
    return(reduced)
  }
  support <- reduced$support
  steps <- lapply(features, function(f) {
    values <- f$x[support]
    if (f$kind == "moment") {
      direction <- values - f$goal
      largest <- max(abs(direction))
      if (largest == 0) {
        return(NULL)
      }
      return(list(kind = "moment", direction = direction / largest))
    }
    cells <- which(f$goal > 0)
    list(kind = f$kind, groups = split(seq_along(values), match(values, cells)),
         log_target = log(f$goal[cells]))
  })
  steps <- Filter(Negate(is.null), steps)
  conflict <- calibration_conflicting_cells(features, steps, tolerance)
  if (!is.null(conflict)) {
    fit <- calibration_fit_status("infeasible_constraints",
      "Identical indicator cells on validation support require conflicting target masses.")
    fit$conflicting_cells <- conflict
    return(list(fit = fit, forced_zero = setdiff(which(p > 0), support)))
  }
  log_q <- calibration_logprob(log(p[support]))
  q <- numeric(length(p))
  error <- Inf
  iteration <- 0L
  numerical_failure <- FALSE
  repeat {
    q[support] <- exp(log_q)
    q <- q / sum(q)
    error <- max(vapply(features, function(f) {
      max(abs(calibration_expectation(f, q) - f$goal))
    }, numeric(1)))
    if (error <= tolerance || iteration >= max_iterations) {
      break
    }
    for (step in steps) {
      updated <- calibration_update(step, log_q)
      if (is.null(updated)) {
        numerical_failure <- TRUE
        break
      }
      log_q <- updated
    }
    iteration <- iteration + 1L
    if (numerical_failure) {
      break
    }
  }
  fit <- if (numerical_failure) {
    calibration_fit_status("numerical_failure", "A continuous tilt could not be bracketed.",
                           iteration, error)
  } else if (error > tolerance) {
    calibration_fit_status("nonconverged",
      "Calibration residuals exceed tolerance at the iteration limit. Joint feasibility is undetermined.",
      iteration, error)
  } else if (any(q[support] == 0)) {
    calibration_fit_status("numerical_failure",
      "Calibrated probabilities underflowed on retained validation support.", iteration, error)
  } else {
    calibration_fit_status("success", "All calibration residuals are within tolerance.",
                           iteration, error, unsupported_target = 0)
  }
  list(probability = q, forced_zero = setdiff(which(p > 0), support), fit = fit)
}
