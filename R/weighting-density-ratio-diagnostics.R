# Assessment weighting. Summarize domain probabilities and classifier
# performance, with diagnostics that retain the distinction between
# probability and density-ratio quality.

# Bayes' rule removes the fitting prior odds from the deployment posterior
# odds. See Bickel et al. (2009, section 3.2 and equation 17), JMLR 10(75), 2137–2155.
ratio_log_odds <- function(probability, validation_prior, deployment_prior) {
  log(probability) - log1p(-probability) + log(validation_prior) - log(deployment_prior)
}

# Convert prior-corrected ratios back to probabilities for reliability
# diagnostics and compare only the corresponding domain masses.
ratio_probability_diagnostics <- function(log_ratio, task, priors, estimation) {
  probability <- stats::plogis(log_ratio + log(priors[["deployment"]]) - log(priors[["validation"]]))
  domain <- task$domain
  mass <- task$reference_probability
  positive <- mass > 0
  evaluated <- is.finite(probability) & positive
  oriented <- brier <- log_loss <- NA_real_
  reliability <- NULL
  p <- mass * unname(priors[domain + 1L])
  if (all(evaluated[positive])) {
    valid <- positive & domain == 0L
    target <- positive & domain == 1L
    # Rank the log ratio so finite extreme odds do not tie due to logistic rounding.
    ranks <- rank(log_ratio[positive], ties.method = "min")
    oriented <- shift_ecdf(ranks[domain[positive] == 1L], mass[target],
                           ranks[domain[positive] == 0L], mass[valid], 1)[["auc"]]
    e <- probability[positive]
    brier <- sum(p[positive] * (e - domain[positive])^2)
    logit <- log_ratio[positive] + log(priors[["deployment"]]) - log(priors[["validation"]])
    err <- ifelse(domain[positive] == 1L, -logit, logit)
    log_loss <- sum(p[positive] * (pmax(err, 0) + log1p(exp(-abs(err)))))
    cut <- seq(0, 1, by = .1)
    bin <- calibration_bins(e, cut[2:10])
    reliability <- do.call(rbind, lapply(sort(unique(bin)), function(k) {
      rows <- bin == k
      prior_mass <- p[positive][rows]
      probability_mass <- sum(prior_mass)
      data.frame(lower = cut[k], upper = cut[k + 1L], n = sum(rows), mass = probability_mass,
        mean_probability = sum(shift_probability(prior_mass) * e[rows]),
        deployment_fraction = sum(prior_mass[domain[positive][rows] == 1L]) / probability_mass)
    }))
  }
  list(probability = probability, reliability = reliability,
       statistics = data.frame(estimation = estimation,
         auc_deployment_above_validation = oriented,
         discrimination = max(oriented, 1 - oriented), brier = brier, log_loss = log_loss,
         validation_scored_fraction = sum(mass[evaluated & domain == 0L]),
         deployment_scored_fraction = sum(mass[evaluated & domain == 1L])))
}

# Inspect marginal task support against validation ranges and levels before
# interpreting apparent balance.
ratio_overlap <- function(input, columns, p, t, prediction, task) {
  x <- input$validation
  y <- input$deployment
  outside <- lapply(seq_len(nrow(columns)), function(j) {
    field <- columns$column[j]
    if (columns$type[j] == "continuous") {
      bounds <- range(x[[field]][p > 0])
      t > 0 & (y[[field]] < bounds[1L] | y[[field]] > bounds[2L])
    } else {
      t > 0 & !as.character(y[[field]]) %in% as.character(x[[field]][p > 0])
    }
  })
  any_outside <- Reduce(`|`, outside)
  known <- !is.na(prediction)
  v <- task$domain == 0L
  list(target_support = data.frame(column = columns$column, type = columns$type,
       outside_validation_probability = vapply(outside, function(z) sum(t[z]), numeric(1)),
       outside_validation_mass = vapply(outside, function(z) sum(input$target_mass[z]), numeric(1))),
       target_outside_any_probability = sum(t[any_outside]),
       target_outside_any_mass = sum(input$target_mass[any_outside]),
       target_outside_task_ids = input$deployment_tasks$task_id[any_outside],
       probability_tail_cutoff = .01,
       validation_high_deployment_probability = sum(task$reference_probability[
         known & v & prediction >= .99]),
       deployment_high_deployment_probability = sum(task$reference_probability[
         known & !v & prediction >= .99]),
       validation_low_deployment_probability = sum(task$reference_probability[
         known & v & prediction <= .01]),
       deployment_low_deployment_probability = sum(task$reference_probability[
         known & !v & prediction <= .01]))
}

# Align raw density-ratio estimates to validation rows and apply any
# explicitly requested ratio bounds before normalizing mass.
ratio_alignment <- function(raw, fitted, prior_a, prior_b, task, p, bounds) {
  v <- task$domain == 0L
  active <- p > 0
  used <- raw[v]
  if (!is.null(bounds)) {
    used[active] <- pmax(bounds[1L], pmin(bounds[2L], used[active]))
  }
  changed <- !is.na(used) & used != raw[v]
  log_ratio <- ratio_log_odds(used, prior_a[v], prior_b[v])
  winning <- log_ratio[active]
  status <- "success"
  message <- "All positive-mass tasks have usable density-ratio predictions."
  multiplier <- NULL
  failed <- !fitted$status %in% c("ok", "flagged")
  if (any(failed)) {
    status <- fitted$status[which(failed)[1L]]
    message <- "A required classifier fit or prediction failed. Inspect the fold records."
  } else if (anyNA(winning)) {
    status <- "prediction_unavailable"
    message <- "A positive-base-mass validation task has no usable probability."
  } else if (any(winning == Inf)) {
    status <- "infinite_ratio"
    message <- "A positive-base-mass validation task has deployment probability one."
  } else if (all(winning == -Inf)) {
    status <- "zero_ratio_mass"
    message <- "All positive-base-mass validation tasks have estimated ratio zero."
  } else {
    # Compute normalized multipliers directly from log ratios. An infinite
    # raw numeric ratio can still have a finite log ratio and valid weight.
    shifted <- winning - max(winning)
    w <- exp(shifted - calibration_logsum(log(p[active]) + shifted))
    if (any(!is.finite(w)) || any(w == 0 & is.finite(winning))) {
      status <- "numerical_failure"
      message <- "Normalized multipliers for finite positive density ratios cannot be represented."
    } else {
      multiplier <- numeric(length(p))
      multiplier[active] <- w
    }
  }
  list(multiplier = multiplier, fit = list(status = status, message = message),
       used = used, log_ratio = log_ratio, changed = changed)
}

# Distinguish finite, zero, divergent and missing ratio values in diagnostics
# without silently clipping them.
ratio_numeric_status <- function(log_ratio, ratio) {
  status <- rep("finite", length(log_ratio))
  status[!is.na(log_ratio) & is.infinite(log_ratio) & log_ratio < 0] <- "zero"
  status[!is.na(log_ratio) & is.infinite(log_ratio) & log_ratio > 0] <- "infinite"
  status[is.finite(log_ratio) & ratio == 0] <- "underflow"
  status[is.finite(log_ratio) & is.infinite(ratio)] <- "overflow"
  status[is.na(log_ratio)] <- "unavailable"
  status
}
