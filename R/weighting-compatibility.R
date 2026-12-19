# Assessment weighting. Determine whether a descriptor-based weighting
# solution describes the task conditions represented by retained predictions.

# Reconcile the task context used for assessment weighting with evidence
# from realized fits and prediction inputs. Supplied and effective training
# occurrences provide different levels of evidence.

# Return a compatibility status and its explanation in the format expected for
# each checked split.
task_context_decision <- function(status, reason) list(status = status, reason = reason)

# Read the available effective training membership from a retained record,
# representing missing learner information explicitly.
realized_reference_evidence <- function(record) {
  if (is.null(record) || is.null(record$membership$train$fit)) {
    return(list(status = "unresolved", reason = "No supplied reference membership was recorded."))
  }
  train <- record$membership$train
  declarations <- record$realized$transformation$declarations
  if (identical(declarations$backend_reference, "changed")) {
    return(list(status = "incompatible", reason = "The backend changed the external reference context."))
  }
  weights <- record$realized$fit$settings$weights
  if (!is.null(train$effective)) {
    status <- "confirmed"
    reason <- "Effective reference occurrences were explicitly confirmed."
    slots <- prediction_effective_membership(train)
  } else if (!is.null(weights$count) && weights$positive < weights$count) {
    return(list(status = "unresolved", reason = "Zero fitting weights have unresolved reference relevance."))
  } else {
    status <- "assumed"
    reason <- "Effective membership is unknown; supplied occurrences are the proposed reference."
    slots <- train$fit
  }
  if (performance_is_planned(slots, record$split$n_train)) {
    slots <- "planned"
  }
  list(status = status, reason = reason, slots = slots)
}

# Evaluate recorded transformation declarations and actual column changes for
# the variables a descriptor uses.
task_column_compatibility <- function(record, fields, stages) {
  evidence <- record$realized$transformation$declarations
  changed <- record$realized$changed_columns
  if (is.null(evidence)) {
    input <- record$membership$test$input
    if (identical(input, "transformed")) {
      return(task_context_decision("incompatible", "Transformed prediction inputs lack role-specific evidence."))
    }
    if (!identical(input, "unchanged")) {
      return(task_context_decision("assumed", "Attribute transformation evidence is unavailable."))
    }
  }
  if ("prediction_preprocess" %in% stages && is.null(record$membership$test$supplied)) {
    return(task_context_decision("assumed", "Prediction inputs for this split were not supplied."))
  }
  for (stage in stages) {
    columns <- changed[[stage]]
    relevant <- intersect(fields, columns)
    if (length(relevant)) {
      return(task_context_decision("incompatible",
        paste0("Transformed descriptor predictors: ", paste(relevant, collapse = ", "), ".")))
    }
    effect <- evidence[[stage]]
    if (identical(effect, "changed") && !length(columns)) {
      return(task_context_decision("incompatible", "A declared external transformation lacks column-level detail."))
    }
    if (is.null(changed) && isTRUE(effect %in% c("unknown", "algorithm_only"))) {
      return(task_context_decision("unresolved", "External predictor transformation cannot be reconstructed."))
    }
  }
  task_context_decision("confirmed", "Descriptor predictors agree with the registry on supplied rows.")
}

# Represent model-specific training slots using the requested identity schema
# so archived comparison keys remain comparable.
realized_signature <- function(record, ref, version = 1L) {
  slots <- ref$slots
  if (identical(version, 2L)) {
    slots <- prediction_membership_payload(compact_prediction_slots(slots, record$split$n_train, canonical = TRUE))
  } else if (is_exclusion_membership(slots)) {
    slots <- prediction_membership_positions(slots, record$split$n_train)
  }
  design_fingerprint("realized-reference-slots",
    descriptor_payload(list(version, record$split$split_id, record$split$fingerprint, slots)))
}

# Determine whether planned descriptors can represent the related realized
# prediction conditions on one split.
planned_descriptor_decision <- function(record, descriptor, bridge_row = NULL, support = NULL,
                                        bridge_version = 1L) {
  if (is.null(record)) {
    if (identical(support$status, "incompatible")) {
      return(support)
    }
    return(task_context_decision("unresolved", "Split execution record is unavailable."))
  }
  dep <- descriptor$dependencies
  external <- record$realized$external$input_context
  if (identical(external, "changed") && (is.null(dep) || length(dep$needs))) {
    return(task_context_decision("incompatible", "The declared external descriptor context changed."))
  }
  weights <- record$realized$fit$settings$weights

  # The first weight format did not record descriptor dependencies. Preserve its
  # compatibility policy for those weight results and earlier split records.
  if (is.null(dep) || is.null(record$realized$transformation) ||
      identical(record$realized$version, 1L)) {
    if (!is.null(bridge_row)) {
      return(task_context_decision("unresolved", "Realized reference compatibility evidence is unavailable."))
    }
    context <- performance_contexts(stats::setNames(list(record), record$split$split_id),
                                    record$split$split_id)
    if (context$fit_context %in% c("deviation", "unknown_supplied") ||
        context$prediction_input == "transformed") {
      return(task_context_decision("incompatible",
        "Planned weights are incompatible with deviating or unverified supplied reference membership or transformed prediction inputs."))
    }
    if (!is.null(external) && !is.null(weights$count) &&
        weights$positive < weights$count && is.null(record$membership$train$effective)) {
      return(task_context_decision("unresolved", "Zero fitting weights have unresolved reference relevance."))
    }
    if (context$fit_context == "unknown_effective" || context$prediction_input == "unknown") {
      return(task_context_decision("assumed", "Confirmed effective membership or unchanged inputs are unavailable."))
    }
    return(task_context_decision("confirmed", "Legacy planned-context contract."))
  }
  if (identical(dep$kind, "unknown")) {
    return(task_context_decision("unresolved", "The custom descriptor has no declared dependencies."))
  }
  checks <- list(support_snapshot = support)
  if ("support" %in% dep$needs && "changed" %in% record$realized$transformation$declarations) {
    checks$support <- task_context_decision("unresolved", "Support equivalence is unverified after external transformation.")
  }
  if (identical(external, "unknown") &&
      any(dep$needs %in% c("coordinates", "prediction_coordinates", "support"))) {
    checks$registry <- task_context_decision("assumed", "Original registry geometry or support is unconfirmed.")
  }
  ordered <- any(dep$needs %in% c("reference_membership", "reference_predictors", "coordinates", "support"))
  needs_reference <- ordered || "reference_size" %in% dep$needs
  if ("prediction_predictors" %in% dep$needs) {
    checks$query <- task_column_compatibility(record, dep$prediction, "prediction_preprocess")
  }
  if ("reference_predictors" %in% dep$needs) {
    checks$attributes <- task_column_compatibility(record, dep$reference,
                                                  c("training_prepare", "training_preprocess"))
  }
  if (needs_reference || !is.null(bridge_row)) {
    ref <- realized_reference_evidence(record)
    checks$reference <- task_context_decision(ref$status, ref$reason)
    supplied <- record$membership$train$fit
    if (is.null(ref$slots) && identical(ref$status, "unresolved") && is.null(bridge_row) &&
        !is.null(supplied) && !performance_is_planned(supplied, record$split$n_train) &&
        (ordered || prediction_membership_size(supplied, record$split$n_train) != record$split$n_train)) {
      # A known supplied-context deviation remains relevant even when zero
      # weights leave the exact effective membership unresolved.
      checks$supplied <- task_context_decision("incompatible",
        "Planned weights are incompatible with deviating ordered reference membership or size.")
    }
    if (!is.null(ref$slots)) {
      if (!is.null(bridge_row)) {
        if (!identical(realized_signature(record, ref, bridge_version), bridge_row$reference) ||
            (bridge_row$status == "confirmed" && ref$status != "confirmed")) {
          checks$reference <- task_context_decision("incompatible", "Realized reference evidence differs from the weight input.")
        } else if (bridge_row$status == "assumed") {
          checks$reference <- task_context_decision("assumed", "The realized weight input used assumed context evidence.")
        }
      } else if (!identical(ref$slots, "planned")) {
        # The size descriptor uses only draw and unique-observation counts.
        # A complete permutation preserves both, even for bootstrap draws.
        if (ordered || prediction_membership_size(ref$slots, record$split$n_train) != record$split$n_train) {
          checks$reference <- task_context_decision("incompatible",
            "Planned weights are incompatible with deviating ordered reference membership or size.")
        }
      }
    }
  }

  for (status in c("incompatible", "unresolved", "assumed")) {
    reasons <- vapply(Filter(function(x) identical(x$status, status), checks),
                      function(x) x$reason, character(1))
    if (length(reasons)) {
      return(task_context_decision(status, paste(unique(reasons), collapse = " ")))
    }
  }
  task_context_decision("confirmed", "Relevant descriptor inputs agree with the weight context.")
}

# Check support declarations only for descriptors that use reference or
# prediction support.
descriptor_support_decisions <- function(descriptors, support, bridge) {
  needed <- vapply(descriptors, function(x) "support" %in% x$dependencies$needs, logical(1))
  decisions <- vector("list", length(descriptors))
  if (!any(needed)) {
    return(decisions)
  }
  scenarios <- support$scenarios
  if (!is.null(bridge)) {
    scenarios <- remap_realized_support(scenarios, bridge$keys)
  }
  hashes <- vapply(scenarios, function(scenario) {
    design_fingerprint("descriptor-support", descriptor_payload(scenario))
  }, character(1))
  for (i in which(needed)) {
    id <- descriptors[[i]]$support_id
    if (is.null(support)) {
      decisions[[i]] <- task_context_decision("assumed", "Support metadata is unavailable on the standalone collection.")
    } else if (is.null(id) || !length(hashes) ||
               identical(id, design_fingerprint("descriptor-support", descriptor_payload(NULL)))) {
      decisions[[i]] <- task_context_decision("unresolved", "The descriptor support cannot be verified against a declared scenario.")
    } else if (!id %in% hashes) {
      decisions[[i]] <- task_context_decision("incompatible", "The declared support scenarios disagree with the weight input.")
    }
  }
  decisions
}

# Combine membership, column and support comparisons for each downstream
# weighting descriptor and split.
weight_descriptor_compatibility <- function(solution, predictions, prepared) {
  descriptors <- solution$descriptors
  bridge <- solution$bridge
  splits <- prepared$splits
  support <- descriptor_support_decisions(descriptors, prepared$support, bridge)
  positions <- match(splits, names(predictions$records))
  details <- lapply(seq_along(splits), function(j) {
    id <- splits[j]
    record <- if (!is.na(positions[j])) predictions$records[[positions[j]]]
    at <- if (!is.null(bridge)) bridge$contexts[j, , drop = FALSE]
    rows <- lapply(seq_along(descriptors), function(i) {
      decision <- planned_descriptor_decision(record, descriptors[[i]], at, support[[i]], bridge$version)
      data.frame(split_id = id, descriptor = i, status = decision$status, reason = decision$reason)
    })
    do.call(rbind, rows)
  })
  do.call(rbind, details)
}

# Summarize compatibility over the selected assessment splits, distinguishing
# unresolved records from known incompatibility.
assessment_compatibility <- function(details, policy, assessed, weighting_input = assessed) {
  checked <- details[details$split_id %in% assessed, , drop = FALSE]
  known <- details$split_id %in% weighting_input & details$status == "incompatible"
  if (any(known)) {
    stop(details$reason[which(known)[1L]], call. = FALSE)
  }
  unresolved <- checked$status == "unresolved"
  if (any(unresolved)) {
    stop(checked$reason[which(unresolved)[1L]], call. = FALSE)
  }
  if (any(checked$status == "assumed")) {
    if (policy == "confirmed") {
      stop("Planned or realized weight reuse requires confirmed effective membership and unchanged relevant inputs. Use compatibility = 'assumed' to declare otherwise consistent unconfirmed contexts.", call. = FALSE)
    }
    return("assumed")
  }
  if (nrow(checked)) "confirmed" else "not_assessed"
}
