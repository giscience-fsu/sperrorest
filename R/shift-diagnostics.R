# Distribution shift diagnostics. Compare marginal descriptor distributions
# using normalized validation and deployment mass, with several weighting
# alternatives on common descriptor scales.

#' Diagnose marginal distribution shift between prediction tasks
#'
#' @param validation A [validation_design()] with named descriptor attachments,
#'   or an external descriptor input as described below.
#' @param deployment A [deployment_task()] with matching descriptor attachments,
#'   or a second external descriptor input.
#' @param descriptors Character attachment names. Use a named vector to map
#'   validation names (the vector names) to deployment names (the values).
#'   NULL selects the common names. Omit for external inputs.
#' @param base_mass Optional numeric vector of validation base masses named by
#'   task ID. Defaults to verified generator masses when available, then one
#'   per validation task occurrence. External inputs can supply their own mass.
#' @param weights Named list of numeric vectors with names equal to validation
#'   task IDs, or successful results from [weight_uniform()] or
#'   [weight_calibration()], [weight_density_ratio()] or [regularize_weights()]
#'   for the same inputs. Each supplies relative alignment multipliers.
#'   "base" is reserved for the validation comparator.
#' @param missing "error" rejects missing descriptors carrying positive base or
#'   target mass. "complete" uses common complete cases across all selected
#'   descriptors and reports excluded mass. Zero-mass rows retain their keys.
#' @param scales Optional positive finite numeric reference scales named by
#'   continuous descriptor column. By default, use the square root of the mean
#'   of the validation-base and deployment population variances.
#' @details External inputs are lists containing a keyed values data frame, a
#'   columns data frame following [characterize_tasks()], and a shared
#'   non-NULL definition declaring settings and preprocessing. Optional tasks
#'   supply keyed metadata, and optional mass is a numeric vector named by
#'   task ID. External definitions are user declarations.
#'
#'   Final validation mass equals base mass times the relative multiplier.
#'   Distributions use eligible masses normalized separately in each domain.
#'   A domain with no eligible positive mass has undefined statistics.
#'   These are descriptive statistics for prediction tasks.
#'
#'   Continuous comparisons use population moments. Differences and variance
#'   ratios are validation relative to deployment. Standardization uses one
#'   scale per column for all alternatives. A zero denominator yields NA.
#'   Weighted AUROC is the probability that a validation draw exceeds a
#'   deployment draw, with half credit for ties. Rank discrimination is
#'   max(AUROC, 1 - AUROC). First Wasserstein distance is in the column's units.
#'   Nominal categories align by label, including categories observed or
#'   declared in just one domain. Ordinal columns require identical ordered
#'   levels and compare cumulative proportions without assuming equal spacing.
#'   The categorical_support tables summarize levels with positive eligible
#'   mass, for the base validation population and each supplied alternative.
#'   They track masses, task counts, distinct observation counts and target
#'   mass in unsupported levels. For external data without obs_id, distinct
#'   counts are unknown. Implied marginal multipliers are deployment
#'   proportions divided by validation proportions, with NA for unsupported
#'   levels. They are descriptive and need not equal multivariate weights.
#'
#'   Screen for limited support with options(sperrorest.categorical_support = TRUE).
#'   This gives one advisory if a descriptor has over one represented level
#'   per four distinct validation observations, or a supported deployment
#'   level has fewer than three distinct validation observations. These
#'   thresholds are screening heuristics. The option also applies to the
#'   calibration and density-ratio estimators. Use FALSE (the default) to
#'   silence advisories, or a list with min_observations, max_level_fraction
#'   and check_folds to customize them. Use 0 and Inf to disable the two
#'   marginal criteria separately. Advisories leave data, weights and status
#'   unchanged.
#'
#'   Weight summaries cover eligible occurrences including zeros. Quantiles
#'   use the inverse empirical CDF. CV uses population SD divided by mean.
#'   The `weight_summary` columns `n`, `kish_ess` and `max_share` describe
#'   eligible task occurrences. Where identities are known for all eligible
#'   tasks, `n_observations` counts distinct observations. For `final_mass`
#'   rows, `observation_kish_ess` and `observation_max_share` use normalized
#'   final masses summed by observation ID. Observation-level quantities
#'   are NA when identities are incomplete. With equal masses on N sites
#'   held out once in each of R repetitions, the two ESS values are N times
#'   R and N. Both ESS values describe concentration; neither estimates
#'   independent sample size or assessment uncertainty.
#' @return A list with marginal and category tables, mass and weight
#'   summaries, keyed task and descriptor tables, column metadata and
#'   provenance. Undefined statistics are NA. Numeric results beyond the
#'   representable range can be infinite.
#' @examples
#' d <- data.frame(x = 1:4, y = 0, height = c(1, 2, 3, 5))
#' v <- validation_design(d, c("x", "y"), predictors = "height",
#'   partitions = list(fold = list(train = 3:4, test = 1:2)))
#' p <- deployment_task(d, d[c(2, 4), ], c("x", "y"), predictors = "height")
#' add_height <- function(object) {
#'   result <- characterize_tasks(object, descriptor_predictors, list(columns = "height"))
#'   attach_task_descriptors(object, "height", result)
#' }
#' weights <- list(emphasize_second = setNames(c(1, 3), v$tasks$task_id))
#' diagnose_shift(add_height(v), add_height(p), weights = weights)$marginal
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Smirnov, N. (1948). Table for estimating the goodness of fit of empirical
#' distributions. Annals of Mathematical Statistics, 19(2), 279–281.
#' \doi{10.1214/aoms/1177730256}
#'
#' Vallender, S. S. (1974). Calculation of the Wasserstein distance between
#' probability distributions on the line. Theory of Probability and Its
#' Applications, 18(4), 784–786. \doi{10.1137/1118101}
#'
#' Hanley, J. A. and McNeil, B. J. (1982). The meaning and use of the area
#' under a receiver operating characteristic (ROC) curve. Radiology, 143(1),
#' 29–36. \doi{10.1148/radiology.143.1.7063747}
#'
#' Kish, L. (1992). Weighting for unequal P_i. Journal of Official
#' Statistics, 8(2), 183–200. [Journal archive](https://www.scb.se/dokumentation/statistiska-metoder/JOS-archive/).
#' @seealso [characterize_tasks()], [diagnose_shift_multivariate()],
#'   [plot_shift()], [plot_balance()], [weight_calibration()]
#' @export
diagnose_shift <- function(validation, deployment, descriptors = NULL, base_mass = NULL,
                           weights = list(), missing = c("error", "complete"), scales = NULL) {
  input <- prepare_shift_inputs(validation, deployment, descriptors, base_mass, weights,
                               match.arg(missing))
  columns <- input$columns
  continuous <- columns$column[columns$type == "continuous"]
  if (!is.null(scales)) {
    if (!is.numeric(scales) || is.object(scales) || !is.null(dim(scales)) ||
        any(!is.finite(scales) | scales <= 0)) {
      stop("Reference scales must be positive finite numbers.")
    }
    shift_keys(names(scales), "Reference scale names")
    if (!all(names(scales) %in% continuous)) {
      stop("Reference scales must name continuous descriptor columns.")
    }
  }

  valid <- input$validation_eligible
  target <- input$deployment_eligible
  my <- replace(input$target_mass, !target, 0)
  base <- replace(input$base_mass, !valid, 0)
  adjusted <- lapply(input$final_mass, function(mass) replace(mass, !valid, 0))
  solutions <- names(adjusted)
  references <- lapply(continuous, function(field) {
    scale <- if (field %in% names(scales)) scales[[field]] else NULL
    shift_reference(input$validation[[field]], base, input$deployment[[field]], my,
                    scale)
  })
  names(references) <- continuous
  reference_scales <- vapply(references, `[[`, numeric(1), "scale")
  marginal <- category_rows <- list()
  for (field in columns$column) {
    kind <- columns$type[match(field, columns$column)]
    x <- input$validation[[field]]
    y <- input$deployment[[field]]
    for (solution in solutions) {
      mx <- adjusted[[solution]]
      key <- list(solution = solution, column = field, type = kind)
      if (kind == "continuous") {
        result <- shift_continuous(x, mx, y, my, references[[field]])
      } else {
        categorical <- shift_categories(x, mx, y, my, input$categories[[field]],
                                        kind == "ordinal")
        result <- categorical$summary
        if (nrow(categorical$categories)) {
          category_rows[[length(category_rows) + 1L]] <- cbind(as.data.frame(key),
                                                             categorical$categories)
        }
      }
      marginal[[length(marginal) + 1L]] <- as.data.frame(c(key, as.list(result)))
    }
  }
  metrics <- unique(unlist(lapply(marginal, names), use.names = FALSE))
  marginal <- do.call(rbind, lapply(marginal, function(row) {
    row[setdiff(metrics, names(row))] <- NA_real_
    row[metrics]
  }))
  category_table <- data.frame(solution = character(), column = character(), type = character(),
    category = character(), validation_proportion = numeric(), deployment_proportion = numeric(),
    difference = numeric(), cumulative_difference = numeric())
  if (length(category_rows)) {
    category_table <- do.call(rbind, category_rows)
  }

  validation_mass <- lapply(solutions, function(solution) {
    data.frame(task_id = input$validation_tasks$task_id, solution = solution,
       base_mass = input$base_mass, multiplier = input$multipliers[[solution]],
       mass = input$final_mass[[solution]], eligible = valid,
       probability = shift_probability(adjusted[[solution]]))
  })
  deployment_mass <- data.frame(task_id = input$deployment_tasks$task_id, mass = input$target_mass,
                                 eligible = target, probability = shift_probability(my))
  mass_table <- c(lapply(validation_mass, shift_mass_summary, domain = "validation"),
                  list(shift_mass_summary(deployment_mass, domain = "deployment")))
  summaries <- lapply(solutions, function(solution) {
    obs_id <- input$validation_tasks$obs_id
    relative <- shift_weight_summary(input$multipliers[[solution]], valid, "multiplier", obs_id)
    final <- shift_weight_summary(input$final_mass[[solution]], valid, "final_mass", obs_id)
    cbind(solution = solution, rbind(relative, final))
  })
  validation_mass <- do.call(rbind, validation_mass)
  provenance <- c(input$provenance, list(version = 1L, reference_scales = reference_scales))
  if (length(input$weight_solution_ids)) {
    provenance$weight_solution_ids <- input$weight_solution_ids
  }
  provenance$diagnostic_id <- design_fingerprint("shift-diagnostics", descriptor_payload(list(
    provenance, columns, input$categories, validation_mass, deployment_mass)))
  provenance$weight_input_id <- weight_input_id(input)
  # Seal difficulty roles separately so stored weight-input IDs remain usable.
  provenance$difficulty <- list(columns = input$difficulty_columns,
    id = design_fingerprint("calibration-difficulty",
                            list(provenance$weight_input_id, input$difficulty_columns)))
  categorical_support <- lapply(adjusted, function(mass) {
    categorical_task_support(input, validation_mass = mass)
  })
  if (all(vapply(categorical_support, is.null, logical(1)))) {
    categorical_support <- NULL
  }
  warn_categorical_support(categorical_support$base, categorical_support_options())
  list(marginal = marginal, categories = category_table, categorical_support = categorical_support,
       mass_summary = do.call(rbind, mass_table),
       weight_summary = do.call(rbind, summaries),
       masses = list(validation = validation_mass, deployment = deployment_mass),
       tasks = list(validation = input$validation_tasks, deployment = input$deployment_tasks),
       values = list(validation = cbind(input$validation_tasks["task_id"], input$validation),
                     deployment = cbind(input$deployment_tasks["task_id"], input$deployment)),
       columns = columns, levels = input$categories, provenance = provenance)
}

# Report expected and eligible descriptor mass separately for a domain and
# weighting alternative before reporting discrepancies.
shift_mass_summary <- function(table, domain) {
  mass <- sum(table$mass)
  retained <- sum(table$mass[table$eligible])
  data.frame(domain = domain,
             solution = if (is.null(table$solution)) NA_character_ else table$solution[1L],
             original_mass = mass, eligible_mass = retained,
             excluded_mass = sum(table$mass[!table$eligible]), retained_fraction = retained / mass)
}
