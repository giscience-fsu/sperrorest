# Assessment weighting. Estimate task density ratios from domain
# probabilities, with prior correction, keyed cross-fitting and normalized
# assessment masses.

#' Classifier-based density-ratio weights for prediction tasks
#'
#' @inheritParams weight_uniform
#' @param features Descriptor column names used in classification. NULL uses
#'   all selected columns. Eligibility still follows every column in the
#'   intake, so a solution can be compared on additional descriptors.
#' @param classifier "logistic", "glmnet" for penalized logistic regression,
#'   "gam" for a logistic additive model, or a custom adapter list.
#' @param classifier_args Named backend settings. Logistic accepts maxit and
#'   epsilon. glmnet accepts alpha (0 ridge, 1 lasso, interior elastic net),
#'   lambda (NULL for automatic tuning, or one positive fixed value), maxit,
#'   thresh, inner_folds (default 5), and lambda_rule (lambda.1se, the default,
#'   or lambda.min). The default alpha is 0. GAM accepts smooth (continuous
#'   descriptor names, by default all), k (maximum cubic spline basis
#'   dimension, default 5), sp (NULL for REML estimation or a fixed positive
#'   penalty), select (TRUE for smooth-term selection) and maxit. Explicit
#'   fixed sp defaults to select = FALSE; it cannot be combined with select.
#'   Automatic glmnet tuning requires at least three eligible fitting groups.
#' @param estimation "cross_fitted" predicts held-out groups. "apparent" fits
#'   and predicts the same represented tasks, and reports in-sample diagnostics.
#' @param priors Positive domain fitting probabilities named validation and
#'   deployment that sum to one. The default balances the two domains.
#' @param folds Requested number of cross-fitting folds (at least two), capped
#'   by the number of positive-mass groups.
#' @param groups Optional list of validation and/or deployment group vectors
#'   named by all task IDs within that domain. Identical supplied labels join
#'   groups across domains. With defaults, repeated observation IDs stay
#'   together within a domain. Cross-domain IDs are joined automatically
#'   only for verified identical dataset and prediction-location identities.
#'   Supplied groups may join observations but cannot split tasks for the
#'   same known observation. Automatic glmnet tuning respects these groups.
#' @param seed Nonnegative integer seed for group assignment and per-fit RNG.
#' @param probability_bounds Optional strictly increasing lower and upper
#'   probabilities inside (0, 1). Applied only when deriving validation
#'   weights. The original probabilities, changed tasks and affected base
#'   masses remain available. No clipping is performed by default.
#' @param keep_models Logical. Keep fitted models in the optional
#'   fitted_models attribute. They can be large and are excluded from the
#'   solution fingerprint.
#' @details Deployment is domain one. Multiply its probability odds by the
#'   effective validation-to-deployment fitting prior ratio in each fit.
#'   This posterior-odds identity follows discriminative covariate-shift
#'   estimation (Bickel et al., 2009). This function estimates assessment
#'   weights for characterized tasks. The grouped evaluation and prior
#'   bookkeeping are implementation choices for the sperrorest workflow.
#'   Within each domain, case weights are proportional to its eligible
#'   masses after restricting to the fitting rows. The resulting validation
#'   multipliers are normalized to eligible base-mass-weighted mean one.
#'
#'   Continuous descriptors use training-only weighted centering and
#'   scaling. Constant columns are dropped. Categorical and ordinal levels
#'   use indicators with the first observed level as reference, preserving
#'   the declared order for ordinal levels. A positive-mass assessment
#'   category absent in its fitting fold yields an unavailable prediction.
#'   The encoding is dense, so many levels can be costly. The categorical_support
#'   table in details shows positive-mass category counts in outer and recorded
#'   inner model fitting partitions. Outer encoding is shared within inner
#'   tuning. Regularization cannot create support for an absent level.
#'   The opt-in advisories in [diagnose_shift()] also screen for levels with
#'   one-domain classifier training support. Rank deficiency
#'   is recorded where the backend makes it available.
#'
#'   glmnet and mgcv are optional dependencies used only by their
#'   respective adapters. Their weights affect the fitting objective.
#'   Automatic glmnet tuning uses grouped inner folds within each outer
#'   fitting partition, weighted binomial deviance and a fixed alpha.
#'   Encoding and case weights are determined by the outer fitting rows;
#'   the built-in inner CV does not re-estimate encoding or rebalance priors
#'   inside each inner fold. The outer held-out rows do not enter tuning.
#'   Inner partitions preserve whole groups and balance domain case mass.
#'   The result records each partition's actual training priors, keyed
#'   membership, CV scores and selected penalty. Solver warnings and unusable
#'   CV paths are reported rather than silently switching to a fixed penalty.
#'   The GAM estimates smoothness by REML and can shrink whole smooth terms.
#'   Linear fallback and categorical coefficients are not selected this way.
#'   The default ranger sampling weights do not provide the required common
#'   effective fitting priors, so the forest adapter is deferred.
#'
#'   A custom adapter is a list of name, version and two functions. The fit
#'   signature is `function(x, domain, weights, priors, settings, seed, schema)`.
#'   x is the processed numeric matrix with unique encoded column names.
#'   The schema maps columns to original descriptors, types and levels. Domain
#'   is integer zero or one and positive weights sum to one up to roundoff.
#'   Return a list containing model, logical converged and named
#'   effective_priors after any backend resampling or prior changes. Preserve
#'   the represented within-domain case masses. Optional logical separated,
#'   boundary, rank_deficient and canonical diagnostics are recorded. The
#'   predict signature is `function(model, x, keys)`. Return a numeric vector
#'   of deployment probabilities named by the supplied domain-qualified
#'   keys. Declared custom provenance and priors cannot be independently
#'   verified. The interface accepts probabilities on their effective-prior
#'   scale, allowing a future adapter to use rigorous independent or nested
#'   calibration within its fit.
#'
#'   Evaluation reports oriented AUROC, weighted Brier and logarithmic loss,
#'   and reliability bins at the requested common priors. Bounds for weight
#'   conversion leave these diagnostics unchanged. Exact one on validation
#'   implies an infinite ratio without bounds. Exact zero can yield zero mass.
#'   Failed fits or unavailable positive-mass predictions invalidate a solution.
#'   Overlap summaries describe represented marginal support and extreme
#'   classifier probabilities. Cross-fitting reduces self-influence. Spatial
#'   dependence and empirical reuse of descriptors for balance can remain.
#' @return A `sperrorestweights` object usable as a named alternative in
#'   [diagnose_shift()] when its status is "success". The details element
#'   contains keyed probabilities, raw and used ratios, fitting partitions
#'   and priors, preprocessing, clipping, overlap and probability diagnostics.
#' @examples
#' external <- function(id, cover, mass) {
#'   list(values = data.frame(task_id = id, cover = cover),
#'        columns = data.frame(column = "cover", definition = "Land cover",
#'                             unit = NA_character_, missing = "NA"),
#'        definition = "Illustrative land cover", mass = setNames(mass, id))
#' }
#' v <- external(c("v1", "v2"), c("forest", "grass"), c(3, 1))
#' d <- external(c("d1", "d2"), c("forest", "grass"), c(1, 1))
#' ratio <- weight_density_ratio(v, d, estimation = "apparent")
#' ratio$weights
#' diagnose_shift(v, d, weights = list(ratio = ratio))$marginal
#' @references
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Sugiyama, M., Krauledat, M. and Müller, K.-R. (2007). Covariate shift
#' adaptation by importance weighted cross validation. Journal of Machine
#' Learning Research, 8(35), 985–1005. <https://jmlr.org/papers/v8/sugiyama07a.html>
#'
#' Bickel, S., Brückner, M. and Scheffer, T. (2009). Discriminative learning
#' under covariate shift. Journal of Machine Learning Research, 10(75),
#' 2137–2155. <https://jmlr.org/papers/v10/bickel09a.html>
#'
#' Friedman, J., Hastie, T. and Tibshirani, R. (2010). Regularization paths
#' for generalized linear models via coordinate descent. Journal of
#' Statistical Software, 33(1), 1–22. \doi{10.18637/jss.v033.i01}
#'
#' Wood, S. N. (2017). Generalized Additive Models: An Introduction with R,
#' second edition. Chapman and Hall/CRC. \doi{10.1201/9781315370279}
#'
#' Wood, S. N. (2011). Fast stable restricted maximum likelihood and
#' marginal likelihood estimation of semiparametric generalized linear
#' models. Journal of the Royal Statistical Society: Series B (Statistical
#' Methodology), 73(1), 3–36. \doi{10.1111/j.1467-9868.2010.00749.x}
#'
#' Marra, G. and Wood, S. N. (2011). Practical variable selection for
#' generalized additive models. Computational Statistics & Data Analysis,
#' 55(7), 2372–2387. \doi{10.1016/j.csda.2011.02.004}
#'
#' Brier, G. W. (1950). Verification of forecasts expressed in terms of
#' probability. Monthly Weather Review, 78(1), 1–3.
#' \doi{10.1175/1520-0493(1950)078<0001:VOFEIT>2.0.CO;2}
#'
#' For software attribution, see `citation("glmnet")` and `citation("mgcv")`
#' for the installed versions.
#' @seealso [weight_uniform()], [weight_calibration()],
#'   [regularize_weights()], [diagnose_shift()], [diagnose_shift_multivariate()]
#' @export
weight_density_ratio <- function(validation, deployment = NULL, descriptors = NULL,
                                 base_mass = NULL, missing = c("error", "complete"),
                                 features = NULL, classifier = "logistic", classifier_args = list(),
                                 estimation = c("cross_fitted", "apparent"),
                                 priors = c(validation = 0.5, deployment = 0.5),
                                 folds = 5L, groups = NULL, seed = 1L,
                                 probability_bounds = NULL, keep_models = FALSE) {
  estimation <- match.arg(estimation)
  priors <- ratio_prior(priors)
  ratio_backend_number(folds, "folds", 2, .Machine$integer.max, whole = TRUE)
  ratio_backend_number(seed, "seed", 0, .Machine$integer.max, whole = TRUE)
  if (!is.logical(keep_models) || length(keep_models) != 1L || is.na(keep_models)) {
    stop("keep_models must be TRUE or FALSE.")
  }
  if (!is.null(probability_bounds) && (!is.numeric(probability_bounds) ||
      is.object(probability_bounds) || !is.null(dim(probability_bounds)) ||
      length(probability_bounds) != 2L || any(!is.finite(probability_bounds) |
      probability_bounds <= 0 | probability_bounds >= 1) ||
      probability_bounds[1L] >= probability_bounds[2L])) {
    stop("Supply two increasing probability bounds strictly inside (0, 1).")
  }
  policy <- if (missing(missing)) NULL else match.arg(missing)
  input <- weight_intake(validation, deployment, descriptors, base_mass, policy)
  if (is.null(features)) {
    features <- input$columns$column
  }
  shift_keys(features, "Density-ratio descriptor names")
  if (!all(features %in% input$columns$column)) {
    stop("Unknown density-ratio descriptor columns.")
  }
  columns <- input$columns[match(features, input$columns$column), , drop = FALSE]
  backend <- ratio_backend_settings(classifier, classifier_args, columns)
  settings <- list(features = unname(features), classifier = backend$provenance,
    classifier_args = backend$settings, estimation = estimation, priors = priors,
    folds = as.integer(folds), seed = as.integer(seed), probability_bounds = probability_bounds)
  probabilities <- weight_probabilities(input)
  if (!probabilities$representable) {
    return(new_task_weights(input, "density_ratio", settings, weight_mass_failure(probabilities),
                            features = columns))
  }
  p <- probabilities$p
  t <- probabilities$t
  if (any(p > 0 & p * priors[["validation"]] == 0) ||
      any(t > 0 & t * priors[["deployment"]] == 0)) {
    fit <- list(status = "numerical_failure",
                message = "Positive case mass underflowed at the requested prior.")
    return(new_task_weights(input, "density_ratio", settings, fit, features = columns))
  }
  grouping <- ratio_tasks(input, p, t, estimation, settings$folds, groups, settings$seed)
  task <- grouping$task
  settings$keep_models <- keep_models
  fitted <- ratio_cross_fit(task, input, columns, backend, settings)
  settings$keep_models <- NULL
  support_options <- categorical_support_options()
  if (!is.null(support_options)) {
    warn_categorical_support(categorical_task_support(input, features), support_options,
                             fitted$categorical_support)
  }
  result <- ratio_weight_output(input, grouping, fitted, settings, columns, p, t)
  if (keep_models) {
    attr(result, "fitted_models") <- fitted$models
  }
  result
}

# Turn fold-specific prior-corrected domain probabilities into aligned task
# masses and retain diagnostics about unsuccessful fits or ratios.
ratio_weight_output <- function(input, grouping, fitted, settings, columns, p, t) {
  task <- grouping$task
  index <- match(task$fold, fitted$folds$fold)
  prior_a <- fitted$folds$validation_prior[index]
  prior_b <- fitted$folds$deployment_prior[index]
  raw <- fitted$probability
  # The classifier predicts deployment in domain one. Remove the fitting
  # prior odds before treating the posterior odds as a task-density ratio.
  log_ratio <- ratio_log_odds(raw, prior_a, prior_b)
  report <- ratio_probability_diagnostics(log_ratio, task, settings$priors, settings$estimation)
  alignment <- ratio_alignment(raw, fitted$folds, prior_a, prior_b, task, p,
                               settings$probability_bounds)
  v <- task$domain == 0L
  est <- data.frame(task_id = task$task_id[v], probability_used = alignment$used,
                    log_ratio_used = alignment$log_ratio, ratio_used = exp(alignment$log_ratio),
                    bounded = alignment$changed)
  est$ratio_status <- ratio_numeric_status(est$log_ratio_used, est$ratio_used)
  raw_ratio <- exp(log_ratio)
  details <- list(
    partitions = task, grouping = grouping[c("verified_joint_identity", "supplied_domains")],
    predictions = data.frame(key = task$key, task_id = task$task_id, domain = task$domain,
      fold = task$fold, probability_deployment = raw, evaluation_probability = report$probability,
      log_ratio = log_ratio, ratio = raw_ratio, ratio_status = ratio_numeric_status(log_ratio, raw_ratio)),
    validation_ratios = est, probability_diagnostics = report$statistics, reliability = report$reliability,
    overlap = ratio_overlap(input, columns, p, t, report$probability, task),
    bounded_base_mass = sum(input$base_mass[alignment$changed]),
    bounded_base_probability = sum(p[alignment$changed]),
    preprocessing = fitted$preprocessing)
  if (!is.null(fitted$categorical_support)) {
    details$categorical_support <- fitted$categorical_support
  }
  alignment$fit$folds <- fitted$folds
  alignment$fit$warnings <- fitted$warnings
  alignment$fit$backend <- fitted$backend
  feature_id <- design_fingerprint("density-ratio-features", descriptor_payload(columns))
  new_task_weights(input, "density_ratio", settings, alignment$fit, alignment$multiplier,
                   features = columns, feature_id = feature_id, details = details)
}
