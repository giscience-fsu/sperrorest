# Assessment weighting. Adapt logistic, penalized logistic and smooth domain
# classifiers, including grouped inner tuning where relevant.

# Validate named positive reference class probabilities for the validation and
# deployment domains used in domain odds.
ratio_prior <- function(prior) {
  key <- c("validation", "deployment")
  if (!is.numeric(prior) || is.object(prior) || !is.null(dim(prior)) ||
      length(prior) != 2L || !setequal(names(prior), key) ||
      any(!is.finite(prior) | prior <= 0) || abs(sum(prior) - 1) > 1e-12) {
    stop("Domain priors must be positive probabilities named validation and deployment that sum to one.")
  }
  prior[key] / sum(prior)
}

# Check scalar backend controls before handing them to the selected
# classifier.
ratio_backend_number <- function(value, name, minimum, maximum = Inf, whole = FALSE) {
  if (!is.numeric(value) || is.object(value) || !is.null(dim(value)) ||
      length(value) != 1L || !is.finite(value) || value < minimum || value > maximum ||
      (whole && value != floor(value))) {
    stop("Invalid classifier setting: ", name, ".")
  }
}

# Validate classifier-specific arguments and retain the actual penalty or
# smoothing settings used by the fit.
ratio_backend_settings <- function(classifier, supplied, columns) {
  if (!is.list(supplied) || is.object(supplied)) {
    stop("Supply classifier_args as a named list.")
  }
  if (length(supplied)) {
    shift_keys(names(supplied), "Classifier settings")
  }
  if (is.list(classifier)) {
    if (!is.character(classifier$name) || length(classifier$name) != 1L ||
        is.na(classifier$name) || !nzchar(classifier$name) ||
        !is.character(classifier$version) || length(classifier$version) != 1L ||
        is.na(classifier$version) || !nzchar(classifier$version) ||
        !is.function(classifier$fit) || !is.function(classifier$predict)) {
      stop("A custom classifier requires name, version, fit and predict.")
    }
    descriptor_payload(supplied)
    return(list(fit = classifier$fit, predict = classifier$predict, settings = supplied,
      provenance = list(name = classifier$name, version = classifier$version, source = "declared")))
  }

  method <- match.arg(classifier, c("logistic", "glmnet", "gam", "ranger"))
  if (method == "ranger") {
    stop("The ranger adapter is deferred: case.weights control sampling, and tree-specific effective priors are not supported.")
  }
  package <- switch(method, logistic = "stats", glmnet = "glmnet", gam = "mgcv")
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("The optional package '", package, "' is required for classifier '", method, "'.")
  }
  defaults <- switch(method,
    logistic = list(maxit = 50L, epsilon = 1e-8),
    glmnet = list(alpha = 0, lambda = NULL, maxit = 100000L, thresh = 1e-7,
                  inner_folds = 5L, lambda_rule = "lambda.1se"),
    gam = list(smooth = columns$column[columns$type == "continuous"], k = 5L, sp = NULL,
               select = TRUE, maxit = 100L))
  if (!all(names(supplied) %in% names(defaults))) {
    stop("Unknown settings for ", method, ".")
  }
  settings <- defaults
  settings[names(supplied)] <- supplied
  # Preserve the old fixed-smoothing-penalty configuration.
  if (method == "gam" && !is.null(settings$sp) && !"select" %in% names(supplied)) {
    settings$select <- FALSE
  }
  ratio_backend_number(settings$maxit, "maxit", 1, .Machine$integer.max, whole = TRUE)
  if (method == "logistic") {
    ratio_backend_number(settings$epsilon, "epsilon", .Machine$double.xmin, 1)
  }
  if (method == "glmnet") {
    ratio_backend_number(settings$alpha, "alpha", 0, 1)
    if (!is.null(settings$lambda)) {
      ratio_backend_number(settings$lambda, "lambda", .Machine$double.xmin)
    }
    ratio_backend_number(settings$inner_folds, "inner_folds", 3, .Machine$integer.max,
                         whole = TRUE)
    if (!is.character(settings$lambda_rule) || length(settings$lambda_rule) != 1L ||
        !settings$lambda_rule %in% c("lambda.1se", "lambda.min")) {
      stop("lambda_rule must be lambda.1se or lambda.min.")
    }
    ratio_backend_number(settings$thresh, "thresh", .Machine$double.xmin, 1)
  }
  if (method == "gam") {
    continuous <- columns$column[columns$type == "continuous"]
    if (!is.character(settings$smooth) || anyDuplicated(settings$smooth) ||
        !all(settings$smooth %in% continuous)) {
      stop("GAM smooths must be selected continuous descriptor names.")
    }
    ratio_backend_number(settings$k, "k", 3, .Machine$integer.max, whole = TRUE)
    if (!is.logical(settings$select) || length(settings$select) != 1L ||
        is.na(settings$select)) {
      stop("select must be TRUE or FALSE.")
    }
    if (!is.null(settings$sp)) {
      ratio_backend_number(settings$sp, "sp", .Machine$double.xmin)
      if (settings$select) {
        stop("Use sp = NULL for GAM smooth-term selection.")
      }
    }
  }
  list(fit = switch(method, logistic = ratio_fit_logistic, glmnet = ratio_fit_glmnet,
                   gam = ratio_fit_gam),
       predict = switch(method, logistic = ratio_predict_logistic, glmnet = ratio_predict_glmnet,
                       gam = ratio_predict_gam),
       settings = settings, provenance = list(name = method, package = package,
         version = as.character(utils::packageVersion(package)), source = "built_in"))
}

# Fit weighted logistic regression with a separate intercept, using the
# constant solution when the slope scores vanish.
ratio_fit_logistic <- function(x, domain, weights, priors, settings, seed, schema) {
  x <- cbind(intercept = 1, x)
  # An intercept-only convex solution also applies when all slope scores
  # vanish at the weighted prior. Preserve ties across fitting partitions.
  score <- drop(crossprod(x, weights * (domain - priors[["deployment"]])))
  tolerance <- 16 * .Machine$double.eps * colSums(abs(x) * weights)
  if (all(abs(score) <= tolerance)) {
    model <- c(stats::qlogis(priors[["deployment"]]), rep(0, ncol(x) - 1L))
    return(list(model = model, converged = TRUE, effective_priors = priors,
                rank_deficient = qr(x * sqrt(weights))$rank < ncol(x)))
  }
  fit <- stats::glm.fit(x, domain, weights = weights * nrow(x),
    family = stats::quasibinomial(),
    control = stats::glm.control(maxit = settings$maxit, epsilon = settings$epsilon))
  aliased <- is.na(fit$coefficients)
  coefficients <- replace(fit$coefficients, aliased, 0)
  list(model = coefficients, converged = fit$converged, effective_priors = priors,
    separated = all((2 * domain - 1) * fit$linear.predictors > 0),
    boundary = fit$boundary, rank_deficient = any(aliased))
}

# Convert linear scores to deployment probabilities and preserve the keys of
# the held-out rows.
ratio_predict_logistic <- function(model, x, keys) {
  stats::setNames(drop(stats::plogis(cbind(intercept = 1, x) %*% model)), keys)
}

# Supply a zero padding column when the backend requires at least two columns;
# it contributes no predictor information.
ratio_glmnet_matrix <- function(x) {
  if (ncol(x) == 1L) cbind(x, .padding = 0) else x
}

# Inner partitions use only outer fitting rows and preserve group identity.
# cv.glmnet uses the same case masses and outer-training encoding throughout
# its path; it does not renormalize the domain priors inside each inner fold.
ratio_inner_folds <- function(groups, domain, weights, folds, seed) {
  labels <- unique(groups)
  k <- min(folds, length(labels))
  if (k < 3L) {
    stop("Automatic glmnet tuning requires at least three positive-mass fitting groups.")
  }
  # Balance held-out fractions of each domain mass, keeping all group members
  # together. Spread the heaviest groups first, with seeded tie breaking.
  group <- match(groups, labels)
  mass <- rowsum(cbind(weights * (domain == 0L), weights * (domain == 1L)),
                 group, reorder = FALSE)
  relative <- sweep(mass, 2L, colSums(mass), "/")
  shuffled <- buffer_permutation(length(labels), seed)
  priority <- shuffled[order(-pmax(relative[shuffled, 1L], relative[shuffled, 2L]),
                             method = "radix")]
  fold <- integer(length(labels))
  load <- matrix(0, k, 2L)
  for (i in seq_along(priority)) {
    row <- priority[i]
    j <- if (i <= k) i else which.min(drop(load %*% relative[row, ]))
    fold[row] <- j
    load[j, ] <- load[j, ] + relative[row, ]
  }
  foldid <- fold[group]
  if (any(vapply(0:1, function(d) length(unique(foldid[domain == d])) < 2L, logical(1)))) {
    stop("An inner glmnet training partition lacks one domain. Use a fixed lambda or revise groups.")
  }
  held_out <- rowsum(cbind(validation = weights * (domain == 0L),
                           deployment = weights * (domain == 1L)), foldid)
  train <- sweep(-held_out, 2L, colSums(held_out), "+")
  list(foldid = stats::setNames(foldid, names(groups)),
       training_priors = as.data.frame(train / rowSums(train)))
}

# Fit a penalized domain classifier with either the declared fixed penalty or
# grouped tuning confined to the classifier training rows.
ratio_fit_glmnet <- function(x, domain, weights, priors, settings, seed, schema,
                             groups = NULL) {
  if (!ncol(x)) {
    return(list(model = list(constant = priors[["deployment"]]), converged = TRUE,
                effective_priors = priors,
                diagnostics = list(tuning = "intercept_only")))
  }
  args <- list(x = ratio_glmnet_matrix(x), y = domain, family = "binomial", weights = weights,
    alpha = settings$alpha, standardize = FALSE, maxit = settings$maxit,
    thresh = settings$thresh)
  if (!is.null(settings$lambda)) {
    fit <- do.call(glmnet::glmnet, c(args, list(lambda = settings$lambda)))
    selected <- settings$lambda
    diagnostics <- list(tuning = "fixed", realized_lambda = selected)
    cv_ok <- TRUE
  } else {
    if (is.null(groups)) {
      stop("Grouped inner tuning requires fitting-group labels.")
    }
    inner <- ratio_inner_folds(groups, domain, weights, settings$inner_folds, seed)
    solver_warning <- FALSE
    cv <- withCallingHandlers(
      do.call(glmnet::cv.glmnet, c(args, list(foldid = unname(inner$foldid),
        type.measure = "deviance", parallel = FALSE, keep = TRUE))),
      warning = function(w) {
        solver_warning <<- solver_warning ||
          grepl("converg|error code|numerical", conditionMessage(w), ignore.case = TRUE)
      }
    )
    fit <- cv$glmnet.fit
    selected <- cv[[settings$lambda_rule]]
    index <- match(selected, cv$lambda)
    cv_ok <- !solver_warning && length(index) == 1L && !is.na(index) &&
      all(is.finite(cv$cvm)) && all(is.finite(cv$cvsd)) &&
      all(is.finite(cv$fit.preval[, index]))
    diagnostics <- list(tuning = "grouped_cv", lambda_rule = settings$lambda_rule,
      realized_lambda = selected, inner_foldid = inner$foldid,
      inner_folds = nrow(inner$training_priors),
      inner_training_priors = inner$training_priors,
      cv_scores_usable = cv_ok,
      lambda = cv$lambda, cvm = cv$cvm, cvsd = cv$cvsd)
  }
  ok <- cv_ok && isTRUE(fit$jerr == 0) && length(selected) == 1L &&
    is.finite(selected) && selected > 0 && selected %in% fit$lambda
  diagnostics$backend_status <- fit$jerr
  list(model = list(fit = fit, lambda = selected), converged = ok,
       effective_priors = priors, diagnostics = diagnostics)
}

# Evaluate the trained or constant penalized classifier as keyed probabilities
# in the deployment orientation.
ratio_predict_glmnet <- function(model, x, keys) {
  value <- if (!is.null(model$constant)) rep(model$constant, nrow(x)) else
    as.double(stats::predict(model$fit, newx = ratio_glmnet_matrix(x),
                             s = model$lambda, type = "response"))
  stats::setNames(value, keys)
}

# Fit a weighted binomial additive domain model with the selected smooth terms
# and recorded smoothing settings.
ratio_fit_gam <- function(x, domain, weights, priors, settings, seed, schema) {
  # Bind s() for formula evaluation without attaching mgcv.
  s <- mgcv::s
  terms <- colnames(x)
  selected <- schema$encoded[schema$descriptor %in% settings$smooth & schema$type == "continuous"]
  size <- vapply(selected, function(field) length(unique(x[, field])), integer(1))
  smooth <- selected[size >= 3L]
  for (field in smooth) {
    k <- min(settings$k, size[[field]])
    penalty <- if (is.null(settings$sp)) "" else sprintf(", sp = %.17g", settings$sp)
    terms[match(field, terms)] <- sprintf("s(%s, bs = 'cr', k = %d%s)", field, k, penalty)
  }
  formula <- if (length(terms)) stats::reformulate(terms, ".domain") else .domain ~ 1
  data <- data.frame(.domain = domain, .case_mass = weights * nrow(x), x)
  fit <- mgcv::gam(formula, data = data, weights = data[[".case_mass"]],
    family = stats::quasibinomial(), scale = 1, method = "REML",
    select = isTRUE(settings$select),
    control = mgcv::gam.control(maxit = settings$maxit))
  reml_status <- fit$outer.info$conv
  converged <- isTRUE(fit$converged) &&
    (is.null(reml_status) || identical(reml_status, "full convergence"))
  realized_sp <- if (is.null(settings$sp)) unname(fit$sp) else rep(settings$sp, length(smooth))
  list(model = fit, converged = converged, effective_priors = priors,
       rank_deficient = fit$rank < length(stats::coef(fit)),
       diagnostics = list(select = isTRUE(settings$select),
         realized_sp = realized_sp, reml_status = reml_status,
         smooth = schema$descriptor[match(smooth, schema$encoded)],
         linear_fallback = schema$descriptor[match(setdiff(selected, smooth), schema$encoded)]))
}

# Return the fitted deployment probability for each selected row, including
# intercept-only fits.
ratio_predict_gam <- function(model, x, keys) {
  if (!ncol(x)) {
    value <- rep(stats::plogis(stats::coef(model)[1L]), nrow(x))
  } else {
    value <- as.double(stats::predict(model, newdata = as.data.frame(x), type = "response"))
  }
  stats::setNames(value, keys)
}
