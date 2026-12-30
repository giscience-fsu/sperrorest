# Signature reference from sperrorest 3.0.5 (b4d2a14). Bodies are unused.

add.distance <- function(object, ...)
NULL

as.represampling <- function(object, ...)
NULL

as.resampling <- function(object, ...)
NULL

as.tilename <- function(x, ...)
NULL

dataset_distance <- function(d1, d2, x_name = "x", y_name = "y", fun = mean, method = "euclidean", ...)
NULL

err_default <- function(obs, pred)
NULL

get_small_tiles <- function(tile, min_n = NULL, min_frac = 0, ignore = c())
NULL

is.resampling <- function(x, ...)
NULL

is_represampling <- function(object)
NULL

partition_cv <- function(data, coords = c("x", "y"), nfold = 10, repetition = 1, seed1 = NULL, return_factor = FALSE)
NULL

partition_cv_strat <- function(data, coords = c("x", "y"), nfold = 10, return_factor = FALSE, repetition = 1,
    seed1 = NULL, strat)
NULL

partition_disc <- function(data, coords = c("x", "y"), radius, buffer = 0, ndisc = nrow(data), seed1 = NULL,
    return_train = TRUE, prob = NULL, replace = FALSE, repetition = 1)
NULL

partition_factor <- function(data, coords = c("x", "y"), fac, return_factor = FALSE, repetition = 1)
NULL

partition_factor_cv <- function(data, coords = c("x", "y"), fac, nfold = 10, repetition = 1, seed1 = NULL,
    return_factor = FALSE)
NULL

partition_kmeans <- function(data, coords = c("x", "y"), nfold = 10, repetition = 1, seed1 = NULL, return_factor = FALSE,
    balancing_steps = 1, order_clusters = TRUE, ...)
NULL

partition_loo <- function(data, ndisc = nrow(data), replace = FALSE, ...)
NULL

partition_tiles <- function(data, coords = c("x", "y"), dsplit = NULL, nsplit = NULL, rotation = c("none",
    "random", "user"), user_rotation, offset = c("none", "random", "user"), user_offset,
    reassign = TRUE, min_frac = 0.025, min_n = 5, iterate = 1, return_factor = FALSE,
    repetition = 1, seed1 = NULL)
NULL

remove_missing_levels <- function(fit, test_data)
NULL

represampling_bootstrap <- function(data, coords = c("x", "y"), nboot = nrow(data), repetition = 1, seed1 = NULL,
    oob = FALSE)
NULL

represampling_disc_bootstrap <- function(data, coords = c("x", "y"), nboot, repetition = 1, seed1 = NULL, oob = FALSE,
    ...)
NULL

represampling_factor_bootstrap <- function(data, fac, repetition = 1, nboot = -1, seed1 = NULL, oob = FALSE)
NULL

represampling_kmeans_bootstrap <- function(data, coords = c("x", "y"), repetition = 1, nfold = 10, nboot = nfold, seed1 = NULL,
    oob = FALSE, ...)
NULL

represampling_tile_bootstrap <- function(data, coords = c("x", "y"), repetition = 1, nboot = -1, seed1 = NULL, oob = FALSE,
    ...)
NULL

resample_factor <- function(data, param = list(fac = "class", n = Inf, replace = FALSE))
NULL

resample_strat_uniform <- function(data, param = list(strat = "class", nstrat = Inf, replace = FALSE))
NULL

resample_uniform <- function(data, param = list(n = Inf, replace = FALSE))
NULL

runfolds <- function(j = NULL, current_sample = NULL, data = NULL, i = NULL, formula = NULL, model_args = NULL,
    model_fun = NULL, pred_fun = NULL, imp_variables = NULL, imp_permutations = NULL,
    imp_sample_from = "test", err_fun = NULL, train_fun = NULL, importance = NULL, current_res = NULL,
    current_impo = NULL, pred_args = NULL, pooled_obs_train = NULL, pooled_obs_test = NULL,
    pooled_pred_train = NULL, response = NULL, progress = NULL, pooled_pred_test = NULL,
    coords = NULL, test_fun = NULL, imp_one_rep = NULL, do_gc = NULL, test_param = NULL,
    train_param = NULL)
NULL

runreps <- function(current_sample = NULL, data = NULL, formula = NULL, model_args = NULL, do_gc = NULL,
    imp_one_rep = NULL, model_fun = NULL, pred_fun = NULL, imp_variables = NULL, imp_permutations = NULL,
    imp_sample_from = "test", err_fun = NULL, importance = NULL, current_res = NULL,
    current_impo = NULL, pred_args = NULL, progress = NULL, mode_fold = "sequential",
    pooled_obs_train = NULL, pooled_obs_test = NULL, pooled_pred_train = NULL, response = NULL,
    pooled_pred_test = NULL, test_fun = NULL, test_param = NULL, train_fun = NULL, train_param = NULL,
    coords = NULL, i = NULL)
NULL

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
                       common_random_numbers = FALSE, execution = NULL)
NULL


sperrorest_legacy <- function(formula, data, coords = c("x", "y"), model_fun, model_args = list(), pred_fun = NULL,
    pred_args = list(), smp_fun = partition_cv, smp_args = list(), train_fun = NULL,
    train_param = NULL, test_fun = NULL, test_param = NULL, err_fun = err_default, imp_variables = NULL,
    imp_permutations = 1000, imp_sample_from = c("test", "train", "all"), importance = !is.null(imp_variables),
    distance = FALSE, do_gc = 1, progress = "all", benchmark = FALSE, mode_rep = c("future",
        "sequential", "loop"), mode_fold = c("sequential", "future", "loop"), verbose = 0)
NULL

tile_neighbors <- function(nm, tileset, iterate = 0, diagonal = FALSE)
NULL

transfer_parallel_output <- function(my_res = NULL, res = NULL, impo = NULL, pooled_error = NULL)
NULL

validate.resampling <- function(object)
NULL

# Public task characterization API introduced in M2a.
validation_design <- function(data, coords = NULL, id = NULL, crs = NULL,
                              partitions = NULL, smp_fun = NULL, smp_args = list(),
                              assessment = "heldout", allow_overlap = NULL,
                              replacement = NULL, predictors = character(),
                              support = list(), ..., source_provenance = NULL) NULL

deployment_task <- function(data, newdata, coords = NULL, id = NULL, crs = NULL,
                            newcoords = NULL, newid = NULL, newcrs = NULL,
                            training = NULL, context = NULL, mass = NULL,
                            predictors = character(), prediction_support = NULL, ..., source_provenance = NULL) NULL

characterize_tasks <- function(object, descriptor_fun, descriptor_args = list(),
                               predictors = object$predictors, version = NULL,
                               reference_model = NULL, reference_provenance = NULL,
                               support_scenario = NULL) NULL

attach_task_descriptors <- function(object, name, result) NULL

descriptor_neighbours <- function(batch, reference_model = NULL, ranks = 1L,
                                  exclude_self = FALSE) NULL

descriptor_training_size <- function(batch, reference_model = NULL) NULL

descriptor_predictors <- function(batch, reference_model = NULL, columns) NULL

# Sampling-geometry descriptors introduced in M2b.
descriptor_local_density <- function(batch, reference_model = NULL, radii,
                                     exclude_self = FALSE) NULL

descriptor_angular_coverage <- function(batch, reference_model = NULL, k,
                                        exclude_self = FALSE) NULL

# Feature-space descriptor introduced in M2c.
descriptor_feature_distance <- function(batch, reference_model = NULL, columns,
                                        method = c("euclidean", "gower"), ranks = 1L,
                                        scales = NULL, exclude_self = FALSE) NULL

# Reference semivariance descriptor introduced in M2d.
descriptor_semivariogram <- function(batch, reference_model = NULL, k = 1L,
                                     scale = NULL, partial_sill = NULL, nugget = 0,
                                     normalize = FALSE, total_sill = NULL,
                                     exclude_self = FALSE, unit = "response^2") NULL

# Compact buffered LOO constructors introduced in M3b.
buffered_loo_design <- function(data, coords = NULL, id = NULL, crs = NULL,
                                buffer_m = 0, min_train = 1L,
                                coincident = c("observation", "location"),
                                predictors = character(), repetition = 1L) NULL

target_buffered_loo_design <- function(data, target, coords = NULL, id = NULL,
                                       crs = NULL, min_train = 0.80,
                                       coincident = c("observation", "location"),
                                       seed = 1L, base_mass = NULL,
                                       target_descriptor = NULL, target_provenance = NULL,
                                       allow_reorder = FALSE, comparison_buffer_m = NULL,
                                       predictors = character(), repetition = 1L,
                                       include_unbuffered = TRUE,
                                       distance_transform = c("identity", "log1p"),
                                       distance_scale_m = 1000,
                                       matching = c("distribution", "quantile_closest"),
                                       matching_control = list()) NULL

# Compact buffered LMO constructors introduced in M3c.
buffered_lmo_design <- function(data, coords = NULL, id = NULL, crs = NULL,
                                groups = NULL, group_size = NULL, n_groups = NULL,
                                group_seed = 2L, buffer_m = 0, min_train = 1L,
                                coincident = c("observation", "location"),
                                predictors = character(), repetition = 1L) NULL

target_buffered_lmo_design <- function(data, target, coords = NULL, id = NULL,
                                       crs = NULL, groups = NULL, group_size = NULL, n_groups = NULL,
                                       group_seed = 2L, min_train = 0.70,
                                       coincident = c("observation", "location"),
                                       seed = 1L, base_mass = NULL,
                                       target_descriptor = NULL, target_provenance = NULL,
                                       allow_reorder = FALSE, comparison_buffer_m = NULL,
                                       comparison_loo = FALSE, predictors = character(),
                                       repetition = 1L,
                                       distance_transform = c("identity", "log1p"),
                                       distance_scale_m = 1000,
                                       matching = c("distribution", "quantile_closest"),
                                       matching_control = list()) NULL

# Optional CAST validation constructors introduced in M3d.
nndm_design <- function(data, target, coords = NULL, id = NULL, crs = NULL,
                        cast_args = list(), seed = 1L, allow_reorder = FALSE,
                        predictors = character()) NULL

knndm_design <- function(data, target, coords = NULL, id = NULL, crs = NULL,
                         cast_args = list(), seed = 1L, allow_reorder = FALSE,
                         predictors = character(), allow_fallback = TRUE) NULL

# Marginal distribution-shift interface introduced in M4a.
diagnose_shift <- function(validation, deployment, descriptors = NULL, base_mass = NULL,
                           weights = list(), missing = c("error", "complete"), scales = NULL) NULL

# V56–V90 added the density grid and weight-density display and raised the
# default bivariate density resolution. The established ECDF defaults remain.
plot_shift <- function(results, descriptors, type = c("ecdf", "density", "proportion"),
                       solutions = NULL, bandwidth = NULL, grid_size = 256L,
                       by_design = FALSE, labels = NULL) NULL
plot_balance <- function(results, descriptors,
                         statistic = c("abs_smd", "standardized_wasserstein", "ks", "total_variation"),
                         solutions = NULL, reference = NULL) NULL
plot_shift_bivariate <- function(results, descriptors, solutions = NULL,
                                 bandwidth = NULL, grid_size = 64L) NULL
plot_weights <- function(results, type = c("multiplier", "final_mass"),
                         solutions = NULL, log_scale = FALSE,
                         distribution = c("ecdf", "density")) NULL

diagnose_shift_multivariate <- function(results, descriptors, methods = "energy",
                                        scales = NULL, classifier = c("fixed", "refit", "both"),
                                        folds = 5L, groups = NULL, seed = 1L, block_size = 256L) NULL
plot_shift_pca <- function(result, solutions = NULL, bandwidth = NULL, grid_size = 40L) NULL

# Reference and entropy-calibration weighting introduced in M5a.
weight_uniform <- function(validation, deployment = NULL, descriptors = NULL,
                           base_mass = NULL, missing = c("error", "complete")) NULL
weight_calibration <- function(validation, deployment = NULL, descriptors = NULL,
                               base_mass = NULL, missing = c("error", "complete"),
                               features = NULL, n_intervals = 5L, breaks = list(),
                               tolerance = 1e-8, max_iterations = 1000L,
                               descriptor_selection = c("none", "forward", "aic", "bic"),
                               max_descriptors = NULL, required_descriptors = character()) NULL

# Classifier-based density-ratio weighting introduced in M5b.
weight_density_ratio <- function(validation, deployment = NULL, descriptors = NULL,
                                 base_mass = NULL, missing = c("error", "complete"),
                                 features = NULL, classifier = "logistic", classifier_args = list(),
                                 estimation = c("cross_fitted", "apparent"),
                                 priors = c(validation = 0.5, deployment = 0.5),
                                 folds = 5L, groups = NULL, seed = 1L,
                                 probability_bounds = NULL, keep_models = FALSE) NULL

# Post-estimation regularization introduced in M5c.
regularize_weights <- function(weights, method = c("shrinkage", "truncate", "ess"),
                               lambda = NULL, upper = NULL, quantile = NULL,
                               min_ess = NULL, ess_fraction = NULL, diagnostic = NULL) NULL

prediction_result <- function(prediction, auxiliary = NULL, metadata = NULL) NULL

estimate_performance <- function(predictions, metrics, weights = list(),
                                 aggregation = "pooled", missing = c("strict", "available"),
                                 compatibility = c("confirmed", "assumed"),
                                 event = NULL, threshold = 0.5, tasks = NULL, support = NULL) NULL

model_spec <- function(model_fun, model_args = list(), pred_fun = stats::predict,
                       pred_args = list(), formula = NULL, response = NULL, predictors = NULL,
                       prepare = NULL, preprocess = NULL, fit_weights = NULL,
                       model_data = c("attributes", "native"), pred_data = model_data,
                       prediction_metadata = NULL, response_scale = NULL, packages = character(),
                       provenance = list(), seed = NULL, fit_evidence = NULL, retain = character()) NULL

model_spec_mlr3 <- function(learner, response, predictors = NULL, event_level = NULL,
                           fit_weights = NULL, prepare = NULL, prediction_metadata = NULL,
                           packages = character(), provenance = list(), seed = NULL,
                           retain = character(), learner_factory = NULL, factory_args = list()) NULL

run_validation <- function(design, models, response = NULL, seed = NULL,
                           training_predictions = FALSE, common_random_numbers = FALSE,
                           execution = NULL) NULL

realized_task_design <- function(run, model = NULL, predictors = NULL,
                                 compatibility = c("confirmed", "assumed")) NULL

check_task_compatibility <- function(run, weights, model = NULL,
                                     compatibility = c("confirmed", "assumed")) NULL

import_predictions <- function(design, predictions, response, memberships,
                               row_map = NULL, model = "external", metadata = NULL,
                               inputs = c("unknown", "unchanged", "changed"),
                               provenance = list()) NULL

import_mlr3 <- function(result, data, row_map, coords = NULL, id = NULL, crs = NULL,
                        predictors = character(), event_level = NULL,
                        inputs = c("unknown", "unchanged", "changed"),
                        provenance = list(), source_provenance = NULL) NULL

import_caret <- function(result, data, row_map, response, coords = NULL, id = NULL, crs = NULL,
                         predictors = character(), configuration = NULL, event_level = NULL,
                         inputs = c("unknown", "unchanged", "changed"), metadata = NULL,
                         provenance = list(), source_provenance = NULL,
                         effective = NULL, fit_weights = NULL) NULL

import_tidymodels <- function(result, data, row_map, response, coords = NULL, id = NULL,
                              crs = NULL, predictors = character(), configuration = NULL,
                              event_level = NULL, inputs = c("unknown", "unchanged", "changed"),
                              metadata = NULL, provenance = list(), source_provenance = NULL,
                              auxiliary = character(), evidence = NULL, case_weights = NULL) {}

read_validation_run <- function(path, snapshot = NULL) NULL

support_adjust_performance <- function(metric, estimate, measurement_error_variance,
                                       observation_variance = NULL, assessment_variance = NULL,
                                       support_difference = NULL) NULL

spherical_support_variance <- function(block_side, partial_sill, range, true_nugget = 0,
                                       method = c("integrated", "linear_disk")) NULL

reproducibility_report <- function(run, weights = list(), assessment = NULL,
                                   metadata = list(), replace_metadata = FALSE,
                                   final_fit = NULL, deployment = NULL) NULL

write_reproducibility_report <- function(report, path,
                                         format = c("markdown", "json")) NULL

export_validation <- function(run, path, weights = list(), assessment = NULL,
                              include = character(), metadata = list(),
                              replace_metadata = FALSE, final_fit = NULL,
                              deployment = NULL) NULL

monitor_validation <- function(path, weights = list(), metrics = c("rmse", "mae"),
                               refresh = 15, event = NULL, threshold = 0.5) NULL

split_membership <- function(design, splits = NULL, roles = c("train", "test")) NULL

task_descriptor_columns <- function(object) NULL

prediction_table <- function(predictions, role = c("test", "train"),
                             model = NULL, tasks = NULL) NULL
