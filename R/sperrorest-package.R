# Package and dataset help. Supply the package help overview and its links to
# supported workflows.

#' Spatial and deployment-oriented model validation
#'
#' Estimate predictive performance for a specified prediction problem.
#' Validation design determines the training and held-out observations;
#' model execution generates predictions; assessment determines how those
#' predictions contribute to performance measures. These steps can be reused
#' independently, for spatial and ordinary nonspatial data.
#'
#' @section Three scientific questions:
#' 1. **Which prediction tasks should be validated?** Construct reusable
#'    designs and describe the training context and prediction locations.
#'    Spatial and target-informed resampling can change the distribution
#'    of prediction tasks.
#' 2. **Whose errors should count?** Compare validation and deployment task
#'    distributions. Calibration and density-ratio weights change the
#'    assessment population without refitting. Adequate empirical overlap
#'    and relevant descriptors are necessary for a deployment interpretation.
#' 3. **At what support should performance be assessed?** Conditionally
#'    adjust selected regression metrics for reference measurement error
#'    and spatial change of support, using stated variance and covariance
#'    assumptions. This is distinct from task-distribution adjustment.
#'
#' @section A first workflow:
#' Construct a [validation_design()], describe the learner with
#' [model_spec()], execute [run_validation()] and assess its retained
#' predictions with [estimate_performance()]. Use [prediction_table()]
#' to inspect the held-out predictions. The same design can be used for
#' several models; the same predictions can be used for several assessments.
#' Use [reproducibility_report()] to prepare scientific study metadata and
#' [write_reproducibility_report()] for portable Markdown or JSON.
#' Use [fit_model()] and the standard `predict()` generic to refit the
#' learning procedure on all eligible training data for deployment.
#'
#' Optional learner adapters and imports connect this workflow to other
#' modeling ecosystems. Persistent execution and archival export support
#' independent monitoring and reassessment. The legacy [sperrorest_legacy()]
#' interface retains historical metrics and permutation-based variable
#' importance.
#'
#' @details Cite Brenning (2012) for the original package. Cite Brenning and
#'   Suesse (2026) for deployment-oriented assessment or support-adjusted
#'   validation, according to the method used.
#'   Verified occurrence correspondence, execution declarations and separately
#'   reusable predictions support independent reassessment. Reproduction of
#'   the original experiment also relies on archived inputs, implementation,
#'   software and relevant external state (Schlögl et al., 2026).
#' @section Find functions by workflow:
#' - Start here: [validation_design()], [model_spec()], [run_validation()],
#'   [estimate_performance()], [prediction_table()]. Omit coords and crs for
#'   ordinary nonspatial data. Names such as x and y remain predictors unless
#'   declared as coordinates.
#' - Nonspatial resampling: [partition_cv()], [partition_loo()],
#'   [represampling_bootstrap()]. [split_data()] inspects membership with or
#'   without spatial geometry.
#' - Spatial resampling: [partition_kmeans()],
#'   [buffered_loo_design()], [target_buffered_loo_design()],
#'   [buffered_lmo_design()], [target_buffered_lmo_design()], [nndm_design()],
#'   [knndm_design()], [split_membership()], [split_data()],
#'   [plot_validation_split()].
#' - Deployment and task characterization: [deployment_task()],
#'   [characterize_tasks()], [attach_task_descriptors()],
#'   [task_descriptor_columns()].
#' - Shift diagnostics: [diagnose_shift()], [diagnose_shift_multivariate()],
#'   [plot_shift()], [plot_shift_bivariate()], [plot_balance()].
#' - Weighting: [weight_uniform()], [weight_calibration()],
#'   [weight_density_ratio()], [regularize_weights()], [plot_weights()].
#' - Support adjustment: [support_adjust_performance()],
#'   [spherical_support_variance()].
#' - Persistence and reproducibility: [read_validation_run()],
#'   [monitor_validation()], [reproducibility_report()], [export_validation()].
#' - Interoperability: [model_spec_mlr3()], [import_predictions()],
#'   [import_mlr3()], [import_caret()], [import_tidymodels()].
#' - Legacy execution: [sperrorest_legacy()] and [err_default()]. Established
#'   partition generators remain useful in modern designs.
#'
#' @section Tutorials:
#' Use `browseVignettes("sperrorest")` to find the articles.
#'
#' - **Foundations.** Start with spatial cross-validation for Meuse soil zinc.
#' - **Scientific workflow.** The German NO2 sequence covers spatial prediction,
#'   validation designs, deployment mismatch and target-oriented weighting.
#'   The articles use the bundled [no2_stations] and [no2_grid] teaching data.
#' - **Advanced methodology.** Explore weight regularization, support-adjusted
#'   validation, probabilistic NO2 prediction and grouped crop classification.
#' - **Practical workflows.** Archive predictions for reassessment, or run,
#'   monitor and resume spatial validation.
#' - **Interoperability.** Fit and tune mlr3, caret or tidymodels learners within
#'   spatial validation.
#' - **Compatibility.** See the migration guide and historical Maipo case study.
#'
#' @references
#' Brenning, A. (2012). Spatial cross-validation and bootstrap for the
#' assessment of prediction rules in remote sensing: The R package sperrorest.
#' 2012 IEEE International Geoscience and Remote Sensing Symposium, 5372–5375.
#' \doi{10.1109/IGARSS.2012.6352393}
#'
#' Schratz, P., Muenchow, J., Iturritxa, E., Richter, J., and Brenning, A. (2019).
#' Hyperparameter tuning and performance assessment of statistical and machine-learning algorithms using spatial data.
#' Ecological Modelling, 406, 109–120. \doi{10.1016/j.ecolmodel.2019.06.002}
#'
#' Brenning, A. and Suesse, T. (2026). Aligning Validation with Deployment in
#' Spatial Prediction: Target-Weighted Cross-Validation. arXiv preprint.
#' \doi{10.48550/arXiv.2603.29981}
#'
#' Brenning, A. and Suesse, T. (2026). Support-adjusted validation metrics
#' in environmental prediction: A minimal-information framework \[Preprint\].
#' SSRN. \doi{10.2139/ssrn.7477848}.
#'
#' Schlögl, M., Waltersdorfer, L., Regner, P., Siposova, A., and Brenning, A.
#' (2026). Overcoming barriers to reproducibility in geoscientific data analysis:
#' Challenges and practical implementation strategies. Environmental Modelling
#' & Software, 200, 106962. \doi{10.1016/j.envsoft.2026.106962}
#' \url{https://rexthor.gitlab.io/reproducibility-in-geosciences/checklist.html}
#' @seealso [run_validation()], [estimate_performance()], [prediction_result()],
#'   [import_predictions()], [import_mlr3()], [import_caret()], [import_tidymodels()],
#'   [validation_design()], [deployment_task()], [characterize_tasks()],
#'   [diagnose_shift()], [weight_calibration()], [weight_density_ratio()],
#'   [regularize_weights()]
#' @import future
"_PACKAGE"
