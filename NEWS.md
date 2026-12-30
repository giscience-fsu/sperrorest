<!-- NEWS.md is maintained by https://cynkra.github.io/fledge, do not edit -->

# sperrorest 4.0.0.9000

- `model_spec_mlr3()` now accepts `learner_factory` and named `factory_args`.
  Each outer fit builds its own learner, so nested tuning and feature
  selection can run on multisession workers without transferring a live
  learner. Transport errors now identify the offending model when possible.

- `partition_disc()` and `partition_loo()` now handle tibble coordinates
  consistently with data frames. Thanks to Mark Colley (@M-Colley) for
  the fix and regression test (issue #74, PR #76).

- Reproducibility reports and archive exports now identify CAST NNDM and
  kNNDM from the recorded method, distinguish random CV fallback and
  retain the effective settings. Saved predictions can be reassessed
  without refitting.

- Automatic pooled matching now checks the workspace for one active split
  and the scoring budget for one sweep. Eligible singleton tasks still
  take precedence for global assignment. Shortlists use guard ranks by
  default. Set `matching_control = list(strategy = "hybrid")` for distance
  and deployment-aware refinement. Diagnostics record the selection reason.

- Target-buffered LOO and LMO now stream attainable distances. Use
  `matching_control` to choose exhaustive or budgeted coordinate search,
  cap the active candidate table, or set sweep and assignment limits.
  Large designs can exceed ten million pooled entries. Candidate selection
  uses the complete deployment distribution. Diagnostics distinguish global
  assignment from coordinate search and report the attainable-distance bound.

- Target-buffered LOO and LMO now minimize pooled distance mismatch by default.
  Equal-mass singleton tasks use exact empirical Wasserstein assignment within
  the documented workspace limit. Grouped and unequal-mass tasks use bounded
  coordinate descent. Use `matching = "quantile_closest"` to reproduce the
  previous seeded assignment. Diagnostics report the objective, stopping status
  and a lower bound on mismatch that buffering cannot remove.

- Built-in descriptors compare only the predictor inputs they use. Diagnostics
  identify incompatible descriptor fields. Stored descriptor identifiers are
  preserved.
- Target-buffered LOO and LMO optionally match distances on a log1p scale.
  Physical distances and guard constraints remain in metres. Generation records
  identify the objective, and diagnostics show Wasserstein mismatch on both scales.
- Explain the scientific foundations of spatial resampling, spatial tuning,
  and target-weighted cross-validation in the README, package help and
  tutorials, and clarify which publications to cite for each method.

# sperrorest 4.0.0

## A new validation framework

- Reusable `validation_design()` objects and `model_spec()` declarations separate resampling, model execution (`run_validation()`) and assessment (`estimate_performance()`). Retained keyed point and probabilistic predictions can be reassessed without refitting; `prediction_table()` exposes their availability and auxiliary outputs.
- Modern workflows accept ordinary data frames and tibbles without coordinates, as well as supported native spatial point objects. Geographic methods require explicit geometry and appropriate CRS information.
- Spatial and nonspatial designs include random folds, LOO, bootstrap, grouped folds, spatial blocks, fixed and target-buffered LOO/LMO, and optional CAST-backed NNDM/kNNDM. `split_membership()`, `split_data()` and `plot_validation_split()` support inspection, including assigned guard zones.

- The four modern buffered LOO/LMO generators accept balanced repetitions. Repeated target-buffered designs stratify assigned deployment distances across repetitions. Target-buffered LOO adds one ordinary LOO repetition by default, with an opt-out. The default minimum retained training fractions are 80% for target-buffered LOO and 70% for target-buffered LMO. Weight summaries report concentration across both task occurrences and distinct observations.

- `fit_model()` refits an executable model specification on the full eligible training data. Its `predict()` method returns keyed point or probabilistic deployment predictions with fit and input provenance.

## Deployment-oriented assessment

- `deployment_task()`, `characterize_tasks()` and descriptor attachments represent geographic, environmental and feature-space prediction conditions independently of outcome-model fitting. `diagnose_shift()` and multivariate diagnostics compare validation and deployment; shared-scale plots support interpretation.
- `weight_calibration()` and `weight_density_ratio()` estimate assessment weights with explicit eligibility, support and concentration diagnostics. The latter supports grouped cross-fitting and optional glmnet or GAM classifiers. Automatic grouped inner penalty tuning is available for glmnet; GAM uses REML and term selection by default. Ordinary logistic remains the default classifier.
- Calibration can optionally screen whole descriptor terms by quasibinomial domain discrimination while retaining mandatory difficulty descriptors. Screening is disabled by default.
- `regularize_weights()` supports shrinkage, truncation and minimum-Kish-ESS shrinkage. Categorical diagnostics distinguish task occurrences, assessment mass and distinct observations. Optional advisories leave estimators unchanged.
- `estimate_performance()` supports pooled and explicitly grouped regression and binary classification assessment, quantile and interval scores and declared Gaussian predictive distributions, with retained-mass accounting.

## Support-adjusted validation

- `support_adjust_performance()` conditionally adjusts correlation, squared correlation, predictive skill, MSE and RMSE from external validation summaries. `spherical_support_variance()` supplies spherical covariance support calculations.
- Integrated support scenarios in `estimate_performance()` can be combined with compatible target weights. Raw comparators, adjustment assumptions and eligibility remain explicit.

## Interoperability and reproducibility

- Scientific reproducibility reports combine research declarations, validation and assessment evidence, case-level concentration and optional final-model linkage. Write portable Markdown or JSON and include both as checksummed sidecars in validation exports.

- Optional mlr3 model specifications support nested graph preprocessing and tuning. Native wrappers demonstrate caret and tidymodels training workflows. Import held-out predictions from keyed tables or supported mlr3, caret and tidymodels results.
- Modern execution supports user-managed future plans, split-specific RNG streams, independent job failures, structured logs and optional hooks. Persistent local stores publish verified immutable checkpoints, support explicit resumption and retry, and expose partial or historical snapshots through `read_validation_run()`. Per-attempt job and elapsed dispatch budgets retain the intended assessment population. Incomplete available-case assessment warns of possible selection bias.
- `monitor_validation()` provides optional read-only Shiny monitoring. `reproducibility_report()` and `export_validation()` document retained evidence and enable independent archival reassessment.

## Compatibility and documentation

- The German 2018 NO₂ tutorials use bundled teaching data from 200 monitoring stations and the full eligible 2 km deployment grid. Attribution and dataset-specific terms are documented alongside the data.
- The architecture and contribution guides document the validation workflow for developers. Source modules now have consistent names, function descriptions and a navigable source index.
- R 4.1 is the core minimum. Optional ecosystems retain their own requirements. Spatial input supports sf POINT, terra SpatVector points and legacy sp point objects. CI covers Windows, Linux and macOS, with a separate hard-dependency check on R 4.1.0.
- Existing legacy calls retain their historical interface via `sperrorest()` and `sperrorest_legacy()`, with a suppressible migration message. Modern error, aggregation and RNG conventions are documented separately.
- A reorganized tutorial family covers Meuse, German NO₂ prediction, grouped crop classification, support adjustment, interoperability, persistence and migration. New examples distinguish prediction-task alignment from spatial support adjustment.

# sperrorest 3.0.5

---
- adjust handling of class name in response to R check 'Note'


# sperrorest 3.0.4.9000

- adjust handling of class name in response to R check 'Note'


# sperrorest 3.0.4

- implemented parallelization modes at fold and repetition levels
- more flexible permutation options (especially for LOO CV)
- handle formulas with 0 or 1 predictor(s), e.g. y~1
- updated vignette


# sperrorest 3.0.3.0001

- "fixed train_fun / test_fun issue
- more flexible parallelization of `add.distance`


# sperrorest 3.0.3

- added parallelization modes (arguments `mode_rep` and `mode_fold`)
- more flexible permutation (argument `imp_sample_from`)
- updated vignette


# sperrorest 3.0.2.9000

- `partition_disc()`: set default value of arg `buffer` to 0 instead of NULL, fixes #61


# sperrorest 3.0.2

- `partition_disc()`: set default value of arg `buffer` to 0 instead of NULL, fixes #61
- `partition_loo()`: Sequence along observations instead of columns.
  Before, the train set was only composed of `ncol` observation. (#60)


# sperrorest 3.0.1

- Resolve minor NAMESPACE issues for {future} on CRAN


# sperrorest 3.0.0

## Breaking

- All parallel modes got removed in favor of using parallelism via package {future}.
  This simplifies usage a lot and helps simplifying future maintenance.
  Also it gives users the freedom to choose the parallel backend on their own.
- `sperrorest()` run sequentially by default again rather than in parallel.

## Package infrastructure

- Removed the following packages from Imports: {glue}, {purrr}, {doFuture}, {gdata}, {magrittr}, {parallel}, {pbapply}, {pbmcapply}, {foreach}
- Moved the following packages from Imports to Suggests: {rpart}
- Removed the following packages from Suggests: {pacman}, {ipred}, {RSAGA}
- The "spatial-use-case" vignette now runs and is not read-only anymore.

# sperrorest 2.1.5 (20-Mar-2018)

## Bugfixes
  * Updated error message displayed to the user if `err_fun()` throws an error during performance calculation.
    An exemplary case would be a binary classification in which only one level of the response exists in the test data (due to spatial partitioning).

# sperrorest 2.1.4 (12-Feb-2018)

## Minor
  * import `future_lapply` from `future.apply` instead of `future`

# sperrorest 2.1.3 (08-Dec-2017)

## Minor
  * update CITATION file

# sperrorest 2.1.1 (15-Oct-2017)

## Bugfixes
  * `train_fun` and `test_fun` are now handled correctly and eventual sub-sampling is correctly reflected to the resulting 'resampling' object

# sperrorest 2.1.0 (25-Sep-2017)

## Features
  * error handling during model fitting & performance evaluation: If a model does not converge for some folds or an error occurs during performance calculation, results of this fold are set to `NA` and a message is printed to the console. `sperrorest()` will continue normally and uses the successful folds to calculate the repetition error. This helps to run CV with many repetitions using models which do not always converge like `maxnet()`, `gamm()` or `svm()`. 
  
## Bugfixes
  * Size of example data set `ecuador` has been adjusted to avoid exact duplicates of partitions when using `partition_kmeans()`. 
  

# sperrorest 2.0.1 (20-Jul-2017)

## Bugfixes
  * Fixes a bug which caused equal importance of all predictors when performing permutation-based variable importance assessment


# sperrorest 2.0.0 (12-Jun-2017)

## Major
  * integration of `parsperrorest()` into `sperrorest()`. 
  * by default, `sperrorest()` now runs in parallel using all available cores. 
  * `runfolds()` and `runreps()` are now doing the heavy lifting in the background. All modes are now running on the same code base. Before, all parallel modes were running on different code implementations. 
  * function and argument name changes to 'snake_case'
  
## Features
  * new (parallel) modes: 
    * `apply`: calls `pbmclapply()` on Unix and `pbapply()` on Windows.
    * `future`: calls `future_lapply()` with various `future` options (`multiprocess`, `multicore`, etc.). 
    * `foreach`: `foreach()` with various `future` options (`multiprocess`, `multicore`, etc.). Default option to `cluster`. This is also the overall default mode for `sperrorest()`.
    * `sequential`: sequential execution using `future` backend.
  * RMSE instead of MSE as error measure
  * You can now pass also single values to `repetition` argument of `sperrorest()`. Specifying a range like `repetition = 1:10` will also stay valid. 
  * New vignette `sperrorest::parallel-modes` comparing the various parallel modes.
  * New vignette `sperrorest::custom-pred-and-model-functions` explaining why and how custom defined model and predict functions are needed for some model setups.
    
## Misc
  * Limit workers to number of repetitions if number of cores > number of repetitions. This ensures that no unnecessary workers are started and increases robustness of parallel execuction.
  * documentation improvements.
  * `do_try` argument has been removed.
  * `error.fold`, `error.rep` and `err.train` arguments have been removed because they are all calculated by default now.

## Bugfixes
  * partial matching of arguments
  * account for factor levels only present in test data but missing in training data. Previously, {sperrorest} errored during the predict step when this occurred. Now, this is accounted for and an informative message is given. 

# sperrorest 1.0.0 (08-Mar-2017)

## New features
  * add `parsperrorest()`: This function lets you execute `sperrorest()` in parallel. It includes two modes (`par.mode = 1` and `par.mode = 2`) which use different   parallelization approaches in the background. See `?parsperrorest()` for more details.
  
  * add `partition.factor.cv()`: This resampling method enables partitioning based 
  on a given factor variable. This can be used, for example, to resample 
  agricultural data, that is grouped by fields, at the agricultural field level 
  in order to preserve spatial autocorrelation within fields.
  
  * `sperrorest()` and `parsperrorest()`: Add `benchmark` item to returned object giving information about execution time, used cores and other system details. 
  
Changes to functions: 
  * {sperrorest}(): Change argument naming. `err.unpooled` is now `error.fold` and `err.pooled` is now `error.rep`
  
  * `sperrorest()` and `parsperrorest()`: Change order and naming of returned object
      - class `sperrorestpoolederror` is now `sperrorestreperror`
      - returned {sperrorest} list is now ordered as follows: 
           1. error.rep
           2. error.fold
           3. importance
           4. benchmarks
           5. package.version  

## Package related
  * add package NEWS
  
  * add package vignette -> `vignette("sperrorest-vignette", package = "sperrorest")`
  
  * package is now ByteCompiled
  
  * Github repo of {sperrorest} now at 
  [https://github.com/giscience-fsu/sperrorest/](https://github.com/giscience-fsu/sperrorest/)
  
# sperrorest 0.2-1 (19 June 2012)

* First release on CRAN

# sperrorest 0.2-0 (19 June 2012)

* last pre-release version
* replaced Stoyan's data set with Jannes Muenchow's data, adapted examples


# sperrorest 0.1-5 (1 Mar 2012)

* made training set estimation optional
* robustified code using try()


# sperrorest 0.1-2 (29 Jan 2012)

* internal release 0.1-2
* some bug fixes, e.g. in err.* functions
* improved support of pooled versus unpooled error estimation
* changed some argument names
* this version was used for Angie's analyses

# sperrorest 0.1-1 (29 Dec 2011)

* built internal release 0.1-1

# sperrorest 0.1

* general code development (2009 - 2011)
* package project and documentation created (Oct-Dec 2011)
