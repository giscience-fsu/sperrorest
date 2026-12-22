# sperrorest

<img src="man/figures/logo.png" alt="sperrorest logo" width="120" align="right">

**Spatial and deployment-oriented model validation in R.**

How accurate is a prediction model under the conditions in which it will actually be used? A validation experiment may differ from deployment in training-data geometry, environmental conditions or the spatial support of reference observations. sperrorest helps you investigate these differences and estimate predictive performance accordingly.

[Brenning (2012)](https://doi.org/10.1109/IGARSS.2012.6352393) introduced sperrorest and its spatial cross-validation and bootstrap methods. [Schratz et al. (2019)](https://doi.org/10.1016/j.ecolmodel.2019.06.002) examine how spatial resampling affects hyperparameter tuning and performance assessment.

**Target-weighted cross-validation (TWCV)** is the principal new methodological foundation of version 4. [Brenning and Suesse (2026)](https://arxiv.org/abs/2603.29981) formulate deployment-oriented validation by weighting held-out prediction tasks to represent a specified deployment domain. The package also supports [adjustment for measurement error and change of spatial support](https://doi.org/10.2139/ssrn.7477848).

The version 4 interface separates **validation design**, **model execution** and **performance assessment**. You can compare models on the same partitions, inspect their held-out predictions, and reassess those predictions without refitting.

## What can you do with sperrorest?

- **Design validation experiments.** Use conventional nonspatial CV, spatial blocking, buffered resampling or target-informed designs that approximate deployment prediction distances.
- **Characterize prediction tasks.** Describe geographic training context, predictor values and feature-space distances; diagnose differences between validation and deployment before fitting outcome models.
- **Estimate deployment-oriented performance.** Use calibration or density-ratio weights, inspect empirical overlap and weight concentration, and explore weight regularization. Assessment weights do not change the fitted model.
- **Adjust for reference support.** Reinterpret selected regression metrics under explicit assumptions about measurement error and spatial change of support, including post-hoc adjustment of published summaries.
- **Keep experiments reproducible.** Retain predictions and provenance, resume persistent runs, monitor published results from another R session, and export evidence for independent reassessment.

## Installation

This documentation covers the development version **4.0.0.9000**, which requires R 4.1 or later. The [4.0.0 release](https://github.com/giscience-fsu/sperrorest/releases/tag/v4.0.0) is available on GitHub. Install an available CRAN version with `install.packages("sperrorest")`, or install a local source checkout with `remotes::install_local(".")` at its root. Optional spatial, learner and monitoring features require additional packages.

Existing version 3 calls remain available through `sperrorest()` or explicitly through `sperrorest_legacy()`. See the migration guide before comparing old and new performance summaries.

## A first spatial validation experiment

Can a regression fitted to soil samples predict zinc concentrations in a held-out part of the Meuse floodplain? Form geographical blocks with k-means clustering, fit a regression in the remaining blocks, and assess the held-out predictions.

```r
library(sperrorest)
data("meuse", package = "sp")
meuse$log_zinc <- log(meuse$zinc)

design <- validation_design(
  meuse, coords = c("x", "y"), crs = 28992,
  smp_fun = partition_kmeans,
  smp_args = list(nfold = 5, seed1 = 41)
)
model <- model_spec(stats::lm, formula = log_zinc ~ dist)
run <- run_validation(design, model, seed = 41L)

estimate_performance(run, c("rmse", "mae"))
```

This requires the optional package `sp` for the dataset. Errors refer to natural-log zinc concentrations. The design holds out entire blocks; it does not automatically establish that the resulting prediction tasks represent all locations on a map. The introductory Meuse tutorial explains this distinction.

Use `split_data()` to inspect folds, `plot_validation_split()` to visualize a split, and `prediction_table()` to retrieve the held-out predictions. Other learners can reuse the same design.

## From validation to deployment

Reuse the model specification to apply the same learning procedure to the complete training dataset:

```r
data("meuse.grid", package = "sp")
final_model <- fit_model(model, meuse, coords = c("x", "y"), crs = 28992, seed = 41L)
forecast <- predict(final_model, meuse.grid, coords = c("x", "y"), crs = 28992)
```

Cross-validation assesses the learning procedure, not the particular full-data fitted model. The returned deployment predictions retain row identities. Use `reproducibility_report()` and `export_validation()` to document the experiment and optionally link the final fit and deployment predictions to the validation evidence.

## Ordinary cross-validation without coordinates

Spatial information is optional. For an ordinary data frame, omit `coords` and `crs`:

```r
design <- validation_design(iris, smp_fun = partition_cv,
                            smp_args = list(nfold = 5, seed1 = 41))
model <- model_spec(stats::lm, formula = Sepal.Length ~ Petal.Length)
run <- run_validation(design, model, seed = 41L)
estimate_performance(run, "rmse")
```

Feature-space characterization and target-oriented weighting also work without geography. Geographic descriptors, spatial blocking and spatial maps require coordinates.

## Documentation

Developers can start with the [architecture guide](ARCHITECTURE.md) and
[contribution instructions](CONTRIBUTING.md).

- **Foundations.** [Getting started with spatial cross-validation](vignettes/getting-started.Rmd) uses Meuse soil zinc.
- **Scientific workflow.** The German NO₂ sequence covers [spatial prediction](vignettes/no2-spatial-prediction.Rmd), [validation designs](vignettes/no2-task-gallery.Rmd), [deployment mismatch](vignettes/no2-task-shift.Rmd) and [target-oriented weighting](vignettes/no2-target-weighting.Rmd).
- **Advanced methodology.** Explore [weight regularization](vignettes/no2-weight-regularization.Rmd), [support-adjusted validation](vignettes/support-adjusted-validation.Rmd), [probabilistic NO₂ prediction](vignettes/custom-pred-and-model-functions.Rmd) and [classification of unseen agricultural fields](vignettes/grouped-spatial-classification.Rmd).
- **Practical workflows.** [Reproducible model validation and research compendia](vignettes/reproducible-spatial-validation.Rmd) or [run, monitor and resume validation](vignettes/persistent-validation.Rmd).
- **Interoperability.** Use [mlr3](vignettes/mlr3-interoperability.Rmd), [caret](vignettes/caret-interoperability.Rmd) or [tidymodels](vignettes/tidymodels-interoperability.Rmd) inside spatial validation.
- **Compatibility.** [Migrate from 3.x](vignettes/migration.Rmd) or consult the [historical Maipo case study](vignettes/spatial-modeling-use-case.Rmd).
- The [German NO₂ application in this checkout](dev-notes/no2-application/README.md) documents the external replication workflow using the [TWCV compendium](https://doi.org/10.5281/zenodo.20090837).
- The German NO₂ tutorials load the 200 stations with `data("no2_stations", package = "sperrorest")` and the bundled 2 km GeoTIFF with `terra::rast(system.file("extdata", "no2_grid.tif", package = "sperrorest"))`. See [data sources and licensing](inst/extdata/DATA-LICENSES.md) for attribution and reuse conditions of the bundled teaching datasets.

## Citation and acknowledgements

Use `citation("sperrorest")` to cite the software and choose the methodological references relevant to your analysis.

- Brenning, A. (2012). Spatial cross-validation and bootstrap for the assessment of prediction rules in remote sensing: The R package sperrorest. *IEEE International Geoscience and Remote Sensing Symposium*, 5372–5375. [DOI](https://doi.org/10.1109/IGARSS.2012.6352393)
- Schratz, P., Muenchow, J., Iturritxa, E., Richter, J., & Brenning, A. (2019). Hyperparameter tuning and performance assessment of statistical and machine-learning algorithms using spatial data. *Ecological Modelling*, *406*, 109–120. [DOI](https://doi.org/10.1016/j.ecolmodel.2019.06.002)
- Brenning, A., & Suesse, T. (2026). Aligning Validation with Deployment in Spatial Prediction: Target-Weighted Cross-Validation [Preprint]. arXiv:2603.29981. [DOI](https://doi.org/10.48550/arXiv.2603.29981)
- Brenning, A., & Suesse, T. (2026). Support-adjusted validation metrics in environmental prediction: A minimal-information framework [Preprint]. SSRN. [DOI](https://doi.org/10.2139/ssrn.7477848)

Alexander Brenning led the scientific conception, methodological development, software architecture and verification of sperrorest version 4. The redevelopment involved substantial AI-assisted software engineering using OpenAI ChatGPT and Codex, including implementation, testing, code review and documentation, under the direction and supervision of the maintainer.

Patrick Schratz and Tobias Herrmann are credited as contributors. We acknowledge them and the other contributors to earlier versions for their work on sperrorest.
