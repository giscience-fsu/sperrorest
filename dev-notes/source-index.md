# R source navigation

Find a module by the work it performs. The function inventory lists the current source path and enclosing function for each definition.

## Observation data and spatial distances

- [registry-distances.R](../R/registry-distances.R#L11) — Check CRS compatibility and compute metric distances between registry positions. Neighbour queries retain occurrence order to break ties and support repeated training draws. The planar primitive returns distances in the input coordinate units.
- [registry-observations.R](../R/registry-observations.R#L8) — Construct identity-preserving views of ordinary and spatial observations. Native objects retain their geometry, while attribute and coordinate views serve model inputs and spatial descriptors.

## Design, task populations and membership

- [design-data-sources.R](../R/design-data-sources.R#L6) — Normalize user declarations about data origin, licensing and preparation for inclusion in design and reproducibility records.
- [design-inspection.R](../R/design-inspection.R#L43) — Join ordered split memberships back to observations for plots or downstream inspection, retaining native geometry when available. Expand requested split roles in occurrence order and link held-out rows to their task IDs.
- [design-partition-membership.R](../R/design-partition-membership.R#L6) — Expose selected split memberships with observation IDs and occurrence order for review and interchange.
- [design-provenance.R](../R/design-provenance.R#L7) — Record the origin of the partition, compact storage, generation settings and scientific design identity. Preserve earlier fingerprint representations for replay.
- [design-realized-tasks.R](../R/design-realized-tasks.R#L39) — Build a design from model-specific realized membership and transformed inputs recorded during execution. Allow characterization against the actual prediction conditions.
- [design-task-collections.R](../R/design-task-collections.R#L58) — Construct deployment and validation task collections and associate prediction positions with their reference observations. Align downstream quantities by task ID.
- [design-validation.R](../R/design-validation.R#L9) — Build and check validation plans from ordered training and test draws. Keep display labels separate from the keys used to associate tasks and predictions. Recompute validation design keys and check serialized design contents. Split access may expand a single compact membership on demand.

## Spatial validation designs

- [resampling-buffered-lmo-membership.R](../R/resampling-buffered-lmo-membership.R#L7) — Validate group membership and apply the union of guarded exclusions in a held-out group subject to the training-size floor.
- [resampling-buffered-lmo.R](../R/resampling-buffered-lmo.R#L54) — Build fixed and target-buffered leave-many-out designs using explicit or replayable groups. Each group shares one training set.
- [resampling-buffered-loo-membership.R](../R/resampling-buffered-loo-membership.R#L7) — Select retained training positions and record guard radii for each held-out observation. Keep assigned exclusions distinct from realized nearest-training distances.
- [resampling-buffered-loo.R](../R/resampling-buffered-loo.R#L49) — Build fixed and target-buffered leave-one-out designs with distance constraints and stable held-out identities.
- [resampling-buffered-repetitions.R](../R/resampling-buffered-repetitions.R#L11) — Generate balanced held-out repetitions and assign stratified target distances without altering the established one-repetition path.
- [resampling-cast-membership.R](../R/resampling-cast-membership.R#L7) — Convert CAST inputs and returned indices to checked observation positions and record which target and training data the backend received.
- [resampling-cast.R](../R/resampling-cast.R#L72) — Adapt CAST nearest-neighbour distance matching to validation plans while recording the options that produced the folds.
- [resampling-distribution-candidates.R](../R/resampling-distribution-candidates.R#L7) — Index tied guard thresholds and retrieve common training distances at selected ranks.
- [resampling-distribution-design.R](../R/resampling-distribution-design.R#L7) — Stream attainable guard candidates and construct the selected compact memberships.
- [resampling-distribution-matching.R](../R/resampling-distribution-matching.R#L7) — Minimize pooled nearest-training distance mismatch by assignment or coordinate descent.
- [resampling-target-distances.R](../R/resampling-target-distances.R#L6) — Compute deployment distance distributions and assign desired distances for target-informed resampling.

## Task descriptors

- [descriptor-categorical-support.R](../R/descriptor-categorical-support.R#L6) — Report empirical comparisons of categorical levels and advisory support diagnostics without assigning outcome-model weights.
- [descriptor-characterization.R](../R/descriptor-characterization.R#L78) — Evaluate the same descriptor definitions on validation or deployment tasks. Keep results keyed to occurrence IDs and attach their input provenance.
- [descriptor-dependencies.R](../R/descriptor-dependencies.R#L7) — Identify which data and membership changes can invalidate each descriptor rather than treating every model-side change alike.
- [descriptor-feature-dissimilarity.R](../R/descriptor-feature-dissimilarity.R#L7) — Compute dissimilarities in predictor space with explicit preprocessing and variable types so task populations can be compared on the same scale.
- [descriptor-feature-distance.R](../R/descriptor-feature-distance.R#L68) — Apply a shared predictor-space distance definition to task locations and their training reference sets.
- [descriptor-inspection.R](../R/descriptor-inspection.R#L27) — List available task descriptor columns together with their attachment and metadata so weighting inputs can be chosen explicitly.
- [descriptor-provenance.R](../R/descriptor-provenance.R#L6) — Record descriptor definitions and their inputs so stored columns can be checked before being reused.
- [descriptor-semivariogram.R](../R/descriptor-semivariogram.R#L56) — Derive task descriptors from a declared reference semivariogram and metric distances, with explicit model parameters.
- [descriptor-spatial-sampling.R](../R/descriptor-spatial-sampling.R#L35) — Summarize local prediction geometry through neighbour distances, density and angular coverage in the task reference sample.
- [descriptor-specifications.R](../R/descriptor-specifications.R#L31) — Define reusable specifications for descriptors of a prediction location and its reference sample.
- [descriptor-task-batches.R](../R/descriptor-task-batches.R#L7) — Represent shared reference sets and task positions so characterization can work in batches without copying training tables for individual tasks.

## Distribution shift diagnostics

- [shift-diagnostics.R](../R/shift-diagnostics.R#L115) — Compare marginal descriptor distributions using normalized validation and deployment mass, with several weighting alternatives on common descriptor scales.
- [shift-domain.R](../R/shift-domain.R#L6) — Prepare shared domain data and masses for diagnostics that compare validation and deployment descriptor distributions.
- [shift-inputs.R](../R/shift-inputs.R#L7) — Check and align descriptor and weight inputs to shared validation and deployment populations before diagnostics or weighting.
- [shift-multivariate.R](../R/shift-multivariate.R#L80) — Compare joint distributions using binned summaries, distances and domain-classifier diagnostics independently of outcome-model fitting.
- [shift-pca.R](../R/shift-pca.R#L7) — Build a common PCA projection for multivariate shift diagnostics so the domains are evaluated on identical axes.
- [shift-statistics.R](../R/shift-statistics.R#L6) — Compute weighted marginal distributions and discrepancies, including Wasserstein distance for numeric descriptors.

## Assessment weighting

- [weighting-calibration-features.R](../R/weighting-calibration-features.R#L6) — Translate descriptor targets into constraint columns and identify when target support is absent from validation tasks.
- [weighting-calibration-selection.R](../R/weighting-calibration-selection.R#L8) — Screen calibration descriptors against a common validation and deployment population.
- [weighting-calibration-solver.R](../R/weighting-calibration-solver.R#L10) — Solve calibration constraints with explicit mass limits, convergence checks and diagnostics for infeasible targets.
- [weighting-calibration.R](../R/weighting-calibration.R#L50) — Provide uniform and calibration weights using selected descriptor constraints and assessment mass. Keep outcomes out of the weighting calculation.
- [weighting-compatibility.R](../R/weighting-compatibility.R#L10) — Determine whether a descriptor-based weighting solution describes the task conditions represented by retained predictions.
- [weighting-density-ratio-backends.R](../R/weighting-density-ratio-backends.R#L6) — Adapt logistic, penalized logistic and smooth domain classifiers, including grouped inner tuning where relevant.
- [weighting-density-ratio-diagnostics.R](../R/weighting-density-ratio-diagnostics.R#L7) — Summarize domain probabilities and classifier performance, with diagnostics that retain the distinction between probability and density-ratio quality.
- [weighting-density-ratio-fitting.R](../R/weighting-density-ratio-fitting.R#L6) — Make group-preserving cross-fitting partitions and fit domain classifiers with the appropriate case weights and preprocessing.
- [weighting-density-ratio.R](../R/weighting-density-ratio.R#L161) — Estimate task density ratios from domain probabilities, with prior correction, keyed cross-fitting and normalized assessment masses.
- [weighting-regularization-methods.R](../R/weighting-regularization-methods.R#L6) — Calculate shrinkage paths, truncation and concentration-based regularization on the specified validation population.
- [weighting-regularization.R](../R/weighting-regularization.R#L71) — Recompute existing assessment weights under explicit shrinkage or truncation while retaining the original solution identity and provenance.
- [weighting-results.R](../R/weighting-results.R#L7) — Record assessment multipliers and normalized task masses with compatibility information and task- and site-level concentration.

## Model declarations and input preparation

- [model-inputs.R](../R/model-inputs.R#L12) — Verify transformed training and test inputs and preserve the identities of supplied and effective observations.
- [model-predictions.R](../R/model-predictions.R#L10) — Convert adapter predictions into a normalized prediction schema and check row order, availability and declared prediction type.
- [model-provenance.R](../R/model-provenance.R#L7) — Record model implementation, phase results and transform declarations so prediction records can be verified and reused.
- [model-specification.R](../R/model-specification.R#L124) — Declare learning and prediction functions, preprocessing, fitting options and optional artifact retention for reuse across splits and final fitting.

## Learner adapters and imports

- [adapter-caret-import.R](../R/adapter-caret-import.R#L90) — Adapt caret resampling predictions and settings to the shared prediction import path.
- [adapter-execution.R](../R/adapter-execution.R#L7) — Run preparation, fit, prediction and optional result extraction in declared phases. Capture conditions and separate optional artifact failures from unusable predictions.
- [adapter-mlr3-configuration.R](../R/adapter-mlr3-configuration.R#L9) — Validate and configure optional mlr3 learners and parameters before fitting.
- [adapter-mlr3-import.R](../R/adapter-mlr3-import.R#L62) — Adapt mlr3 prediction and resampling result objects to the shared prediction import path.
- [adapter-mlr3-specification.R](../R/adapter-mlr3-specification.R#L124) — Declare mlr3 learner settings through a model specification while keeping mlr3 an optional dependency.
- [adapter-mlr3.R](../R/adapter-mlr3.R#L6) — Construct training-local mlr3 tasks and adapt fitted learners and predictions to the shared model execution path.
- [adapter-native.R](../R/adapter-native.R#L10) — Call user-supplied training and prediction functions with their declared data representation and argument lists.
- [adapter-tidymodels-import.R](../R/adapter-tidymodels-import.R#L96) — Adapt tidymodels resampling predictions and memberships to the shared prediction import path.

## Validation execution

- [execution-collection.R](../R/execution-collection.R#L6) — Collect verified jobs in the parent and assemble a run with expected coverage, conditions and records independent of arrival order.
- [execution-print.R](../R/execution-print.R#L6) — Provide shared short console previews for run and performance print methods.
- [execution-rng.R](../R/execution-rng.R#L6) — Assign repeatable RNG streams to model and split jobs independently of the worker schedule and restore caller state where required.
- [execution-run-assessment.R](../R/execution-run-assessment.R#L6) — Link validated run records to performance estimation and its expected assessment population.
- [execution-run.R](../R/execution-run.R#L272) — Orchestrate validation jobs, RNG allocation, scheduling, acceptance and optional publication. A scientific job is one model and one split.
- [execution-scheduling.R](../R/execution-scheduling.R#L6) — Group scientific jobs into backend batches and enforce dispatch budgets independently of model identity and publication chunk size.
- [execution-verification.R](../R/execution-verification.R#L6) — Check job plans and returned prediction evidence for consistent model, split, data and scientific fingerprints before reuse.
- [execution-workers.R](../R/execution-workers.R#L8) — Transport executable plans to workers, reuse verified worker-local state and return batches of scientific jobs to the parent.

## Retained predictions

- [prediction-collections.R](../R/prediction-collections.R#L6) — Group records into reusable prediction collections and retain the intended task population even when results are missing.
- [prediction-import.R](../R/prediction-import.R#L106) — Map externally supplied held-out predictions to a verified design while distinguishing declared and original execution information.
- [prediction-membership.R](../R/prediction-membership.R#L7) — Encode and expand ordered realized memberships and retain compatibility with older prediction record versions.
- [prediction-records.R](../R/prediction-records.R#L7) — Construct prediction records that bind raw values, availability, model and split identity, and supplied and effective memberships.
- [prediction-result.R](../R/prediction-result.R#L100) — Construct structured predictions with explicit semantics for point, probability and distributional outputs.
- [prediction-semantics.R](../R/prediction-semantics.R#L6) — Validate prediction types and align auxiliary probabilities, quantiles and intervals with their primary prediction rows.
- [prediction-table.R](../R/prediction-table.R#L45) — Expose keyed prediction rows from native and imported records, optionally selecting training rows or a subset of models and tasks.
- [prediction-verification.R](../R/prediction-verification.R#L7) — Validate retained record structure, response and prediction alignment, and expected membership before downstream assessment.

## Final fitting and deployment

- [deployment-final-fit.R](../R/deployment-final-fit.R#L88) — Fit a declared learning procedure to the complete training population and predict on independent deployment data via the shared adapters.
- [deployment-final-inputs.R](../R/deployment-final-inputs.R#L7) — Prepare and check final fitting and deployment prediction inputs, including response separation and native spatial representations.

## Performance estimation

- [performance-aggregation.R](../R/performance-aggregation.R#L6) — Normalize eligible mass and compute pooled, split or repetition estimands with explicit treatment of missing mass.
- [performance-estimation.R](../R/performance-estimation.R#L327) — Estimate metrics from verified held-out predictions and optional assessment weights or support scenarios.
- [performance-inputs.R](../R/performance-inputs.R#L6) — Prepare the expected and eligible prediction populations, including metric applicability and weight provenance.
- [performance-metrics.R](../R/performance-metrics.R#L6) — Define assessment metrics and weighted calculations for point, binary and ranking predictions.
- [performance-probabilistic-scores.R](../R/performance-probabilistic-scores.R#L6) — Compute scores for predictive distributions using the declared quantities and response scale.
- [performance-probabilistic.R](../R/performance-probabilistic.R#L7) — Select eligible distributional predictions and pair declared probabilities, quantiles and intervals with the correct scoring inputs.
- [performance-support.R](../R/performance-support.R#L10) — Apply measurement-error and change-of-support corrections to pooled assessment moments on the same eligible population.

## Support adjustment

- [support-adjustment.R](../R/support-adjustment.R#L85) — Implement standalone conditional adjustment of summary metrics and validate admissibility without clipping estimates.
- [support-spherical-variance.R](../R/support-spherical-variance.R#L51) — Calculate integrated covariance for declared reference and target supports under a spherical model.

## Persistent execution

- [storage-publication.R](../R/storage-publication.R#L7) — Publish verified prediction chunks and attempt information immutably under a single writer, with checksums and a publication chain.
- [storage-read.R](../R/storage-read.R#L60) — Read a verified partial or complete validation run from disk, including historical snapshot and coverage information.
- [storage-resumption.R](../R/storage-resumption.R#L7) — Recover a published run and determine which jobs may resume or retry after checking design, model and implementation compatibility.
- [storage-verification.R](../R/storage-verification.R#L9) — Verify published chunks and reconstruct the accepted state of a selected publication prefix.

## Read-only monitoring

- [monitoring-dashboard.R](../R/monitoring-dashboard.R#L46) — Poll for new persistent snapshots and display verified progress and estimates through optional Shiny.

## Execution logging and environment records

- [logging-environments.R](../R/logging-environments.R#L7) — Capture and deduplicate computational environments across processes, keeping runtime details separate from scientific identity.
- [logging-events.R](../R/logging-events.R#L6) — Record optional execution events and hook failures without using them to define prediction identities.

## Research metadata and archives

- [reproducibility-export.R](../R/reproducibility-export.R#L44) — Export compatible evidence for independent reassessment, with explicit data and artifact inclusion and content checksums.
- [reproducibility-formats.R](../R/reproducibility-formats.R#L23) — Format scientific reports for console, Markdown and JSON while retaining stable collection types.
- [reproducibility-metadata.R](../R/reproducibility-metadata.R#L5) — Normalize researcher-supplied declarations without treating an unverified declaration as recorded execution history.
- [reproducibility-projection.R](../R/reproducibility-projection.R#L6) — Project run and research metadata into report sections that can be represented consistently across output formats.
- [reproducibility-report.R](../R/reproducibility-report.R#L59) — Assemble a scientific report from a run, compatible assessments and available implementation and environment information.
- [reproducibility-science.R](../R/reproducibility-science.R#L6) — Extract interpretable methodology, coverage and assessment summaries from verified run and assessment records.

## Plots

- [plot-design-split.R](../R/plot-design-split.R#L36) — Draw training, held-out and excluded observations for one split, optionally using the assigned guard radii rather than observed neighbour distances.
- [plot-shift-comparisons.R](../R/plot-shift-comparisons.R#L30) — Prepare comparative balance and weight graphics using the same domain and descriptor metadata as the diagnostics.
- [plot-shift-data.R](../R/plot-shift-data.R#L6) — Prepare marginal diagnostic data including weighted distribution curves and comparable display scales.
- [plot-shift.R](../R/plot-shift.R#L57) — Provide public diagnostic plots for validation and deployment descriptor alignment and weight concentration.

## Compatibility functions

- [legacy-bootstrap.R](../R/legacy-bootstrap.R#L34) — Draw bootstrap samples for existing resampling interfaces.
- [legacy-dispatch.R](../R/legacy-dispatch.R#L8) — Distinguish established callback-style sperrorest calls from modern validation designs and model specifications.
- [legacy-distances.R](../R/legacy-distances.R#L36) — Calculate the distances used by the legacy summaries and attach them to legacy resampling objects.
- [legacy-error-functions.R](../R/legacy-error-functions.R#L46) — Calculate the established legacy error summaries for regression and classification.
- [legacy-execution.R](../R/legacy-execution.R#L256) — Implement the established repeated-resampling execution and result layout used by older sperrorest analysis scripts.
- [legacy-partition-objects.R](../R/legacy-partition-objects.R#L72) — Coerce, validate and display the nested resampling objects used by the legacy interface.
- [legacy-processing.R](../R/legacy-processing.R#L12) — Run legacy folds and repetitions, with callback arguments and result structures expected by historic workflows.
- [legacy-resampling.R](../R/legacy-resampling.R#L55) — Produce the legacy nested train and test list representation and resampling operations used by both established workflows and modern design input.
- [legacy-summary.R](../R/legacy-summary.R#L50) — Summarize and print legacy error, importance and benchmark objects with their established aggregation conventions.
- [legacy-tiles.R](../R/legacy-tiles.R#L28) — Convert legacy tile identifiers and find neighbours for spatial tiling and tile bootstrap.
- [legacy-utils.R](../R/legacy-utils.R#L10) — Support the established execution and resampling paths with input and result helpers.

## Package and dataset help

- [sperrorest-data.R](../R/sperrorest-data.R#L1) — Document the package datasets and their scientific use.
- [sperrorest-package.R](../R/sperrorest-package.R#L1) — Supply the package help overview and its links to supported workflows.
