# sperrorest development instructions

Use [CONTRIBUTING.md](CONTRIBUTING.md) for the human-oriented coding,
source documentation and verification standards.
[ARCHITECTURE.md](ARCHITECTURE.md) describes the current implementation.

## Project objectives

Extend the R package sperrorest for spatial and non-spatial model performance assessment, with current development priorities being:

- Weighted cross-validation and target-weighted performance estimation.
- Modular multidimensional prediction-task characterization and distribution-shift diagnostics.
- Standalone and integrated support-adjusted performance estimation.
- Extensible logging and diagnostic interfaces.
- Optional persistent, resumable execution and reproducible provenance across independent R jobs.
- Improved access to observation-level cross-validation results.
- Preservation of backward compatibility.

## Coding conventions

- Write human-readable, maintainable R code with informative comments.
- Follow established package conventions unless explicitly revising them.
- Use explicit braces for conditional statements and loops.
- Prefer small, well-defined functions with clear responsibilities.
- Avoid unnecessary dependencies and global options.
- Preserve existing public interfaces and default behavior.
- Do not silently suppress errors, warnings or invalid results.
- Avoid unrelated refactoring.

## Scientific requirements

- Distinguish model-fitting weights from performance-estimation weights.
- Distinguish observation-level weights from prediction-task-level weights.
- Prevent information leakage between training and validation samples.
- Preserve observation, fold and repetition identifiers throughout processing.
- Explicitly document aggregation and normalization of weighted performance measures.
- Ensure consistent behavior across sequential and parallel execution modes.
- Support Windows-compatible parallelization.

## Additional scientific and architectural requirements

- Treat prediction-task characterization as modular and potentially multidimensional. Spatial distance is one descriptor family, not the universal abstraction. Allow multiple descriptors from geographic, feature-space and covariance-based measures, without requiring a scalar difficulty score or assuming monotonicity with loss.
- Keep low-level distance backends separate from task descriptors and task-level aggregation. Use the same descriptor contracts for validation and deployment; avoid held-out response leakage and record reference-model provenance.
- Distinguish distribution alignment through weighting from observation/prediction support alignment through support adjustment. Support standalone post-hoc correction of externally supplied performance estimates and sufficient statistics following the manuscript, without requiring a validation design or a sperrorest run. Document potential residual bias due to task-distribution shift. Also support integrated adjustment of target-oriented estimators using keyed task records, weights and estimator-specific assumptions.
- Retain raw predictions and observations; store support metadata, adjustment assumptions, weights and adjusted estimates separately. Do not assume that weighting and support adjustment commute or that all metrics admit a per-task correction. Derive and test each weighted support-adjusted estimator against the manuscript and independent numerical references before exposing it.
- Use DEVELOPMENT.md to find supporting technical resources. Keep changes within the currently approved scope.

## Execution architecture and research scope

- Preserve the modern runner based on reusable designs and keyed predictions, and the separate legacy model_fun and pred_fun interface.
- Preserve model specifications for native functions and optional external learners. Keep fitting, preprocessing, feature selection and tuning inside each fold's training data. Track the declared procedure separately from the realized fit, and retain large fitted artifacts only when requested.
- Keep ecosystem dependencies optional. Distinguish learner execution inside a sperrorest design from importing retained external predictions.
- Keep task descriptors, distribution diagnostics, assessment weighting and reusable performance estimation separate. Conditional error modeling is outside the current public scope.

## Scientific documentation and attribution

- For scientifically substantive functionality, cite appropriate academic work in the authoritative roxygen2 documentation and relevant vignettes. Cite Brenning and Suesse's target-weighted cross-validation paper wherever it provides the conceptual or methodological foundation.
- Cite original methodological publications for established algorithms, estimators and diagnostic measures. Label citations to external software separately and identify extensions introduced during sperrorest development.
- Verify bibliographic information and use persistent DOI links where available. Cite only publications that substantively support the documented methodology. Update preprint references to their final published versions when available.
- Use roxygen2 `@references` sections, explanatory citations in `@details` where scientifically useful, and `@seealso` links to related sperrorest functions. Keep bibliographic information consistent across help pages, vignettes, README.md and `inst/CITATION`.
- Add methodological references to source comments where they materially aid understanding of nontrivial mathematical or numerical implementations.
- Regenerate affected Rd files from their authoritative roxygen2 sources, then verify them at the applicable risk-based level. Include them in a standard package check at consolidation or when integration changes warrant it.

## Computational reproducibility and research provenance

- Treat computational and methodological reproducibility as software design objectives. Preserve realized partitions, occurrence keys, model settings, RNG allocations, raw predictions, assessment weights and estimator definitions. Support reassessment of archived predictions without refitting.
- Capture workflow and computational provenance at the appropriate boundaries. Distinguish user declarations, verified evidence and unverifiable external state. Keep scientific identities separate from operational attempts. Capture relevant software and runtime information once per shared context. Allow optional declarations of data sources, versions, persistent identifiers, licences and preprocessing references.
- Provide concise human-readable summaries and interoperable machine-readable exports. Report unavailable predictions, failed computations, missing assessment mass and unresolved reproducibility limitations. Before reuse or resumption, check compatibility of data, model implementation and settings.
- Keep this work proportionate. Reuse shared metadata, fingerprints, compact memberships and established records. Avoid duplicate data, repeated environment introspection, default retention of fitted models, arbitrary environment serialization and collection of credentials or unrelated sensitive settings. Use existing tools for workflow and environment management.
- Computational reproduction alone does not establish methodological correctness or scientific validity.

Schlögl, M., Waltersdorfer, L., Regner, P., Siposova, A., and Brenning, A. (2026). Overcoming barriers to reproducibility in geoscientific data analysis: Challenges and practical implementation strategies. *Environmental Modelling & Software*, 200, 106962. [DOI](https://doi.org/10.1016/j.envsoft.2026.106962) · [Supplementary checklist](https://rexthor.gitlab.io/reproducibility-in-geosciences/checklist.html)

## Persistence and provenance requirements
- Distinguish stable scientific/computational identities from operational job and attempt identifiers. Design versioned, deterministic fingerprints and explicit compatibility checks; do not rely on filenames, timestamps, transient registry scope tokens or row positions alone.
- Keep realized partitions, raw prediction records and downstream estimates independently reusable. Changing weights, metrics, deployment scenarios or support adjustments should not trigger model fitting unless prediction-relevant inputs change.
- Design folds as independently executable units and checkpoint chunks as independently serializable units. Preserve explicit task keys, membership, status, failure conditions and required provenance.
- Keep persistence optional. Use immutable checkpoint files, unique names, validated publication and safe recovery; never append concurrently to a shared result file. Coordinate shared mutable metadata with appropriate locking.
- Aim for split-specific reproducible RNG streams independent of scheduling, worker count and resumption. Document limitations of external model libraries and custom functions.
- When changing execution or storage, select relevant tests for interruption, resume, invalidation, duplicate records, corruption and concurrent Windows execution. Do not silently combine incompatible or conflicting results.
- Before changing identity, storage or scheduling, check the supported serialized formats and execution paths in ARCHITECTURE.md.

## Verification

Apply the targeted, integration and release verification levels in
[CONTRIBUTING.md](CONTRIBUTING.md#verify-at-the-appropriate-scale).
Reuse accepted baseline evidence, run the focused scientific or technical
checks affected by the change, and report limitations and elapsed times.

## Development workflow

- Read DEVELOPMENT.md and the relevant technical documentation before starting development. Follow the agreed scope and flag conflicts for maintainer review.
- Inspect the existing implementation before proposing changes.
- Separate architectural decisions from implementation.
- Obtain maintainer approval for substantive public API changes.
- Keep changes narrowly scoped and reviewable.
- Update roxygen documentation, examples and NEWS.md when appropriate.
- Do not commit or push changes without explicit authorization.
- Record important design decisions in the repository.
- Report modified files, tests performed, unresolved issues and deviations from the agreed plan.

## Git and publication policy

- All development must take place on the designated development branch, never directly on main.
- Leave file modifications uncommitted by default.
- Do not stage files or create commits without explicit maintainer authorization.
- Do not push commits, publish branches or create pull requests without separate, explicit maintainer authorization.
- Authorization to commit does not imply authorization to push.
- Prefer coherent, tested development milestones over frequent minor commits.
- Before a proposed commit, summarize modified files, substantive changes, test results and outstanding issues.
- Never discard or overwrite unrelated maintainer changes.
- Treat the upstream GitHub repository as public. Do not publish preliminary or confidential research materials.

## Editorial review

- Follow [the vignette style guide](dev-notes/vignette-style-guide.md). Editorial authors develop scientific narratives and tutorial design. Technical integration verifies public API use, executable examples, numerical claims, attribution and rendered accessibility.
- Use the Meuse getting-started article as the editorial template. Review desktop and narrow layouts for changes that affect article presentation.
- Keep established legacy URLs and labels. Legacy designation does not imply deprecation. Cite the authoritative preprint or publication, and distinguish it from a discussion page.
- In interoperability tutorials, show one complete outer validation workflow and verify the backend's realized inner membership against sperrorest's ordered split membership.
- Keep provenance and monitoring tutorials separate. Generate monitor screenshots from actual published snapshots and review them for local paths and other sensitive content.
- Give each article one distinct question and keep visible code focused on the user workflow. Put partition audits, assertions and backend state inspection in regression tests or developer scripts. Cover specialized interfaces in reference help.
- For a family-wide editorial review, record each article's disposition, execute the substantive examples, inspect the actual desktop and narrow HTML, and assess each article against the shared editorial checklist.
