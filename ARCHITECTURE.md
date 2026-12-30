# sperrorest architecture

This guide is for R developers working on spatial and deployment-oriented
validation. Start with the overview and worked example. Use the
[source navigation index](dev-notes/source-index.md) to find implementation
files and the [function inventory](dev-notes/function-inventory.tsv) to
locate individual definitions. See [Contributing](CONTRIBUTING.md) for
development and verification practices.

## The five-minute overview

sperrorest assesses a **learning procedure** under a specified collection of
prediction conditions. A procedure can include transformations, feature
selection and tuning, all repeated within the appropriate training sample.
An outer split identifies the observations available to train the procedure
and the observations to predict. It does not characterize the final model
trained on the full sample.

Three separations shape the implementation.

1. **Design and fitting.** A design records what would be held out before
   any outcome model runs. Descriptors such as distance to training data or
   similarity in predictor space can be examined for the planned design
   or for a deployment population without fitting outcome models.
2. **Raw predictions and assessment.** Predictions and observed responses
   are retained with their occurrence keys. The same predictions can be
   assessed with several metrics, aggregation schemes and assessment
   masses. Assessment weights do not enter model fitting. Fit weights are
   an independent model input.
3. **Scientific and operational records.** Scientific identifiers describe
   data, realized partitions, model declarations and predictions. Attempt
   identifiers, process information, checkpoint numbers and elapsed times
   describe how computing took place. They must not make identical
   prediction records scientifically distinct.

For deployment-oriented assessment, descriptor-based weighting changes the
relative frequency of retained validation tasks in the estimated loss.
Support adjustment addresses a different question about measurement error
or spatial support in the outcome used for scoring. Neither procedure can
supply absent predictions. Consequently an assessment records intended and
retained mass, compatibility decisions, and where a statistic is undefined.

This is a conceptual dependency diagram. An arrow leads from information
produced upstream to a component that consumes it.

```mermaid
flowchart TD
    Registry["Observations and geometry"] --> Design["Validation and deployment tasks"]
    Design --> Descriptors["Task descriptors"]
    Descriptors --> Shift["Distribution diagnostics"]
    Descriptors --> Weight["Assessment weights"]
    Design --> Execute["Model execution and RNG streams"]
    Specifications["Model specifications and adapters"] --> Execute
    Specifications --> Final["Final fitting and deployment"]
    Execute --> Predictions["Verified prediction records"]
    Imports["External prediction adapters"] --> Predictions
    Predictions --> Realized["Model-specific realized task design"]
    Realized --> Descriptors
    Execute --> Storage["Durable checkpoints"]
    Storage --> Monitor["Verified snapshot reader and monitor"]
    Monitor --> Assessment["Performance assessment"]
    Predictions --> Assessment
    Weight --> Assessment
    Support["Declared support and variance information"] --> Assessment
    Assessment --> Report["Reports and reassessment exports"]
    Predictions --> Report
    Final --> Report
```

The backward-looking arrow from retained predictions through realized task
design to descriptors enables reassessment after transformations change
prediction conditions. It does not cause another fit.

## Walkthrough with four sites

Take observations `A` through `D` on a local coordinate grid. Hold out the first
two together and train on the last two. Keeping the validation membership
explicit makes this small workflow easy to trace.

```r
sites <- data.frame(site = LETTERS[1:4], east = c(0, 100, 300, 450),
                    north = c(0, 50, 30, 80), response = c(6, 8, 11, 13))
outer <- validation_design(
  sites, coords = c("east", "north"), id = "site",
  partitions = list(west = list(train = 3:4, test = 1:2))
)
split_membership(outer, roles = "test")
spec <- model_spec(stats::lm, formula = response ~ east)
run <- run_validation(outer, spec, response = "response", seed = 41L)
prediction_table(run)
estimate_performance(run, metrics = "rmse")
```

`observation_registry()` retains the native table, typed attributes and XY
columns in input order. A stable key such as `"A"` identifies the same
site across repeated splits. The internal design builder checks that
`3:4` and `1:2` are ordered positions in that table, with no overlap under
the default held-out policy. It records `n_train = 2L`, `n_test = 2L`,
and `first_task = 1` for the split. The display label `west` is separate
from the machine-generated split key.

The runner enumerates one scientific job for the single model and split,
and sends the training occurrences for `C` and `D` to the native adapter.
It supplies the predictor `east` for `A` and `B` independently. The
collector validates the returned values against the occurrence keys and
constructs a collection expecting both assessment tasks. The design never
drops a row just because a fit failed. The complete result scores
`sqrt(mean((prediction - response)^2))` under the unweighted default.
The same records and two expected tasks would remain identifiable if one
prediction were missing, with the missing mass reflected in the assessment.

The workflow uses an arbitrary small coordinate grid and illustrates
execution rather than model adequacy. Distance-based characterization
would require a suitable declared CRS and uses metres internally.

## Reading the runtime path

The public entry points are `validation_design()`, spatial design generators,
`model_spec()`, `run_validation()` and `estimate_performance()`. Below are
the principal calls for an ordinary modern run. The native and mlr3
adapters supply functions looked up at runtime, so the static function
inventory cannot recover all calls.

```mermaid
sequenceDiagram
    participant U as run_validation
    participant P as validation_execution_plan
    participant D as dispatch_validation
    participant J as validation_job
    participant A as execute_model_split
    participant C as accept_validation_job
    U->>P: Verify design and declarations, allocate split streams
    U->>D: Supply plan and execution options
    loop Each model and split in the dispatch budget
        D->>J: Execute locally or on a worker via validation_job_result
        J->>A: Prepare training, fit and predict with the selected adapter
        A-->>J: Values, membership, phases and optional artifacts
        J-->>D: Scientific job result
        D->>C: Receive and verify returned result
    end
    D-->>U: finish_validation_run assembles model collections
```

The sequence omits intermediary calls `dispatch_validation_jobs()` and
`receive_validation_job()`. The parallel path uses
`schedule_validation_futures()` and `validation_worker_batch()`. Workers
reconstruct a verified plan from transported data and explicitly discovered
callback globals. The parent is the only collector. It checks declarations
and predictions before publication, associates failures with expected jobs
and detects contradictory returns. The finished run groups records by model,
independent of arrival order. Artifacts have a separate retention policy
and can fail independently of raw predictions.

`with_validation_rng()` scopes RNG changes. The scientific execution
manifest is a versioned list of verified data, model and RNG declarations.
It is prepared before dispatch and underlies worker verification, records
and resume checks. Stream allocation is based on the scientific jobs, so
batch size and worker arrival do not choose their streams. Callbacks that
use uncontrolled randomness, external resources or independent threads
still need explicit consideration. Logging records phases, conditions and
environments without redefining data or prediction identity.

## Objects, indexing and lifecycles

The structures below show representative fields. Fingerprints and variable
names in these examples are abbreviated. These lists describe the
implementation and should be created through constructors or read through
the public accessors. In particular, changing a keyed field without
recomputing the relevant verified identity creates an inconsistent object.

| Object | Construction and representative fields | Invariants and consumers |
| --- | --- | --- |
| Observation registry | Internal `observation_registry()` returns `list(obs_id = c("A", "B", "C", "D"), id_scope = NULL, attributes = ..., xy = ..., crs = ..., native = ..., coord_names = ...)`. | Registry positions are one-based in original order. Explicit IDs are unique. Generated IDs are meaningful within the registry's own scope. `xy = NULL` represents an ordinary nonspatial dataset. |
| Validation design (`sperrorestdesign`) | Public constructors call `new_validation_design()`. Fields include `registry`, `partitions`, `repetitions`, `splits`, `tasks`, `identity`, `policy`, `support`, `descriptors` and `provenance`. | `partitions[[r]][[s]]` is the authoritative train and test draw list. Repetition and split tables index it. A compact training complement expands in registry order. Ordered explicit draws preserve multiplicity. `validate_validation_design()` reconstructs and checks identities before reuse. |
| Deployment population (`sperrorestdeployment`) | `deployment_task()` keeps the training `registry`, prediction `locations`, `membership`, `tasks` and attached `descriptors`. | Each deployment task is paired with a specified reference sample and base mass. Deployment need not have an observed response. |
| Descriptors (`sperrorest_characterization`) | `characterize_tasks()` returns `list(values = data.frame(task_id = ..., distance = ...), columns = ..., provenance = ...)`. | Value rows identify the intended task. Metadata records definitions, units and missingness. An attachment has a verified source and descriptor identity. |
| Model declaration (`sperrorest_model_spec`) | `model_spec()` records fitting and prediction operations, arguments, selectors, metadata, optional preprocessing and artifact retention. `model_spec_mlr3()` supplies the mlr3 variant. | Model specification identity records inspectable configuration and flags opaque settings. Artifact retention is separate. This does not certify external dependencies or closures equivalently implemented. |
| Raw output and prediction record | `prediction_result()` constructs a `sperrorestprediction` and declares primary values, metadata and auxiliary outputs. `new_prediction_record()` creates the internal `sperrorest_prediction_record` with `split`, `membership`, `phases`, `batches` and `record_id`. | The record retains every expected held-out task, even if not returned. Typed padding distinguishes missing values and preserves alignment. Optional training predictions occupy a separate role. Older encoding versions are still checked. |
| Collection and run (`sperrorest_prediction_collection`, `sperrorestrun`) | `new_prediction_collection()` accepts verified records; `build_prediction_collection()` assembles them. Collection fields include `expected_tasks`, `coverage`, `records` and `identity`. `finish_validation_run()` returns a `sperrorestrun` with `design`, `manifest`, model-specific `predictions`, `phases` and separately retained operational data. | Coverage distinguishes recorded splits, returned task rows and available values. Model-specific collections reassemble against the full intended design, including after interrupted runs. |
| Weights (`sperrorestweights`) | `weight_uniform()`, `weight_calibration()`, `weight_density_ratio()` or `regularize_weights()` produce `weights`, `status`, `mass_summary`, `settings`, `fit`, `residuals` and `provenance`. | Task IDs anchor multipliers, weighted mass and normalization to their specific population and descriptor inputs. Solution status distinguishes a usable solution from infeasibility or insufficient support. |
| Assessment | `estimate_performance()` returns `sperrorestperformance` for a collection or `sperrorest_run_performance` for a run. Results contain estimates and coverage and can contain support-adjusted estimates. | Every requested metric has its own eligible population. The run result retains per-model assessments alongside combined tables. |
| Final model and deployment predictions | `fit_model()` returns a `sperrorest_fitted_model`. Its `predict()` method returns a `sperrorest_deployment_prediction` with rows, output schema and provenance. | Final fitting repeats the declared learning procedure on all supplied training rows rather than reusing a convenient fold fit. Prediction checks required features, response semantics and independent input rows. |

```mermaid
flowchart LR
    O["Registry with observation IDs"] --> P["Partition with ordered draws"]
    P --> T["Expected split and task keys"]
    T --> J["Fit and predict for a model and split"]
    J --> R["Verified raw record with availability"]
    R --> C["Model-specific collection with expected coverage"]
    C --> A["Reassessment on selected masses and metric"]
    C --> Z["Checkpoint or reassessment archive"]
```

### Glossary

- **Observation** is an original data row identified by its stable key.
  In case-level weighting diagnostics, a **case** means a distinct observation
  identity, irrespective of how often that observation is held out. A
  training draw is an occurrence in an ordered training sample; repeated
  bootstrap draws can refer to the same observation.
- **Prediction task** combines a prediction location and its reference
  training sample. A **task occurrence** is the individual keyed prediction
  row within a split and role. Repeating a site changes the occurrence
  even if a fixed design repeats the same training context.
- **Split** is one ordered pair of training and test draws. A
  **repetition** is a set of such splits under one resampling realization.
- **Planned membership** is the ordered draw list in the design.
  **Supplied membership** identifies what was passed to fitting after
  callback selection and preprocessing. **Reported effective membership**
  is what the learner confirms it used. It can be unknown. Training
  stages use slots in the planned draw list, so duplicate draws remain
  distinguishable after subsetting.
- **Base mass** represents the validation or deployment population before
  reweighting. An assessment **multiplier** changes a validation task's
  base mass. Probabilities normalize the eligible positive mass to one.
  **Expected** and **retained mass** show the effect of selection,
  absent returns and metric-specific eligibility.

## Characterization, diagnostics and weighting

Target-buffered designs order reference sites by their minimum distance to
a held-out group. Complete tie blocks determine the guard ranks at which
the training set can change. One scan establishes attainable endpoints.
Later visits regenerate a single split and compute its nearest-training
distances at requested ranks. Deployment CDF integrals are indexed once,
so coordinate scores depend on the other validation tasks and binary
lookups on the complete deployment support. Equal-mass singleton splits within the
assignment limit use integrated empirical rank costs and linear assignment.
For coordinate descent, compare each active split's distance table with
`candidate_entries` and the cost of one complete sweep with `coordinate_work`.
A large sum of table sizes across splits consumes no shared workspace.
When either limit binds, automatic search scores a shortlist. Rank spacing
is cheap. Hybrid refinement uses group distances and deployment mass at
additional cost. Both retain endpoints and the current guard and score the
entire deployment distribution. A stable shortlist may miss a better guard.
A stable exhaustive sweep rules out single-coordinate improvements within
tolerance. Only assignment certifies a global solution. A work or sweep
limit can interrupt convergence. Store the selected distances in metres
alongside the scaled objective so reconstruction need not enumerate guards
again. Target-buffered LOO appends one fixed
ordinary LOO repetition by default and includes it in the pooled objective.
The ordinary folds exclude only the held-out observation, so coincident sites
can remain in training. Each fold has its own occurrence keys. The explicit
`"quantile_closest"` strategy retains the previous seeded selection. The target-buffered LOO and LMO training
floors are 80% and 70%, respectively. An integer specifies a count. A fraction
is rounded up, subject to the capacity of an ordinary one-out split. For LMO,
the whole test group and any guard exclusions still have to fit under the
size limit. Smaller training sets may make more distances attainable.

`characterization_source()` and `make_task_batch()` create query and
reference views from a validation or deployment object. Descriptors can
summarize training size, neighbour geometry, predictor similarity or
a declared reference semivariogram. Distance calculations check CRS
compatibility and convert planar units or compute spherical distances
where appropriate. One-based reference occurrences and deterministic tie
order matter when a training observation is drawn more than once.
Reference semivariance is a descriptor of the task, not a held-out
response estimate.

For a fitted procedure, `realized_task_design()` can characterize
model-specific training inputs and remap original test tasks to the new
design. It relies on reported membership and transformed inputs.
Weight compatibility checks whether the descriptor's actual inputs were
changed. When a learner cannot verify its effective sample, retain the
distinction between an explicit assumption and confirmed compatibility.

Within `shift-inputs.R`, `prepare_shift_inputs()` aligns selected
descriptors across the two populations. It is also used by weighting.
Marginal diagnostics compare empirical CDFs and weighted proportions.
Joint diagnostics compare common bins, descriptor distances or
cross-fitted domain classification. The calibration path builds
constraints before running its solver, making unsupported deployment
mass and failed balance visible. Density-ratio weighting fits domain
probabilities and converts their odds using the domain priors. Keep
repeated observations together in classifier assessment and any inner
tuning folds. Better domain classification alone does not establish
stable relative mass or improved balance. Task and site Kish ESS describe
concentration of mass, not independent sample size or precision.

### Statistical interpretation of the weights

Let `p_i` be the normalized eligible base mass of validation task `i`,
`q_i` its normalized assessment mass, and `L_i` its held-out prediction
loss. For an additive loss, the pooled estimate is `sum(q_i * L_i)`.
For RMSE, the square root is applied after averaging squared errors.
The target is performance under the deployment task distribution, not
necessarily under the empirical distribution of held-out observations.
Weighting can address a change in the distribution of measured task
descriptors; it cannot establish that the conditional expected loss is
unchanged between validation and deployment or repair absent joint support.

Calibration chooses `q` close to `p` by minimizing relative entropy
`sum(q_i * log(q_i / p_i))`, subject to matching specified deployment
feature means and to normalization. With categorical or binned numeric
features these means are cell proportions. The solver works in log mass
and uses iterative proportional fitting or exponential tilting. The
constraint construction and solver are in `weighting-calibration-features.R`
and `weighting-calibration-solver.R`.

Optional forward screening in `weighting-calibration-selection.R` starts
with mandatory descriptors and uses a quasibinomial classifier to compare
validation and deployment. The same positive-mass complete cases and
encoded terms enter each fit, with half the mass in each domain. Penalized
comparisons scale the rank penalty by the number of eligible validation
cases with distinct IDs. The calibration solver receives only the selected
features. Compatibility and downstream balance checks still use the full
candidate inputs because those descriptors determined eligibility.

Density-ratio weighting instead estimates the deployment-domain probability
`h(t)` from the task descriptors `t`. With effective classifier fitting
priors `pi_V` and `pi_D` for validation and deployment, respectively, the
ratio is `h(t) / (1 - h(t)) * pi_V / pi_D`. The normalized assessment mass
is proportional to the base mass times this ratio. Grouped cross-fitting
keeps repeated occurrences of a case together; prior correction uses the
actual fit-specific priors. See `weighting-density-ratio-diagnostics.R`
for the log-odds calculation.

Task-level Kish ESS is `1 / sum(q_i^2)`. For case-level ESS, first sum
`q_i` over task occurrences sharing an observation ID and then apply the
same formula to these case masses. Neither quantity accounts for spatial
or other dependence between prediction errors.

## Metrics, support and missingness

Performance intake verifies collections and aligns expected tasks, outcomes,
prediction types and task weights. Per-metric eligibility determines
whether a row can contribute. Under strict assessment, positive selected
mass lost to ineligibility makes the corresponding statistic undefined.
Available-case assessment conditions on retained mass and reports losses.
A pooled metric is computed from all retained task rows together.
Record the normalization, treatment of missing mass and aggregation used
by each assessment.
Equal-group and mass-group summaries combine group-specific metrics;
averaging split RMSE values is generally different from a pooled RMSE.

Support adjustment is implemented for specified metrics under documented
measurement-error and change-of-support assumptions. The standalone
functions consume sufficient statistics and variance information. Integrated
assessment resolves support terms by observation or task key, calculates
weighted moments on the same eligible population and invokes the
adjustment calculations. Negative corrected errors or inadmissible
correlations are reported with status. Do not repair them by clipping.
For example, write the noisy reference as `Y = W + E`, where `W` is the
latent reference-support response and `E` is measurement error. Write
`D = W - U`, where `U` is the latent target-support response. Under the
appropriate zero-mean and orthogonality assumptions, Tier 1 subtracts
`Var(E)` from observed MSE; Tier 2 additionally subtracts
`Var(W) - Var(U)`. The latter equals `Var(D) + 2 * Cov(U, D)`, not
necessarily `Var(D)`. These are population moment relationships, not
individual residual corrections. In the integrated assessment, the
moments and assumptions must correspond to the same weighted eligible
population. Consult `support-adjustment.R` and `performance-support.R`
for the metric-specific formulas and admissibility rules. Keep raw
predictions and references available when storing weights, support inputs
and adjusted results. Derive and independently verify weighted support
adjustments for each metric. Applying weights and applying a support
correction need not commute, and residual task-distribution shift may
still affect the result.

Probabilistic assessment instead uses declared quantiles, intervals or
predictive distribution parameters on the recorded response scale.

## Final fitting and external learners

Native model specifications adapt ordinary R functions. The mlr3 adapter
constructs tasks and maps backend rows to ordered occurrences. It clones
a registered or supplied learner, or calls the declared `learner_factory`
under the fit stream. Only the callback and its declared arguments travel
for a factory. Workers discover globals as for other callbacks. They check
the constructed procedure and its declared package dependencies before
forming the training task. Final fitting uses the same path. A factory's
visible syntax and arguments enter its identity. Captured state remains
unverified. Optional model and tuning objects pass a separate transport
check after prediction. Native wrappers for caret or tidymodels can build
and tune models inside the supplied outer-training data. Importing
retained predictions from another ecosystem is a separate workflow.
It establishes their alignment with the design and recognizes declared
provenance, rather than proving the original analysis was leakage-free.

Final fitting uses the same adapter operations on a complete training data
view. Its prediction method verifies required attributes and response
semantics, keeps native geometry where specified, and returns keyed
point or probabilistic output. The learning procedure, final fit and
deployment prediction have separate provenance.

## Checkpoints, monitoring and reproducibility

```mermaid
sequenceDiagram
    participant P as Parent collector
    participant W as Store writer
    participant S as Published chunks
    participant R as read_validation_run
    participant M as monitor_validation
    P->>W: Supply accepted jobs or terminal attempt information
    W->>S: Publish sealed next chunk with previous checksum
    M->>R: Poll and request new durable snapshot
    R->>S: Read and verify selected chain prefix
    R-->>M: Reconstructed run with job coverage
```

The writer publishes complete immutable chunks via same-directory rename.
A lock directory separates writers; readers do not start a fit or claim
that a writer is alive. Resume checks the supplied design, model procedure
and relevant implementation declarations and recovers previously accepted
records. Attempt budgets govern dispatch. An interruption can leave an
intended job without a durable result, which is not the same as a
recorded failure. The optional dashboard plots verified published
snapshots. Available-case results from incomplete runs can be biased
because task availability can depend on dispatch or execution.

Reports combine verified predictions, assessments, normalized research
declarations and available computational information. The scientific
projection drives console, Markdown and JSON output. Export supplies
portable records and integrity checks for independent reassessment;
inclusion of native data and retained artifacts is controlled separately.
Review sensitive response values, identifiers and declared metadata
before sharing. A checksum detects changes in the bytes and does not
establish authorship, scientific validity or reproducibility of the
complete upstream workflow. In particular, repeatable computation does
not establish scientific validity. Record which details were verified,
declared by the analyst or could not be established. Archive enough
information to reassess without refitting and check the data, model
implementation and settings before reuse.

## Legacy implementation

Existing calls to `sperrorest()` without a modern design or model specs
use the legacy path. The familiar nested lists, resampling methods, error
summaries, plotting methods and callback arguments have compatibility
obligations. Some modern design generators accept legacy partition
output as input, but modern assessment and scheduling do not dispatch
through legacy fold execution. See the migration vignette for differences
in error signs, event orientation and aggregation.

## Practical extension points

- **Descriptor.** Supply a descriptor function to `characterize_tasks()`.
  Its inputs include a batch with query and training reference data.
  Return a keyed `values` table and a `columns` table with definitions,
  units and missing-value meaning. Declare which inputs it relies on
  according to the public help. Compare the same definition and
  preprocessing across task populations. Geographic, feature-space and
  covariance-based descriptors can coexist. Keep distance calculations
  separate from descriptor aggregation. Record any reference-model
  provenance with the descriptor, and avoid using held-out responses.
  Comparing descriptors does not require a single difficulty score or
  assume that loss is monotone in a descriptor. Conditional error
  modeling is outside the public interface. Read `descriptor_training_size()`
  for a compact built-in example.
- **Resampling.** A function supplied as `smp_fun` to
  `validation_design()` can produce ordinary train and test membership
  lists. Test ordering, repeated draws, overlap rules and replay before
  working on internal compact membership or identity formats. A new
  spatial generator must verify distance units and report feasibility
  constraints as part of the design.
- **Metric.** The documented custom metric interface in
  `estimate_performance()` accepts an `evaluate(data, mass, args)`
  function and eligibility settings. Use the supplied mass for the
  chosen estimand, and test against independent examples with unequal
  masses and absent predictions. Built-in scoring and adjusted estimators
  use private code and need explicit numerical and compatibility review.
- **Domain classifier.** The documented classifier list for
  `weight_density_ratio()` accepts fit and predict functions. Return
  probabilities for the deployment domain under the actual fitting priors,
  keyed by its supplied row identifiers. Keep grouped evaluation intact
  and test conversion to relative mass independently of predictive accuracy.
- **Learner.** Implement new user workflows through the fitting and
  prediction callbacks in `model_spec()`, optionally returning
  `prediction_result()`. Ensure that inner tuning or preprocessing sees
  only the supplied training rows. Adding a package-owned learner
  adapter requires review of the private operations in
  `adapter-execution.R`, the learner-specific fit and prediction files,
  and their storage and transport behavior. The private adapter list is
  not a public registration API.

### Worked extension: a custom training-size descriptor

The following intentionally simple descriptor reports the number of ordered
training draws (including duplicates). In ordinary use, prefer the existing
`descriptor_training_size()`; the example illustrates the callback interface.
It uses the `outer` design introduced in the four-site walkthrough.

```r
training_draw_count <- function(batch, reference_model = NULL) {
  list(
    values = data.frame(
      task_id = batch$tasks$task_id,
      n_draws = length(batch$reference$obs_id)
    ),
    columns = data.frame(
      column = "n_draws",
      definition = "Number of ordered training draws",
      unit = "count",
      missing = "Always defined"
    )
  )
}
attr(training_draw_count, "sperrorest_dependencies") <- "reference_size"
characterize_tasks(outer, training_draw_count, version = "1")
```

The callback returns one row per task, not one row per reference observation.
The descriptor definition and declared dependencies allow compatibility checks
when training membership changes. Read `descriptor-characterization.R` for
validation of callback outputs and `descriptor-specifications.R` for further
built-in examples.

The [source navigation index](dev-notes/source-index.md) covers every
production R file. The [function inventory](dev-notes/function-inventory.tsv)
includes directly named local functions and syntactic calls to package
functions. The [cross-subsystem call index](dev-notes/cross-subsystem-calls.tsv)
collects callees shared across modules. It cannot infer dynamic dispatch, callback globals, function
values returned by factories or the behavior of optional learners.
