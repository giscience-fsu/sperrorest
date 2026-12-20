# Scientific reproducibility report schema, version 1

The R result inherits `sperrorest_reproducibility`. Legacy R evidence fields
such as `run_id`, `coverage`, `checks` and `estimates` remain available.
The `scientific` component is the authoritative report for publication.
Console, Markdown and JSON render it without rerunning assessment.
The schema version is separate from the versions of validation designs,
prediction records, estimates, weights and archives.

## JSON contract

The document is a UTF-8 object with the following fields in this order.

| Field | Type and contract |
| --- | --- |
| `schema_version` | Integer, currently 1. |
| `generated_at` | UTC RFC 3339 timestamp recorded once at report creation. |
| `study` | Object with a declaration state, title, description, objectives, creator and analyst records, optional related works, sources, funding, keywords and research-output licence. |
| `prediction_problem` | Response name, declared scientific problem, verified processed-input identity and case count, geometry class, CRS identifier and descriptive names, available input column names, declarations about original sources, and known deployment attachments. |
| `validation` | Generator or partition label, evidence state, optional declared scientific label and rationale, repetitions, fold or replicate counts, anticipated tasks and cases, plan and guard-radius summaries, model-specific coverage and incomplete status. |
| `models` | Object keyed by model entry. Each entry distinguishes modelling declarations, learning-procedure ID, software backend, supplied variables/settings, and reported fit evidence. The training summaries distinguish supplied membership, sets without regard to order, ordered inputs and explicitly reported effective membership. |
| `task_characterization` | Recorded attached descriptor definitions and weighting-source references. These descriptors characterize prediction tasks independently of outcome-model predictors. |
| `weighting` | Objects keyed by model and solution. Each solution describes base masses, counts, task- and case-level Kish ESS and maximum mass shares, plus estimator, overlap and balance evidence where retained. |
| `assessments` | Object keyed by assessment name. One unnamed result is `primary`. Each assessment describes metric definitions, group and missing-prediction rules, result/coverage rows and any support-adjusted results and assumptions. |
| `final_fit` | Optional linked full-data fit summary. The link is checked against the procedure ID. |
| `deployment_predictions` | Optional output schema, input and prediction IDs, counts, recorded execution and link to the final fit. |
| `computation` | Original, import, report and optional archive-export environment evidence, backend, worker evidence, UTC attempts and RNG declaration. Assessment and final-fit/deployment environments accompany their own sections. |
| `evidence` | Stable run and manifest identifiers, publication snapshot if applicable, record-set references and limitations. Archive sidecars also record the archive preparation time. |

Record collections are arrays of objects, including when empty. Keyed
model, solution, assessment and descriptor collections are objects.
Documented vector collections such as available, specified, supplied and
selected predictors, descriptor names, keywords, linked model names and
RNG kinds are arrays for zero, one or multiple values. A status object
can mark an inapplicable import, fit or deployment. Scalar fields such
as response, timestamp, estimate and count retain their scalar encoding.
Unavailable scalar values are null or are absent from an optional object.
Metrics retain their status alongside numeric zero, finite estimates and
null for undefined or unavailable numerical results.
Numbers are emitted with 17 significant digits for binary64 round trips
with a suitable reader. The serializer checks JSON syntax and validates the
required top-level fields, timestamp and schema version before writing.

The evidence states describe the source of a fact. **Verified** denotes
a package correspondence or integrity check. **Recorded** denotes
evidence captured by an operation or supplied as a retained artifact with
its scope identified. **Declared** denotes statements supplied by the
researcher. **Derived** denotes summaries obtained from those inputs.
**Unknown** and **not applicable** distinguish missing and irrelevant
evidence. The older R status field retains its existing labels for
compatibility. Missing historical clocks remain unknown.

## Scientific boundaries

Case-level Kish ESS sums normalized task mass within case before taking
the reciprocal of the sum of squared shares. Task-level ESS applies the
same calculation to individual task shares. The concentration summaries
cover eligible rows of the supplied weight solution. Positively weighted
cases are counted separately from eligible cases. Metric-specific selection
and retained mass can further restrict an assessment. Both ESS values
describe concentration. They are separate from independent sample counts.
Unsupported deployment mass from marginal calibration cells is a solver
diagnostic. Joint-bin support and geographic overlap require their own
verified definitions and remain uncomputed by the report.

Where the retained assessment recorded the required variance terms, the
two named ratios have numerators equal to target-support variance. Their
denominators are observed-reference variance and latent-reference variance,
respectively. Latent-reference variance is the recorded observed variance
minus retained measurement-error variance under the declared assumptions.
Tier 1 adjusts measurement error. Tier 2 also addresses a change in support.
Raw comparators, eligibility, weights and adjusted estimates keep their
recorded scope. The report introduces no estimator or additional model fit.

## Privacy and transport

The portable document projects known evidence fields and avoids raw case
and task identifiers, response values, coordinates, process identities,
machine paths, arbitrary call representations, external pointers and
executable objects. It replaces common local-path and credential patterns
in text. Source HTTP locators can be reported when they have no query,
fragment or credentials. Markdown text is escaped. Usernames are not
collected. Explicit study authors and analysts are publication declarations.
Review all free text, formulas, column names and supplementary materials
for sensitive context before disclosure.

Source locators and their optional checksums describe original resources.
The processed-input fingerprint describes the actual analysis input
registered with the run. Neither a checksum nor recorded software versions
archive a data source or executable environment by themselves.

Archives retain evidence version 1 and its original reassessment objects.
New sidecars are `report.md` and `report.json`. Both appear in
`checksums.csv`, together with the existing text, RDS and any assessment
tables. For a named list of assessments, CSV prefixes are
`assessment-1-`, `assessment-2-` and so forth, in supplied order.
Archive paths are relative to the enclosing directory. Explicit artifact
selection can add `final-fit.rds` or `deployment-predictions.rds`.
Portable report projection leaves the exact underlying evidence untouched.
Even the compact RDS can contain held-out responses and case identities.
Verify checksums and load RDS and fitted objects only from a producer you
trust. A correctly redacted report does not anonymize the archive.
