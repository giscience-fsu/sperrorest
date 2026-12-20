# Contributing to sperrorest

Development uses normal R package tools. Start with the
[architecture guide](ARCHITECTURE.md), which traces an experiment from
resampling through assessment. Use the
[source navigation index](dev-notes/source-index.md) and
[function inventory](dev-notes/function-inventory.tsv) to find a module
or definition. [Development resources](DEVELOPMENT.md) links to the
archive schema, tutorial guidance and data preparation.

## Set up a local checkout

Use R 4.1 or later and install the dependencies listed in
[DESCRIPTION](DESCRIPTION) into a development library. The package can
load without its suggested modelling, spatial plotting or monitoring
packages. Install the suggestions needed by the part you change.
Use `pkgload::load_all()` for source development, testthat 3.2 or later
for the test suite, and roxygen2 7.3.2 to regenerate help and NAMESPACE
from their authoritative source. Pandoc, knitr and rmarkdown are needed
when rendering vignettes. Full reference-manual generation also uses a
LaTeX installation. Windows worker verification uses
`future::multisession` in a fresh R process.

For a checkout with the relevant dependencies already installed, run the
following from the repository root in an R session:

```r
pkgload::load_all()
# Run a focused test while modifying a particular subsystem.
testthat::test_file("tests/testthat/test-validation-runner.R")
# Regenerate help and namespace only when their roxygen sources change.
# roxygen2::roxygenise()
```

Use the designated development branch. Preserve other contributors'
working changes and obtain approval before modifying a public interface
or serialized representation. Leave changes unstaged unless the
maintainer authorizes a commit, and obtain separate authorization for a
push or publication. Keep private research materials and development
records out of the public tree.

## Organize and document source

Keep the flat `R/` directory and use lowercase, hyphen-separated filenames
beginning with the relevant subsystem, such as `prediction-records.R`.
Group operations that implement the same responsibility. Keep
independently substantial algorithms in separate files. Use `-utils.R`
only for subsidiary functions with a shared subsystem.

Start every file with a brief explanation of its responsibility, how
developers enter the module and what other components it serves.
Place a meaningful header immediately above every named function,
including local helpers and S3 methods. Public roxygen counts if it
explains responsibility as well as arguments. A private helper usually
needs an ordinary comment. Add details about inputs, return shape, units,
row ordering, RNG scope and side effects where these matter to a caller.
Use inline comments for numerical decisions and nonobvious indexing.
Keep error and warning conditions visible unless there is a documented
reason to handle them differently.
Identify an archived format by the fields or behavior it preserves.
Use the [developer documentation](DEVELOPMENT.md) for supporting technical resources.

Write explicit braces around conditional statements and loops in new
code. Keep optional backends behind namespace checks. Keep help examples
short and use [the vignette style guide](dev-notes/vignette-style-guide.md)
when revising tutorial material. Cite primary scientific work in roxygen
and tutorial prose, including the target-weighted cross-validation paper
where it supplies the method. Distinguish software and implementation
references from methodological attribution. Keep DOI, publication status
and author information consistent with the bibliography and
`inst/CITATION`.

## Protect the scientific interpretation

Keep observation identity distinct from task occurrences and backend row
positions. Preserve ordered draws, including duplicate bootstrap draws,
and keep planned, supplied and reported effective training membership
distinct. Check spatial units before interpreting distances. Keep
observation IDs, geometry and the assessment response out of model
predictors unless scientifically intended and explicitly appropriate.

Select and tune a procedure inside each outer training set. When
cross-fitting weights, keep repeated observations together in both the
classifier evaluation and any inner tuning. Model-fitting weights and
assessment weights belong to different operations. Preserve the expected
assessment population and report metric-specific missing mass. For new
metrics, write down the estimand and normalization before implementing the
calculation. Test against an independent numerical result with unequal
mass and missing predictions.

Keep stable scientific identifiers separate from execution-attempt and
environment details. Avoid collecting unnecessary data, credentials or
private paths. Recheck persisted data and provenance before reuse. When a
schema must evolve, document which old versions remain readable and cover
them with focused tests. Check assumptions before changing protected
invariants, legacy dispatch or an archived representation.

## Verify at the appropriate scale

From the repository root, run the base-R
[source documentation audit](dev-notes/audit-source-documentation.R):

```sh
Rscript dev-notes/audit-source-documentation.R
Rscript dev-notes/audit-source-documentation.R --write
```

The first command reports gaps without changing files. Run the second after
reviewing findings to refresh function line numbers, the cross-subsystem
call index and the line links in the source navigation index. The audit
distinguishes ordinary descriptions and roxygen prose from registration or
parameter tags alone. Read the flagged headers in context and check that
the explanations are accurate.

Run tests for the changed behavior under `tests/testthat`. For example,
after `pkgload::load_all()`, run
`testthat::test_file("tests/testthat/test-validation-runner.R")` for a
specific runner change. Add or update focused tests for failures, missing
values, degenerate cases and the intended scientific calculation.
Use a fresh worker session when changing transport, RNG or namespace
loading. For persistence changes, exercise relevant interruption, resume,
invalidation, duplicate-record, corruption and concurrent Windows cases.
Check that serial and parallel execution agree where the learning
procedure controls randomness. Keep regression assertions and backend audits out of visible
tutorial examples.

- **Targeted verification.** Match checks to the change. For documentation
  and source moves, check parsed function definitions and initialization,
  namespace registration, generated help and source loading.
- **Integration verification.** Exercise interacting subsystems when
  behavior changes across their interfaces. Reuse earlier optional-backend,
  numerical and archival results when their inputs and implementation
  remain unchanged.
- **Release verification.** Use the installed package tests from a checked
  source archive as primary evidence. Include executable vignettes and the
  PDF manual in the final full check. Run a second complete suite only
  when it exercises meaningfully different behavior.

Record commands, versions, timings, skips and unresolved limitations.
See [the architecture guide](ARCHITECTURE.md) for the invariants behind
representative subsystem tests.
