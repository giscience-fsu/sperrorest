# Development resources

Deferred for a subsequent iteration: LP-based calibration feasibility
diagnostics. The current weighting estimators and constraints are retained.

Start with [CONTRIBUTING.md](CONTRIBUTING.md) for development and
verification practices and [ARCHITECTURE.md](ARCHITECTURE.md) for the
package's design and invariants.

- Locate implementation files in the [source index](dev-notes/source-index.md)
  or [function inventory](dev-notes/function-inventory.tsv).
- Inspect portable output formats in the [scientific report and archive schema](dev-notes/reproducibility-report-schema.md).
- Follow the [vignette style guide](dev-notes/vignette-style-guide.md)
  when adding or revising tutorials.
- Reproduce the [NO₂ teaching data preparation](dev-notes/no2-tutorial-setup.md)
  or use the [German NO₂ application scripts](dev-notes/no2-application/README.md)
  to compare validation designs on the full compendium data.
- Consult the [data attribution and reuse notice](inst/extdata/DATA-LICENSES.md)
  before redistributing teaching data or outputs.
- The [package checks workflow](.github/workflows/main.yml) records the
  supported release verification configurations.
- Use the [tutorial nesting audit](dev-notes/check-tutorial-nesting.R) to
  inspect realized inner memberships when revising an interoperability
  workflow. The [schematic generation script](dev-notes/draw-concept-schematics.R)
  maintains the tutorial diagrams.
- For research provenance and workflow review, see the
  [Schlögl et al. (2026) checklist](https://rexthor.gitlab.io/reproducibility-in-geosciences/checklist.html)
  and its [accompanying paper](https://doi.org/10.1016/j.envsoft.2026.106962).
