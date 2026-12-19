# German annual NO₂, 2018

This application compares two 10-fold validation designs and two models on the complete monitoring records and nationwide 2 km deployment grid. It first compares the TWCV and sperrorest assessments under identical newly seeded partitions and historical weighting rules. A separate extension uses modern calibration and density-ratio weights, target-informed buffering and probabilistic random forest. The run produces tables comparing the pinned reference and the modern implementation.

## Inputs and software

Use a local checkout of TWCVpaper at commit `81ae3097fdf6fde5355d5b170d7f332138b76be6`, with the two processed inputs in `inst/extdata`. The scripts call the existing preparation functions. The NO₂ observations come from Umweltbundesamt and the predictor inputs include USGS elevation, Copernicus CORINE and EU GISCO/JRC population data. Consult the compendium’s data-preparation README for the individual attribution and reuse terms. [TWCVpaper](https://github.com/alexanderbrenning/TWCVpaper) · [Archived supplement](https://doi.org/10.5281/zenodo.20090837)

Use the sperrorest package from this checkout, with `pkgload`, `digest`, `ranger`, `gstat`, `sf`, `terra`, `FNN`, `CAST`, `MASS`, `future` and `png` available, in addition to the package’s ordinary dependencies. The scripts use the TWCVpaper functions directly from their pinned source. TWCVpaper code is GPL (>= 3). The predictor datasets retain their respective licences.

Set `TWCV_REPO` to the checkout path. Run each command separately from the sperrorest checkout root.

```text
Rscript --vanilla dev-notes/no2-application/01-reference.R
Rscript --vanilla dev-notes/no2-application/02-extension.R
Rscript --vanilla dev-notes/no2-application/03-reassess.R
Rscript --vanilla dev-notes/no2-application/04-figures.R
Rscript --vanilla dev-notes/no2-application/05-sequential-check.R
```

- **01** prepares inputs, records the station ID crosswalk, characterizes deployment tasks and compares pinned reference weights and model predictions with the modern runner. `NO2_DESIGNS=random` runs only the random 10-fold bridge. Both random and spatial are selected by default.
- **02** compares buffered design diagnostics and fits an example quantile regression forest on the random folds. It stops after dispatching two jobs, then resumes the same store. Set `NO2_WORKERS=1` for sequential resumption or use the default of two multisession workers. `NO2_TREES` defaults to 250. Changing the tree count selects a different store.
- **03** runs in a fresh R process. It reads the pinned partial and complete snapshots, checks exceedance scores, verifies archive checksums and reassesses the archived predictions. The scorer code in `metrics.R` defines the event as annual mean NO₂ strictly above 40 µg/m³, the historical EU annual limit. [Directive 2008/50/EC, Annex XI](https://eur-lex.europa.eu/legal-content/en/TXT/?uri=CELEX%3A32008L0050)
- **04** digitizes selected published RMSE markers and draws a comparison against the newly seeded bridge. Run after producing the comparison tables.
- **05** optionally repeats the complete quantile forest sequentially and checks identity against the resumed run.

The first run computes descriptors, weights and outcomes. Later invocations reuse files under `NO2_OUTPUT` by defaulting to the ignored `output/` directory. Use a new output directory after changing package source, package builds or unrecorded dependencies. Nominal package versions in cache names do not identify their full computational environment. Run one script at a time with the same output directory. If execution stops before the script records the first budget snapshot, inspect the store before attempting to reuse it. Keep the original data outside this repository.

The output directory holds local tables, the figure, precomputed descriptors, a persistent store and a representative reassessment archive. The archive explicitly includes the shared validation design and observation attributes so that planned-weight checks can be repeated. It contains station coordinates, outcomes, observation identifiers and task-level weights. Review provider terms and output contents before sharing. Neither the output directory nor these development scripts enter the distributed R package. Keep the custom scoring script with any archive used for independent reassessment.

Captured run evidence is sufficient to repeat the selected calculations on retained predictions. Recreating the complete research workflow requires the computing environment, original inputs, preprocessing, experiment code, and any extra resources. [Schlögl et al. (2026)](https://doi.org/10.1016/j.envsoft.2026.106962) · [Reproducibility checklist](https://rexthor.gitlab.io/reproducibility-in-geosciences/checklist.html)
