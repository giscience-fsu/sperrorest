## Draft for the 4.0.0 update

This release adds reusable validation designs, retained predictions,
independent assessment, target weighting, support adjustment and
reproducibility tools. Legacy workflows remain available. The core
requires R 4.1 or later.

This release includes processed NO₂ teaching data. The GISCO-derived population predictor is provided for non-commercial use only. Third-party data attribution and reuse conditions are documented in `inst/extdata/DATA-LICENSES.md`. The software itself remains licensed under GPL-3.

Patrick Schratz is credited as a contributor in the 4.0.0 package metadata.

## Local release-candidate verification

One comprehensive check of sperrorest 4.0.0 from commit
`b420742c2551dc39b9431f7c25f4674102c5f4d5` completed under Windows 11
x64 with R 4.4.2 (UCRT). The pre-publication archive SHA-256 is
`eaecbdfa4cc0e64fd99c8f579cb69703d235acde0f17d0f6c3e3191cb7fa9dd7`.
The source build took 1,098.15 seconds and the check 921.73 seconds.

`R CMD check --as-cran` reported zero errors, zero warnings and three
notes. All 16 vignettes built and rebuilt. The PDF and HTML reference
manuals passed. The installed suite had 3,833 passing expectations, zero
failures, 11 expected skips and one warning from a ggplot2 binary built
under R 4.4.3. A targeted diagnostic reproduced the warning in the caret
fit fixture.

- CRAN incoming received HTTP 403 responses from three ORCID lookups.
  The NO₂ application link now resolves within the publication tree.
- Installed size is 9.5 MiB, mainly vignettes, teaching data and R code.
  The source archive is 7,118,334 bytes.
- The checker could not verify the current time.

Installation verified the indexed vignette files, licensing notice and
both NO₂ teaching datasets, as well as Ecuador and Maipo. The focused
mlr3spatiotempcv 2.3.5 comparison passed 14 expectations and matched the
retained sperrorest 3.0.5 baseline for tile-resampling behavior.

## Cross-platform verification

The initial publication-branch run found a CAST 1.1.2 vignette
compatibility issue and two stale test fixtures affecting the parallel
suite and the Windows R 4.1 smoke check. The corrections passed focused
checks. See the [initial GitHub Actions run](https://github.com/giscience-fsu/sperrorest/actions/runs/50551166956).
Record the corrective run and the exact CRAN submission archive before
submission. Earlier local checks apply to their respective archives.
