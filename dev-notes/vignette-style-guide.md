# Modern sperrorest documentation: editorial standard

Strategy B: Meuse first; NO2 as the principal realistic case study; specialist articles and clearly labelled legacy material. Scientific questions drive the sequence. Tutorials teach, how-to guides solve a task, explanation articles develop assumptions, and help files are authoritative references. Use short learning objectives, small chunks, interpretation after results, and one optional exercise. Prefer public APIs and native sf/terra plotting; use simple ggplot calls. Avoid artificial fixtures unless needed to isolate a phenomenon. Use full-width figures, normally 8 x 4 inches, with equal coordinate scaling for Cartesian maps, adjusting height for geographic shape. Use meaningful captions, accessible palettes, clear units. Use concise formatted tables where numerical precision or coverage matters, not console dumps. Shared CSS, selective key concept/tip/caution/exercise callouts; bold blue core terminology. Shared BibTeX author-year citation style, verify metadata and distinguish preprints from discussion pages. No Zermatt raw data. Preserve optional dependencies and executable examples. Inspect rendered HTML visually on desktop and narrow viewport before accepting. Keep technical implementation details late in help; distinguish legacy from deprecated; do not remove or warn on historical APIs without explicit approval.

## Explanation and references

Use APA 7th edition with the bundled `vignettes/apa.csl` for modern
vignettes. Keep full author names where verified in shared BibTeX.
Use narrative citations when authors form part of the sentence and
parenthetical citations when they support a statement. Inspect both
forms and the bibliography after rendering. The CSL file is the upstream
Citation Style Language APA style at revision
`3c6698d791a83016d699f50cbbea857f6ee3d2f8`. Its licence and contributor
metadata are retained in the file.

In scientific tutorials, explain what results mean for the prediction
problem and qualify interpretations by the models, data and partitions.
Put implementation guarantees and detailed coverage accounting in
reference help unless they matter directly to the scientific question.

## Comparing spatial task distributions

Call the k-means block design leave-one-block-out (LOBO) CV on first use
and LOBO CV thereafter. Use spatial CV as the broader category.

Use ordinary unbuffered LOO as the leave-one-out baseline. For a buffered
comparison, prefer a target-informed design with an explicit minimum
training size. Reserve positive fixed-radius LOO and LMO and fixed-radius
optimization for reference help and tests.

Use `split_data()` to attach held-out fold labels to observation
geometry and `plot_validation_split()` to show assigned guard zones.
Explain the assigned radius separately from the distance to the
nearest retained station. Use grey for excluded observations, retain
equal projected coordinate scales, and explain an empty guard whenever
it helps distinguish the intended rule from the realized split.

Prefer explicitly selected density plots where the concentration and joint
structure of tasks are the teaching focus. Use common axes, bandwidths
and evaluation grids for like-for-like comparisons. Draw deployment in thick
dashed blue (`#1655C4`) last and unweighted validation in red (`#CF4141`).
Use teal for calibration (`#26947E`), purple for logistic density ratios
(`#8652AD`), dark purple for ridge (`#6E429D`) and mauve for elastic net
(`#AD69A0`). Use line type, facets or explicit labels to distinguish
regularized alternatives. Retain distinct colours for arbitrary series and
keep continuous log-multiplier palettes separate from method colours. Name the units,
convert density heights as well as coordinates when changing units, and
identify any visible-range truncation without treating it as renormalization.
For design galleries, pair geographic and environmental marginal densities
in columns, with one row per design and common scales within each
descriptor. Pair Wasserstein barplots in the same design order and show
each descriptor in its own units. Give a scientifically important
marginal difference a prominent panel. Remove repeated solution labels when showing only the base
distribution. A good match on distance alone does not establish joint
agreement or unbiased validation.

Use the native marginal density grid and shared deployment-reference
bandwidths. State units when relabelling a plot and transform densities
with their coordinates if changing the measurement unit. Keep empirical
Wasserstein calculations separate from smoothing. In the introductory
weighting article, show a single shrinkage example. Reserve penalty
comparisons, paths and truncation for the specialist article. Choose and
interpret penalties using domain predictions and weight diagnostics
independently of outcome-model performance.

Include `code-copy.html` in modern HTML vignettes. Keep R source in
top-level chunks and use `#>` as the console prefix for collapsed chunks.
Check that copying works from local HTML using a keyboard and that
console output and line numbers stay out of the copied source.

Use the shared banner only in the opening Meuse article and principal
NO₂ application. Use the small logo elsewhere. Keep original graphics
separate from optimized presentation assets and verify that the rendered
HTML embeds its artwork.

Use actual backend resampling records to verify nested training and
assessment membership. Keep reusable setup chunks short and inline them
in the rendered tutorials so readers can copy each example into RStudio.
Use verified local dashboard screenshots to teach independent monitoring
and identify any capture-only delay. Estimate performance on published
partial snapshots only with an explicit discussion of missing coverage.

## Family-wide quality gate

Organize the articles into foundations, scientific workflow, advanced
methodology, practical workflows, interoperability and compatibility.
Give every modern article one recognizable scientific or practical
question. Introduce the concept before the code. Give each substantive
chunk a purpose and interpret the results. Use the existing public
diagnostic and plotting functions where they serve the question.

Treat worked examples as code readers can copy, modify and run in
RStudio. Keep resampling audits, backend object traversal, assertions
and compatibility probes in developer scripts or regression tests.
Keep detailed API contracts and specialized options in reference
help. Remove a superseded article once its unique material has a
destination. Preserve established historical URLs where useful.

Assess each article's purpose, motivation, realism, code clarity,
public API use, interpretation, figures, references, limitations,
duplication, visual standard and suitability for public reading.
Inspect full-data examples in a browser at desktop and narrow widths.
Check actual panel order, units, labels, legends, captions, citations,
copy controls and links. Successful execution alone is insufficient.

## Selective scientific citation

Cite original work where it supports a specific concept, estimator or
algorithm used in the article. Keep introductory references close to
the scientific question. Put specialist algorithms and numerical
identities in authoritative help or source comments, with persistent
links. Distinguish original methodology, scientific motivation,
software, dataset attribution and pinned implementation provenance.
Identify package-specific extensions as such. Keep one verified record
per cited work, protect acronyms in BibTeX, and verify author names,
title, venue, year, status and DOI against the publisher or registration
record. Use APA 7 for articles. Remove unused bibliography entries once
any relevant help or attribution has been retained. Record unresolved
metadata and link failures explicitly.

## Review from a reader's perspective

Read the rendered tutorial from beginning to end. State the scientific
question and what each important step produces. Show and interpret
outputs when inspection is the purpose, especially provenance reports
and assessment summaries. Explain task mass separately from distinct
observations. Use equal-length stacked bars to illustrate categorical
alignment, with category colours separate from method colours. Present
nonspatial validation as an ordinary use of the same tools and require
geometry only for geographic methods.
