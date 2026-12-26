# atima revamp: mieco as the engine

Design for rebuilding what sits between an uploaded file and a figure.
Approved by Daniel on 2026-12-03. The build order and its status are at
the end.

This replaces steps 16 to 18 of `RENOVATION.md` until the revamp is done:
the release waits for it, and the trial server
(`atima-dev.research.bcm.edu`) will be replaced by it. `RENOVATION.md`'s
decision log and conventions still apply to everything this file does
not change.


## Decided (Daniel, 2026-12-03)

- **mieco replaces rbiom as the engine.** rbiom stays for files only:
  reading uploads, writing downloads, the HDF5 project store, and the
  conversion of legacy projects.
- **Figures are mieco's own**, drawn with base graphics on a device atima
  opens. ggplot2 leaves the Imports.
- **Provenance is mieco's `history`**, and the Methods text is
  `methods_text()`. rbiom's provenance tracking is not used.
- **Not a page-by-page port.** The plot pages and their controls are
  designed again from the start.
- **Two modes**: Guided Analysis and Explore (below).
- **The revamp comes before the release.** `main` may be broken while it
  is built.
- **Nothing on the trial server is carried over.** Projects from atima 2
  are imported into the revamped version, as planned in step 8.
- **Names:** "Guided Analysis" and "Explore".
- **The transformation is a control of the page**, not part of the shared
  preparation.
- **Depth-sensitive metrics without rarefying warn**; they are not
  disabled.
- **The first release has all 36 pages.**
- **Pages with no mieco function are dropped**, and so is a filter of
  features by prevalence or abundance (the list is under "Dropped").
- **svglite** is a new dependency.
- **The visit log** ("what else was tried") is in the Report by default.
- **Git.** Commits go straight to `main` and are pushed as the work goes
  (Daniel, 2026-12-03, for the revamp: this replaces `RENOVATION.md`'s
  "ask before every push"). One session supervises; the sessions it
  starts take turns to merge and push.


## The idea

A user uploads a table and confirms what it is. From then on there are
two ways in:

- **Explore.** Any analysis page, with its controls. This is the default,
  because looking at one's data is what atima is for.
- **Guided Analysis.** A button. It asks what the user wants to learn,
  then walks through a preset sequence of the same pages with the
  controls filled in and a few sentences on what each result says.

Both modes run on three things a project knows about itself:

| | What | Where it comes from |
|---|---|---|
| **Data type** | whole-number counts, proportions, or other abundances | detected at upload, confirmed by the user |
| **Roles** | what the metadata columns are: group, subject, time, batch, control, ... | guessed at upload, confirmed or skipped |
| **Preparation** | which samples, which rank, rarefied or not | chosen once, shared by every page |


## What stays and what goes

**Stays as it is:** the router, sign-in, sessions and permissions, the
job queue and worker pool, storage and cleanup, collections and sharing,
usage monitoring, the MCP transport and OAuth, legacy import's reading of
old databases, and the browser's schema-driven widgets (`controls.js`,
`widgets.js`, `schema.js`).

**Rebuilt:**

| File | Today | After |
|---|---|---|
| `R/schema.R` | exposes 23 rbiom functions from `rbiom::fn_schema()` | serves the page registry, with controls from `mieco_schema()` |
| `R/worker-plot.R`, `R/worker-stats.R`, `R/fn-table.R`, `R/plot.r` | call one rbiom function, save a ggplot | run a page's chain of mieco calls, draw on a device |
| `R/methods-text.R` | rbiom's `$methods` | `methods_text()` of the result |
| `R/biom-data.R`, `R/projects.r`, `R/import.R` | a project is three files (original, full, rarefied) and a depth | a project is one file and its state (below) |
| `R/mcp-tools.R` | `make_plot`, `run_stats`, `describe_function` | the same tools over pages |
| `inst/www/js/pages/plot.js`, `table.js`, `clusters.js`, `guides.js` | one page type per rbiom use | one page type for every analysis; notes from mieco's `use_when` |
| `inst/sql/` | `full_bf_id`, `rare_bf_id`, `median_depth` | migration 009: one stored file, a `state` JSON column |

`DESCRIPTION` gains `mieco` and `svglite`, and loses `ggplot2`.


## Project state

Stored with the project as JSON, and edited through one route
(`POST /api/project/state`):

```json
{
  "data_type": "counts",
  "roles": {
    "group":     ["status"],
    "subject":   "patient_id",
    "time":      "day",
    "batch":     "run",
    "control":   { "column": "sample_type", "levels": ["blank"] },
    "covariates": ["age", "sex"]
  },
  "columns": { "status": "categorical", "age": "numeric", "barcode": "ignore" },
  "preparation": {
    "samples": { "sample_type": ["stool"] },
    "rank":    "Genus",
    "depth":   { "route": "rarefy", "depth": 5000, "seed": 0 }
  }
}
```

### Data type

| Type | Detected by | Consequence |
|---|---|---|
| `counts` | every value a whole number | everything is offered |
| `proportions` | not whole; each sample sums to 1 or 100 | no rarefying; methods whose `input` is `counts` are shown disabled, with the reason |
| `abundances` | anything else that is non-negative | as `proportions`, and methods that are not scale-invariant say so |

The step that scales relative abundances up to whole numbers
(`rbiom::biom_inflate()`) is removed.

### Roles

| Role | What it switches on |
|---|---|
| `group` (one or more) | the default grouping of every page; the comparison of a Guided Analysis |
| `subject` | paired and repeated-measures tests (`random`, `blocked` in mieco's registries); the Longitudinal pages |
| `time` | the Longitudinal pages; trend tests |
| `batch` | a confounding check against `group`; the Batch effects page |
| `control` | the Contaminants page; controls are left out of other pages by default |
| `covariates` | offered first wherever a model takes them |
| `concentration`, `load` | frequency-based `decontam()`; absolute abundance (`qmp_scale()`) |
| `latitude`, `longitude` | the Spatial pages |
| `source` / `sink` | the Source tracking page |

Guessing at upload: a column's class from its values; `subject` from a
categorical column whose values repeat across samples and whose name
looks like one; `control` from levels such as "blank" or "negative";
coordinates from their names. Every guess is shown and can be changed or
cleared. Until the roles are confirmed, the guessed sample groups are the
groups, so a page that compares them runs at once; the other guesses wait
to be confirmed. A page that needs a role nobody set asks for it there.

### Preparation

Shared by every page of the project, and shown on every page as one line
("Genus · stool samples · rarefied to 5,000") that opens to edit.

1. **Samples**: a subset by metadata values.
2. **Rank**: `count_rollup()` to a taxonomic rank, or the features as
   uploaded.
3. **Depth**: `rarefy` (a depth and a seed) or `as is`.
4. **Filter**: every taxon, or those found in enough samples
   (`filter_features()`: `prevalence`, and `detection`, the abundance that
   counts as found). It runs last, on the taxa the page analyses.

The transformation (`norm`: relative abundance, clr, rclr, ...) is **not**
part of the preparation. It belongs with the metric or method that uses
it, so it is a control of the page.

Rules:

- A page uses the shared preparation unless it can't. When it can't, it
  says what it is using instead and why, in the preparation line:
  "Differential abundance models sequencing depth itself, so it uses the
  counts before rarefying."
- A page may override the preparation for itself. The override is
  marked on the line, and the Methods text states it (mieco's `history`
  records what ran).
- With `as is`, metrics that are sensitive to depth carry a warning; they
  are not disabled.
- An option that the data type or another choice rules out is shown
  disabled with the reason, never hidden.
- mieco refuses a second transformation of an already transformed table
  (`mieco_norm_error`); atima shows that message as it is.

The rarefied table is a cached intermediate, not a stored file.


## Pages

A page is one kind of result and the ways to draw it, not one mieco
function. Its definition is data, in one registry (`R/pages.R`):

```r
ordination = list(
  area  = 'beta',  label = 'Ordination',
  needs = list(roles = character(0), input = 'any'),
  chain = list(
    dist = step('beta_div'),                 # method chosen by `metric`
    ord  = step('dist_ord', dm = 'dist'),    # or count_ord, by `method`
    test = step('dist_test', dm = 'dist', optional = TRUE) ),
  result = 'ord',                            # what is drawn and tabled
  wired  = list(groups = role('group')) )    # defaults taken from roles
```

- **Controls** are, for each step of the chain, the parameters
  `mieco_schema()` gives for the chosen method, without the R-only ones
  and with the wired ones defaulted from the roles. Choices carry the
  registry's columns (`input`, `tree`, `tier`, `use_when`, `citation`),
  which is how the page disables, sorts and explains them.
- **Plots** are the result's own list (`attr(x, ".mieco")$plots`): the
  page offers a tab for each, and calls that `plot_*()` function.
- **A request** names the page and gives the arguments of each step.
  Each step's arguments go through `mieco_check()` before a job is
  queued; rules between arguments come from the schema.
- **A response** has the figure, the result as a table
  (`as.data.frame()`), the Methods text (`methods_text()`), the R code
  (written from `history`), and warnings.
- **Caching** is by step: the prepared table, the distances and the
  fitted result are each stored under a hash of the project file, the
  preparation and the step's arguments, so a change of color redraws
  without recomputing, and pages share distances.

### Figures

- The worker opens the device and calls the `plot_*()` function:
  `ragg::agg_png()` for the screen, `svglite::svglite()` for SVG,
  `grDevices::cairo_pdf()` for PDF.
- A base plot is not an object. A change of size, font or color is a new
  call on the cached result.
- The browser sends the figure's size; each page has a default aspect.
- One font, set the same way on all three devices, so a download matches
  the screen.

### Inventory (Explore, first release)

From mieco's topics registry at `e688b3a`. "Needs" is what must be true of
the project for the page to be offered; other pages are listed disabled
with the reason. Where a label would not fit on one line of the
navigation, the navigation has a shorter one: a page's full name, its
heading, is in quotes after it, and an area's short label after its
name.

| Area | Page | mieco | Needs |
|---|---|---|---|
| **Data check** | Rarefaction ("Reads and rarefaction") | `rarefaction_curve()` | counts |
| | Zeros | `zero_pattern()` | |
| | Contaminants | `decontam()`, `decontam_not()` | `control` or `concentration` |
| | Batch effects | `batch_correct()` (5 methods, `percentile_norm()` among them) | `batch` |
| **Composition** | Stacked bars | `plot_composition()` | |
| | Heat map | `plot_abundance()` | |
| | Core features | `core_features()`, `core_abundance()`, `core_occupancy()` | |
| | Shared features | `shared_features()` (Venn, its areas equal or in proportion; UpSet) | `group` |
| | Community types | `enterotype()`, `dmm()`, `valencia()` | |
| | Ternary | `plot_ternary()` | a group of 3 levels |
| **Alpha diversity** | Compare | `alpha_div()` (37 metrics) + `alpha_test()` (7 tests) | |
| | Richness estimates | `hill_extrapolation()`, `hill_standardize()`, `species_accumulation()`, `species_pool()` | counts |
| **Beta diversity** | Ordination | `beta_div()` (60 metrics) + `dist_ord()` (13) or `count_ord()` (12) | |
| | Distances | `beta_div()` + `plot_heatmap()` | |
| | Group tests | `dist_test()`: PERMANOVA, PERMDISP, ANOSIM, MRPP, MiRKAT | `group` |
| | What explains it | `envfit()` (of the columns chosen, or those that can inform), `varpart()`, `varpart_hierarchical()`, `forward_select()`, `bioenv()` | numeric or categorical columns |
| | Turnover ("Turnover and nestedness") | `beta_partition()` | |
| | What drives it ("What drives the difference") | `simper()` | `group` |
| | Matrix correlation | `mantel()`, `mantel_partial()`, `mantel_regression()` | |
| | Joint ordination ("Joint ordination of two projects") | `rpca_joint()` | a second project |
| | Procrustes ("Procrustes comparison of two projects") | `procrustes()`, `procrustes_test()` | a second project |
| **Differential abundance** ("Diff. abundance") | Test | `da_test()` (24 tests), ANCOM-BC's post-hoc tests | `group` or a model |
| | Sensitivity | `da_sensitivity()` | |
| | Log ratios | `log_ratio()`, `balance()` | |
| **Longitudinal** | Volatility | `volatility()`, `first_differences()`, `first_distances()` | `subject`, `time` |
| | Feature volatility | `feature_volatility()` | `subject`, `time` |
| | Response curves | `principal_response_curves()` | `time`, `group` |
| | Subjects over time ("Compositional tensor factorization (CTF)") | `ctf()`, `permanova()` | |
| | Dysbiosis score | `dysbiosis_score()` (+ `alpha_test()`) | |
| **Associations** | Network | `feature_assoc()` (9 methods) + `assoc_network()` (a threshold, or RMT's), `assoc_rmt()` | |
| | Pairs | `assoc_pairs()` | |
| | Network properties | robustness, vulnerability, cohesion, random networks (`assoc_network_random()`), compare, diff | |
| | Taxa and variables | `cross_assoc()`, `halla()`, `coinertia()` | numeric columns, or a second project |
| **Prediction** | Random forest | `random_forest()` (ROC and precision-recall curves) | `group` or a numeric column |
| | Log-ratio signature | `coda_lasso()`, `coda_lasso_pairwise()` | |
| **Ecology** | Assembly | `neutral_model()`, `stochasticity_ratio()`, `phylo_signal()`, `assembly_processes()`, `icamp()`, `mpd_ses()`, `mntd_ses()` | a tree for some |
| | Niche breadth | `niche_breadth()`, `niche_breadth_test()` | |
| | Nestedness | `nodf()`, `nodf_test()` | |
| | Thresholds ("Threshold indicator taxa (TITAN)") | `titan()` | a numeric column |
| | Spatial | `geo_dist()`, `moran_i()`, `dbmem()`, `mantel_correlogram()`, `distance_decay()` | coordinates |
| | Source tracking | `sourcetracker()`, `feast()` | `source` (and `sink`, if set) |
| **Planning** | Power | `alpha_power()`, `permanova_power()`, `composition_power()` | |

**Split by** (the notes of 2026-12-23): a page has the control where mieco's
schema says that its own result can be split. At mieco `0c27955`: Rarefaction;
Stacked bars, Heat map, Core features; Compare, Richness estimates;
Ordination, Group tests, What explains it, Turnover, Matrix correlation,
Procrustes; Differential abundance > Test; Volatility, Dysbiosis score; Random
forest; Assembly, Spatial, Source tracking; Power.

42 pages (36 in the first build; Thresholds was added on 2026-12-17, the
Dysbiosis score on 2026-12-21, Taxa and variables, Joint ordination and
Procrustes on 2026-12-22, Subjects over time on 2026-12-23). A project has one table of features. The pages
that relate two of them borrow the table of a second project, matched by
sample name (the note of 2026-12-22, "a second project's table"). Left for
later: `diablo()` and its relatives.

### Dropped

Pages of atima 5.0 that have no mieco function, and are not rebuilt:

| Page | Nearest in mieco |
|---|---|
| Beta diversity box plot (distances within and between groups) | none; `beta_div()` results draw a heat map |
| Clusters (k-means or PAM of samples, by taxa or by distance) | Community types, which is narrower |
| Top taxa table | none |
| Taxa abundance box plot (one taxon across groups) | none; DA results draw volcano, effect, MA, forest and rank |
| Taxa and beta diversity correlation plots | `alpha_cor()` covers alpha only |

The filter of features by prevalence or abundance was missing too, until
mieco had `filter_features()` (2026-12-17, below).


## Upload

1. The file is read by rbiom, as today.
2. atima detects the data type and guesses the roles.
3. **One confirmation screen**: "This looks like whole-number counts from
   212 samples. These are your sample groups: ..." Each line can be
   changed. "Skip for now" is always there.
4. The project opens on Explore, at the Data check area, with the Guided
   Analysis button beside it.


## Guided Analysis

A workflow is data (`inst/workflows/*.json`), not code. Abridged from
`compare-groups.json` (the format as built is under "Notes from the
steps", R7):

```json
{
  "id": "compare-groups",
  "order": 1,
  "title": "Compare groups of samples",
  "question": "Do my groups of samples differ in their microbiome, and how?",
  "description": "For samples that fall into groups, ...",
  "requires": { "columns": [ { "class": "categorical", "min_levels": 2, "says": "a column that puts the samples into two or more groups" } ] },
  "asks": [
    { "id": "group", "kind": "role", "role": "group", "text": "Which column says which group each sample is in?", "help": "..." },
    { "id": "subject", "kind": "role", "role": "subject", "optional": true, "text": "...", "help": "..." },
    { "id": "taxa", "kind": "choice", "text": "...", "help": "...",
      "choices": [ { "id": "yes", "label": "Yes, test each taxon" }, { "id": "no", "label": "No, the overall picture is enough" } ], "default": "yes" }
  ],
  "steps": [
    { "page": "reads", "title": "Were the samples sequenced deeply enough?", "say": "...",
      "preset": { "steps": { "rarefaction": { "metric": "observed" } }, "plot": { "step": "rarefaction", "type": "curve" } } },
    { "page": "alpha", "title": "Do the groups differ in diversity?", "say": "...",
      "preset": { "steps": {
        "alpha": { "metric": "shannon" },
        "test":  { "test": [ { "value": "alpha_lm", "when": { "answers": { "subject": "set" } } },
                             { "value": "alpha_wilcoxon", "when": { "groups": "two" } },
                             "alpha_kruskal" ],
                   "formula": { "model": [ { "answer": "group" } ], "random": { "answer": "subject" } } } } } },
    { "page": "ordination", "title": "Do the samples cluster by group?", "say": "...",
      "preset": { "steps": { "dist": { "metric": "bray" }, "ord": { "method": "pcoa" }, "test": false },
                  "plot": { "step": "ord", "type": "scatter" } } },
    { "page": "group-tests", "title": "Is the difference in composition real?", "say": "...",
      "preset": { "steps": { "dist": { "metric": "bray" },
                             "test": { "test": "permanova", "strata": { "answer": "subject" } }, "disp": true } } },
    { "page": "da-test", "title": "Which taxa differ between the groups?", "say": "...",
      "when": { "answers": { "taxa": "yes" } },
      "preset": { "steps": { "test": { "test": [ "linda", "ancombc2", "maaslin2", "da_wilcoxon" ] } },
                  "preparation": { "rank": [ "Genus", "Family", "Order" ] } } }
  ]
}
```

A preset is exactly what the page's request takes (`steps` by the
page's chain, each step's controls by name, `true`/`false` for an
optional step, `plot`, `preparation`), checked against the page registry
and schemas when the workflows load. A list is only ever an ordered list
of candidates for a step's method (or a rank), and the first one the
project's data can use wins.

- The questions are about intent only; the data type and roles are
  already known. A workflow whose `requires` the project doesn't meet is
  listed with what is missing.
- Each step is an Explore page with its controls preset. "Open in
  Explore" on any step leaves the workflow with those settings.
- A step's first candidate is a method mieco marks `tier = recommended`;
  a candidate the project's data can't use is passed over (the step says
  so), so a preset is never a method the data can't use.
- Steps whose results the user keeps go into the **Report**: figures,
  the Methods paragraph, references, tables, and the R script.
- Every page visited with a project, guided or not, is logged with its
  settings, so the Report can say what else was tried.

First workflows, from mieco's guide outlines
(`vignettes/articles/_guide_*.Rmd`): compare groups, repeated measures
over time, low-biomass samples with controls, environmental gradient,
what predicts an outcome.


## MCP

The same page registry. `describe_function` becomes `describe_page`;
`make_plot` and `run_stats` become `run_page`; `describe_project` gains
the project's state. An AI app then sees the same disabled-with-reason
choices and `use_when` notes a person does.


## Legacy import

Unchanged up to the converted file. An imported project then gets a
detected data type, guessed roles, and its old rarefaction depth as its
preparation's depth, and shows the confirmation screen when first opened.


## Build order

Each step is a session started by the supervising session, which merges
and pushes its work to `main` when the step's tests pass.

| # | Step | Depends on | Status |
|---|---|---|---|
| R1 | Design and decisions | | done (2026-12-03) |
| R2 | **The slice.** Page registry, chain runner, devices, cache, the one page type in the browser; migration 009; upload confirmation; preparation line; the Ordination page, end to end | R1 | done (2026-12-04) |
| R3 | Alpha diversity, Beta diversity, Composition, Data check | R2 | done (2026-12-04) |
| R4 | Differential abundance | R2 | done (2026-12-04) |
| R5 | Longitudinal, Associations, Prediction, Ecology, Planning | R2 | done (2026-12-04) |
| R6 | Methods, R code, downloads, the Report, the visit log | R3, R4 | done (2026-12-04) |
| R7 | Guided Analysis | R6; mieco's `tier` and `use_when` | done (2026-12-04) |
| R8 | MCP tools, legacy import, articles, load test, the server | R7 | done (2026-12-04) |

R3, R4 and R5 can run at the same time.

Each step ends by updating its row, and by adding under "Notes from the
steps" what the next step needs to know.

### mieco

Built against `cmmr/mieco` `main`. At `b7fa1d1` (2026-12-04) the schema
has what the design uses: `count_values` on every function (`counts`,
`proportions`, `abundances`, or `method` where the chosen method
decides), plain-text descriptions, rules between arguments (with the
conditions `is`, `not`, `is_null`, `not_null`, `n_levels` and
`max_levels`, and rules of a kind of result's plot arguments),
`choices_in` for plot arguments whose values are in the result, the
types `rank` and `column_sets`, and `tier` and `use_when` on every
method. Every result has a title, named parts (`result_parts()`,
`as.data.frame(x, part = )`) and a Methods sentence with references.
atima writes the R code from a result's `history` itself.


## Notes from the steps

### R2 (2026-12-04)

- Built against mieco `6dd9f8a`, which has `tier` and `use_when` on every
  method; rbiom 3.1.0 and ecodive 2.3.1 from CRAN.
- One page is built (`built_pages()` is `"ordination"`); the other 35 are in
  the registry and refused until their step builds them.
- The routes are `POST /api/page/schema`, `/api/page/run`, `/api/page/status`
  and `/api/project/state`. `/api/plot`, `/api/table`, `/api/project/rarefy`
  and `/api/metadata/add_clusters` are gone. A project has one stored file;
  the depth is part of the preparation in its state.
- The usage record's `fn` is now the page id and `area` the page's area.
- MCP keeps the tools that do not run an analysis; `describe_function`,
  `run_stats` and `make_plot` come back in R8 on top of the page registry.
- What rbiom 3.1.0 does not read, and is refused with what to upload
  instead: QIIME 2 artifacts (`.qza`) and mothur `.shared` files. It also
  drops, without a word, columns of a delimited table that are not all
  numbers; the upload notes name them.
- Tests are run with `LC_ALL=C.UTF-8`; two checks that depended on the
  locale were made independent of it.

### R3a: Alpha and Beta diversity (2026-12-04)

- Built: `alpha` (Compare), `richness`, `distances`, `group-tests`,
  `explains`, `turnover`, `drivers`, `mantel`. Tests in
  `test-pages-alpha.R` and `test-pages-beta.R`, with the checks every page
  shares in `helper-page-results.R` (`expect_page_result()` runs a page's
  R code in a clean environment and compares its tables with the page's).
- `step()` gained `title` (the controls' heading, and the result's name
  when mieco gives none), `only` (some of a wrapper's methods: Group tests
  and Matrix correlation split `dist_test()`), `labels` (a control's name on
  this page), `omit` (a data argument not given: `envfit()`'s `counts`) and
  `table` (the component of a list result that is tabled).
  `role(name, class)` falls back to the project's first column of that
  class.
- Defaults from roles, and the metadata, are not given where mieco's rules
  forbid them; a one-condition rule reaches the browser as a `when`. A
  plot is checked against the chosen method's `returns`, and the worker
  falls back to the result's own first plot (integration: one fallback
  with R3b's and R4's, `check_plot()` then `result_plot()`). An optional step that is `on`
  runs when a request leaves it out.
- What explains it leaves out `varpart()`: its sets of variables are `...`,
  which only R can give.
- mieco's `methods_text()` gives no references for functions outside its
  registries (`hill_extrapolation()`, `simper()`, `beta_partition()`, ...),
  so those pages cite only mieco and atima until mieco does.

### R3b: Composition and Data check (2026-12-04)

- Built: `stacked-bars`, `heat-map`, `core`, `shared`, `community-types`,
  `ternary` (`R/pages-composition.R`); `reads`, `zeros`, `contaminants`,
  `batch` (`R/pages-data.R`). Tests in `test-pages-composition.R` and
  `test-pages-data.R`, with `page_check()` in `helper-page-checks.R`.
- Drawing steps: a step whose function is one of mieco's `plot_*()`
  (`draws_itself()`) is not run; the figure is its call on its input, the
  plot's controls are the step's, and its table is a part of what the plot
  function returns (`step(table = )`: a list element, else an attribute).
- A step of several functions without a registry (`c("enterotype",
  "dmm", "valencia")`) gets a selector of its own whose choices are the
  functions, named and explained from their help pages, each with its own
  controls under `methods`. (Integration: the selector is `method`, shared
  with R4's log ratios.)
- `page_needs(any_roles = )`: at least one of some roles (Contaminants:
  the negative controls or the DNA concentration).
- `prep_instead(controls = "keep")` keeps the negative controls, marked in
  a logical column `.control` that `role("control", flag = TRUE)` wires
  (`neg` of `decontam()`); the R code writes that column. (Integration:
  one mechanism with R5's made columns, `role("control", made = "flag")`.)
- A default method the data rule out falls back to the first they allow
  (`usable_default()`), and a default from the roles also reaches an
  argument the step hides.
- The plot of a result is its own first plot unless another is asked for;
  a plot asked for by name that the result cannot have is drawn as its
  first, with a note (`result_plot()`). The browser keeps the plot the
  server drew.
- Fixed from R2: zero-count features are dropped before the rank rollup,
  so the table keeps mieco's history and the R code writes the rollup.

### R4 (2026-12-04)

- Built: `da-test`, `sensitivity` and `log-ratios` (`R/pages-da.R`). They
  need the group role, and use the counts before rarefying
  (`prep_instead(depth = "as_is")`): the preparation line says so.
- Roles reach the methods by their design (`finish_design()` in
  `R/schema-methods.R`): a method that compares one grouping takes
  `groups` alone; a model takes the covariates as `given`, or, with a
  subject role and random effects, a model built from parts with the
  subjects as a random intercept. A formula the user writes replaces the
  covariates. `role(name, all = TRUE)` wires every column of a role.
- A step may refuse choices itself (`step(unavailable = )`, beside
  mieco's `count_values` gate) and take defaults from an earlier step's
  result (`step(defaults_from = from_result(step, fn, parts))`: the
  log-ratio features from the ranking). A step of several functions
  (`c("log_ratio", "balance")`) gets a `method` selector named from the Rd
  titles (integration: the same selector as R3b's community types; the
  controls both functions describe alike are the step's, the others each
  function's own).
- A step whose function returns the chosen method's result (`da_test()`;
  integration: decided by the wrapper's `kind` being one of its methods',
  not by `plots_depend`, so that `dist_test()` qualifies too) draws that
  result's plots; the schema gives each plot
  the union of the methods' controls, a control marked with the methods
  whose results take it. The page schema's `covariates` names the
  controls a method that compares one grouping does not use.
- `mieco_norm_error` reaches the user reworded (`step_failure()`), naming
  the control to change, not the R it came from.
- A step's history is completed with the `...` arguments mieco leaves out
  (`complete_history()`), so the R code reproduces `da_sensitivity()`.
- Fixed from R2: subsetting out zero-count features lost the table's
  history (the rank rollup was missing from the R code); the R code now
  drops those features too. (Integration: R3b's fix is the one kept, the
  features dropped before the rollup, so no history needs restoring.)
- Every DA method is a native port in mieco: nothing extra is installed.

### R5 (2026-12-04)

- Built: `volatility`, `feature-volatility`, `response-curves`
  (`R/pages-longitudinal.R`); `network`, `pairs`, `network-properties`
  (`R/pages-associations.R`); `random-forest`, `coda-lasso`
  (`R/pages-prediction.R`); `assembly`, `niche`, `nestedness`, `spatial`,
  `source-tracking` (`R/pages-ecology.R`); `power`
  (`R/pages-planning.R`). All 36 pages are built. Tests in
  `test-pages-<area>.R`, with `expect_page_works()` in
  `helper-pages-r5.R`.
- `step(needs = )`: what one step needs (a tree, whole-number counts where
  mieco's `count_values` says so); an optional step whose needs are not
  met is shown, off, with the reason, and a request that runs it is
  refused (`step_unmet()`). That is the step as a whole; a method the data
  rule out is still disabled in its selector (`choice_disabled()`).
- `role()` takes several roles (`c("longitude", "latitude")`: their
  columns, in order), and a fixed value may be a `role()`, for an argument
  only R can give (`space`). A role that holds a column and some of its
  values can make a column of its own (`role(made = )`): `"values"` keeps
  the values and `NA` elsewhere (`.source` for SourceTracker), `"flag"` is
  `TRUE` for those samples (R3b's `.control`). The worker adds every made
  column to the metadata, the checks know it, and the R code writes it.
- `page(plot_defaults = )`: the starting values of a step's plot
  controls; a `role()` there fills an argument only R can give with the
  data frame of its columns (the map's `coords`). (Integration: one
  mechanism with R3a's column-valued plot arguments, `columns` of the
  checked plot.)
- `step(table = )` (integration: the one place for a step's table; R5 had
  it on the page) takes several parts, one table each, titled with the
  part; `".row"` for a few named values as one row; `FALSE` for none.
- The R code passes each input by argument, continuing the history of
  the one it extends (`history_base()`); this is how `counts = counts`
  reaches `enterotype()` too (integration: replaces R3b's special case).
- Arguments a step fixes are not offered; an input from another step that
  may also name a column is checked with a stand-in per sample (one
  place with R4's stand-ins for derived arguments).
- `conf_level` is "Confidence level" and `col` "Colors" everywhere.
- Not built: comparing the networks of two groups of samples
  (`assoc_network_compare()`, `assoc_network_diff()`), which needs a
  network made from each group's samples alone; no step splits the
  samples.
- Source tracking's default sink depth can be more than the sinks of the
  demo data have, and it then errors until the depth is lowered (seen in
  R5's review; with three body sites of hmp50 as the sources it runs).

### R6 (2026-12-04)

- Methods: the preparation is said once, in atima's words; the 50
  functions mieco can only name get a sentence of atima's from their
  arguments, with the references of their help pages (`own_methods` in
  `R/methods-own.R`); R and mieco are cited. mieco should take these over.
- **Needs** (`R/needs.R`). A page whose controls are not enough for its
  figure is answered, not refused. The request check
  (`check_page_request()`) finds them from the schema without a worker:
  required controls with no value (mieco's `required`, and what each
  method needs, `requires` in the schema by method id), the groups of a
  method whose `design` is `"groups"`, and mieco's `mieco_input_error`
  from `mieco_check()` on an argument the page shows. A mieco input error
  at run time becomes a need in mieco's words. The answer is a 200:

      { "needs": [ { "step": "test", "param": "groups", "label": "Groups",
                     "box": "Test", "message": "Choose a column under 'Groups'
                     in the Test box: the Kruskal-Wallis Test needs it. Marking
                     a column as the project's sample groups fills this in on
                     every page." } ],
        "preparation": "..." }

  `param` is set only for a control the page shows. A needs answer makes
  no visit-log entry and no usage event (`needs_response()` clears
  `REQ$USAGE`), and `/api/page/download` answers the same way. A mieco
  input error on an argument the page does not show is a malformed
  request (400). `role_value()` no longer falls back to a column of the
  right class: no column is guessed. Required column controls start on
  "Choose a column…".
- **Visit log** (`page_visits`, migration `010_report.sql`; `R/report.R`).
  One row per working copy (draft, or project once saved), page and
  settings (`settings_key`, a hash of the page, its checked steps and
  preparation; not the plot or size). A re-run updates `last_utc`,
  `n_runs`, `outcome` (`ran`/`failed`) and `message`; `who` and `user_id`
  are the last runner. Failures logged: user errors and timeouts (400,
  504) with their message, internal errors as "An internal error." At
  most `visit_log_max` (200) per working copy, the oldest dropped. Rows
  are copied with the draft on open, save and save-as (`report_copy()`)
  and are read only through the session's draft (`/api/visits`), so only
  those who can see the project see them. Nothing goes to the usage
  tables. `/api/page/run` takes `workflow` (an id) and `workflow_step`
  (an int), stored on the visit, for R7.
- **Report** (`report_items`, same migration; `R/report-items.R`,
  `R/worker-report.R`). An item is a page's request as the browser sent
  it (`attr(request, "sent")`), the figure's size, the project state when
  kept, caption, note, position, who and workflow. At most `report_max`
  (50). Items travel with the draft like visits. The Report is made again
  by a worker from each item's request and kept state, on the current
  file. Methods are combined: the preparation once (again only when it
  changes), steps in order, one merged reference list; one R script.
  "What else was tried" is the visit log's unkept entries, failures too,
  on by default (`tried = FALSE` leaves it out).
- Routes: `POST /api/page/download` (`what`: `tables`, `table` + `table`,
  `methods`, `code`, `zip`; the figure itself is `/api/page/run` with
  `image.format` and a size), `/api/visits`, `/api/report/keep`, `list`,
  `update` (caption, note), `remove`, `order` (every item id once),
  `view`, `download` (`format`: `html`, `zip`, `docx`). Downloads are made
  by a worker into the session's temp dir with safe file names
  (`safe_filename()`); usage kind `download`. The page zip holds the
  figure as PNG, SVG and PDF, `tables/NN-title.csv`, `methods.txt`,
  `<page>.R` and a README naming project, page, settings and versions.
  The Report zip holds `report.html` (figures embedded), `figures/` in
  three formats, `tables/`, `methods.txt`, `report.R` and a README.
  Word is pandoc from the HTML page (the `pandoc` package was already
  imported).
- `zip` moved from Suggests to Imports (the exports already used it).
- Source tracking: mieco rarefies the pooled sources to `depth = 1000`
  and each sink to `sink_depth = depth`, and errors when a sink or pooled
  source has fewer reads. The summary keeps the reads by value of each
  categorical column (`level_reads`, for the server only), and the page's
  defaults (`step(data_defaults = )`, applied by `page_def_for()`) are
  the depths the project's sources and sinks allow.
- Nestedness's null model always drew its plot, as a second tab; turning
  an optional step on now shows its own plot.
- For R7: a workflow run passes `workflow` and `workflow_step` to
  `/api/page/run` and `/api/report/keep`; needs tell a guided step what
  to ask for; the Report is where a workflow's kept results go.
- For R8: MCP tools can return `needs` as the answer to a call with
  missing settings, and use `/api/page/download` and the Report
  downloads; the visit log's `who` is a name, which public viewers of a
  shared project can see (a decision for the owner).

### R7 (2026-12-04)

- **Workflows** (`inst/workflows/*.json`, `R/workflows.R`). Five, in
  `order`: `compare-groups`, `repeated-measures`, `low-biomass`,
  `gradient`, `predict-outcome`. Loaded once (`workflows()`, cached with
  the schemas) and checked by `workflow_check()`; a file that does not fit
  the page registry or the page schemas stops the load with a message
  naming the workflow, the step and the control (`test-workflows.R` has
  the list).
- **The file format as built.** Top level: `id` (the file's name),
  `order`, `title` (60), `question` (120, ends with "?"), `description`
  (one paragraph, 80 to 900), `requires`, `asks` (at most 6), `steps`.
  - `requires`: `data_type` (list), `tree`, `roles`, `any_roles`, and
    `columns` (`class` categorical/numeric/any, `min_levels`, `repeated`,
    `says`, `how`). What the project lacks is listed as `{what, how}`
    (`workflow_missing()`).
  - `asks`: `id`, `kind` (`role`: sets a project role, saved to the state
    as the confirmation screen does, a `levels` role such as `control`
    taking `{column, levels}`; `column`: a column the presets use;
    `choice`: `choices` [{id, label}] and `default`), `role`, `class`,
    `text` (160), `help` (one line, 240), `optional` (answered "" or null:
    none, which clears the role).
  - `steps`: `page`, `title` (60), `say` (2 to 4 sentences), `when`
    (`answers`: by question, a choice's id, or for a column `set`,
    `unset`, `categorical`, `binary`, `numeric`; `groups`: `two` or
    `more`, the levels of the group role among the samples the pages use,
    controls left out), `preset`.
  - `preset`: `steps` (the page's chain: each step's controls by name, or
    `true`/`false` for an optional step), `plot` (`step`, `type`, `args`),
    `preparation` (`samples`, `rank`, `depth` only). A list is allowed
    only as the candidates of a step's method (the first must be
    `tier = recommended` where the step has any) or of a rank (`.otu` is
    the features as uploaded); a candidate may be `{value, when}`. Values
    may be `{"answer": id}` (left out when unanswered) or, for a model
    control, `{"model": [terms], "random": term}` (a formula, names in
    backticks when not syntactic). A list for a control that takes one
    value is refused.
  - Steps are numbered by their position in the file, from 1; that number
    is the `workflow_step` of the visit log and the Report and the key of
    a step's saved settings. Adding a step anywhere but the end of a
    shipped workflow shifts the numbers of saved progress and kept
    results: append, or bump the id.
- **Resolution** (`workflow_resolve(wf, summary, state, answers)`): the
  steps whose `when` holds, each with `status` (`ready`; `needs`, what the
  page would ask for, as in Explore; `unmet`, with the page's reason;
  `error`), `notes` (a candidate passed over: "This project's data cannot
  use X, so Y is suggested instead."), `request` (checked by
  `check_page_request()` through JSON, as the router reads it) and
  `settings` (`{v, o, p, q, r}`, as `js/address.js` keeps a page's). A
  method of `design = "groups"` gets no `given`/`formula`, one of
  `design = "none"` no design arguments, as the browser would send. A
  preparation preset is the project's with the preset's parts; pages that
  use the counts before rarefying keep their own depth.
- **Routes** (all `POST`, viewer):
  - `/api/workflow/list` (compute): each workflow's description, `met`,
    `missing` [{what, how}], `run`; and `project` (data type in words,
    samples, tree, roles in words, preparation) for the questionnaire's
    confirmation.
  - `/api/workflow/questions` (`workflow`): `asks` with their `options`
    (the columns that may answer) and current `value` (the run's answer,
    else the project's role, else the default), `missing`, `project`,
    `run`.
  - `/api/workflow/start` (`workflow`, `answers`; usage `manage`): refuses
    when something is missing or an answer does not fit (naming the
    question), stores the roles the answers set in the state
    (`update_state()`, `confirmed` too), resolves the workflow, starts the
    run at its first step (a restart replaces the run) and returns
    `steps` and `BIOM`.
  - `/api/workflow/steps` (`workflow`): the workflow resolved with the
    run's answers, and the run.
  - `/api/workflow/progress` (fast; `workflow`, `step`, `settings` as a
    JSON string so that a list of one stays a list, `of`, `reset`,
    `finished`): the current step, a step's changed settings (or `reset`
    to the suggested), and that the last step was left for the Report.
  - `/api/workflow/forget` (fast).
  `/api/page/run` and `/api/report/keep` carry `workflow` and
  `workflow_step` as R6 built them. `report_items_json()` adds
  `workflow_step`, `workflow_label` ("Guided Analysis: <title>, step N,
  <step title>") and `workflow_title`; the Report (page, HTML, Word, zip)
  says which workflows its results were kept from, and each result's step.
- **Progress store and migration** (`inst/sql/011_workflows.sql`,
  `workflow_runs`): one row per owner (draft xor project) and workflow,
  with `answers`, `step`, `settings` (by step number), `started_utc`,
  `updated_utc`, `finished_utc`, `user_id`, `who`. It travels with the
  working copy exactly like the visit log and the Report: `report_copy()`
  copies it on draft open, Save (replacing) and Save as. Rows are read
  only through the session's draft. As with kept results, progress in a
  working copy that is never saved goes when the session does (a reload
  starts a new working copy of the saved project).
- **Browser** (`js/pages/guided.js`): `#/guided` (cards by question;
  workflows the project cannot run, with what is missing and how),
  `#/guided/<id>` (the project's data type, tree, roles and preparation to
  confirm, with "Correct" to the Roles page; the questions),
  `#/guided/<id>/<n>` (the stepper: the `say`, notes, step dots marked
  when kept, Back / Skip / Next, "Keep for the report" (large, shows
  whether kept), "Changed from the suggested settings" with "Reset to
  suggested", "Open in Explore" (the page with the step's settings in the
  address), and on the last step "Finish: open the Report"). The
  navigation has an "Explore" heading over the areas with "Guided
  Analysis" beside it; the project's Summary page has a Guided Analysis
  card. The nav label test allows 15 characters for that one link.
- **Explore's page, embedded** (`js/pages/analysis.js`): `show()` takes a
  fourth argument for a workflow step (`initial`, `suggested`, `workflow`,
  `step`, `onChange`, `onKeep`). Embedded, it reports its settings to the
  stepper instead of the address and `store.pages`, its reset button goes
  back to the suggested settings, its own keep button is hidden (the
  stepper's calls `toggleKeep()`), and runs and kept results carry
  `workflow`/`workflow_step`. Nothing else in Explore changed.
  `js/address.js` gained `storedState()`, `canonical()` and
  `sameState()`.
- **Test projects** (`helper-workflows.R`): `local_controls_project()`
  (hmp50 with 8 blanks, a DNA concentration and two plates, blanks
  holding a few contaminants that also turn up in the samples, more where
  there was less DNA), `local_gems_project()`, and the R5 project
  (subjects and days). Each workflow runs end to end through the handlers
  (`workflow_run_through()`): compare groups on hmp50, repeated measures
  on the R5 project, low biomass on the controls project, gradient and
  predict an outcome on gems.
- The signature step of `predict-outcome` works on orders: `coda_lasso()`
  on gems took 38 s for 69 prevalent genera and over a minute for 159
  families with 2 cpus, past a shared server's 60 s; at Order (76) it is
  about 17 s, with `n_folds = 5`.
- **For R8.** An MCP tool can list workflows (`workflows()`,
  `workflow_missing()`), resolve one for a project
  (`workflow_resolve()`, whose `request` is what `run_page` takes), and
  read or move progress through the same functions as the routes; the
  answers check (`workflow_answers_check()`) returns the state to store
  rather than storing it. Questions to settle there: whether a tool may
  set roles from answers without the confirmation screen, and how a tool
  shows the `say` texts. Legacy import needs nothing new (imported
  projects have no runs). The articles can link to `#/guided/<id>`.


### R8 (2026-12-04)

- **MCP tools on the page registry** (`R/mcp-pages.R`,
  `mcp_page_tools()`). Reading (scope `read`): `list_pages`,
  `describe_page`, `run_page`, `download_page`, `list_workflows`,
  `describe_workflow`, `list_report`, `download_report`. Changing (scope
  `write`, `editor`): `set_project_state`, `start_workflow`,
  `keep_result`, `remove_result`. Each handler calls the route's handler
  (`api_page_schema`, `api_page_run`, `api_page_download`,
  `api_workflow_list`/`_questions`/`_start`, `api_project_state`,
  `api_report_keep`/`_update`/`_remove`/`_list`/`_download`) and reshapes
  its answer (`via_route()` keeps the job's `failed`).
  - `describe_page` gives `page` exactly as `/api/page/schema` does
    (tested against `page_schema_json(page_schema(...))`).
  - `run_page` takes `request` as the route does (required; `{}` is the
    page's defaults) and an `image` of `width`/`height` only (filled in
    from the page's aspect, `tool_image()`). It returns the PNG as image
    content, tables cut to 20 rows and 20 columns with a note pointing to
    `download_page` (`mcp_tables()`, numbered for `table`), the Methods
    with references, the R code, warnings and the preparation. Settings
    that are not enough answer `needs` (not an error), as the route does,
    with no usage counted (`needs_response()`).
  - `describe_project` gained `state` (whole, as `set_project_state`
    takes it), `detected` and a `note` with the order of the tools.
  - `describe_workflow` with `answers` resolves the steps without storing
    anything (`workflow_answers_check()` returns the state) and lists
    `roles_to_set`; `start_workflow` stores them through
    `api_workflow_start` and returns `roles_set` (`role_changes()`, each
    with `said`, from `role_said()`). Each step carries its `say` as plain
    text; `settings` (the browser's address form) is dropped.
  - The instructions (`mcp_instructions()`) and the descriptions give the
    order: describe_project, list_pages or list_workflows, describe_page,
    run_page, keep_result, download_report.
- **One mechanism per idea.** `tool()` gained `usage_fn` and `summary`,
  and takes its usage kind from `usage_tool_kinds` (`run_page` "plot" with
  the page as `fn`, as `/api/page/run`; downloads "download"; the state,
  workflow and Report tools "manage"; the descriptions "describe").
  `tool_call()` now: usage kind (`usage_tool()`), caller, the project's
  session (`tool_session()`), change cap, then, for a tool marked
  `summary` whose project summary is not in memory, a `work_summary` job
  whose finish runs the tool (`tool_run()`: argument check, `usage_args()`
  as for a route, rule, handler, change record). A handler's job can
  carry `failed`; `mcp_call_tool()` calls it before answering with the
  error, so a failed run gets its visit-log entry as in the browser.
- **A tool works on the saved project** (decided here, following
  `set_field_type`). The visit log, kept results, workflow runs and the
  state belong to a working copy; a tool has none, so `working_copy()`
  (`R/report.R`) returns the owner: the session's draft, or, for a tool
  session (`saved_copy = TRUE`), the project. `log_visit`, `kept_item`,
  `visit_rows`, the report-item functions, `workflow_runs`/`_run`/
  `_run_start`/`api_workflow_forget` and `update_state()` (which writes
  `projects.state` for a project owner) all take it. Hence the four tools
  that change those rows need `editor` and the `write` scope, where their
  browser routes are `viewer` (the browser writes to the viewer's own
  draft). `run_page` writes the visit log only when the caller could
  change the project (`log_visits`: editor and `tool_writes()`), so a
  read-only app leaves no trace in a project.
- **A result table sends at most 5,000 cells** (`table_max_cells`,
  `table_rows_sent()` in `R/worker-page.R`). Found by the load test: a
  Distances run on gems (a 1,006 x 1,006 matrix) made the main process
  spend 50 s turning the answer into JSON, during which it answered
  nobody (`jsonlite` takes about 50 us a cell of the unboxed rows). 20,000
  cells still took a second. The browser already says "The first N of M
  rows"; downloads and the Report's zip have every row.
- **Legacy import.** The server side was there (`add_project()` stores
  the old depth in the state's preparation; detection comes from the
  summary). The browser treated any stored state as confirmed, so an
  imported project (state holding only the depth) skipped the
  confirmation screen. `confirmDue()` (`js/actions.js`) now decides from
  `stored.confirmed`; uploading and opening a project an editor has not
  confirmed go to `#/confirm`, which shows the guesses (`fresh`), and the
  Summary's button reads "Check". `test-legacy.R` opens an import with the
  real summary.
- **Load test** (`loadtest/loadtest.R`): people confirm the guessed roles
  (`/api/project/state`), then run pages (`/api/page/schema` once per
  page, `/api/page/run`, `/api/page/status` every 2 s while waiting),
  keep and list results, view the Report, download tables, read tables
  and walk "Compare groups" (`/api/workflow/list`, `/questions`,
  `/start`, `/progress`, each step a page run with `workflow` and
  `workflow_step`). Group tests and Ordination use a new rarefaction seed
  each time so PERMANOVA is always computed. The flood is 40
  `/api/page/download`; AI apps call `run_page`. A run with a setting
  still needed counts as 298. One run (4-core VM at 2.1 GHz, `cpus = 4`,
  local mode, 10 people for 3 minutes, flood of 40, 2 apps x 5 rounds x 6
  calls; 1,365 requests): page runs 231, 225 done, 4 answered 298, 2
  answered 503 during the flood; response median 0.43 s, 95th
  percentile 3.2 s, longest 15.5 s; wait median 0, 95th 1.0 s; run on a
  worker median 0.12 s, 95th 1.1 s; 92 workflow steps; whole page load
  median 1.2 s, 95th 6.0 s (a fresh server reads each project once);
  flood 30 queued, 10 answered 503; 60 of 60 `run_page` calls, median
  0.65 s, 95th 1.7 s, 47 kB each; probe median 0.04 s, 99th 0.53 s,
  longest 0.78 s. Results in `loadtest/results/20261204T075614Z-*`.
- **Server.** `deploy/Dockerfile` installs mieco through `Remotes:`
  and checks that mieco, rbiom, zip and svglite load; the optional list is
  `openxlsx bcrypt` (zip and svglite are imports now; the rbiom plot
  extras went); the ecodive work-around went with rbiom 4 from GitHub.
  The Caddy download matcher names `full.` only. The server article has
  "Upgrading from the earlier design": back up, rebuild (mieco from GitHub, the token
  if rate-limited), start (migrations 9, 10, 11, with `db_backup` and
  `db_migration` lines), confirm the projects, tell users (no `.qza` or
  mothur `.shared`, `make_plot` is `run_page`), and move anything that
  called `/api/plot` or the rarefaction route to `/api/page/run`.
- **Articles.** README, ai-apps, data-handling, legacy-import,
  local-install and server describe the revamped atima; the example script
  (`inst/www/examples/atima_mcp.py`) uses describe_project, describe_page
  and run_page and was run against a local server. Three screenshots in
  `man/figures/` (taken with Playwright from a local server).
- **Open questions.** (1) Should a viewer's app be able to keep results
  or start a workflow? In the browser a viewer can, in their own draft;
  a tool has no draft, so it is refused. A per-user, per-project working
  copy for tools would allow it. (2) Saving an older browser draft copies
  its visit log, Report and workflow runs over the project's
  (`report_copy()`), so results kept by an app in the meantime are
  replaced. (3) `start_workflow` sets roles without the confirmation
  screen; its result says which, and the app is told to say so. (4) The
  page load on a fresh server waits for a worker to read the project;
  loading the example summaries at start-up would avoid it.
- **For the release step.** The version is still 5.0.1 (the server
  reports "ATIMA 5.0.1" and the Methods cite it); RENOVATION.md has the
  release set 6.0.0. There is no NEWS.md: the release notes can start
  from the upgrade steps in the server article. The Docker image was not
  built here (no Docker daemon).

### mieco update (2026-12-04)

atima now builds against mieco `b7fa1d1` (was `6dd9f8a`), which closed
most of the gaps atima had worked around (the list sent to mieco, items
1 to 37). The version stays 5.0.1.

- **Gone.** atima's own Methods sentences (`R/methods-own.R`): mieco has
  a sentence and references for every function. atima still leaves out
  the inputs a sentence names (", with counts from rarefy()"), since its
  preparation sentences come first. The fallbacks of `result_title()`
  (every result has a title; the step's title or the page's label is
  only for a drawing step). Table renaming and fallbacks: a step's
  `table` names mieco's parts (`as.data.frame(x, part = )`), so the
  `".row"` part, the list elements and attributes, the pairs table made
  from a list of distances and the sample column made from row names
  went. Distances are now one row per pair (`item1`, `item2`, the
  metric), which keeps them well under the 5,000-cell cap; the cap
  stays. The history completed for `da_sensitivity()` (its `...` is
  recorded now). Source tracking's depths worked out from the summary's
  reads by value (`level_reads`, `data_defaults`, `page_def_for()`):
  mieco drops sinks shallower than `sink_depth` with a warning
  (`mieco_sinks_dropped`). The network's `isolated = FALSE` default (no
  longer drawn by default). Which methods `da_sensitivity()` can vary
  now comes from mieco's rules, not from the method registry.
- **Kept, and why.** The column-values mechanism of `check_plot()`: the
  dot charts of `mpd_ses()` and `mntd_ses()` still take `groups` as
  values without a `data` argument. `finish_design()`: it is how the
  roles become a method's design, not a check (mieco now checks a
  wrapper's arguments against the method chosen). The step failure
  wording for `mieco_norm_error`. There was no rewording of mieco's
  zero, sink or sample messages to remove.
- **New.** Rules of a kind of result (a rarefaction curve by coverage
  takes no depth) and rules on the number of levels (a ternary plot's
  three groups, MiRKAT's two), counted among the samples the preparation
  keeps, are needs before a worker is used; `any_of()` with `...`
  requires the other member (`mantel_regression()`'s formula,
  `varpart()`'s sets). A selector whose default is `NULL` offers it
  (Power: `alpha_power()` chooses its test). Plot controls filled from
  the result (`choices_in`: SIMPER's pairs, a model's covariates, the
  metrics of a test) become lists once the result is drawn. A
  composition plot's `feature_groups` is a rank of the taxonomy coarser
  than the preparation's; the worker and the R code give each feature's
  group. What explains it offers variation partitioning (`varpart()`,
  sets of columns named by them; the R code writes the sets, which
  mieco's history leaves out because a list is not a small value). Core
  features can test the abundance of the core of all samples between
  the groups (`core_abundance()` then `alpha_test()`). The Pairs page
  draws mieco's dot chart of the pairs.
- **Still to look at.** The network's labels crowd on a circle of 120
  features; a ternary plot's point labels cover a vertex label. A test
  of core abundance is titled "Kruskal-Wallis Test of core_abundance"
  and its Methods sentence says "Alpha diversity was tested" (mieco's
  words). A plot control of a single choice from the result whose
  default is `NULL` reads "None".


### Working copies for AI apps, and four follow-ups (2026-12-04)

- **Working copies for AI apps.** Daniel chose to give apps what the
  browser gives, sign-in optional included. Each caller (a person, or a
  guest) has one working copy per project: a `sessions` row with
  `for_tools = 1` and a draft, made by the first page run or change,
  found again by user and project, dropped after `session_hours` unused
  (by `tool_copy_find()` or the cleanup) or by `discard_changes`
  (`R/mcp-copies.R`). Reading tools read it if it exists. Changing it
  needs only the `read` scope and the viewer level, as in a tab, and is
  neither capped nor recorded; `save_project` (editor, `write`) and
  `save_project_as` (viewer, `write`) are the browser's Save and Save as.
  Every result carries `working_copy` (`exists`, `unsaved`, `parts`,
  `can_save`, `can_save_as`, `expires_utc`, `note`). A copy whose
  project's file changed takes the project's file and state, and says
  so once. Answers R8's open question (1).
- **The Save rule** (R8's open question 2). A draft remembers what it
  started from (`drafts.copied`: row keys per table, `bf_id`, `state`)
  and marks its own rows `changed`. Save writes the file and the state
  only if the copy changed them, upserts the rows it added or changed by
  key (page and settings, or workflow), removes the rows it had and
  removed, and leaves everything else; the Report's order is the copy's,
  then the project's other items. The same item changed by two copies:
  the later save wins. The browser's Save uses the same rule
  (`save_copy()`, `report_merge()`); drafts from before migration 13
  count as having changed everything, as Save always did.
- **Apps that have not signed in** (`auth = "oidc"`). A request to `/mcp`
  without a token is a caller who has not signed in: read tools, copy
  tools, Save as and Save (a guest's own project), and `sign_in`, which
  answers with the 401 that makes an app sign in, as does any tool that
  needs it. Every tool takes `guest_key`; the first change makes a guest
  and returns the key (a guest's auth token, kept for `guest_days`).
  Only guests' tokens are taken. Private and unknown projects get the
  same answer. Jobs count against the guest, or the address.
- **Default rarefying depth** leaves negative controls out (the roles'
  `control`), and says so in the preparation line ("negative controls not
  counted"). **Visit log names** go only to editors, in the browser,
  the Report's files and the tools. **Kept results** carry the file
  hash and state they were made from (`made_from`, migration 12); the
  Report says when one is made again from changed data.
- **Security tests** in `test-mcp-copies.R`: another person's copy and
  item ids, a private project without a token (same answer as no
  project), write tools as a viewer, made-up, expired and signed-in
  browser tokens as `guest_key`, the copy tools and a guest's projects.
- **Open questions.** (1) A guest's work is not carried over when the
  app signs in (the browser carries a guest's over); the article says how
  to keep it by Save as and opening the project's link. (2) No uploads
  and no `copy_project` for apps that have not signed in. (3) Apps from
  one hosted app's servers that have not signed in share one address's
  `jobs_per_user` until they are guests. (4) No limit on how many guests
  are made, as in the browser. (5) The visit log counts as an unsaved
  change. (6) Migrations 12 and 13 may clash with other work in progress;
  the server article's upgrade steps name 9 to 11 only.


### MCP sessions for apps that have not signed in (2026-12-04)

- **The owner's decision.** "Use the MCP session id (`Mcp-Session-Id`
  header) to identify app sessions as the equivalent of a cookie for
  browser sessions. It's fine being limited to a single ai session.
  Provide a way for an ai session to upgrade from an MCP session id to
  an oauth id by logging in, preserving their active project. Also allow
  guest app mode to upload new datasets, the way that guest browser users
  can." `guest_key` is gone, with no fallback.
- **Sessions** (`R/mcp-session.R`, migration 14, `mcp_sessions`). On a
  server with accounts, an app of the handshake era (2025-03-26 to
  2025-11-25) gets an id in the answer to `initialize`. Streamable HTTP's
  rules: a request without it is 400 (`-32600`), an unknown, expired or
  ended one 404 (`-32001`), a notification needs none but a bad one is
  404, and `DELETE /mcp` ends it (204; 405 without accounts). The id is
  `bearer_new()` (64 letters and digits, the auth cookie's form), kept as
  `bearer_sha()` only, and kept `guest_days` after its last use, which
  also touches the guest's `seen_utc`. The guest is made lazily, by the
  first tool that needs one (`tool()`'s new `needs_user`: a working
  copy's change, Save as, an upload, a copy), inside the call's
  transaction, so a call that fails makes nobody. The browser still makes
  its guest at `api_init_session`. Ending a guest's session deletes the
  guest and its working copies; its projects then have no holder and the
  cleanup erases them. Revision 2026-07-28 has no sessions (SEP-2567), so
  its requests ignore the header, as that revision asks; an anonymous
  2026 app reads and runs pages, and a tool that would keep something
  answers the 401 sign-in request saying why. A local install gives no
  sessions.
- **Signed-in apps.** `initialize` with a token gives an id tied to the
  account; the id alone gets the 401 sign-in request, the id with
  another account's token 404, and DELETE needs the token. Every guest
  path checks `is_guest`, so no session id reaches an account's data.
- **Signing in keeps the guest's work**, through `adopt_guest()`, which
  the browser uses, extended to move tool working copies (the guest's
  wins over the account's own copy of the same project), `app_uploads`,
  `app_changes` and `mcp_sessions`. Two ways: (a) a request with a valid
  token and a guest's session id (also on a new `initialize`); (b) for
  apps that start a new session after signing in, the 401 a guest's
  session gets (sign_in, or a tool that needs it) adds the scope
  `guest:<43-char code>` (in memory, `oauth$links`, ten minutes, one live
  code per session). `/oauth/authorize` lets the first request that
  brings it hold it (`oauth_link_claim()`: no other live holder; the
  first client_id binds it), the approval page says the guest's work
  will move, approval binds it to the code's SHA-256 (cancel releases
  it), and `/oauth/token` with that code (PKCE) moves the work
  (`oauth_link_use()`). The token's scope never includes `guest:`. What
  came over is noted in `app_grants.carried` and added once to the next
  tool result as `signed_in` (note, projects, working copies with their
  unsaved parts).
- **Uploads and copies for guests.** `upload_project`,
  `upload_component` (a guest's own projects), `upload_status` and
  `copy_project` are offered to guests. The ticket result gains `url`
  and `fields`; `upload_project` takes `content` (up to 100,000
  characters) and `filename` to make a project in the call, through
  `work_import()` and `add_project()` as a browser upload. A guest's
  tickets have no grant, and are counted and found by user.
- **Guest cap.** `guest_new()` makes every guest, browser and app: one
  address may make `guests_per_hour` an hour (default 100, `run()`
  setting and `ATIMA_GUESTS_PER_HOUR`; `guest_starts`, rows kept an
  hour), else 429 (a tool error for an app). Caddy's `/api/session/init`
  limit stays.
- **Shared machinery changed.** `adopt_guest()`, `bearer_new()` and
  `bearer_sha()` (auth tokens use them), `guest_new()` in
  `api_init_session()`, `route()` allows `DELETE` for raw routes only,
  `check_origin()` covers DELETE, httpuv's first check moved to
  `check_request_headers()` and lets a bodiless DELETE to `/mcp` through,
  and the cleanup (`cleanup_apps()` removes expired sessions and old
  `guest_starts` rows; `cleanup_guests()` keeps a guest that has a
  session).
- **Security tests** in `test-mcp-session.R` and `test-mcp-copies.R`:
  made-up, malformed, expired and ended ids and a browser cookie as an
  id (one 404 for all); an id used after the upgrade (401); one session
  reaching another's copy, report items, uploads, upload status and
  projects; a signed-in session's id alone, with another's token, and
  for DELETE; a private project and a missing one, to a session with and
  without a guest; link codes reused, expired, made up, cancelled, held
  by another app, and used after the session ended; an upload ticket
  reused and used by someone else (the project is the issuer's); the
  guest cap for browsers and apps together, per address, per hour.
- **Run end to end** against a local server with accounts and the mock
  provider: the example script as a guest (BIOM upload by ticket, a
  table inline, run and keep, `--keep-session`, `--session`, DELETE, a
  404 after it), then with an access token minted in the database and
  the guest's session (the guest's project and working copy moved, and
  `signed_in` printed). The link code was not run end to end: an app
  needs a Client ID Metadata Document at a public `https://` address.
  This found that httpuv's first check refused DELETE.
- **Open questions.** (1) Revision 2026-07-28 recommends server-minted
  handles passed as tool arguments for state, which is what `guest_key`
  was; anonymous 2026 apps now cannot keep anything. (2) Option (b)'s
  residual risk: whoever sees the sign-in request's scope before the
  person's own app brings it to the approval page can take the guest's
  work into their own account (ten minutes, once, first app wins).
  (3) Hosted apps share an address, so `guests_per_hour` may need
  raising for them. (4) Apps make their guest lazily, browsers eagerly.
  (5) A guest's working copies are carried over at sign-in for apps but
  a browser's open tab is not.

### One guest identity for browsers and apps (2026-12-04)

- **The owner's decision.** "Yes, I'd like both app and browser users to
  get a guest_id when they're not logged in, and have atima use that for
  server-side session persistence which can be transferred to an oauth
  client_id when they log in. We need to support the latest mcp version,
  so it sounds like we'll need to hand the app a token for them to hand
  back with every request ... A shared code path behind the scenes is
  always the first choice, but only if it's reasonable. ... For both app
  and browsers, unsaved working copies should carry over at sign-in."
  Answer to "too much to expect": it is a reasonable ask. 2026-07-28
  recommends exactly this (server-minted handles passed as tool
  arguments), and the id is asked for in three places the model reads:
  the instructions, the tool schema and every guest result. (Not tried
  with a live model here; the example script sends it.) Open question (1) of the previous section
  is closed: anonymous 2026 apps keep work again.
- **Three carriers, one guest.** A guest is a `users` row with
  `is_guest`. A browser carries it as the auth cookie (an `auth_tokens`
  row); an app as `Mcp-Session-Id` (2025 revisions) or as the
  `guest_id` tool argument (2026-07-28). Both app carriers are rows of
  `mcp_sessions` in one id space (`bearer_new()`, kept as `bearer_sha()`,
  `guest_days` after last use), so an id minted for one works in the
  other. Cookies and app ids are not accepted in each other's place: a
  cookie is a browser credential (httpOnly, SameSite, CSRF-checked) and
  must not become something a model pastes into a chat, and an app id
  must not open a browser tab. A guest id sent as a cookie is just a
  missing cookie (a new browser guest); a cookie sent as a header is 404,
  and as `guest_id` the unknown-id refusal. No migration: schema stays 14.
- **Resolution** (`mcp_resolve_caller()` in `R/mcp-session.R`, the one
  function that decides who an app is, after the token check):
  (1) a valid access token decides who the caller is; a guest carrier
  alongside it only carries that guest over (below) and never widens
  access; (2) without a token, on 2025 revisions the header names the
  guest, and a `guest_id` argument, if sent, must name the same session
  or the call is refused; (3) on 2026-07-28 the argument names the guest
  and the header is ignored, as that revision asks. `guest_id` is taken
  out of the arguments before strict validation (`mcp_take_guest_id()`),
  so every tool accepts it and none sees it. Any id that is unknown,
  malformed, expired, ended, a signed-in session's, an access token or a
  cookie gets one refusal, word for word the same (a tool error on
  2026, saying to call again without it; the header keeps 404).
- **Lazy, in the transaction.** An app's guest is still made by the
  first tool that needs one (`needs_user`), inside the call's
  transaction; on 2026 that also mints the `guest_id` (`tool_new_guest`).
  A call that fails makes nobody and returns no id. Every result for a
  guest starts with `guest_id` and `guest_id_note`: 'Send "guest_id":
  "..." with every later tool call in this conversation, unchanged;
  without it this server cannot find your work.' A failed call by an
  existing guest repeats the sentence. The instructions, every tool's
  `guest_id` property and the guest note say the same; reading and
  running pages still need no guest and give no id.
- **The browser stays eager.** A tab always needs a draft (its working
  copy) to show a project, so `api_init_session` keeps making the guest
  at page load; making it lazily would mean a second, guest-less draft
  path through every route. The cap is the same (`guest_new()`).
- **Sign-in carries everything over**, browsers and apps alike, through
  `adopt_guest()`: projects, uploads, report items, every `sessions`
  row (tabs and app copies; the old `for_tools` filter is gone), app
  changes and app sessions. Apps: a token with the guest's header or
  `guest_id`, or the `guest:<code>` scope, as before; the first signed-in
  result says `signed_in`, lists what moved and `replaced`, and says to
  leave `guest_id` out from then on; each later call that still sends one
  is answered normally, with "This app has signed in: leave guest_id out
  ...". The
  old id then opens nothing: alone it is the unknown-id refusal (401 as
  a header), with the token it is set aside.
- **Browser tabs keep their unsaved working copies.** `sign_in()` makes
  the new token first and, when the previous one was the guest's (or the
  same account's), moves that browser's open tabs to it (`SIn5`) before
  revoking it. The tab that signs in remembers its session key and hash
  in `sessionStorage` (`rememberForSignIn`), and the page after the
  callback asks `/api/session/init` to `resume` that tab
  (`session_resumable()`: an open, non-tool tab of this very token; with
  an access key, of the same project). It shows a notice and tells the
  other tabs over a `BroadcastChannel`, which resume their own keys. The
  sign-in confirmation ("your unsaved changes will be lost") is gone.
  Signing in as someone else still closes the previous person's tabs.
- **The same-project rule.** The guest's copy is kept and nothing is
  merged. An app has one copy per project, so the account's older copy
  of the same project is dropped and named in `replaced`. Browser tabs
  are separate drafts already, so the guest's tab and the account's tab
  of the same project both stay; whichever is saved last wins, the usual
  Save rule.
- **Where the paths stay apart.** Eager guest (browser) and lazy guest
  (app); per-tab drafts and one copy per project; DELETE ends only a
  header session (a 2026 guest ends by expiry); resume through
  `sessionStorage` exists only for browsers. Everything after "who is
  this" is shared: `adopt_guest()`, `guest_new()`, the cleanup.
- **The metadata bug.** `run_page` on a table uploaded without metadata
  failed with "`data$columns` must be a list named by column":
  `check_data()` built `columns` as `list()`, which is unnamed when
  empty, and mieco's `schema_data` refuses that. It is now a named empty
  list. Pages that need a metadata variable now say "This project has no
  sample metadata: add a metadata table to it first" (`needs_no_metadata()`,
  `needs_unmet()`), and `stop_arg` no longer doubles a final period. A
  test runs every page on a project with no metadata.
- **Security tests** (`test-mcp-guest-id.R`, `test-oidc.R`): the same
  refusal for made-up, short, long, empty, spaced, numeric, list and null
  ids, expired and ended ones, a guest's and an account's cookie, an
  access token and a signed-in session's id; two guests cannot reach each
  other's work by argument or by header; header and argument disagreeing
  on 2025 is refused, the header ignored on 2026; ids interchangeable
  between app carriers only; token plus `guest_id` carries over once, the
  old id then refused; the link scope for an argument guest; the guest
  cap counts browsers, 2025 sessions and 2026 guest ids together; resume
  refuses a made-up key, another browser's key, another project, and the
  old cookie.
- **Run end to end** against a local server with accounts and the mock
  provider. The example script (`atima_mcp.py`, now 2026 by default,
  `--protocol 2025-11-25` for sessions, `--guest-id`, `--save-as`): on
  2026 a table without metadata uploaded inline, ordination, keep, Save
  as, a BIOM by ticket, a rerun with `--guest-id`, a made-up id refused;
  on 2025 the same with `--keep-session`, `--session`, DELETE; then with a
  token minted in the database plus the guest's id on both revisions
  (carried over, `signed_in`, the old id refused). Playwright against
  `loadtest/mock-issuer.R`: a guest sets a role, runs ordination and
  keeps it, a second tab is open on another project, signs in through
  the provider's form; the tab comes back on the same working copy,
  unsaved, roles and report item kept, its hash restored, and the other
  tab follows as the account. No console errors.
- **Shared machinery changed.** `adopt_guest()` (all sessions, returns
  `replaced`), `sign_in()` (token order, moves tabs), `api_init_session()`
  and `/api/session/init` (`resume`), `tool_run()`'s result chain,
  `tool_definition()` (`guests`), `stop_arg`, `check_data()`, the MCP
  instructions, and `startSession`/`signIn` in the front end.
- **Open questions.** (1) Only a tab that resumed tells the others. If
  the sign-in finishes somewhere else (a provider page opened in another
  window), the open tabs still work, since their drafts moved to the new
  cookie, but go on showing "guest" until reloaded, and a reload starts
  a tab afresh, as it always has (the session key lives in the page).
  (2) A token plus a different live guest's id carries that guest over;
  knowing the id is the proof, as with the header. (3) A model that
  forgets `guest_id` makes a new guest on its next keeping call,
  silently; `guests_per_hour` caps it and the old guest expires. (4) A
  2026 guest cannot be ended on request, only by expiry; an `end_guest`
  tool would be easy. (5) Open questions (4) and (5) of the previous
  section are settled above.

### Plot controls tidied (2026-12-07)

- **Decided (Daniel).** How a control is presented is atima's, not
  mieco's: `mieco_schema()` and `mieco_check()` stay in mieco as its
  input contract (what is valid, enforced by its own validators and
  tested there); labels, order, what is on show, short names of choices
  and tooltips are atima's, in `R/controls.R`. An argument the tables
  there do not name still appears, so new mieco arguments need no atima
  change to be usable.
- **What changed on the pages.** Every step shows its selector, the
  controls that pick the samples' variables, and a few that shape the
  figure most; the rest is under "More options", which says how many of
  them are changed and stays open while the user works in it. A control
  with no effect for the other settings is hidden (before, it was shown
  greyed out, as RENOVATION.md's step 11 chose). The "(?)" icons are
  gone: a label that has help underlines, dotted, on hover, with the help
  cursor, and shows its tooltip. A method, metric, test or transform
  shows its short name ("PCoA"); the open list shows each one's long name
  and what it is for, and those the project cannot use, with the reason.
  Plot options of an ordination that only some methods' results use
  (biplot, centroids, links) show only for those.
- **Hidden everywhere:** `add` and `keep_forest` (nothing to do in a web
  page), and the `digits` of an alpha diversity value.
- **The preparation is one line at the top of the controls** ("Genus |
  38 samples | Rarefied", the count from the last run), level with the
  tabs and as high, its full wording the tooltip; a click opens the
  Preparation dialog. Keep and Download are two icons beside the tabs;
  Download opens a dialog (format and size remembered in the browser).
  Every dialog closes on a click outside it.
- **Boxes once called "Test"** say what is tested: "Diversity test",
  "Distance test", "Differential abundance" (the page heading there is
  "Differential abundance test", a page's `title`; its navigation label
  stays "Test").

### mieco judges the controls: `mieco_resolve()` (2026-12-08)

- **Why.** A probe of every page over 14 stress datasets found that every
  run-time failure was a choice the schema had offered as valid, and that
  mieco's conditions were read in three places that differed: mieco's own
  evaluator, and an R copy and a JavaScript copy in atima. mieco now has
  one evaluator, `mieco_resolve(fn, args, data, kind)` (mieco 107292c):
  every problem of a call, each argument's `active`, `why`, `required`,
  and why the data or the other arguments rule out each registry choice.
  atima is now its consumer and keeps no copy of mieco's rules.
- **Deleted**, replaced by `mieco_resolve()`: `choice_disabled()`'s counts
  and tree branches (the page's own `unavailable` hook and
  `choice_warning()` stay), `rules_as_when()` and `requires_when_given()`
  (mieco's `when` now holds the rules that forbid an argument, turned
  round), `rules_forbid()`, `cond_holds()`, `arg_value()`,
  `missing_required()`, the schema's `requires`, `design` and
  `covariates` and the browser's code that read them, the
  "groups is required for design groups" branches of `check_step()`, and
  `control_plot_methods` (mieco's plot arguments carry `methods`).
  `finish_design()` stays: a model built from the roles is atima's; what
  it builds is judged by mieco.
- **The data summary** (`check_data()`) says everything mieco can use:
  per column the samples of each level and those without a value
  (`biom_summary()` counts them now; the summary cache is `data7_`), among
  the samples the preparation keeps where the main process can know them
  (`kept_by()`: chosen by one column at most, and rarefying keeps every
  sample); `n_features`, `tree`, and `values` from the data type. What is
  not known is left out, and mieco takes it to hold. The worker judges
  each step and the plot again with `mieco_data()` of what it prepared,
  before running (`rejudge_step()`), and answers with a need.
- **A run's check** (`check_step()`, `check_plot()`) turns every problem
  into a need, not only the first; a problem with an argument the page
  does not show is still a malformed request (400), unless it is about
  the data. A chosen method the data rule out is now a need on its
  control (it was a 400); one the step's own function cannot run
  (`unavailable`) is still a 400. A default (atima's or the roles') that
  mieco says has no effect is left out. The data arguments a rule rules
  out (`hill_extrapolation()`'s `data` without `incidence`) are withheld
  by `withheld_args()`: `mieco_resolve()` does not describe the arguments
  only R gives, so such an argument follows the one its rule forbids with
  it (a gap reported to mieco).
- **`/api/page/resolve`** takes a run's request and answers, in the main
  process and from the summary, by step `method`, `params` (`active`,
  `why`, `required`) and `choices` (the reason, or null), the plot's
  `params`, and `needs` as a run gives them. A value given to a control
  that is not in force is left out first, as the browser leaves it out.
  The page schema carries each choice's reason for the page's defaults.
- **The browser** asks for it 150 ms after a change (the latest answer
  wins) and before every run, whose request then sends what mieco said.
  Until the answer for the settings on screen comes, a control is shown
  by its `when` (`holds()`, checked against mieco's
  `inst/schema/conditions.json` in the tests); mieco's answer wins. A
  chosen method that becomes ruled out stays chosen, marked, with the
  reason; `prune()` no longer drops a disabled choice from the address.
  A `levels` control (a contrast's two groups) is a multi-select of the
  levels of the column its `of` names, at most `max_n`; a choice of a
  plot that is an attribute of the result (`choices_attr`, the settings a
  sensitivity analysis varied) is offered from the result, as
  `choices_in` is.

### Matrix correlation's variable falls back to a numeric column (2026-12-08)

- **Decided (Daniel):** "Yes, I want the fallback back." The Mantel
  page's variable is the first numeric covariate, else the project's first
  numeric column (not one to ignore), until the user chooses one. It is
  what the page's `role()` declares (`role("covariates", class =
  "numeric", fallback = TRUE)`), used only where a page asks for it; the
  control's tooltip says the default is the project's first numeric
  column when it is (`wired_from`, `wired_tip()`). It reverses f6d1ca9's
  "atima does not guess a column" for this page only.

### What mieco chose "auto" is shown, quietly (2026-12-08)

- **Decided (Daniel):** mieco's reports of what it chose for an argument
  left at "auto" are shown "the way it currently displays warnings above
  plots", but not taking much room nor looking scary: it is expected.
- The worker (`run_captured()`) keeps each `mieco_auto` condition apart
  from the warnings, muffled and once; it is stored with a step's cached
  result, and with a plot's (`draw_page_plot()` now keeps every plot's
  warnings and reports under its own key), so a cache hit shows it again.
  A run's answer has `auto`: by report its step, argument, the control's
  label, the value, mieco's reason and its sentence (`auto_reports()`);
  MCP's `run_page` passes it on.
- Above the figure, under any warnings: one small grey line, "Chosen
  automatically: Folds = 2 (the smallest class has 2 samples); ...", the
  first three, the rest behind "+N more" (`autoSummary()` in
  `js/render.js`). No icon, no warning colors.
- A control whose argument has `auto` shows "Auto" as its default (an
  empty number box with that placeholder, an "Auto" choice), the `auto`
  sentence in its tooltip, and after a run what was chosen ("Auto: 2").
- Built against the contract before mieco has it: the installed mieco
  (107292c) has no `auto` argument yet, so the tests signal a fake
  report.

### Columns atima chose for the user, to confirm (2026-12-08)

- **Decided (Daniel):** "show a message above the plot when atima
  auto-selects metadata columns for the user", with a button to confirm,
  after which the column counts as the user's own choice.
- **What counts.** An argument whose value came from the roles
  (`wired_here`) where atima chose the column: a role it guessed that
  nobody confirmed (`state_default()` marks the guessed roles, the sample
  groups, with an attribute `guessed`; a stored role is not one), or a
  role's `fallback` (Matrix correlation's first numeric column). Not a
  role the user set, a column picked in the control, nor a column made
  from a role (`.control`, `.source`). A model built from the roles
  (`finish_design()`) is built from the groups, which are said
  themselves; its random intercept is the subject, a role that is never
  guessed (only the groups are), so it needs no notice.
- The server says them (`chosen_columns()`): in the page schema for the
  defaults (`chosen`), in a checked request and in a run's answer, each
  `step` (or "plot"), `param`, `label`, `columns`, `from` ("guessed" or
  "fallback") and `role`.
- Above the figure, in the quiet line style of "Chosen automatically":
  "Groups: Body Site was chosen for you. Correct"; several are one line,
  "2 columns were chosen for you. Show", with "Confirm all" past two.
- **Confirming** puts the column in the page's settings exactly as a pick
  in the control would (`confirmChosen()` in `js/schema.js`): it persists
  with the page's settings and is sent explicitly. The run's arguments are
  the same, so the page does not run again. A guessed role is also
  confirmed for the project (`confirmRole()` in `js/roles.js`, as
  choosing a column for a role on a page already does), that role only,
  so no other page asks again; the project then reloads its pages, whose
  results come from the cache. A fallback column is the page's only:
  there is no role it stands for.

### mieco fad7712: "auto" defaults (2026-12-08)

- `log_ratio_features()` chooses its `n` itself ("auto": half a ranking
  under ten features) and says so: `from_result(fewer = )`, atima's retry
  with fewer, is gone, and the report reaches the page with the step's
  others (`derive_args()` captures it).
- A selector left at "auto" (`alpha_power()`'s `test`) chooses no method
  of the registry, as one given `NULL` did; its control offers "Auto"
  first, with mieco's `auto` sentence.
- The summary has each numeric column's distinct values (`n_distinct`,
  cache `data8_`), which `check_data()` gives mieco when every sample is
  kept.
- The preparation's rarefying passes its depth, so `rarefy()`'s new
  "auto" depth is not used by the pages.

### mieco 8be9a99: the workarounds go; no choice ruled out on a guess (2026-12-08)

- mieco closed the gaps atima bridged: `da_sensitivity()`'s `...` is
  judged as `da_test()`'s (`passed_on()` is gone); `params` describes the
  arguments only R gives, with `r_only` (`withheld_args()` is gone: the
  data arguments not in force are read from it); `mieco_resolve(supplies
  = )` takes what the worker gives a step itself (`step_supplies()`), so
  `mantel_regression()`'s and `varpart()`'s "one of `...` or" rules are
  mieco's needs (atima's own is gone).
- `check_data()` sends a fact only when the main process knows it exactly
  for the preparation in force, so that a valid choice is never disabled
  on a guess; the worker judges again with what it prepared. Always: the
  columns' classes, the ranks, the tree, what the table holds. Levels of a
  categorical column: when no other column chooses the samples, with the
  levels rarefying leaves out (each level's deepest sample, `depth_max`,
  now in the summary, whose cache is `data10_`). Samples per level,
  missing values, distinct values, and the number of samples: only when
  no sample is left out but by that column (no rarefying that drops a
  sample). The features and
  their number: only when no sample is left out and the counts are not
  rarefied, counted at the rank among those some sample has (`n_taxa`).
- Notices: the same column of a role given to several controls (a step's
  groups and the plot's) is one "chosen for you" line, confirmed for all.

### Automatic choices are shown in the controls (2026-12-09)

- **Decided (Daniel):** "only show that information using the "auto:
  <value>" format in the relevant plot control", and under the plot, in
  subtle text with an (i), which controls were selected automatically. No
  notices above the plot and no "Correct" button; warnings stay above it.
- **A control left to atima or mieco** (`isAuto()` in `js/schema.js`: an
  argument with mieco's `auto`, or a column from a role atima guessed or
  fell back on) reads "auto", or "auto: <value>" once the value is known:
  a drop-down has it as its first choice ("auto: Body Site"), a box as
  what it holds ("auto: 5", in the color of a value). A guessed or
  fallback column is known at once; what mieco chose is known from the
  last run's `auto` reports, and shown only while the settings are those
  of that run. Picking a value, even the one chosen, makes it the user's,
  shown plainly; the "auto" choice, or an emptied box, gives it back.
  Picking the column of a role atima guessed confirms that role for the
  project (`confirmRole()`), as the "Correct" button did.
- **The rarefying depth** atima chose (the project's default, which the
  user did not set for the project or the page: `page_auto_depth()`) reads
  "Rarefied (auto: 1,183)" in the preparation line, and a run's answer has
  `auto_prep`.
  *Removed on 2026-12-10 at the owner's request: no note under the figure;
  what was chosen is in the controls only ("auto: ...").*

### The preparation box: the table, then what was done to it (2026-12-09)

- **Decided (Daniel):** the box above a page's controls is two lines, the
  table the results came from and what was done to it: "300 Genera × 58
  Samples" over "Rarefied to 1,300 (58/100)", 58 the samples rarefying kept
  of the 100 the preparation selects by their metadata; "auto: " where
  atima chose it (the default depth, or what a page uses instead of the
  shared preparation: "auto: Not rarefied"). No border, a hover and focus
  state; no warning icon for samples rarefying leaves out, which the
  numbers say.
- The numbers are the worker's for the result on screen
  (`page_preparation_short(sizes = )`); before a run, only what the main
  process knows exactly (`prep_sizes()`), else left out.
- Mieco 34f9bac: its defaults now "auto" show in the controls with no code
  of atima's (criterion, max features, perplexity, sizes, thresholds, ...);
  a run of numbers reads "1–7" (`auto_value()`); a word choice "auto"
  among the others (t-SNE's gradient) reads "auto: exact". envfit() takes
  no pseudocount on the page (`fixed = list(pseudocount = NULL)`): with
  its default "auto", mieco 34f9bac asks for the counts the page leaves
  out.

### mieco 257c56b: only the choices a function takes (2026-12-09)

- **A setting mieco no longer offers** (a bookmark's CLR on Core features,
  now percent or none; the `norm` of one DA method kept when another is
  chosen) takes the control's default, shown as such, with no error: the
  browser drops it when the schema arrives and as settings change
  (`prune()`, judging a method's own control by that method's choices),
  and the server's check leaves it out too (`unoffered()` in
  `step_call()` and `check_plot()`).
- **Choices a rule refuses with the other settings** (mieco's `choices`
  for fixed-choice arguments: MaAsLin's transform and norm, ANCOM-BC's
  zeros, ...) come with `/api/page/resolve`'s answer, by control
  (`ruled_choices()`); drop-downs and pickers show them disabled with
  mieco's reason (`ruled`, `withRuled()`), as the selector's methods. A
  value such a rule refuses stays chosen, marked with the reason, and is a
  need of its control (`ruled_needs()`), so "Show me" points at it.
- A need the last run found stays marked while its message is on screen,
  though mieco's fresh answer for the same settings has none.

### Tables, Methods, the calculating box, the Preparation dialog, figure descriptions (2026-12-09)

- **Tables** are as wide as their content (they scroll when wider), and a
  column of numbers has its header aligned to the right with its cells:
  result tables, the metadata table, the Report's tables.
- **Methods** has no lead-in; the calls it names show as code, its
  citations quietly, each a button (a link in the Report) to its
  reference (`js/methods.js`, `methods_html()`). Copy gives plain text.
- **Calculating** counts up the time ("0:07"), and says the cores a
  running result was granted (`/api/page/status`'s `cpus`).
- **Preparation**: rank, then rarefying, each on one line; what rarefying
  leaves out of the samples selected right under them, live; then
  conditions on the samples, added by picking a column (searched): a
  categorical column's values, a numeric column's range, each with
  "Invert" and an "x"; all must hold (`R/prep-samples.R`). A list of
  values is still the shape of a plain condition, so stored preparations
  and bookmarks work as they were. The depth's up and down step from one
  sample's reads to the next among those selected.
- **What each figure is for** (`R/plot-descriptions.R`, by page and
  plot): a novice's description above the figure, with the choices on
  screen put in (`{groups}`, `{metric}`; `[...]` is left out without its
  value); one line by default, all of it, or folded to its caret, as the
  user last chose on any page (the browser's storage, not the address).
  The Report leaves them out: its readers have the Methods, and a page's
  description is help for reading the app's figure as it is set.

### mieco 381ead4: messages in the controls' words, `colors`, the script's wrangling (2026-12-09)

- **Labels**: every call of `mieco_resolve()` (the page's check, what
  mieco says of the settings on screen, the worker's second look) gives
  the page's labels of the controls (`mieco_labels()`), so a need or a
  reason reads "Normalization can't be Centered Log Ratio when Transform
  is log"; the box is named only on a page of several boxes.
- **Colors**: `col` is `colors`; a stored or bookmarked `col` is read as
  `colors` (`renamed_args()`, `renamedArgs()`). The spelling is American
  throughout. The default group colors are mieco's (Okabe-Ito, then
  "Dark 3": `default_group_colors()`), on the Sample metadata page too. A
  figure colored by a field with colors of its own is given them
  (`with_group_colors()`), so the Sample metadata page's colors reach the
  figures again; a plot's Colors control opens the same editor
  (`js/group-colors.js`), saved for the project or for this page only.
- **New plot controls**: the depth curves' x axis limit and scale, the
  box plot's largest p-value with a bracket. A plot's control with nothing
  to choose in the result drawn (the metric of a test of one) is left out,
  as mieco says of the result (`rejudge_plot()`'s `idle`).
- **R code**: `object_parts()`, `keep_samples()` (an inverted condition is
  its `drop`, which keeps samples without a value: the dialog's invert
  does too now), `count_rollup(counts, feature_rank(...))`, and
  `feature_rank(..., by = )` for a plot's feature groups; the metadata is
  not subset. The worker prepares the table with the same calls, so the
  script is what ran.
- Methods: calls in backticks in the plain text, no gap around the code
  in the tab and the Report.

### The header holds the project; the sidebar the analysis; uploads step by step (2026-12-10)

- **Sidebar**: Explore (Guided Analysis and the ten areas), Import, and
  About, which now starts with Home. Home, Projects, the Dataset group
  and Report are gone from it; Home is still a page and the address with
  no page (`#/`) still shows it. The removed pages are gone as pages (no
  redirects: the site is not in production).
- **Header**: Upload, then Projects, in the same style. Under the
  project's title a row of quiet buttons: Summary, Metadata, Taxonomy,
  Roles, Sharing (only on a server with accounts, as before), Report. Each
  opens over the page (`js/modals.js`, `modal()` in `js/widgets.js`),
  drawn by its page module as before and following the project
  (`onBiom`); Roles is its dialog (`openRoles()`), which offers "Skip for
  now" to a project never confirmed. One window at a time; a link inside
  to another page closes it. The row scrolls sideways in a narrow bar.
  Dialogs have an x too.
- **Upload** (`js/upload.js`): six steps in a window: the counts (chosen
  or dropped), the metadata, taxonomy and tree (optional, "Skip"), the
  name (the file's), the data type ("auto: <detected>"), rarefying (the
  Preparation dialog's depth control, `depthControl()`) and the roles (the
  Roles dialog's editor), then "Create project". The counts are sent on
  the first Next (`/api/project/upload`, which makes the project and opens
  it), the other files on the second (`upload_component`); a refusal shows
  on its step in the server's words. Going back sends nothing again; a
  file changed or taken away makes the project again from the counts.
  "Create project" stores the state and saves under the name, and the
  project opens on its first analysis page. Until then the page behind
  stays with the project that was open (`wizard` in the store). Cancel
  opens that project again (from where it was saved) and leaves the new
  one (`/api/tree/leave`), which the cleanup erases. No new routes. The
  `#/confirm` screen is gone.

### Summary pruned; Tree; download and replace each part (2026-12-10)

- **Summary**: the title (an editor changes it in place: the node is
  renamed, `/api/tree/rename`, so the working copy's unsaved changes stay
  unsaved), the description, the public address and the BIOM file. The
  rest went: the numbers, Guided Analysis (in the sidebar), data type and
  roles (Roles), the other downloads (the parts' own; the server still
  makes them for AI apps), links. Publishing moved to Sharing, "Save a
  copy" to the open project's card in Projects.
- **Tree** (`js/pages/tree.js`), between Taxonomy and Roles, always shown:
  without a tree it says so and offers "Add a tree" to editors. The tree
  is drawn by mieco's `plot_tree()` in a worker (`/api/project/tree_plot`,
  `work_tree_plot()`), in the layouts mieco's schema lists for `type`,
  with tip names auto, all or none; each drawing is kept for the session
  by file, layout and names, as exports are. Not a page of the registry:
  a page's preparation (rank, rarefying, samples) has nothing to do with
  the tree, and a hidden page would have touched every check over the
  registry. 5,000 tips draw in 0.1 to 2.5 s.
- **Download and replace**: Metadata, Taxonomy and Tree download the
  working copy's part (tables as tab-separated text, `format = "tab"`,
  the tree as Newick; `source = "copy"`), which uploads again unchanged.
  "Upload replacement" (editors only, in the browser) reads the file
  first (`upload_component` with `check`: `component_changes()`) and asks
  before samples, features or columns go, as an import drops samples a
  metadata file does not list; then replaces. The colors of fields that
  went are dropped; roles are fitted as before (`state_fit()`); a new
  file means new cache keys.

### Search above the navigation (2026-12-10)

- **Index** (`R/search.R`, `/api/search/index`): made from every built
  page's schema as the browser gets it, for a project that has everything
  (rbiom's hmp50), so only what a page offers is in it, with the page's
  labels: pages, methods (a step's selector), metrics, other options (a
  step's, its methods', its plots'), plots (by type and plot function) and
  the mieco functions the steps call. Each entry says where it is (area,
  page, step, control) and what to choose there (value, the method an
  option belongs to, an optional step to switch on, the plot). About 2,400
  entries; made in a worker (about 20 s), kept in memory and on disk under
  a key of mieco's schema, atima's version and the pages.
- **Matching** (`js/search-match.js`): without case or punctuation
  ("bray curtis" = "Bray-Curtis" = "braycurtis"); exact, start, word start,
  anywhere, one letter off; a method's `use_when` line last (so "aldex"
  finds the "ALDEx2-style" Dirichlet-multinomial t-test, the row showing
  that line). Pages, then methods and metrics, plots, functions, options.
  Ten rows; one per page a thing is on, shared between equally good names.
- **Box** (`js/search.js`): a combobox above the navigation; "/" or Ctrl+K
  goes to it (opening the navigation when it is folded or the window is
  narrow); arrows, Enter, Escape. A result goes to its page through the
  address, as a bookmark, so the page checks the settings as for any
  bookmark, and lights the control up as "Show me" does.

### Stars (2026-12-10)

- **Pages and plots** (`R/stars.R`, `inst/sql/016_stars.sql`): a person's
  starred pages, and plots named by page and tab ("richness" and
  "curve/curve"; the rarefaction page's curve is another star), in every
  project; guests' too (they are users). `/api/stars/list`,
  `/api/stars/set` (`page`, `plot`, or `area` to unstar, and `on`):
  starring a plot stars its page, unstarring a page unstars its plots, an
  area is only unstarred; pages and plots that are not there are refused,
  stars of pages no longer built are left out and pruned.
- **Navigation** (`js/stars.js`, `js/stars-model.js`): a page's star at the
  right of its line, outlined on hover or focus (and on the open page's
  line, for touch), filled once starred; an area's while it has a starred
  page, which unstars them all. Shown at once, put back if the server
  refuses.
- **Page**: a star beside the bookmark and the download stars the plot on
  screen; a starred plot's tab has a star for its chart. A page opens on
  its first starred plot it can draw, unless the address (or what the page
  remembers of this visit) names one.

- **2026-12-11, the control role is "Negative controls".** The role `control`
  (blanks: water, extraction-kit, no-template controls, which analyses leave
  out and the Contaminants page compares against) is called "Negative
  controls" everywhere it is named to the user: the Roles dialog and the New
  project step (with help that says what belongs there: not mock
  communities, not a study's control group), the Preparation dialog and box
  ("negative controls left out"), "needs" messages, the Contaminants page,
  the Methods text. Its id, stored settings, the column `is_control` and R
  arguments are unchanged; "controls" in the sense of a page's settings is
  another word and stays.

- **2026-12-11, Guided Analysis lines up with the tabs.** Guided Analysis is
  a row of its own under the search box (`#nav-guided` in `index.html`),
  outside the links that scroll, as high as an analysis page's tab bar
  (`--tabs-h`, its rule included): its rule continues the tabs' as the
  search box's continues the top bar's, on every page (Home too) and
  whether the sidebar is open, closed or over the page. The tabs stay on
  one line: when they do not fit, the tabs not chosen keep only their
  icons (`fitTabs()`, class `compact`), with their names as labels and
  tooltips; every tab is as high as a named one, so their rules line up.

- **2026-12-11, the figure's row.** The bookmark (keep) and the download
  left the tab bar for a row over the figure (`figureHead`), on the right,
  above the figure's right edge; they are the figure's, so the Table,
  Methods and R code tabs (with their CSV and Copy) do not show them.
  Keeping keeps the whole result, from the figure's tab, where a page
  opens. On the row's left, what the figure is for: one line cut short
  with "more..." (only when it is cut), or all of it followed by "less";
  the chevrons and the folded-away state are gone (a stored 0 is one
  line). The row is as high as the tools with or without a description or
  a result, so the figure's box keeps its size: one `/api/page/run` per
  visit.

### Settings and the save button (2026-12-11)

- **Header**: one line. The project's title and a cog are one button
  (framed on hover and keyboard focus; the cog faint until then) that opens
  the project's **Settings** (`js/settings.js`, `openPart('settings', {
  tab })`, `openSettings(tab)`). The row of links under the title
  (Metadata, Taxonomy, Tree, Roles, Sharing, Report) is gone.
- **Settings**: one large window of tabs: Description, Metadata, Taxonomy,
  Tree, Roles, Sharing. A tab is drawn the first time it is chosen and kept
  while the window is open; the window keeps its size. Description: the
  title and description, saved with a button (`/api/project/save`, which
  saves the working copy too, as the title's dialog did); read only for
  viewers. Metadata, Taxonomy and Tree: as their windows were, changes
  applied at once to the working copy. Roles: the Roles dialog's editor,
  saved with a button into the working copy, "Skip for now" for a project
  never confirmed, which opens on that tab. Sharing: as before without
  Export; without accounts only a public project has the tab (its address).
  Description or Roles with changes not saved ask before the window closes.
  Texts that named the old places say "Settings > Roles" and so on.
- **Save** (`js/save.js`): a split button. Its left saves: the working copy
  becomes the saved project for an editor (`/api/project/save` with the
  title and description as they are); anyone else saves a copy. Disabled
  with nothing to save, marked with something, a tick for a moment after.
  Its arrow opens a menu: Save as (a copy, title and description asked,
  which opens: `/api/project/save_as`; Projects' "Save a copy" is the same
  code), Export, Report (the Report window).
- **Export**: a file of the working copy (`source = "copy"`), grouped: the
  whole project (BIOM HDF5, JSON, tab-separated; Excel; QIIME 2 and mothur
  zips), one part (counts, metadata, taxonomy, tree) and R objects
  (phyloseq, and new: SummarizedExperiment and TreeSummarizedExperiment
  through rbiom's `convert_to_SE()` and `convert_to_TSE()`); new also
  `counts` (`rbiom::write_counts()`, which `read_biom()` reads back). Only
  what the server can make (`export_choices()`); a part the project lacks,
  disabled with why. The Excel workbook of the working copy is rarefied at
  the working copy's depth.

### Stars for tests and metrics; the recent bar's starred plots (2026-12-11)

- **Stars**: every star's tooltip is "Remember for later". A page's starred
  plots' tabs come first (each kind in its own order). Tests, methods and
  metrics are starred too: in the open list of a control that picks from
  mieco's registries (a step's selector, a metric), a star in the upper-right
  corner of each option's row stars it without choosing it or closing the
  list; the starred ones are listed first, under "Starred", from the next
  opening, on every page with that control. They change no default. Kept by
  the control's name and the choice's id in `star_choices`
  (`inst/sql/017_star_choices.sql`), listed and set through `/api/stars/list`
  and `/api/stars/set` (`param`, `choice`), at most 500 a person.
- **Recent bar** (`js/recent.js`, `js/recent-model.js`): the pages visited
  lately, and the starred plots seen lately, a tab each, with a star, named
  by page and plot ("Test: MA"), in place of their page's tab; a page can
  have several. A page with a starred plot in the bar gets no tab of its
  own; seeing it or another of its plots adds nothing. Unstarring a plot
  takes its tab away (the page's comes back when it was the last); starring
  the plot on screen turns the page's tab into the plot's. A starred plot's
  tab opens its page on that plot.
- **The plot last viewed**: each page remembers, in this browser, the plot
  last viewed on it (`atima.lastPlot`), and opens on it: after the address's,
  the one chosen in this tab and the first starred plot (see LEfSe's
  cladogram below for the order).

- **2026-12-11, save, tabs, cog, controls.** The save button is disabled with
  nothing to save, enabled with something, and highlighted only when the
  user is signed in (`store.hasAccount()`) and an editor of the project; its
  menu is always there. A plot tab cut to its icon shows its whole name
  while the pointer is on it, over the tabs beside it and letting the
  pointer through (so nothing moves and the tab under the pointer is the
  one named). More room between the title and the cog. The heading over
  an analysis page's controls is gone; "back to the defaults" ends the
  preparation's line.

- **2026-12-11, Download and Copy.** One look and one label set
  (`downloadButton()`, `copyButton()` in `js/dom.js`): "Download", with its
  format in parentheses when it has one ("Download (CSV)", "(TSV)",
  "(Newick)", "(HTML)", "(Word)", "(zip)"), and "Copy", small, each at the
  right end of its content's row of tools, or just above the content: a
  result's table (search on the left), the R code (Copy above it, as the
  Methods'), the metadata and taxonomy (search on the left; Upload
  replacement, then Download, on the right), the tree (with its layout and
  tip names, no lead-in), the Report, Sharing's and AI apps' addresses, the
  citation, the usage numbers. The figure's own download stays as it is.

- **2026-12-11, LEfSe's cladogram.** mieco's `lefse()` tests every clade of a
  taxonomy with `taxonomy`, an argument only an R caller gives, which also
  takes `TRUE` (the taxonomy the rbiom object holds). Such an argument (a
  "switch", `R/schema-switches.R`: `r_only` with mieco's "logical" form;
  today only this one) is offered as a yes/no, "Test every clade", on show,
  on by default; atima passes `TRUE` itself (`switch_args()`), so the R code
  reads `lefse(biom, groups = ..., taxonomy = TRUE, data = biom)`. It is off,
  with why, when the project has no taxonomy, or when the page's rank sums
  the features (a summed table holds no taxonomy, and the clades cover the
  ranks anyway). With it, LEfSe's result has a row per clade and the "tree"
  plot, the cladogram, which comes first (`result_types()`), with its layout
  (`layout`); without it, the bars only, and the browser does not ask for
  the tree (the plot's `switch` in the schema). Not on Sensitivity or the
  Log ratios' ranking (hidden there). Which plot a page shows: the one
  chosen or drawn last, if the result can have it; else the first starred;
  else the one last viewed on the page; else the result's first.

- **2026-12-11, offering a page's choice to its role.** A column chosen on a
  page for a control a role sets (Groups, say), when the role is set to
  another, is no longer asked in a dialog: a small box appears to the left of
  the control's label, pointing at it (`offerDefault()` in `js/roles.js`),
  with "Make default" and an "x" (this page only, ask again), whose ring
  counts down 5 seconds before it goes by itself. The pointer or the
  keyboard on it stops the countdown for good and shows "Never" and
  "Always" (always shown without a pointer). It is not modal: the page's
  run does not wait for it, it takes no focus, one shows at a time and it
  goes with the page. "Make default" sets the role in the working copy;
  "Never"/"Always" are kept in this browser (as the old "don't ask" was),
  and Settings > Roles changes them back ("When I choose another column
  for a role on a page: Ask each time / Always / Never").

- **2026-12-11, colour gradients (mieco ea535f9).** A control mieco gives
  `from = "gradients"` (a heat map's `colors`, a tree's, the core features')
  is a list of mieco's gradients by name, each with a strip of its colours,
  grouped Sequential then Diverging, first "Default" (the plot's own, which
  the schema does not name). The R code says the one that ran (`colors =
  "roma"`). The groups' colours are not sent to such a control
  (`with_group_colors()`); they stay where colours are categorical. No
  reversed gradients (mieco's check refuses "-name"). The gradients are
  searchable by name, as every choice is.

- **2026-12-11, other names of methods.** The search index carries mieco's
  aliases of each choice (`aliases`, "aldex", "adonis", "betadisper",
  "mannwhitney", "indval", ...), matched as names are, lowercase letters and
  digits only. A row found by an alias, when its own names do not match,
  shows it: "aldex -> Dirichlet-Multinomial t-test". The index's key is
  "search2".

- **2026-12-11, a plot's size by hand.** The figure's lower-right corner is
  a grip: dragged, the plot shrinks or grows round its middle (the upper-left
  corner follows), never smaller than 200 pixels nor larger than its box;
  the image on screen is scaled while dragging, and one run follows the
  release. A bar under the plot, in the middle (over its bottom when there
  is no room, gone after 2.5 s without the pointer), reads W x H and offers
  a lock of the ratio while dragging, 1:1, 4:3, 3:2, 16:9, 3:4 (the largest
  that fits), Custom... and Fit. The Size button (between the bookmark and
  the download) and Custom open a dialog: width and height in px, in, cm or
  mm (96 px to the inch), and DPI, the zoom of the text (96 as it is); it
  may make the plot larger than its box, which then scrolls. The size set
  is every plot's, on every page, kept in this browser (`atima.plotSize`),
  until Fit; a bookmark carries the size in force (`s` in the address), and
  its own wins for that page. The server draws `width` / (96 x `zoom`)
  inches (`image.zoom`, R/figures.R), so the pixels stay and the text
  grows; the Download dialog's "As on screen" is this size, and its print
  sizes keep the zoom.

- **2026-12-11, a column's colors and order: one dialog.** A palette button
  sits beside every control that picks one metadata column (disabled with
  none chosen; it does not open the list) and under each column of the
  Metadata table in Settings, where it replaces "Order" and "Colors"
  (`js/palette.js`). For a categorical column: a palette (Default, the
  plots' own, then R's `palette.colors()` sets, Okabe-Ito first; or
  Custom), each group's swatch choosing among the palette's colors, or
  under Custom a colour picker and a hex field; groups in order by
  dragging, the arrows, or Alt+Up/Down. Groups of one colour are marked
  with a warning, and allowed. A palette shorter than the groups starts
  again from its first colour (so those are marked). Under Default the
  colours go by position, and saving Default with nothing picked by hand
  removes the project's own colours. For a numeric column: a gradient of
  mieco's, kept in the project beside the group colours (`.gradients` in
  the colors attribute) and given to `plot_scatter()` as `colors =
  "roma"`, the only plot of mieco's that takes a gradient's name for a
  numeric `groups` (the others draw their own). Buttons: Cancel, Only this
  page (from a page, when the plot on screen takes `colors`: the plot's
  own, no new order, which is the project's), Save (the working copy).
  "Use the project's" appears when the page has its own.

- **2026-12-11, Settings > Counts.** A tab after Description: four tiles
  (values that are not zero, of how many; whole numbers or not; their
  range and median; the samples' totals, or "All 1" / "All 100"), a
  histogram of the values that are not zero (the values on a log scale,
  four bins to a power of ten, when they are all above zero and span more
  than one; the bars' heights on a log or linear scale, the user's
  choice), and the first sample's first 20 values (each names its feature
  on hover). The profile comes from `/api/project/counts`
  (`counts_profile()`, R/counts-profile.R): read from the sparse table's
  non-zero values only, cached for each stored file (`counts1_<file>`).
  Under it the data type (moved from Roles; "detected" by the one the
  values look like) and, for counts only, rarefying: the depth every page
  starts from, with its seed apart, labelled "Seed" (the Preparation
  dialog's line too, where it read "reads seed"). Both apply at once to
  the working copy, one request after another (`js/autosave.js`), with a
  tick that fades or what was wrong (a depth no sample reaches is not
  stored); the depth on leaving the field or Enter, not at each key.
  Leaving counts rarefies no more ("as is"); back to counts, atima's depth.
  While the settings are open the page behind waits, and follows once,
  when they close (`pageHold`, js/main.js), for every tab. The Roles tab
  keeps the roles only and no longer writes the data type.

- **2026-12-11, Settings apply at once.** No tab of the settings has a
  Save button now, and closing them asks nothing. Description: the title
  and description are the working copy's own (`drafts.title`,
  `drafts.description`, migration 018; NULL while they are the project's)
  through `/api/project/details`, after a pause of 800 ms in the typing or
  on leaving the field; the header shows the new title at once and the
  header's Save writes them into the project (and sets the copy's back to
  NULL); an export of the working copy takes them. A title under three
  characters is refused beside the field, and the old one comes back on
  leaving it. Roles: the rows only (a label whose tooltip says what the
  role is, its control, a few words), each change applied at once, in
  order, with a tick that fades; a role whose values are still to be
  chosen ("Negative controls") waits for them; a refused change puts the
  roles in force back and says why. A project never confirmed shows its
  guesses and takes them when the window closes (as Save did). The line
  "A column chosen on a page: Ask / Always make it the default / Never"
  stays, kept in this browser. The page behind follows once, when the
  window closes (as for every tab, since Counts).

- **2026-12-11, the figure's download: one click.** The Download dialog is
  gone. The download button downloads the figure at once, the picture on
  screen at its physical size (the box's, or the one set by hand, with its
  text scale); the arrow joined to it chooses among six rows, one ticked:
  "png - 300 dpi", "png - 600 dpi", "tiff - 300 dpi", "tiff - 600 dpi",
  "svg", "pdf",
  kept in this browser (`atima.download`, png at 300 dpi at first). The button's tooltip names them ("Download (PNG, 300 dpi)").
  TIFF is new: `ragg::agg_tiff()`, LZW, the PNG's fonts. The model of a
  figure (R/figures.R): inches = CSS pixels / 96 in every format; a raster
  has `ratio` pixels to each (the screen's on screen, dpi / 96 in a
  download) at res = 96 x ratio, which the file records; the text scale
  is ragg's and svglite's `scaling` and cairo_pdf()'s `pointsize` (12 x
  scale), so it never changes a file's size. A PNG or TIFF of more than 50
  million pixels is refused, in the browser and by `check_image()`. The
  zips of a result and of the Report hold PNG, SVG and PDF as before. The
  dialog's print sizes (3.5 x 3, 7 x 5, 10 x 7.5 in) are dropped: the Size
  dialog sets any size, in px, in, cm or mm.

- **2026-12-11, journal widths and the text's size in points.** The Size
  dialog's "DPI" is "Text scale" (0.5 to 3; 1 as it was), with the size of
  the text it gives: axis text 12 pt x scale, smaller labels 9.6 pt x
  scale (mieco draws axis text at cex 1 and legends and labels at 0.8:
  measured in svglite's output of a scatter plot). The points do not
  depend on the physical size: a smaller figure has the same text taking
  more of it. Two journal widths, "1 column, 89 mm" and "2 columns, 183
  mm", set the width (the units become mm) and keep the ratio (a "Keep the
  ratio" box, on by default, holds it while typing too). On screen the
  plot is its physical size at 96 px to the inch (89 mm is 336 px; sizes
  are whole CSS pixels, so it reads 88.9 mm), and a 300 dpi download of it
  is 1,050 px wide (183 mm: 2,160). They are in the dialog only: the bar
  under the plot stays as it was.

- **2026-12-11, one layout for every dialog.** `dialog()` (js/widgets.js)
  lays out every dialog's foot the same: over a line, the button that
  dismisses it (Cancel, Close, Keep going: a value of `null` or `false`)
  at the lower left, quiet; the actions at the lower right, the main one
  (primary, or danger) last, a secondary one just left of it. The focus
  goes to the first field, else the main action, but never to one in the
  danger style (then to the way out). `confirm()` and `prompt()` no longer
  default to "OK"; the Preparation dialog's "This page only" is "Only this
  page", as the palette's. The windows (`modal()`: Settings, Projects,
  Report, the new project's steps) keep their x and their own foot (the
  steps: Cancel at the left, Back and Next at the right).

- **2026-12-11, preferences with the account.** A person's preferences are
  kept with their account (`user_prefs`, migration 019; a guest's too, and
  the single "Local" user's on a server without accounts), checked by
  their rules (`pref_rules`, R/prefs.R) when written and again when read,
  and sent with the session (`PREFS`), so the first page drawn uses them:
  plot_size (every plot's size and text scale), download (format and
  dpi), ask_roles (Ask / Always / Never), plot_about (how much of a
  description shows), report_tried, export (the export chosen last),
  last_plot (the plot last viewed on each page) and recent_rows. A change
  is kept in the browser at once (`atima.prefs`) and sent 600 ms later
  (`/api/prefs/set`, the newest value of each); a failed send is tried
  again after 30 s, a refused one dropped. The account's win; one the
  account lacks and this browser has is given to it once (after signing
  in for the first time, say). Kept in the browser only, as the state of
  this device: the list of recent pages, the navigation open or closed,
  the table chosen on each page, and a tab's own session.

- **2026-12-11, the rank atima chooses.** The features are summed by
  default to the taxonomy's rank with the most distinct values (missing
  and empty ones not counted; between two with as many, the finer), not
  kept as uploaded: `auto_rank()` (R/worker.R), in the summary's
  `detected$rank` (its key is "data13"). A project with no rank but the
  features keeps them. The state in force says so (`rank_auto`); the
  preparation reads "Genus (auto)", its box "auto: 179 Genera", and the
  Preparation dialog offers "auto: Genus", "Features as uploaded" (".otu")
  and the ranks. A stored rank is the user's: a rank's name, or ".otu"
  (and `null` sent by the browser, the state in force for the features);
  none stored is atima's. The browser sends the state back without the
  rank when it is atima's (`stateToSend()`, js/store.js), so that it stays
  so; a rank sent by name (a tool, the dialog) is the user's. A run that needs the features
  themselves takes them in place of atima's rank (`request_needs_tree()`,
  `tree_rank`): a function or a choice mieco says needs a tree (UniFrac,
  Faith's PD and the other phylogenetic metrics, phylo-RPCA, the
  phylogenetic assembly models, DPCoA, PhILR, ...), and LEfSe testing
  every clade. So those stay on offer under atima's rank (`check_data()`
  says there is a tree), and their R code shows the features (no
  `count_rollup()`). A rank the user chose is kept, and a method that
  needs a tree is not offered with it, as before.

- **2026-12-11, the diversity pages use the features.** Every page of the
  Alpha diversity and Beta diversity areas computes on the features as
  uploaded, whatever rank the project's preparation has, chosen or atima's
  (`rank = "features"` on the area, `page_preparation()`): their R code has
  no `count_rollup()`, their box reads "421 OTUs x 49 Samples", and the
  Preparation dialog opened from them shows "Features as uploaded",
  disabled, with "Diversity is calculated on the features as uploaded"
  ("All pages" keeps the project's own rank). A rank a request names for
  such a page (older settings, a bookmark, a tool) is left out, not
  refused, and the result says what ran; UniFrac and Faith's PD are always
  on offer there. Rarefaction (Data check) keeps the features as atima's
  choice only (`auto_rank = "features"`): a rank the user chose applies
  there. Every other page keeps atima's rank (the most taxa) or the
  user's, with the tree's tips taken where a method needs them.
  The exception is What drives it (SIMPER, its only step): a list of the
  taxa that drive a difference, not a diversity, it takes the project's
  rank like the pages of other areas (`rank = NULL` on the page), so its
  box reads "auto: 179 Genera", its dialog offers the ranks, and its code
  sums to the rank (`simper(genera, ...)`).
  Rarefaction (Data check) is fixed to the features as well (it was so
  only as atima's choice): its curves count the features as uploaded,
  whatever the project's rank. The reason the dialog gives comes from the
  page or its area (`rank_why`): "Rarefaction curves count the features as
  uploaded." here, "Diversity is calculated on the features as uploaded."
  on the diversity pages.
  On those pages (the rank fixed: the diversity pages but What drives it,
  and Rarefaction) nothing speaks of a rank: the Preparation dialog has no
  "Sum to rank" row, the preparation line starts with the samples ("All
  samples - rarefied to 1,183"), and the box's tooltip gives the
  features' number, not a rank. The page schema keeps `rank_fixed` and
  `rank_why` for a tool (`describe_page`), which the browser no longer
  shows.

- **2026-12-11, arrows on an ordination (mieco 667dad8).** Every
  ordination stays on the features; an "Arrows" control in the plot's
  controls (R/arrows.R; on every plot whose kind takes an `arrows` result
  that mieco's `ord_biplot()` makes, for the methods mieco names: the
  Ordination page's scatter plot and its loadings ranking) fits taxa to
  the finished ordination: None, a rank of the taxonomy, "Features as
  uploaded", or "auto": for an ordination of the counts (PCA, RPCA, ...,
  which drew its own loadings) arrows at the project's rank ("auto:
  Genus"), for one of distances (PCoA, NMDS, ...) none, as before. The
  arrows' table is the page's prepared one summed to the rank
  (`page_arrows()`), cached by the ordination's key with the rank and the
  transform; the ordination is never made again for them. Their transform
  ("Arrows' transform", under More options) is by default the one the
  ordination saw: robust CLR for RPCA and Phylo-RPCA, percentages
  otherwise. The R code: the ordination, `genera <- count_rollup(biom,
  "Genus")`, `arrows <- ord_biplot(ord, genera, norm = "percent")`,
  `plot_scatter(ord, ..., arrows = arrows)`; the Methods have mieco's
  sentence; the figure's description says what the arrows are.

- **2026-12-11, Colors and Symbols.** A plot's colours by group are set
  only with the palette button beside Groups: where a plot is coloured by a
  column's groups it has no "Colors" control of its own (its `colors`, and
  `pch`, are kept `hidden` for a page's own values). Where the plot takes
  symbols too (`pch`: the Ordination's scatter plot, the Log ratios plot),
  two switches take their place: "Colors" (on) and "Symbols" (off), whether
  the groups are told apart by colour and by symbol (R/aesthetics.R); off,
  one colour (#4D4D4D) or mieco's one symbol; neither, no legend. The
  palette dialog gives symbols too ("Symbols by group": a drawn symbol for
  each group, from R's 0 to 18; the defaults filled circle, triangle,
  square, diamond, then open ones), kept with the project beside the
  colours (`.symbols` in the colors attribute, `/api/metadata/colors`
  `symbols`) or the page's own ("Only this page": the plot's `pch`, which
  also switches its Symbols on). mieco reads per-group symbols by position:
  atima gives them in the column's level order, named for the reader. The
  dialog's palettes are striped strips of their colours (Custom: the
  colours now), it is as wide as its content (`dialog({fit})`), long names
  are cut short with their whole in the tooltip, and the up and down
  arrows are gone: rows are dragged, or moved with Alt+Up and Alt+Down
  (said in a live region).
  Arrows mieco cannot fit (a transform the table cannot take, RLE or GMPR
  on hmp50) leave the figure without them and a warning with mieco's
  message, never a server error (`page_arrows()` runs as a step does,
  `run_captured()`). The project's tree (Settings > Tree) says mieco's
  message as the user's error too.

- **2026-12-11, transforms a metric refuses (mieco c761114).** mieco's
  rules now refuse CLR, RCLR and log for the metrics of abundances
  (Bray-Curtis, Canberra, ...): the Transform's choices are shown ruled
  out with mieco's reason when such a metric is chosen, and those metrics
  when CLR is. A value the method's own description leaves out but the
  function's offers (`beta_div()`'s `norm = "clr"` with `bray`) is no
  longer dropped silently (`unoffered()` takes any description that
  offers it): mieco then refuses it, and the page says why as a need of
  the control, instead of running another transform than the one chosen.
  mieco's `mieco_invalid_distances` warning comes on the page as other
  warnings do. Arrows mieco cannot fit stay a warning with the figure
  (their error is now an input error of `norm`, but marking the control
  would stop the figure).

- **2026-12-12, the import offered at sign-in.** After an OpenID Connect
  sign-in on a server with a legacy source, the provider's email address
  (unless the provider says `email_verified` is false; none from ORCID) is
  noted in memory for the new auth token (`legacy_offer_note()`); the
  session's `CONF.legacy_offer` says one is waiting. The first tab that
  can show it (no other dialog open, not on the Import page, not in a
  frame) asks `/api/legacy/offer`, which takes the note away (once per
  sign-in) and answers only whether that address has projects there that
  the account does not have yet (`atima2_owned()`: one lookup on the
  converted file's unique email column, in the main process; a file that
  cannot be read is "none"). It takes no address and no password, so it
  cannot be asked about anyone else and does not touch `legacy_attempts`;
  nothing about the match is logged. Nothing is offered while an import
  runs, when every project is already the account's (imported or shared),
  or after "Don't ask again" (the `legacy_offer` preference, "never", kept
  with the account only, not in the browser's copy). The dialog ("You may
  have projects in <source>") starts with the provider's address, which
  can be changed (Globus, for one, gives only the primary address), asks
  for the old password, and checks the pair with `/api/legacy/list` as
  the page does (same limits, same answer for any wrong pair); then the
  Import page opens with the form filled in and the projects listed.
  "Not now" asks again at the next sign-in. The Import page now starts
  with the account's own address too (`/api/legacy/sources` `email`).
  The sidebar's "Import" link is gone: the account menu's "Import older
  projects" and the sign-in prompt lead to the page.

- **2026-12-12, mieco's plots take `col` (mieco b2285fe).** mieco renamed
  its plots' `colors` argument back to `col`, with no alias: a `colors =`
  falls into `...` and is ignored. atima now gives `col` everywhere it gave
  `colors` (the group colours and gradients it adds in
  `with_group_colors()` and `with_aesthetics()`, the page's own colours in
  `check_plot()`, the aesthetics switches' hiding, the R code's named
  vector, the gradient choices read from `plot_abundance()`'s schema, the
  label "Colors", the browser's palette and Colors control), and reads a
  stored or bookmarked `colors` as `col` (`args_renamed`, `RENAMED`), so
  saved pages, bookmarks and Report items carry over. Not renamed: atima's
  own group-colour store (`/api/metadata/colors`, the colors attribute,
  the MCP tool), and the gradient choices' `colors` field. Since a miss
  would be silent, every page run in the tests checks that its R code
  gives no `colors =`, and `test-plot-col.R` checks the drawings: the
  colour chosen is in the SVG (the project's, the page's own, the one grey
  with Colors off, the rarefaction curves), and a gradient chosen changes
  the colours drawn (a numeric column on the ordination, the heat map).

- **2026-12-12, guides for people who use a site.** The site's Articles
  menu has two groups: "Using ATIMA" (Getting started, Running an
  analysis, What each analysis section is for, Figures and results,
  Projects and sharing, Bringing projects from the earlier ATIMA, Using
  ATIMA from an AI app), then "Installing and running atima" (the guides
  that were there). Their screenshots are in `vignettes/articles/images/`
  (the hmp50 demo, a 1280 x 800 window). The README leads with both
  lists; its figures are new and the confirmation screen's is gone. In
  the app, About > Docs opens Getting started, and the AI apps page and
  Home's line on them open "Using ATIMA from an AI app" on a server
  (the full article on your own computer). The admin guides now say
  where things are today: the account menu's "Import older projects" and
  the import offered at sign-in, the Settings' Roles and Counts tabs in
  place of the confirmation screen, values that are not whole numbers
  kept as they are, migrations 16 to 19, and the preferences kept with
  the account and in the browser.

- **2026-12-17, mieco d1e5abb: a filter of the taxa, distances along the
  Earth, models without the groups.** (1) The preparation has a fourth
  part, `filter: {detection, prevalence}`, as `filter_features()` takes
  them ("all" for every sample): the Preparation dialog's "Taxa to keep",
  the MCP tools, workflows, the R code and the Methods. It runs after
  rarefying and summing to a rank, so it filters what the page analyses;
  of the features as uploaded it is applied by name (`subset_taxa()`), so
  the object keeps its taxonomy and tree. The box reads "23 of 179
  Genera". Pages whose results depend on the rare taxa never use it and
  say why (`page(all_taxa = )`: Alpha diversity, Richness estimates,
  Rarefaction, Zeros, Contaminants). A filter that leaves fewer than two
  taxa, or a sample with none, is an error that says so. (2) Spatial
  measures the distances between places with `geo_dist()`, once, for the
  correlogram, Moran's I and dbMEM; before, it took longitudes and
  latitudes as plane coordinates. (3) A model the user types without the
  project's groups drops them (`finish_design()`): they were passed on as
  its term of interest and refused, for `alpha_lm()` as for `alpha_gam()`.
  (4) `core_features()` and `shared_features()` have no `norm` any more.

- **2026-12-17, contours on ordinations (mieco `ord_surface()`).** Every
  ordination's scatter plot has a "Contours" control beside Arrows: none,
  or a numeric column, fitted as a smooth surface over the finished
  ordination (vegan's `ordisurf()`) and drawn over its samples
  (`plot_contour(add = TRUE)`), with the fit as a table of its own
  ("Contours"), in the R code and the Methods (`R/contours.R`). Like the
  arrows, it does not run the ordination again.

- **2026-12-17, significance letters (mieco `pairwise_letters()`).** The
  box plot of an alpha diversity test has mieco's `letters` among its
  first controls ("Letters"): each box's compact letter display, from the
  test's pairwise comparisons, in place of the brackets. Ticking it on the
  page ticks the test's "Pairwise" too (`pairsFor()`), so that the request
  says what ran; a request without the pairs (an AI app's) gets mieco's
  need, which says to run them.

- **2026-12-21, the dysbiosis score, distance decay and precision-recall
  curves (mieco `dysbiosis_score()`, `distance_decay()`, `plot_pr()`).**
  Written first against an older `main` (`2638d02`) and brought onto this
  one; where `main` had meanwhile done the same, its way was kept: the
  editor of mieco's `levels` controls (`controls.js`, `S.levelsOf()`) is
  the one that was already here, so the earlier copy of it is gone.
  (1) **Dysbiosis score** (`dysbiosis`, area Longitudinal; 38 pages now):
  distances (`beta_div()`, Bray-Curtis), then `dysbiosis_score()`, then,
  switched off until wanted, `alpha_test()` of the scores (kinds
  `dysbiosis_score` and `alpha`, so every alpha test takes them). Wired:
  `groups` and `subjects` from the roles, and `random` from the subject
  role, so a model test has the subjects as a random intercept. The
  `control` role (blanks) is another thing, so the control group is not
  wired: it is required, has no default, and until it is chosen the page
  says where the figure would be "Choose a value under 'Control group' in
  the Dysbiosis score box." (a missing `levels` control's need, one value
  or several, `need_entry()`). The page needs no role: it is for
  case-control studies, over time or not. The scores do not feed the Alpha
  diversity page; the test here is the same `alpha_test()` with the same
  controls, its `groups` from the group role.
  (2) **Distance decay**, an optional step of Spatial (`decay`), on the
  page's distances between communities and between places: the
  great-circle distances of `geo_dist()` that the correlogram, Moran's I
  and dbMEM use (`space = geo`, hidden), so the slope is per kilometre. An
  earlier version took the coordinates as plane coordinates, or one
  numeric column (a time, a depth); the second is left for a page of its
  own, if wanted, since Spatial is about places. mieco puts `when` on `fit`
  (not the linear model), `log_space` and `similarity` (the linear model
  only), `compare`, `n_draws` and `p_adjust` (with groups); the browser
  sends only the controls in force. mieco's rules that forbid a value
  (`fit = "glm"` with the linear model, `log_space` with the power model)
  are `mieco_check()` input errors, so a request that sends them (an app,
  an old address) is answered with a need on that control; zero
  similarities under a least-squares power or exponential model are found
  when it runs and come back as a need in mieco's words ("Use fit =
  "glm" ..."). Tables: `fits`, `comparisons` (with groups) and `pairs`.
  (3) **Parts that depend on the result.** `step(table = )` may name parts
  a result has only for some arguments: `step_frames()` leaves out those
  `result_parts()` does not list (a forest of a number has no curves,
  distance decay without groups no comparisons).
  (4) **Precision-recall curves.** Random forest and Log-ratio signature
  offer mieco's `pr` plot wherever the result has it (groups;
  cross-validated binomial lasso), labelled "Precision-recall"
  (`plotLabel()`). Random forest's tables are importance, performance
  (with `auprc`, or `auprc_macro` and `auprc_micro`), `roc` and `pr`. A ROC
  or precision-recall curve asked for by name of a model that predicts a
  number is answered with a need on the outcome (`plot_need_classes()`),
  not drawn as another figure (the rule that a page whose controls cannot
  make the figure says what to change). `predict-outcome` gains a last
  step (number 6, for an outcome of groups): the forest's precision-recall
  curve, appended so that saved progress keeps its step numbers.

- **2026-12-21, hierarchical partitioning and percentile normalization
  (mieco `varpart_hierarchical()`, `percentile_norm()`; mieco
  `a487410`).** (1) **What explains it**'s variation partitioning is a step
  of two functions, chosen by atima's selector "Method" (as Log ratios'
  `log_ratio()` and `balance()`): `varpart()`, the Venn diagram's fractions
  among two to four sets, or `varpart_hierarchical()`, each set's
  individual importance (its own fraction and an equal share of those it
  shares; Lai et al. 2022, rdacca.hp) among up to twenty, or among the
  columns of one set, each on its own (mieco's note on `sets`, shown under
  the sets). Same input, the page's distances (db-RDA), so neither offers
  the controls that only a table of counts takes: the transform (`norm`,
  `pseudocount`), CCA (`chisquare`) and CCA's `permutations`; offering them
  would need the step to take the counts instead of the distances, which a
  step cannot switch. Offered: `adjusted`, `test_permutations` (the test of
  each importance), `seed`. Plots: `bar` (its first) and `venn`; tables:
  `sets`, `commonalities`, `unions` (`varpart()`'s result, which has no
  parts, is one table: `step_frames()`). A Venn diagram asked for with more
  than four sets is not drawn as the bars: the page says, where the figure
  would be, "A Venn diagram is drawn for two to four sets, and these are
  5 ... Choose at most four sets, or the bar chart" (`plot_need()`, the
  need on `sets`). The sets' control shows a row for each set chosen and
  one more (at least two, at most mieco's `max_n`), not twenty empty rows.
  mieco now records `sets` in the history of both, so the R code writes
  them from it, and atima's own copy of the sets (an argument mieco kept no
  value of, in `page_code()`) is gone.
  (2) **Batch effects** offers `batch_correct(method = "percentile_norm")`
  with its own controls: the sample groups (wired to the group role), the
  control group (mieco's `levels` of the groups, one, required, "Control
  group"; not the control role, which is the negative controls),
  `min_prevalence`, `min_controls` and `seed`; mieco's `when` hides the
  model (`formula`) for it. The batch may be left empty ("None": the
  samples are one batch). Its figure is `plot_means()`, and its tables the
  percentiles and, as a table of its own, the features each batch kept
  (`step(attrs = c(kept = ...))`, a row for each feature and a column for
  each batch: `step_attr_frames()`), in the Table tab, the downloads and
  the Report's zip. A batch with too few controls is mieco's need, which
  says to lower `min_controls`.
  (3) **For mieco** (a487410). `mieco_resolve()` keeps some names for its
  wrappers' own arguments (`WRAPPER_OWN`: `groups`, among others), so it
  refuses `batch_correct(method = "percentile_norm", groups = )` ("has no
  argument `groups`"), which `batch_correct()` itself passes on. atima
  judges such a call by the method's own function for the method's own
  arguments, the wrapper's judgement standing for the wrapper's
  (`resolve_call()`); once mieco takes it, the wrapper's call is judged as
  it is. And `percentile_norm()`'s description has `batch` required, while
  it takes `NULL` (one batch), as `batch_correct()`'s says.


- **2026-12-21, stochasticity ratios, phylogenetic signal, the
  abundance-occupancy core and network null models (mieco
  `stochasticity_ratio()`, `phylo_signal()`, `core_occupancy()`,
  `assoc_rmt()`, `assoc_network(threshold = "rmt")`,
  `assoc_network_random()`; mieco `0379ef2`).**
  (1) **What mieco now does itself.** `mieco_resolve()` takes a wrapper's
  method's own arguments (`batch_correct(method = "percentile_norm",
  groups =, control =)`, mieco `1c2cc16`), and `percentile_norm()`'s
  `batch` may be `NULL` in its description (`b3a8c16`): `resolve_call()` is
  gone, and `step_call()` and `rejudge_step()` judge the wrapper's call as
  it is. A batch left empty is `percentile_norm()`'s default, so the R code
  no longer writes `batch = NULL`. mieco titles the tests of dysbiosis
  scores and core abundance by what they test ("Kruskal-Wallis Test of
  Dysbiosis Score") and says so in the Methods (`1159ebe`); atima had no
  wording of its own to drop. `distance_decay()`'s error for similarities
  of 0 under a least-squares fit is an input error about `fit` now
  (`271e431`), so the need is at Fit, as for any setting; and on
  `geo_dist()` distances its axis says "Distance (km)" itself (`9654837`),
  which atima never relabelled.
  (2) **Stochasticity ratio** (`nst`), an optional step of Assembly after
  the neutral model: each group's NST, MST and ST (Ning et al. 2019) from
  the groups of the roles (or one group of all samples), with mieco's
  settings and `when`s (the bootstrap and its p-value adjustment only with
  Compare). Its bars first (`index`), the bootstrap values as boxes; its
  four parts (`groups`, `pairs`, `bootstrap`, `comparisons`) as tables,
  those the result has. A box plot without Compare has no values to draw:
  the page says "The box plot shows each group's bootstrap values, which
  are made only when the groups are compared. Turn on Compare, or choose
  the bar chart" where the figure would be (`plot_need()`, a need on
  `compare`).
  (3) **Phylogenetic signal** (`signal`), an optional step of Assembly
  before the assembly processes (beta NTI and RC Bray), the check they rest
  on; it needs the tree. Its variables are a choice of the project's
  numeric columns ("Variables"; none chosen is every numeric column), its
  other settings mieco's (`taxa_dm` and `breaks` hidden). The correlogram,
  and the classes and the taxa's optima as tables. A step the page says
  needs the tree (`step(needs = page_needs(tree = TRUE))`) now takes the
  features as uploaded where atima chose a rank (`tree_rank`), as a step
  whose function mieco says needs a tree does: mieco's description of
  `phylo_signal()` does not say so, since `taxa_dm` could stand for the
  tree.
  (4) **A model as a choice of columns** (`step(columns = list(formula =
  list(class = "numeric", none = "Every numeric column")))`): the control
  is the columns control of that class, whose placeholder says what none
  chosen does (`p.none`); the names are sent to mieco as the parts of a
  model (`list(terms = )`), which `mieco_resolve()` takes, as it refuses
  the names alone; mieco writes the formula (`formula = "~ Age + BMI"`) in
  the R code. A formula's text from an app is passed as it is.
  (5) **Slow steps say so** (`step(slow = )`): a sentence on how the
  step's time grows and what makes it quicker, shown under the step's title
  while it is on and, while the result is calculated, under "Calculating"
  in the figure's box (`progress()`'s hint; a queued result keeps its word
  on the queue). Every page run is already a job of the pool, so a long run
  holds up no one else; a shared server's time limit still applies.
  Stochasticity ratio: "about a minute for 200 samples and ten for 1,000,
  with 1,000 null tables. Fewer null tables (Draws), or no comparison of
  the groups, make it quicker." Phylogenetic signal: its time grows with
  the square of the number of taxa, so on a large table keep the taxa
  found in a share of the samples (the Preparation's filter of the taxa).
  (6) **Abundance-occupancy core** (`occupancy`), an optional step of Core
  features: `core_occupancy()` with the groups of the roles (ranked by
  occupancy within the groups) or none, `max_rank`, `rule`, `increase`;
  the occupancy plot first, the curve, and `features` and `curve` as
  tables. mieco's occupancy plot can also draw a neutral model's fit and
  colour the core by it (`plot_occurrence(neutral = )`), but a page's plot
  takes no other step's result as an argument (only a role's columns,
  `plot_defaults`), so the figure is drawn without it.
  (7) **RMT threshold.** On Network, the network's Threshold takes a
  number or "rmt" (shown "RMT", beside the number box: the number
  control's words, `numberOrWord()` in `controls.js`, named by the
  server's `word_labels`); and an optional step "RMT threshold"
  (`assoc_rmt()` of the page's associations; its cutoffs scanned are
  mieco's, `unfold` and `alpha` offered): the tests' p-values at each
  cutoff (curve), the spacings at the cutoff chosen (histogram), the scan
  as one table. When no cutoff passes, `assoc_network()`'s input error
  about `threshold` is the need, at Threshold, where the figure would be;
  a scan that tested no cutoff at all (too few features linked) has
  nothing to draw, and the page says to use more features (a finer rank, a
  looser filter of the taxa).
  (8) **Random networks**, an optional step of Network properties:
  `assoc_network_random()` (`model`, `n_random`, `n_swaps`, `connected`,
  `seed`), its histograms of the random values (`plot_null()`, whose
  subtitle has sigma), its table of the properties, and the small-world
  coefficient as a table of its own (`step(attrs = c(sigma = ...))`: an
  attribute of one value is a table of one cell, `step_attr_frames()`).
  (9) Descriptions of the nine new figures; tests through the routes, the
  MCP tools, the Report and the browser's scripts; the article on the
  analysis sections.
  (10) **For mieco** (`0379ef2`). `mieco_resolve()` refuses
  `phylo_signal(formula = c("Age", "BMI"))` ("must be a formula, or its
  parts") although the function and its help take column names; atima
  sends parts. `phylo_signal()`'s description (as `beta_nti()`'s) has no
  `needs$tree`, where `mpd_ses()`'s, with the same `taxa_dm` alternative,
  has. Its error for a column that is not numeric ("Not numeric: 'Sex'")
  is an input error with no `arg`, so a form cannot put it at `formula`.
  `plot_correlogram()` of its result is titled "Mantel correlogram", not
  the result's title (an `auto_title`). And the RMT scan's plots, where no
  cutoff was tested, say "There is nothing to plot" without what to change.
- **2026-12-22, iCAMP, corncob, HAllA and co-inertia (mieco `icamp()`,
  `corncob()`, `halla()`, `coinertia()`, with `cross_assoc()`; mieco
  `7743b06`).**
  (1) **Processes by bin (iCAMP)** (`bins`), an optional step of Assembly
  after the assembly processes; it needs the tree and whole-number counts.
  The groups of the roles (pairs within a group only) or none; `index`
  (which threshold applies to which is mieco's `when`), its other settings
  under More options, `taxa_dm` hidden. Bars first, the heat map of one
  group's bins (`group`, chosen from the groups the result has:
  mieco's `choices_in` and `choices_part` since 2026-12-23); all five
  parts as tables. `slow` says how its time grows and what makes it
  quicker.
  (2) **corncob** came with mieco's registry as a method of Test, Log
  ratios and Sensitivity (which varies `phi_formula`). Its second model,
  "Variability model", is a choice of columns (`step(columns)`): none
  chosen is the abundance model, and one option is a model of no columns
  (`constant`, sent as `~ 1`). Bootstrap draws say what they cost under
  their control while they are above 0, and while the result is calculated
  (`control_fn_slow`, a control's `slow`). A plot's choice that differs
  from method to method (`model`: abundance or prevalence of MaAsLin 3's,
  abundance or variability of corncob's) offers all of them to the server
  and each method's own in the browser (`choices_by`); before, the first
  method's hid the others'. Its effects are log odds ratios: mieco's axes
  say so, and the volcano's description and the Covariate control's tooltip
  no longer speak of fold changes only. mieco's two sentences about tests
  of variability that were not or cannot be made are said in the page's
  words (*since 2026-12-23 they are mieco's own, with the controls' labels*).
  (3) **Taxa and variables** (`variables`, Associations; 39 pages now): the
  features against the samples' numeric metadata columns, the one second
  table a project has. Correlations (`cross_assoc()`, which no page had),
  Blocks (HAllA; optional) and Co-inertia (optional). Blocks and
  co-inertia take the Correlations' variables until they are given their
  own (`from`, `shared_columns()`); none at all, or a column that is not
  numeric, is a need (mieco's to say since 2026-12-23). No role gives the variables: a
  choice on a page is offered to its role, and the covariates are what the
  models of differential abundance adjust for. HAllA finding no block is a
  result, drawn as mieco draws it, with a note of what to try. Co-inertia
  starts from the pair ecologists use (Doledec and Chessel 1994): a
  correspondence analysis of the counts and a PCA of the standardized
  variables; `"pcoa"` is not offered, as the page has no distances
  (`step(without)`). Its null plot without permutations says to set
  Permutations above 0 (`plot_need()`).
  (4) **A table given as columns** (`step(columns)` of an argument only an
  R caller can give; `step_columns()`): the names with the metadata where
  the function takes them (`cross_assoc()`, `halla()`), or, with `frame =
  TRUE`, the data frame the worker makes of them (`coinertia()`, which has
  no `data`), written `y = biom$metadata[c("Age", "BMI")]` in the R code.
  mieco judges the call with the table as supplied. *Gone on 2026-12-23:
  mieco takes `y` as columns in all three.* The prepared table is
  given to the argument mieco describes as the counts when it is not called
  `counts` (`counts_arg()`: `x`).
  (5) **Not built: several tables of features in one project** (a second
  upload, a BIOM split by data type), which `rpca_joint()`, `diablo()`,
  `procrustes()` and metabolite tables need: a decision for the owner.
  (6) **For mieco** (`7743b06`). `coinertia()` has no `data`, so its `y`
  cannot be given as column names, as `halla()`'s and `cross_assoc()`'s
  can; `mieco_resolve()` cannot judge a `y` given by name (it "can only be
  given by an R caller"), nor say that a required one is missing;
  `plot_scatter()` of a co-inertia analysis takes an ordination plot's
  arguments (`groups`, `ellipses`), but its schema lists only `...`; the
  heat map of `icamp()` has no `choices_in` for `group`; and the two
  sentences about corncob's `variability` name R arguments that
  `mieco_resolve(labels = )` does not put in the page's words.
- **2026-12-22, a second project's table, matched by sample name (mieco
  `rpca_joint()`, `procrustes()`, `procrustes_test()`; mieco `4d835b5`).**
  Decided by the owner, of the options for several tables: "Borrow a second
  project, matched by sample name". No project has several tables, and the
  database did not change. `R/second-project.R` is the whole of it; its
  head says the rules.
  (1) **What a page says.** `step(second = list(<argument> = "table" |
  "pair"))`: the argument is given the second project's table alone
  (`cross_assoc()`'s `y`; `beta_div()`'s `counts`, for a step about the
  second table), or a list of both, named by their projects' titles
  (`rpca_joint()`'s `counts`). An argument that `columns` offers too is a
  choice of metadata columns until a project is picked. The user picks one
  project for the page, in a box of its own above the steps; a request has
  it as `second: {"project": <number>}`, the address as `b`.
  (2) **Who may borrow.** Whoever may open the second project, by the rule
  that decides that (`project_access()`): their own, shared with them, or
  public; guests too. What a request names is only a name: `second_open()`
  asks the rule in the main process before every job that reads the table
  (a run, a run again from the cache, a download, a Report, a tool's
  call), and `second_kept()` asks again when the job is done, before
  anything of it is given out. A project that does not exist, a deleted one
  and one the user cannot open get one and the same answer, where the
  figure would be. A private project's key opens nothing here (as for a
  tool's `project`), and is never kept: `second_by_number()` turns a key
  into the project's number before a request is stored.
  (3) **What is kept, and who sees it.** The visit log and the Report's
  items keep the request with the second project's number, and in words only
  "With the table of a second project": no title, no key, no value, no name
  of a sample or feature of it; what failed is not said either, since
  mieco's words can name features. The Report was already made again for
  each reader, from the requests; so a reader who can open this project but
  not the second one sees that there is a result, and not the result
  ("This result could not be made again: it uses the table of a second
  project that is not available to you"), in the view, its downloads and a
  copy saved with Save as. Sharing the second project with them is what
  shows it. Two things are as they are for any result: a file somebody with
  access downloaded is theirs to pass on, and its R code reads each project
  at the address that opens it, which for a private project is its share
  link.
  (4) **What is borrowed.** The second project as it is saved. Unsaved
  changes to it, in the user's own tab too, are not used: a Report and a
  script would read something else. Its own saved settings prepare it
  (`second_preparation()`): the columns' classes and those ignored, the
  samples kept, negative controls left out, the rank (atima's choice, where
  nobody made one), the filter; and rarefied only where someone chose a
  depth for it, not to the default depth, which is a guess about reads that a
  table of metabolites with whole numbers would fall for. A rank of atima's
  choosing gives way to the features where a step on that table needs the
  tree. The page's rules (the diversity pages' "features as uploaded") and
  its own preparation are about this project's table only. The transform is
  the page's, as always (`norm`, `y_norm`).
  (5) **Matching** (`prepare_pair()`) is exact, letter for letter: names that
  differ in capital letters or spaces can be two samples of one project, and
  the R code matches with `intersect()`. Where more would match without
  them, the page says how many. (A name twice in one file is refused when
  it is uploaded.) Each table's samples are chosen and rarefied first, then
  cut to those both have, then summed and filtered, so that the filter
  counts the samples analysed. Fewer than three in both is a need
  ("Second project") that says what names each has. A result says how many
  match, how many are only in each (five named, the rest counted), how many
  of those the other project does have but leaves out by its preparation,
  and how the second table was prepared: under the picker, in a tool's
  result (`second`) and in a download's README.
  (6) **Caches.** The pair is cached under a key of both files, both
  states, both preparations and both titles, and every step under a key
  made from it, so a change of either project gives new results. A kept
  result's fingerprint (`made_from`) has the second project's file and saved
  state (`second_print()`); the Report uses that project's settings as they
  are now, not as they were (they are its own to keep), and says when
  something changed.
  (7) **The pages.** *Joint ordination* and *Procrustes*, in Beta
  diversity with the other ordinations; both need a second project.
  Features of one name in both tables each get their project's title after
  them (`rpca_joint(shared_names = "suffix")`, since 2026-12-23; before, atima
  renamed the second's). The Procrustes page makes
  distances of each table, with a metric each, and fits the second
  project's PCoA to this one's; PROTEST is on. *Taxa and variables* takes a
  second project in place of the metadata, for its three steps at once.
  (8) **Tools.** `run_page`, `download_page` and `keep_result` take
  `second` with the project's key; `describe_page` says which steps take one
  and whether it is required. An app that has not signed in borrows public
  projects only.
  (9) **Known limits.** SQLite may give the number of a project that was
  erased for good (30 days after it was deleted) to a new one, if it was the
  newest; a kept result then borrows the new one if its reader can open it,
  and says that the data changed.
  (10) **Next**, each a page over the same mechanism: *DIABLO*
  (`diablo()`, `diablo_tune()`): the pair, an outcome (the group role) and,
  per table, how many features to keep, which needs a control of one value
  per table; *sparse PLS* of two tables, if mieco gets one without an
  outcome; Mantel's test between two projects' distances (`mantel()`, with
  the two distance steps Procrustes has); a third table (the request's
  `second` would become a list).
  (11) **For mieco** (`4d835b5`). `rpca_joint()`'s history has its tables
  only as `omitted`, without their own histories, so `methods_text()` and
  code written from it say nothing of the rarefying or the rank before it.
  `cross_assoc()`, `halla()` and `coinertia()` take an rbiom object as `x`
  but not as `y` (`t(as.matrix(other))` in the R code). `rpca_joint()`
  stops at a feature name that two tables share; an argument to prefix them
  would save the caller three lines.
- **2026-12-23, second tables by name, and an ordination's controls on
  co-inertia and PROTEST (mieco `4f7a8c1`).**
  (1) **`y` is an ordinary choice of columns.** mieco describes the second
  table of `cross_assoc()`, `halla()` and `coinertia()` as numeric columns of
  the metadata, no longer as an argument only R can give, so *Taxa and
  variables* passes it as any other argument: mieco judges the columns named
  and says when there are none. `step(columns)` of it only says what choosing
  none does (`none`, `from`). Gone: `frame = TRUE`, `step_columns()`,
  `step_frame_args()`, `column_tables()`, `column_needs()`, a step's
  `frames`, and `offered_params(keep = )`. The R code writes `coinertia(genera, y = c("Age",
  "BMI"), data = biom)`. A step whose columns are another's until it has its
  own does not ask for them: that step does (`step_needs()`).
  (2) **A second project's table** is given to those three as the page's own
  is, as the rbiom object or the table summed to a rank (`second_table()`),
  and `y = other` in the R code; `second_def()` hides the control it stands
  for. In *Joint ordination*, features of one name in both tables are mieco's
  to tell apart (`shared_names = "suffix"`, always given): each takes its
  project's title, `Prevotella:Gut study` and `Prevotella:Metabolites`, where
  atima renamed the second project's alone. The numbers are the same. Gone:
  `second_pair()`, `second_same()`, `second_mark()`, `second_matrix()`,
  `second_pair_code()` and the script's lines that marked them.
  (3) **Methods.** `rpca_joint()`'s history now has its tables' names and how
  each was prepared. atima says both already, and says more (the samples
  left out, the matching), so its sentences stay and mieco's on it are left
  out (`without_tables()`; gone since `7b46bb2`, whose sentences
  quote the names): a project's title can have commas and full stops,
  which mieco's sentences do not quote. mieco's sentence on `filter_features()`
  is left out too, on every page: with a rank and a filter it repeated
  atima's.
  (4) **Color by group, ellipses, hulls** and the other controls of an
  ordination on the scatter plots of co-inertia and PROTEST, with "Arrows"
  (`target`) to leave the arrows out. The groups are the roles' (*Taxa and
  variables* has `wired` groups now, which only this plot takes). These plots
  take neither the taxa's arrows nor contours.
  (5) **mieco's words for corncob's variability.** `need_words` is gone. A
  variability model of no columns with the test of variability is refused
  before the run, at the Variability model, which is called by the page's
  words for it (`step_labels()`). An error raised while a step or a plot runs
  names arguments in backticks; those that are controls of the page now have
  the control's label, on every page (`need_labelled()`: "with 'Test
  variability' turned on", "lower 'Min controls'").
  (6) `choices_in_part` is gone: iCAMP's groups are where mieco says
  (`choices_part`).
  (7) New methods in mieco's registries are offered without a change here, as
  always: the order-restricted trend test (CLME) in Alpha diversity's Test
  and PHATE among the ordinations. Pages of their own for the other new
  functions (`feast()`, `ctf()`, `dca()`) are a later step.
  (8) **For mieco** (`4f7a8c1`). Refusing a column that is not numeric or
  not there, `mieco_resolve(labels = )` ends with "It may also be: values,
  table, counts", which a form cannot give, and says "`data` has no column".
  The message of a plot of tests that were not made says "when corncob()
  runs with `variability` turned on", with no labels at that point.
  `methods_text()` does not quote the names of a list's tables. The captions
  of co-inertia's scatter plot say "from x to those from y". The `target` of
  `plot_scatter()` is listed for a PROTEST but not for a `procrustes()` result
  (`methods` is empty), so the Fit's arrows cannot be left out. Long feature
  names (with a table's name after them) are cut off at the right edge of the
  loadings' rank plot.
- **2026-12-23, FEAST, CTF, ordered groups (CLME), DCA, PHATE and LargeVis
  (mieco `feast()`, `ctf()`, `alpha_clme()`, `dca()`, `phate()`,
  `largevis()`; mieco `48270ed`).** With that mieco and no change here, the
  whole suite passed: the last four came into their selectors by themselves.
  What follows is what they needed to be used rightly.
  (1) **Source tracking** has a second method, FEAST, beside SourceTracker
  (atima's own selector, as Log ratios'); it opens on SourceTracker, so kept
  results are what they were. The sources are the samples the `source` role
  names, as before. The `sink` role, which nothing read, now has an effect:
  once it is set, only the sources and the sinks it names are analysed
  (`prep_instead(only = )`, `prep_only()`: `rbiom::subset_samples()` in the
  worker and the R code); without it every other sample is a sink. `Pool each
  source` (`environments`) is on: without it every source sample is a source
  of its own, and slow. How many sources and sinks there are is said above
  the figure. Roles that leave no sink, no source, or a source called
  "Unknown" are needs in the page's words (`sources_need()`). The figure's
  description says that an unknown source like the known ones is
  underestimated.
  (2) **Subjects over time** (`tensor-factorization`, Longitudinal; 42 pages
  now): CTF. Its two columns come from the subject and time roles or from the
  page's controls, since a state can be a visit or a body site: it needs no
  role. The rows of its scores are subjects: mieco's column `sample` is called
  `subject` (`result_frame()`). No contours on its map (they are of samples).
  **No PERMANOVA of its distances** (*there is one since mieco `7b46bb2`: the
  next note*; `attr(x, "dm")`), which was considered:
  those are between samples, several of each subject, and `permanova()`
  shuffles samples, freely or within strata. Groups of subjects would be
  tested as if every sample were a subject, which finds differences that are
  not there. It needs permutations of whole subjects in mieco first.
  (3) **The order of a column's levels** (`R/level-order.R`). mieco says which
  functions need one (a rule that requires a column to be `ordered`), and
  every such method gets the control *Level order* by itself: the levels of
  its groups (or of its model's term), lowest first, to arrange by buttons,
  keyboard or dragging. It is an argument of atima's, `level_order`; the
  worker and the R code make the column an ordered factor. rbiom keeps every
  categorical column as a factor, so mieco cannot tell an order someone gave
  from the alphabetical one every column starts with; atima does
  (`level_orders()`): numbers are in numeric order, an order that is not the
  alphabetical one is the project's (the palette's), and an alphabetical one
  is flagged, at the control, which has a button to confirm it, and in a
  warning with the result. The Methods say the order tested (in mieco's
  sentence since `7b46bb2`). An order that
  leaves out a level, or names one the column does not have, is a need. The
  browser's reading of conditions knows `ordered` (mieco's cases).
  (4) **CLME** in Compare (and wherever `alpha_test()` is): patterns are a
  list to tick; `nodes`, which mieco describes as text, is a choice of the
  levels, shown with the patterns that have one (`control_fn_as`,
  `control_fn_when`, whose condition `some` is atima's: mieco's `is` never
  holds for several values); under Statistic, always, why to keep Williams'
  (`control_fn_hints`). (*Since `7b46bb2` mieco says the type and the
  condition: `control_fn_as` and `control_fn_when` are gone.*) On Compare the subject role is its random intercept
  (`step(random = )`): of this test alone, because the page's linear models
  never took it from the role, and kept results would change.
  (5) **DCA** is offered for its gradient lengths: they come first above the
  figure, with what the rule of thumb makes of them, and the table of the axes
  comes first (`step(table_by = )`). Its description and a line under the
  selector say to prefer NMDS for showing samples. The biplot scalings are
  only offered for the methods mieco takes them for (mieco's to say since
  `7b46bb2`; `control_fn_methods` is gone).
  (6) **PHATE and LargeVis**: a line under the selector says what each is for
  (`choice_notes`); in the list LargeVis is "superseded by UMAP". A
  `perplexity` not below `n_neighbors` is mieco's need, at Neighbors.
  (7) **For every page.** *Notes* (`R/result-notes.R`): what a result says that
  its figure does not show, in the browser before the figure's description
  (the line keeps its height, so that the figure is not drawn twice), in a
  tool's answer and in the Report. A description may be one method's own
  (`"test/box@alpha_clme"`). Warnings name controls as needs do. The buttons
  that choose a table name the part, not the title all of them share. A
  Report's script reads the file again after a result that reordered a
  column. A tooltip of an "auto" argument no longer repeats `"auto"` or points
  to R's help.
  (8) **A new differential abundance test** in mieco's registry (`rademu()`
  is being written) needs no change here to run: its selector entry, controls,
  plots, tables, Methods and R code come from its description. What to look
  at when it comes: a short name (`choice_short_names`), a `slow` word for a
  setting that costs time (`control_fn_slow`), and `describe_da`, if its
  effects are neither fold changes nor log odds ratios.
  (9) **For mieco** (`48270ed`). `mieco_resolve()` does not catch what the
  functions refuse when they run: `alpha_clme()`'s `nodes` without a pattern
  that has them, or that are no levels, and `largevis()`'s `perplexity` not
  below `n_neighbors`. `nodes` has no `when` and is a `string`, not `levels`.
  `methods_text()` does not say the order of the levels `alpha_clme()` tested.
  `plot_scatter()`'s `scaling` lists no `methods`, though it is refused for
  all but six. "Only 1 of the first 5 eigenvalues are > 0" is for an R caller.
  The parts listed for one kind of ordination are those of every kind.
  `sourcetracker()`'s error for a source called "Unknown" has no `arg`.
  `permanova()` cannot permute whole subjects.
- **2026-12-23, radEmu, a test of the subjects over time, and what mieco now
  says itself (mieco `7b46bb2`).** Before any change here, five expectations
  in four tests failed with it: three of mieco's old words, CLME's condition
  given twice, and its new column of bounds.
  (1) **A test of groups on *Subjects over time***: `permanova()` of the
  distances between the samples that `ctf()` carries, off until switched on.
  It always exchanges whole subjects (`plots`), which are the column the model
  was made of, whatever the role says (`same_as("tensor", "subjects")`): a
  step's argument that is another step's, neither offered nor taken from a
  request (`same_steps()`). `strata`, `formula` and `by` are not offered.
  Shuffling the samples gave 91% false positives in mieco's simulation. A
  variable that changes within the subjects is a need at Groups
  (`plots_need()`; *mieco refuses it itself since `a35994b`*): mieco runs that test, and gives a p-value that means
  nothing (1, for the day of a balanced design). Subjects of a size no other
  has stay where they are, and mieco's warning of it is shown.
  `step(input_attrs = )` gives a step an attribute of another's result, in the
  worker and the R code (`attr(tensor, "dm")`).
  (2) **radEmu** (`rademu()`) in Test, Log ratios and Sensitivity (which
  varies `constraint_param`, "Median smoothing"). With covariates it is given
  `score_tests = <the groups>` (`score_tests_groups()`): each test fits the
  model again, and the covariates are there to be adjusted for. A model of the
  user's own is tested whole. "Score tests" can be turned off (Wald tests),
  with what that costs under it, always; on, it says how slow it is, before
  and while it runs (`slow` of a yes/no: while it is on). The subject role is
  its `subjects`, for this method alone (`role(only = "rademu")`): the t and
  rank tests have a `subjects` too, and would become paired tests. A plot of a
  covariate that was not tested would be empty, or say that nothing differs:
  it is a need at Covariate (*only a volcano is, by mieco, since `a35994b`*). Its effects are natural-log fold differences from the
  typical feature, so its four figures have descriptions of their own
  (`describe_rademu`); the forest's says that the intervals are Wald's and the
  p-values the score tests', so that they can disagree.
  (3) **A run stopped at the time limit** says what the slow settings in use
  say of being quicker, on every page: it only said to install atima.
  (4) **P-values below a bound.** A table with a column `p_value_bound`
  (CLME's, `p_adjusted_bound` too) shows a 0 as "< 0.001" and not the column
  of bounds (`bounds_shown()`, in `result_frame()`: so in the browser, the
  downloads, the Report and the tools' answers). A column with such a value is
  text in a CSV; the browser aligns and sorts it as numbers (`isBounded()`).
  (5) **"Arrows"** is offered on the Procrustes fit too: mieco lists `target`
  for it.
  (6) **Gone**, because mieco says it: `control_fn_as`, `control_fn_when` and
  `resolve_own_when()` (`nodes` is of type levels, with a `when`, and is
  judged before the run); `control_fn_methods` (`scaling`); `without_tables()`
  (names of tables are quoted, and `split_sentences()` does not cut within
  quotes); the sentence on the order of the levels tested. atima's words of
  `nodes` stay (`control_fn_words`). So do its sentences on how the two tables
  of a joint ordination were prepared: mieco's name the calls, atima's also
  say how many samples and features each left, and which samples matched.
  `step_frames()` still leaves out parts that a result does not have: the
  schema says what a function's results can have, and which one has depends on
  its arguments. The browser reads mieco's conditions `some`, `none` and
  `above`.
  (7) **For mieco** (`7b46bb2`). `permanova(plots = )` does not say when a
  variable changes within the plots, and `methods_text()` says only the
  argument, not that subjects were permuted. A plot of a covariate that
  `rademu(score_tests = <a term>)` did not test says "0 of 69 features
  differentially abundant" (the volcano is empty). The warning that null fits
  did not converge says "see the `converged` attribute". The "observed" label
  of `plot_null()` prints over the subtitle when the line is at the left edge.
- **2026-12-23, Split by (mieco `a5f9495`).** A page's analyses run within each
  level of a metadata column and drawn as a panel for each: "a visualization
  feature, to enable a user to visually skim a collection of related plots to
  identify different trends among them" (Daniel). mieco's `split`
  (`?mieco_split`, its `plans/facets.md`); atima's side is `R/split.R`.
  Before any change, five expectations in four tests failed with that
  mieco: the R code of an unsplit ordination said `data = biom`, which only
  a split needs (`split_only_data()` keeps it back).
  (1) **One control for the page**, not one for each step: a box "Split"
  above the steps, "Split by" with "None" as its default. The question a
  split asks ("the same, in each body site") is of the whole page: an
  ordination and its test split by different columns would be one figure and
  another study's table, and the user would set the same column twice. It is no
  role: roles set defaults on every page quietly, and a split changes what the
  page asks. It is the part `split` of a request, `{by, adjust, level}`; `f` in
  the address and in a workflow's progress. Without it a page, its request, its
  cache keys and its Report entries are what they were.
  (2) **mieco's schema decides everything.** A step is split when its function,
  and the method it runs, has `split` in `mieco_schema()`; one that `follows`
  (`envfit()`) is when its input is. A figure is offered for a split when the
  function's `split$plots` names it, and one that only a split has
  (`split_only`) only then; its panels' arguments are `split$args`. So a function
  that gains `split` is split here with no change, tried with mieco `0739d34`
  (the distance tests and differential abundance): Group tests opens on its new
  chart of the levels, Test on volcano panels. Not split: a step whose result
  another takes without following it, or works its defaults out from (the
  ranking behind Log ratios). A result with a figure that is not split is
  said to be of all the samples.
  (3) **What is refused, and where.** The arguments of the split are among
  the step's fixed ones (`split_call()`), so mieco judges them with the rest:
  the groups' column, or the subjects', is a need at Split by, before any
  worker starts; more than one level for two samples, or no level that can be
  tested, is one after. A figure asked for that cannot show every level (a
  bookmark's, an app's) is a need that names the figures that can.
  (4) **"Show": all the levels, or one**, whose own result
  (`split_level()`) has every figure, loadings and forests too. It is in the
  same box, because it changes the tables and the Methods as well as the
  figure. "Levels shown" (`panels`), in the figure's own controls, only
  picks panels.
  (5) **The adjustment** ("P-values adjusted: across all levels, within each
  level") is shown when a split step has p-values, with a line on what the
  choice means. That separate tests do not compare the levels is said in
  its tooltip, at the end of the figure's description, in a tool's answer and in the
  Report. Only "within each level" is passed on: a few methods cannot adjust
  over the levels, and refuse to be told to.
  (6) **The figure's size.** The browser sends its box's size with `grow`, and
  the worker, which knows how many panels there are, makes the figure as
  tall as they need (`split_grow()`, `split_panel`): 235 by 215 pixels
  for a panel that shares its axes, 230 by 255 for one with its own. The
  answer has the size made; the box scrolls, and always keeps room for its
  scroll bar while a page is split, so that the figure is not drawn again
  for it. A size set by hand is kept (and one larger than
  the box scrolls again: the box of a figure that had been drawn cut it off).
  Downloads, the Report (which stores
  `grow`) and a tool's image without a height are made the same way.
  (7) **Models made from the roles.** Split by body site, each subject has one
  sample in each level: the random intercept that `finish_design()` makes of
  the subject role cannot be fitted, and every level failed. The worker, which
  has the samples, then runs the step without it, and the box says so
  (`split_subjects()`). A split column among the covariates of the roles is
  not adjusted for (`split_wired()`).
  (8) **Tables** are mieco's: the split column first, `reason` last; a table
  "Levels of <column>" after them (mieco's part `levels`) says how many samples
  each has and why one was not analysed. The table of Stacked bars has a column
  per sample, and does not say its level.
  (9) **Guided workflows** are as they were. A split would fit after the main
  comparison of *compare-groups*, as an optional question ("Is there a column,
  such as body site, to look at separately?") whose answer is the `split` of
  its alpha, ordination and composition steps; and in *repeated-measures*, by time.
  (10) **For mieco** (`a5f9495`, `0739d34`). A level's reason names arguments
  ("x must have at least two samples", "groups must have", "dm must
  have"). `mieco_resolve()` does not find a split with more than one level
  for two samples, which only the run does. `p_adjust` of a function that
  follows a split has no condition, only a note. The value of
  `plot_composition()` has each sample's level but no table with it, and its
  `split` no `shared_axes`. LEfSe, ANCOM and the like have no figure of a split
  at all, so their page has a message in place of the tables too, until one
  level is chosen. New descriptions to write when `0739d34` or later is taken:
  the distance tests' "dotchart" has only the general sentence on splits.
- **2026-12-23, Split by on every page that can (mieco `0af86a8`).** mieco's
  fourth phase gave `split` to 30 more functions, and 11 more pages have the
  control: Rarefaction, Heat map, Richness estimates, Turnover, Procrustes,
  Volatility, Random forest, Assembly, Spatial, Source tracking and Power. On
  Core features and Dysbiosis score, which had it for their test, the core and
  the scores are split too. Each was run split and its figure looked at.
  (1) **A page has the control when its own result can be split**, the one it
  opens on (`page_splits()`). Left without it by this rule: *Taxa and
  variables* (only the co-inertia beside the correlations can be split),
  *Network properties* (only the cohesion, and its associations are of all the
  samples) and *Subjects over time* (only the test, of distances from a
  factorization of all the samples); and *Log ratios*, as before. Such a page
  opens on a figure of all the samples, which the control would deny. It has
  no figure or control that is only a split's either.
  (2) **Dysbiosis score.** Split, each level's samples are scored against that
  level's own controls. The test of the scores takes no split result, so the
  rule on inputs would have made the scores those of all the samples as soon
  as the test was turned on. The scores are now given to it as a value for each
  sample (`step(split_value)`), in the worker and the R code.
  (3) **Assembly.** The neutral model's figure of several groups divides the
  page, so a split one shows one group in each panel. The groups of the role are
  not used in a split (`step(split_without)`), and the control reads "None"; a
  user who chooses groups is asked for one, at Group.
  (4) **Power.** Each level's curve has the study sizes that its own effect
  calls for, 20 a group in one and 30,000 in another: its panels share the y axis
  only (`plot_defaults`).
  (5) **Controls show what a split uses** (`withSplit()` in `js/schema.js`): the
  split column is taken out of "Adjust for", and the box says that a
  covariate of the project's is not adjusted for.
  (6) **What adjusts within each level whatever is asked** (ANCOM, a
  correlogram while Progressive is on) is read from the result: the choice is
  disabled and says why, or, beside a step that does adjust over the levels,
  names the one that does not.
  (7) **One figure in place of panels.** Stochasticity ratios, assembly
  processes, iCAMP and core features without groups have a bar or a curve for
  each level in one figure, though mieco's schema says panels
  (`split_one_figure()`): the size and the description follow.
  (8) **Left over from the first note.** The tables of Stacked bars and Heat map
  have a row for each sample when split, its level first. The visit log and the
  Report say the model that ran when the subjects were set aside. "Split
  by" is found by "facet", "panels" and "stratify" in the search. The figures
  with every level in them have texts of their own (`split_descriptions`): the
  distance tests' row for each level, ROC and precision-recall curves, and the heat map's blocks.
  (9) **For mieco** (`0af86a8`). A split neutral model with `group` is an error
  when one level lacks that group, where the other levels could be drawn. The
  schema does not say which kinds draw one figure without groups, nor,
  but for a note, when `split_adjust = "all"` is refused. `alpha_power()`
  shares an x axis that its own "auto" sizes make useless.
- **2026-12-23, mieco's fixes round (mieco `a35994b`).** What the two notes on
  Split by and the one on radEmu had left for mieco. Before any change here,
  two expectations of one test failed with it: a level's old reason.
  (1) **What changes within the subjects.** `permanova(plots = )` and
  `principal_response_curves(plots = )` refuse a tested variable that changes
  within the plots, and mieco's schema says so as a condition
  (`constant_within`), read from a new field of each column, `constant`: the
  other columns that are the same in all the samples of each of its values. The
  project's summary has it for each field (`constant_fields()`; the summaries in
  the caches are made again), `check_data()` passes it on when every sample is
  kept, and the browser's reading of conditions knows it, a formula's terms
  included (`formulaTerms()`). So *Subjects over time*, *Group tests* and
  *Ordination* with Plots, and *Response curves* with Plots say it at the
  control: before a worker starts when every sample is kept, else the worker
  says it, before the test runs. The sentence is mieco's, and
  `plots_words()` adds the way out that the page has: a variable of the
  subjects; Block by, or Adjust for (which mieco puts in `Condition()`); or
  one treatment for each plot. `plots_need()` is left with the one case that
  is atima's: no subjects at all.
  Every pair of columns is compared for `constant`. With 150 columns and 5,000
  samples that takes ten seconds, so a run asks it only of the columns that the
  request names (`prepared_data(request)`), and the summary leaves it out of
  wide metadata (`constant_most`), which the worker then judges. (*Both gone
  since `0c27955`, where it takes a third of a second.*)
  (2) **Now mieco's to say**, and atima's own rules gone: which panels are one
  figure (`one_figure` of a plot's `split`, for the four kinds that
  `split_one_figure()` named); that a method adjusts within each level only (the
  rule on `split_adjust`), which `/api/page/resolve` answers (`split`), so that
  "P-values adjusted" is disabled with mieco's reason before the run and not
  after it; the reasons of the levels, in words already; and the axes of power
  curves (the page's `plot_defaults`). One case of the first is not in the
  schema: assembly processes and iCAMP with groups, where every level has one
  group only, are one figure too. The data say so (`constant` again), and
  `split_one_group` names the two (*gone since `0c27955`, which draws panels*).
  (3) **radEmu.** The figures of a covariate that was not tested are drawn, and
  say "not tested, estimates only". A volcano is mieco's error, at Covariate, in
  which `score_tests_words()` puts what this page can do in place of
  `score_tests`, an argument it sets itself. A sensitivity analysis of such a
  covariate is still a need of atima's (`plot_need()`; *mieco's since `0c27955`*): its figures say "No
  feature rejected in any run". The covariate drawn when none is chosen, which
  the control called "None", is "Automatic", as is any choice left to the result.
  (4) **A need of the figure can be met where it is said.** Its control was not
  marked, and had no "Show me" (the need's step is `plot`, the box's `.plot`);
  and opened from an address, it was a text box, since what a result offers was
  sent only with a figure. The answer now has it (`choices`).
  (5) **A split neutral model** draws the group chosen in every level that has
  it, and the reason in the panel of a level that does not. The text above a
  figure names the groups of the step drawn, where it took the first step's.
  (6) **For mieco** (`a35994b`). `mieco_data()`'s `constant` is slow for wide
  metadata (above). The rule on `plots` says "and `split` is not given" to a
  reader who has no split. `da_sensitivity()`'s figures of a covariate that
  radEmu did not test do not say so. `plot_neutral(group = )` has no
  `choices_in`, so that its groups cannot be listed. `one_figure` leaves out the
  case above. A subtitle of a constrained ordination in a panel breaks after "adj.
  R-squared =". `envfit()` of every column of a split ordination has the names
  of forty subjects over each other: left empty, `formula` could leave out a
  column with one sample in each value.
- **2026-12-24, Venn diagrams in proportion, and mieco's seventh round of fixes
  (mieco `0c27955`).** Before any change here, two expectations of two tests
  failed with it, both mieco's new words.
  (1) **Region sizes: equal / in proportion**, Shapes (circles / ellipses) and,
  under More options, Fit by (the loss): mieco's `layout`, `shape` and `loss` of
  `plot_venn()`, on every page that draws a Venn diagram (Shared features, and
  both partitionings under What explains it). They are arguments of the plot as
  any other, so the address, kept results, the R code, the Report and the
  tools have them with no change. New and general: `word_labels`, what a choice
  of plain words is called (`control_fn_words`; the value sent, and what a tool
  is told to send, is mieco's); parts of a figure's description that depend on
  the plot's controls (`[layout=proportional? ...]`), for a text that must not say
  "not drawn to scale" of a figure that is; and a table that a figure
  returns (`figure_tables`): "Areas of the regions", with the page's
  tables, its downloads and the Report. mieco lists `n_intersections` and `order_by`,
  of the UpSet plot, for the Venn diagram too: they are not offered there.
  The caption has room in the page's box, in a tool's 800 pixels and in the Report.
  (2) **What a figure can pick among is listed from the result** wherever mieco
  says it is: `choices_not`, a column by its place (`panels`), features (those of
  the result, unless there are more than 2,000: the browser has the page's
  list). So a neutral model's Group is a list of its groups. What an empty
  control means is said without "Default: `NULL`" (`null_words()`).
  (3) **Variables fitted** on What explains it (`envfit(formula = )`), a choice of
  columns. Left empty, the control says which it uses and why it leaves
  the others out (`takes`, mieco's `default_columns`); so do Candidates and
  Variables searched, and the phylogenetic signal's variables. The project's
  summary does not always know the samples kept, so what the run left out
  (`left_out`) takes its place there, and is said above the figure, in the
  Report and to a tool. A model given as a formula is shown among the columns.
  (4) **The levels of a split that will have no result** are said in its box
  before the run (`split_notes()`, mieco's `notes`), each with why, and after it
  those of the other steps. A split that no level can run is a need at Split by,
  which names the box to turn off when it is of a step beside the page's own. Neither
  is known beforehand when rarefying leaves samples out, since the
  summary cannot count each level's samples then: the worker says it.
  (5) **Gone**, because mieco does it: `split_one_group` (a level with one group
  has a panel); the need of a sensitivity analysis of an untested covariate (its heat
  map is mieco's error, in the page's words: `score_tests_words()`; its curves
  are drawn, "Not tested: estimates only"); the clean-up in `plots_words()`;
  `constant_fields()`, its limit, and `prepared_data(request)`; `pseudocount =
  NULL` of `envfit()`. The table of Stacked bars is mieco's own: a row for each
  sample and segment, in a split the level first.
  (6) **For mieco** (`0c27955`). `plot_venn()`'s schema has the UpSet plot's two
  arguments. A negative fraction that the fit gives a little area all the same
  is labelled in the figure ("-0.01") and not named in the caption, where
  `?varpart_plots` says it is. `methods_text()` has nothing of a figure, so
  the paper that a proportional diagram rests on (Larsson & Lee 2026) is not among the
  references. The caption names the loss by its argument's value ("by
  sum_absolute"). `plot_abundance()` returns no table with the level, as
  `plot_composition()` now does.
- **2026-12-24, models are checked, not trusted.** A security fix; mieco is
  unchanged (`bc86fc3`), by the owner's decision: it is a library for R users and
  goes on evaluating formulas. What a request may say to it is atima's to limit.
  (1) **What was wrong.** A model's text went to mieco as it was sent, and R runs
  what a term calls (`model.frame()`): `~ Age + f(Age)` ran `f` in a worker. Worse,
  the main process ran some of it as well, on `/api/page/resolve` and in the check
  of a run: `stats::as.formula()` evaluates text that begins with a bracket or a
  brace, and it was called on the model by `mieco_resolve()` and by atima's own
  `model_columns()`. No page had to run and no worker to start. The `viewer`
  permission was enough, so on a server with public projects a visitor
  without an account could do it. mieco also evaluates any other argument whose
  text has a `~`, and writes formulas from the names of columns (in backticks, not
  escaped), so a name in an upload could hold code. A caption with a line break
  in it could put a line of code into the Report's R script (`report_code()`).
  (2) **The rule** (`R/model-text.R`). A model is parsed (`parse()`, one
  expression, never evaluated), walked, and built again from the parts that pass:
  the project's columns, `.`, 0 and 1, numbers inside functions, the operators
  of a model, random effects in brackets, and the functions of
  `model_functions`, each with its own arguments and what each may be. A call whose
  head is not a plain name on that list is refused, whatever it is. There is no list
  of what is dangerous, and nothing is decided by a pattern on the text. Limits:
  10,000 characters, 2,000 parts, 40 brackets deep, 1,000 terms written out.
  What mieco gets is written from the new expression and read back to be the same,
  so what was checked is what is evaluated. To add a function: only one that
  computes from its arguments, that takes no function, expression or code, and with
  each argument's kind; then to `js/model.js` and `fixtures/models.json`.
  (3) **The choke point** (`R/mieco-calls.R`). `mieco_judge()` is the only caller of
  `mieco_resolve()`, and `mieco_call()` of every function of mieco's that a
  request's values go to, the preparation's two included; both check every
  argument (`mieco_args()`), each time. The six that are called directly are given
  no text of a request, and are listed with why in `test-model-text.R`. So the browser's
  pages, the tools of AI apps, downloads, kept results and the Report, bookmarks,
  the visit log and the guided workflows are all behind it, whenever what
  they replay was stored; and a worker checks again what the main process passed.
  `test-model-text.R` reads the source for any other way. A model's argument
  is checked as one, and any other text with a `~` is refused. A value is
  numbers, `TRUE` or `FALSE`, text, or a list of those: mieco reads the one cell of
  a matrix of text as it reads text (the first version of this check let that
  by). An argument's name must be whole, since R takes the start of one. A
  column whose name has a `~`, a backtick or a backslash is ignored by the state in
  force (`columns_usable()`) and by the preparation (`columns_kept()`), so mieco
  never sees the name; `prepare_rows()` says so.
  (4) **How it is said.** A refusal is a need of its control (`stop_refused()`,
  class `atima_refused`, an `atima_needs`): what cannot be used, and what can. No
  worker is started, not even without the project's summary in memory
  (`request_refused()`). The log notes those that were code (`model_refused`,
  with the user's id). The browser says the same while a model is typed
  (`js/model.js`); that is a convenience and nothing relies on it. Both are run
  on `fixtures/models.json`.
  (5) **Enforced besides.** What a job started is ended with it (`worker_started()`;
  the next note has how, and what escapes). Workers are started without the
  server's environment (`worker_env_kept()`, a list of names). An uploaded file's description is sanitized as one
  typed is. The container has a limit on processes.
  (6) **Not enforced.** A worker is no sandbox: it is the server's user, and can
  read the data directory, the database and `/proc/<server>/environ`. Another
  user for the workers needs a privileged launcher and a directory for each job; see
  "Security" in the article on running a server. A server that is killed outright
  does not end what a running job started.
  (7) **What no longer runs**: `ifelse()`, `cut()` and any other function not on the
  list, a `~` in the name of a chosen feature, value or rank. (Comparisons
  were on this list until the next note.)
  (8) **For mieco**, if the owner wants: a way to have formulas as language
  objects or a caller's own evaluator for `mieco_resolve()`; `is_formula_string()`
  only where a formula is an argument's documented form, and only when the
  text parses to a call of `~`; `as.formula(<text>)` nowhere; and `name_code()` to
  escape a backtick and a backslash.
- **2026-12-24, models are checked: the second round.** An independent verifier
  found no way to run code past the check, and gaps in what stands behind it, and
  models refused that should not be. mieco is unchanged (`bc86fc3`).
  (1) **JSON.** A request was read with `fromJSON()`, which makes a matrix of an array of
  arrays and a data frame of an array of objects, when their parts are equally
  long. So a model's `interactions` and `splines` could not be given (mieco's
  parts of a model; before the first round they failed too, in mieco), and a value's
  type depended on lengths. `json_read()` reads JSON now and keeps lists. (Not yet all
  of it: one way to `fromJSON()` was left, which the third round closed.)
  It also closed a hole nobody had looked for: `fromJSON()` **fetches a text that is an
  address and opens one that is a file's path**. A request's body, an app's metadata
  document and the notes atima keeps in an HDF5 file were such texts, so anybody could
  have the server ask any address, or parse a file of its own, with no session.
  The table routes answer 400, not 500, for an order or a search that is none.
  (2) **Names.** Every argument has a plain name (`arg_names_checked()`): no `...`,
  `..1`, none empty. The walker refuses an unsafe name itself, whatever the list
  of columns says, and the columns must be given; without them there is a look
  (`model_looked()`, `mieco_looked()`), which has no answer that could be
  used. A name must also be itself after a round trip through backticks.
  (3) **A state that was stored is checked again** (`state_replayed()`) for a kept
  result, for a worker that makes the checks and for a second project; one that does
  not suit the project is said, and not replaced by another, which would be another
  result.
  (4) **Size** (`model_size()`). A model is refused above 400 coefficients of
  smooths (a tensor's `k` multiplied out; 400 take about 20 seconds, 600 a
  minute), 10,000 columns of its matrix, counted with the groups of the columns in it,
  or 1,000 terms.
  (5) **More models.** Inside `I()`, `factor()`, `as.factor()`, `as.numeric()` and
  `as.integer()`: comparisons with numbers, text, columns and `c()` of
  constants (`I(Age > 40)`, `I(Site %in% c("gut", "skin"))`), joined by `&` and `!`.
  Not by `|`, which mieco takes for a random effect wherever it is in a term.
  Values: `%%`, `%/%`, `round`, `floor`, `ceiling`, `sign`, `tanh`, `expm1`,
  `as.integer`, `as.character`, `droplevels`; `labels` of `factor()` and
  `ordered()`; `pi`, which is written out as a number, since mieco looks for a column
  of every name; and any function of the list with its own package before it. Line
  ends of Windows. Refused still: `T` and `F`, which are names and could be a column's;
  `ifelse()` and `cut()`; `mean()` and what else sums up a column, which is
  not a value for each sample; text with a `~`.
  (6) **Workers.** The pool ends a process that it launched and found itself, by process
  id and start time (`worker_known()`); what a job writes in its marker file
  decides at most which of the pool's own workers it is, is read as soon as the
  worker wrote it, and when it names none, the workers that no job is known to have are
  ended. What a job started is found by its mark, by the session that the worker leads
  (`setsid`, Linux), and by descent. **What escapes**: a process that has cleared
  its environment, and has a session of its own, and whose parent is gone, all
  three; on macOS and Windows, where there is no session, one that has cleared
  its environment and lost its parent. A cgroup or a container for each worker is
  the answer to that. A kill that fails is logged (`worker_tree_failed`), and so is a
  system where workers cannot be found (`worker_tree_unsupported`).
  A job is one of atima's `work_*()` functions (`job_function()`). The
  environment's list is of names, not of how one begins, and has no `LD_PRELOAD`.
  (7) **The log** has the first five refusals of a person in an hour, then every
  hundredth, with their number.
  (8) **For the day mieco changes**, `test-model-text.R` fails when its schema has a new
  argument whose description speaks of a formula, when a function passes `...`
  on to something new, and when a column's name goes into a model without
  backticks.
  (9) **An order of levels** given to a method that tests none is said to have had no
  effect.
  (10) **For rbiom**: four errors are made with `cli_abort(c(..., conditionMessage(e)))`
  (`write_wrapper()`, `rb_counts()`, `taxa_map()`, `taxa_table()`), and cli
  runs what is in braces in them. No upload was found that gets text of its own
  into one. atima gives no text of a request to `sprintf()` as its format, and
  uses neither cli nor glue; a test says so.
  (11) **Windows.** The one failure of the first round there was the test's own:
  its hostile name held the path of a temporary file, which is
  `C:/Users/RUNNER~1/...` on that runner, and a name with a `~` is refused. The same
  line fails on Linux with such a `TMPDIR`. The payloads set an option now, and a run
  without a figure is reported with what it answered. Names of an upload are in
  no file name: figures, caches and stored files are named by a hash, and
  downloads by `safe_filename()`, which avoids the names of devices too.
- **2026-12-24, models are checked: the third round.** The verifier found that the
  hole of the second round's (1) was still open by another door, and smaller gaps.
  mieco is unchanged (`bc86fc3`).
  (1) **The body of a request.** atima gave every body that it did not take for JSON to
  `webutils::parse_http()`, which looks for the type in the header by a search, after it
  has cut `Content-Type:` out of it, and reads JSON with `fromJSON()`. A header
  made for that had the server open an address or a file again, with no
  session. Now `media_type()` reads the header strictly, `request_args()` picks one
  of three readers by the exact type (`json_read()`, `parse_query()`,
  `parse_multipart()`, of which the last two only cut text up), and any other type
  with a body is answered 415. `parse_http()` is not imported any more.
  Every function atima calls that opens what a text names is in a list in
  `test-model-text.R`, with what it is given; a new call fails the test.
  (2) **HDF5 files that name other files.** Found while going through that list, and the
  worse of the two. A dataset of an HDF5 file can have its values in another file
  (external storage), or be put together from others (a virtual dataset), and a
  link can lead into one. The HDF5 library opens what is named, by any path, and rbiom reads
  on: whoever could upload a project, a guest too, could have any file that the server
  can read shown as a metadata column, the database among them. h5lite does not say
  where a dataset's values are, so `hdf5_elsewhere()` looks in the file's bytes for
  what each of the three must have, wherever it is, and such an upload is
  refused. Files stored before are atima's own writing and have the values in them.
  **For h5lite and rbiom**: this belongs there, where the library itself can be asked
  (`H5Pget_external_count()`, `H5Pget_layout()`, `H5Lget_info()`), or told not to follow.
  (3) **pandoc** fetches the address of an `<iframe>` when it reads HTML. Descriptions
  are cleaned when they are saved, and now also just before they are given to it.
  (4) **Size.** `model_size()` counts as mgcv does: `k` is raised to one more than the
  null space, which grows with the penalty's order `m` (now from -10 to 10);
  `k` and `m` of the wrong length fall back to mgcv's own; smooths with one `id` are
  all as large as the largest; only `bs = "re"` alone is exempt, and `s()` takes one `bs`.
  `d` must add up. Also counted: numbers made groups by `factor()`, matrices from
  `cbind()` and `poly()` of one, and a model given as its parts. A test makes
  the smooths with mgcv and compares.
  (5) **Workers** have a mirai profile each (`pool$slots`), so the pool knows which has a
  job because it gave it that job. The mark in the marker file is gone, and that
  the file is gone is believed only when mirai has nothing with the worker. The
  search for what a job started follows descent from every process found, not only
  from the worker. What escapes is what did: no environment, a session of its own and no
  parent left, all three.
  A worker says its process id itself, before it has a job (it was looked for among all
  processes, by its mark). No wait is without an end: a worker that does not come
  in 120 seconds is said in the log (`worker_not_started`), a job whose worker is gone
  is told so within some seconds, also where there is no time limit and where a fork
  holds the connection (`job_watch()`), a worker whose process is not known or
  cannot be ended leaves its place to another (`worker_not_ended`), and asking all
  workers has a limit (`pool_everywhere()`).
  **The hang of the tests on Linux** after the second round (`650b253`): R evaluates
  an argument when it is used, and `worker_look(pool, worker_launch(pool))` used it in
  a function put off for later. So a worker's replacement was launched by the
  event loop a tenth of a second on, and not at once. In a server the loop turns,
  and nobody noticed. A test asked all workers, by `mirai::everywhere()`, while
  mirai still counted the one just killed, and waited, with no limit, for a second
  answer, which kept the loop from launching who was to give it. On Ubuntu 26.04 this
  happened every time, on 24.04 not. The tests' output says now which test it is in,
  and `R CMD check` ends them after 55 minutes and shows it.
  (6) **Requests**: a name given twice is refused at any depth, for a page and an app.
  (7) **Models**: a term must have a column in it, and so must each variable of a smooth.
  The parts of a model are checked for how each is made. Taken now:
  `1:3` and `c(1:3, 7)` on the right of `%in%`, and `TRUE` and `FALSE` in comparisons and as
  levels. Refused still: `as.character()` and `droplevels()` of a comparison.
  *After the verifier's look at this round*: a file that `hdf5_elsewhere()` cannot read
  whole is refused, where it passed as "not HDF5"; so is one with HDF5's signature
  after a user's block. A reference to the same file is refused as well: the file has
  another name on the server, so it cannot be told from one to another. The pool
  makes its directories for claims and markers again when a job has deleted them
  (`pool_dirs()`).
  *Two failures on a Mac*, whose tests ran for the first time. `ps::ps_status()` is `NA` there
  for a process that is just ending, and a condition of it stopped with an error:
  what the system does not say is `NA` in `proc_gone()` now, and for a worker its
  connection decides (`worker_dead()`). And R on an ARM Mac does not read a number of 17
  digits exactly as it wrote it, so a model with one was refused: the model is now
  the expression that R reads in the text that is sent, checked itself
  (`model_text()`). The tests do both on any system. (A Mac has no `setsid`: mirai
  launches the workers as it does by itself, and what they start is found by mark
  and descent.)
- **2026-12-26, HDF5 files that name others: atima leaves it to h5lite and rbiom.**
  What the third round's (2) asked for is there. h5lite 2.2.0.2 opens no file that
  an HDF5 file names (`h5lite_external_error`), and rbiom refuses the whole upload
  (`rbiom_external_error`), whatever part the reference is in.
  (1) **Gone from atima**: the search of a file's bytes (`hdf5_elsewhere()`,
  `hdf5_link_out()`, `refuse_elsewhere()`). It refused what it could not tell (a
  user's block, addresses of another size, a heap with a filter, by chance a
  harmless file), and had to be right about a format that HDF5 defines.
  (2) **What atima does itself.** *The version*: `h5lite (>= 2.2.0.2)` in Imports and
  `cmmr/h5lite` in Remotes until it is on CRAN; `check_h5lite()` as the server and each
  of its first workers start, for what R's own check does not say or see
  (`load_all()`). An older h5lite opens the files, and rbiom reads no HDF5 with one,
  atima's own store included. *The options*: `h5lite_closed` switches
  `h5lite.external` and `h5lite.plugins` off before every job (`worker_run()`),
  since an `.Rprofile`, or a job before it, could have set them; `HDF5_PLUGIN_PATH` is
  not among the variables a worker is given. *The words*: `import_try()` keeps
  the class of either error and `import_stop()` says it, for a project and, by the
  same functions, for the old atima's. In a stored file, which atima wrote,
  such a reference is somebody's doing: `worker_run()` answers 500 with that.
  *Whole files*: `refuse_unreadable()`, of which HDF5 is only one case.
  (3) **HDF5 opens an upload before anybody has looked at it** now, where the search
  came first. That was no protection against damage: a damaged file that names
  nothing passed the search too. Two faults of HDF5 are known, an endless loop in the
  reader of the global heap, which R cannot interrupt, and a crash on writing into a
  damaged file (atima never writes into an upload). hdf5lib 2.3.1 has fixes. What
  contains them is the pool: uploads are read in a worker, one that does not
  stop is ended from outside and one that dies is replaced, with an answer for the
  sender (`upload_error()`: a file's fault, not an internal error). `test-async.R`
  does both through the upload route. **What is left**: such files can keep workers
  busy, up to the time limit each; on one's own computer there is no limit.
  (4) **Compressed.** Nobody unpacks a compressed HDF5 file: rbiom takes it for a
  table and refuses it as binary, and h5lite reads files as they are. So it is
  refused, now with what to do (`unread_kind()`, "packed"). A zip archive, a `.qza` too,
  is refused before rbiom sees it. (rbiom 4 unpacks a `.qza` itself and
  looks for references in what was in it. The day atima lets them through, that is what
  it rests on; the old atima's projects are read that way already.)
  (5) A part of a project (metadata, taxonomy, tree) is never read from HDF5.
