# metaUI

metaUI turns a meta-analytic dataset into an editable Shiny app. Readers
can filter studies, compare models, inspect influential results, and
download the data and R code behind a selection. Authors choose the
analyses and can identify the model used in their paper.

[Try the live
demo](https://lukaswallrich.github.io/metaUI/articles/live_demo.html) ·
[Build your first app](#getting-started) · [Choose
models](#default-models) · [Edit the app](#editing-the-app) · [Publish
it](#publishing-the-app)

## What an app looks like

The [live
demo](https://lukaswallrich.github.io/metaUI/articles/live_demo.html)
runs entirely in your browser and is rebuilt from the current
development version. The screenshots below show the same app, built with
the default models from the bundled facial-feedback data of Coles et
al. (2019; `inst/extdata/coles2019.csv`, MIT licence), with 286 effects
from 138 studies. Visitors narrow the data with the filters on the left
and press **Update results**. The **Summary** leads with the authors’
primary model and draws each estimator’s 95% interval on a shared axis.

![Summary tab of a metaUI app: the primary multilevel estimate, followed
by robust variance estimation and publication-bias-adjusted estimators
drawn as diamonds on a shared axis](reference/figures/app-summary.png)

The **Forest plot** pages through the studies, combines each study’s
effects into one row that visitors can expand, and offers PDF, PNG and
CSV downloads.

![Forest plot tab: studies with their estimates and 95% intervals, the
summary models at the top, and controls to search, sort and
page](reference/figures/app-forest.png)

**Moderation** tests one moderator at a time. With dependent effects,
the app tries to extend a compatible primary model and otherwise uses
the default multilevel model. It reports whether cluster-robust
inference was possible. With one effect per study it uses a
random-effects model with Hartung–Knapp adjustment.

![Moderation tab: an omnibus test for the stimulus type and an estimate
for each category](reference/figures/app-moderation.png)

**Publication bias** collects the funnel plot, Egger’s test, p-curve and
z-curve. Further tabs describe the **Sample** (by effect, study or
source), show **Outlier diagnostics** with leave-one-out influence, and
document the analysis under **About**. Unless the author customises the
background, panel or text colours, apps follow the visitor’s dark-mode
setting, and a menu in the header switches to light or dark. On phones
the filters fold away and wide tables become cards.

![Publication bias tab: a funnel plot of study-level effects with shaded
significance regions](reference/figures/app-publication-bias.png)

## Installation

Use R 4.1 or later. To install the development version and the packages
used by generated apps, run

``` r

if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("LukasWallrich/metaUI", dependencies = TRUE)
```

## Getting started

Try the bundled synthetic dataset first. It has two effects from each of
six studies. Run this in a folder where you want to keep the app.

``` r

library(metaUI)
csv <- system.file("examples", "tiny.csv", package = "metaUI")
app_data <- prepare_data(csv, study_label = "study", es_id = "effect",
                         es_field = "yi", variance = "vi", es_type = "SMD",
                         direction = "unspecified")
app_folder <- generate_shiny(app_data, "Synthetic example", save_to_folder = "my-app")
preview_app(app_folder)
```

The preview shows the build checklist beside the relevant parts of the
app. Stop it with Escape or RStudio’s **Stop** button. Run
`shiny::runApp(app_folder)` to see the visitor view. Neither command
publishes the app.

For your own dataset, supply a CSV path or data frame with one row per
effect. Use the same study ID for dependent effects. Map the estimate
and either its sampling variance or standard error. Add filters such as
`filters = c(Country = "country", Year = "year")`. Numeric columns give
range sliders. Text, logical, and factor columns give categories.

- Set `direction` to `"positive"` or `"negative"` only for a directional
  hypothesis. With `"unspecified"`, the default app omits p-curve,
  p-uniform\*, and the selection model, and uses a two-sided PET test.
- Use `"COR"` for correlations and r-scale variances or `"ZCOR"` for
  Fisher z and z-scale variances. By default the app fits both on
  Fisher z. `fitting_scale = "r"` keeps raw correlations, including ±1,
  for the main models. Bias analyses still use Fisher z and omit ±1.
- For odds and risk ratios (`"OR"`, `"RR"`), supply log ratios and
  log-scale variances, or map 2×2 cell counts with `counts`. The app
  displays ratios.

See the [Getting started
guide](https://lukaswallrich.github.io/metaUI/articles/getting_started.html)
for worked examples. In RStudio, choose **File → New File → R Markdown →
From Template → Create a metaUI Shiny app** for a script to adapt.

### Editing the app

Rebuild with
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
after changing the data or settings. It protects hand edits to generated
files and names them if a rebuild would replace them. Use a new folder
to compare versions. Use `overwrite = TRUE` only to discard those edits.
After a manual edit, restart the app to see the change.

| File | What to look for |
|----|----|
| `models.R` | Model definitions and any author-supplied helpers |
| `labels_and_options.R` | Headings, explanations, analysis settings, and plot colours |
| `ui.R` | Layout, filters, tabs, and About content |
| `server.R` | How selections update results, plots, and downloads |
| `global.R` | Startup checks, data loading, and shared caches |
| `validation.json` | Column mappings, exclusions, model settings, and build checks |
| `dependencies.csv` | Packages checked by the builder and their installed versions |

For scripted builds, copy the bundled `examples/tiny.json` and
`examples/tiny.csv` into the same directory and run
`metaUI::build_app("tiny.json")` there. Paths are relative to the
configuration file. The [JSON
schema](https://github.com/LukasWallrich/metaUI/blob/main/inst/examples/config.schema.json)
lists the available settings.

### Default models

The default models estimate the average effect with a random-effects
multilevel model and robust variance estimation, and explore publication
bias with trim-and-fill, PET-PEESE, and—when `direction` is `"positive"`
or `"negative"`—p-uniform\* and a selection model. The multilevel model
follows the correlated and hierarchical effects (CHE) approach: it
assumes that sampling errors of effects from the same study correlate at
.6, which `options = list(correlation_dependent = ...)` changes. The
study-level estimators (trim-and-fill, p-uniform\*, the selection model
and PET-PEESE) use one unweighted average per study by default;
`options = list(aggregation_method = ...)` selects `"unweighted"`,
`"gls"` or `"first"` (see the Bayesian analysis section). When every
study in the data has one effect, one standard random-effects model
([`metafor::rma.uni`](https://wviechtb.github.io/metafor/reference/rma.uni.html),
REML, Hartung-Knapp interval) replaces the multilevel model and robust
variance estimation, which would otherwise nearly repeat it; pass
`models = metaui_default_models()` to keep them.

To put the paper’s main analysis first, set `primary_model` to its exact
name in `models.R`. The app labels other rows as explorations and
reports when the primary model cannot be estimated. Without a primary
model the app leaves the choice to readers.

Each row is a
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
call with fitting code and instructions for extracting estimates and
intervals. Use [`rbind()`](https://rdrr.io/r/base/cbind.html) to combine
your models with rows of
[`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md).
The [model
guide](https://lukaswallrich.github.io/metaUI/articles/customise_models.html)
shows how to add a CHE model with cluster-robust standard errors.

### Examples

Copy `inst/examples/dannheim` to a fresh working directory and run
`Rscript --vanilla build.R`. Launch separately with
`shiny::runApp("mental-health-app")`. The tiny CC-BY mental-health pool
retains 12 exact benchmark member IDs and original signed Hedges g with
CI-derived native SE. The source-reference REML/Hartung–Knapp model is
checked against metafor; other models/diagnostics are exploratory. Read
the example’s README/provenance before interpreting results. No
benchmark corpus is deployed.

The [synthetic correlation
example](https://github.com/LukasWallrich/metaUI/tree/main/inst/examples/correlations)
demonstrates raw-r variance conversion and checks the fitted summary
against an independent metafor reference.

### Outlier and influence diagnostics

**Outlier diagnostics** shows the effect distribution, flags
observations more than 1.5 interquartile ranges beyond the quartiles,
and reports heterogeneity. Leave-one-out results show what changes when
you omit each study or, where mapped, each source. The app labels
approximations and exact refits. When an approximate interval ends
within a tenth of its width of no effect, the app checks it by refitting
where possible. Visitors can start slower checks.

### Fit reuse and performance

By default, the build saves results for the initial selection, including
custom models. Set `options = list(opening_results = FALSE)` if each
visitor should get a fresh fit, for example when a model uses random
draws or external data. With `static_folder`, this also skips the
Summary preview, so visitors wait for R to fit the models in their
browser. For a separate
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
call, use `precompute = FALSE` to skip the preview.

With built-in models, each session caches up to three recent Summary
selections and up to 16 MiB of moderator results. Sessions in the same R
process can reuse built-in fits of the published data. Uploaded data
stay in the visitor’s session. Custom models default to no session
cache. Set `fit_cache_entries = 0` in `options` to disable fit caches
independently of the saved opening results.

Tabs render on demand. After a filter update outside Summary, the app
draws the visible tab first and prepares Summary in the background. On
native R hosts with at least two effective CPUs and about 2 GB of
memory, built-in models can run in a separate R process. Smaller hosts
and browser-based apps fit in the current process.

### Downloads, uploads, and selection links

Use **Copy link** to share the applied selection on the published
dataset. If the dataset has changed, review the notice and restored
filters. A link cannot carry uploaded data. Share the full workbook in
that case.

Under **Data & code**, visitors can download selected rows as CSV or
Excel. The **Full workbook** also includes unselected rows, settings,
and results. Follow its `instructions` sheet to edit and upload data.
The app recalculates derived values. If a selection is empty, previous
results stay labelled until the visitor applies a nonempty selection.

Choose **Workbook + code (.zip)** to get the full workbook, R script and
Quarto file for one selection. Unzip them together and run the script
from that folder or render the Quarto file. This option requires the
`zip` package when building and hosting the app. You can always download
the files separately. Keep the full workbook from the same analysis with
the code.

The code reruns the applied selection and Summary models without metaUI
and checks agreement. It records package versions and includes an
optional [groundhog](https://CRAN.R-project.org/package=groundhog)
setup. Randomness, external data, and package versions can affect
reproducibility. The code omits plots and diagnostic tabs.

### Practical equivalence and forest exports

Summary includes an interval assessment for a visitor-chosen symmetric
smallest effect size of interest, on the displayed SMD, r or ratio scale
(for ratios, a bound x means 1/x to x). No bound is assumed. The strict
containment criterion uses each model’s 90% interval (two one-sided
tests at .05) without refitting; model assumptions and small-sample
limitations are shown beside the assessment. Downloads record the bound
and classification in an `equivalence` sheet, and uploading the workbook
restores the bound, as selection links do.

The **Forest plot** shows up to 50 studies per page. The PNG captures
the current page. The A4 PDF and CSV include the full selection. PDF
pages hold at most `max_forest_plot_rows` effects (default 60), with
long studies continuing on the next page. The CSV includes fitting and
display scales.

### Alternative effect-size computations

Authors can supply up to five alternative computations in
`prepare_data(alternatives = ...)`. Each named entry declares
`es_field`, `variance` or `se`, `es_type`, optionally `variance_scale`,
and a `justification`. `primary_label` names the original computation
and `primary_justification` explains it. All alternatives use the same
effects and fitting scale. Visitors apply a computation with Update
results; the comparison tab fits the configured effect-level summary
models (multilevel and RVE, or the random-effects model) for the same
selection. The descriptive z filter and source p-values remain anchored
to the primary computation.

### Bayesian analysis

Enable study-level Bayesian analysis with
`generate_shiny(..., bayesian = list(enabled = TRUE))`. The mean prior
is flat; the heterogeneity prior is half-normal with scale 0.5 for SMD
and log odds or risk ratios, or 0.25 for Fisher z and r, configurable
with `tau_scale`. Central 95% credible intervals and posterior medians
are reported, and the sensitivity tab compares half and double that
prior scale. This uses aggregated studies and the declared within-study
correlation (unweighted study averages by default, matching Borenstein
et al., 2009). Configure `options = list(aggregation_method = ...)` with
one of `"unweighted"`, `"gls"`, or `"first"` in
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
or
[`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md)
— this setting applies to all study-level models (bias analyses and the
opt-in Bayesian model) as well as combined forest-plot rows, and the
build records both the priors and the aggregation settings (and GLS
diagnostics) in `validation.json`. The posterior is computed by
numerical integration over the between-study SD on a 2,000-point grid;
given that SD, the mean is exactly normal, so its posterior is a normal
mixture. This needs no extra package and takes well under a second, even
for 646 studies in the browser (webR). Across 412 simulated and two real
datasets, its results were within 10⁻⁷ posterior standard deviations of
adaptive numerical integration for the mean and 2 × 10⁻⁴ for
heterogeneity quantiles (see
[validation/bayesian-grid.md](https://github.com/LukasWallrich/metaUI/blob/main/validation/bayesian-grid.md)).
There is no study limit by default; authors can set one with
`max_studies` (an integer of at least 2). See [Röver et
al.](https://doi.org/10.1002/jrsm.1475) for the prior rationale.

### Study details

Visitors can open a row in the list of effect sizes to see the study’s
reference and, where permitted, its abstract. Authors supply the details
as a data frame in `generate_shiny(study_info = ...)` or a CSV path in
the `study_info` field of the JSON file. Use one row per study and a
`study` column matching the study IDs. To fill this from DOIs, call
[`fetch_study_metadata()`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md)
while authoring. It queries the free Crossref REST API once per DOI,
asks OpenAlex for licences and abstracts that Crossref lacks, and can
cache results in a CSV. The generated app stores the result and never
contacts either service. Missing, malformed or unknown DOIs are listed
and left without details; nothing is matched by title.

``` r

data <- metaUI::prepare_data("effects.csv", "study", "d", variance = "vi", url = "doi", direction = "unspecified")
info <- metaUI::fetch_study_metadata(data, cache = "study-metadata.csv")
metaUI::generate_shiny(data, "My meta-analysis", study_info = info,
                      save_to_folder = "my-app", launch_app = FALSE)
```

In
[`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md),
`study_info` can instead run the lookup on the mapped `url` column while
building and save the result for review:

``` json
"study_info": {"cache": "study-metadata.csv", "abstracts": "open_licence", "openalex": true}
```

Only `cache` is required. DOIs already found in the cache are not
queried again, so rebuilds
(`metaUI::build_app("config.json", overwrite = TRUE)`) reuse the
reviewed CSV.

Set `METAUI_MAILTO` and, if available, `OPENALEX_API_KEY` in your R
environment. Review the cached metadata and permissions before
publication. By default metaUI includes abstracts with a recognised open
licence and displays that licence. Use `abstracts = "none"` for
references only, or `"exclude_nc"` to exclude non-commercial licences.
See
[`?fetch_study_metadata`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md)
for all options.

Visitors can copy a reference or download selected references as text,
BibTeX, or Excel.

### Author design settings

Run
[`metaUI::design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md)
to choose colours, font stacks, text size, spacing and panel corners.
The helper previews an illustrative analysis and provides R and JSON
downloads. Low-contrast choices keep the previous valid preview and
disable export until corrected.

Copy its R settings, then pass the resulting list to app creation:

``` r

design <- metaUI::app_design(accent = "#69429A", font = "georgia",
                            spacing = "compact", radius = 4)
metaUI::generate_shiny(app_data, "My meta-analysis", design = design,
                      save_to_folder = "my-app", launch_app = FALSE)
```

For
[`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md),
put the exported JSON object in the `design` field. `design.json`
records your choices. To restyle the app, rebuild it with new settings
or edit `www/app-design.css`. The app bundles Source Sans and Source
Serif. Other fonts depend on visitors’ devices.

## Publishing the app

**Check every column before sharing.** The full workbook includes
unmapped columns too. Remove private material before calling
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md).
Review `validation.json`, check the default results against your
analysis, and test a filtered selection. Deploy the generated app folder
to a Shiny host with its dependencies. The host does not need metaUI.
Check any extra packages your own model code uses.

### Publishing without a server (experimental)

With `shinylive` installed, run
`metaUI::export_static(app_folder, "my-site")`. This copies the app and
bundles R for the browser. Serve the site over HTTPS or preview on
localhost. Visitors receive the app code and data, and controls become
interactive once R has loaded. The default app needs only files from the
site. Custom models and external links may need other network access.

To build both folders at once, pass `static_folder = "my-site"` to
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md).
To customise the site, edit `www/metaui.css` or `www/metaui.js` in the
app folder and run
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
again. Rebuilding the app with `generate_shiny(overwrite = TRUE)`
replaces those edits. Re-exporting with
`export_static(overwrite = TRUE)` **replaces the entire static
destination**, including unrelated files.

## Not included, and why

Some analyses are left out on purpose. Suggestions and arguments are
welcome as [issues](https://github.com/LukasWallrich/metaUI/issues).

- **Meta-regression with several moderators.** Moderation takes one
  moderator at a time. With sparse categories and correlated moderators,
  a visitor-built model with several of them invites searching for a
  significant combination, and fair use would need model-building
  controls and warnings beyond the scope of an exploration app.
- **Cumulative meta-analysis.** Showing how the estimate changed as
  studies accumulated mainly serves the history of a literature rather
  than visitors’ questions about subsets of it.

## Sources

Much of the package code was based on two previous interactive
meta-analyses apps:

- Röseler, L., Körner, R., & Schütz, A. (2021). Dynamic Meta-Analysis.
  Retrieved from <https://osf.io/ns65r/>, Shiny app accessible
  [here](https://metaanalyses.shinyapps.io/bodypositions/)
- Röseler, L., Weber, L., Helgerth, K. A. C., Stich, E., Günther, M.,
  Tegethoff, P., Wagner, F. S., Ambrus, E., Antunovic, M., Barrera, F.,
  Halali, E., Ioannidis, K., McKay, R., Milstein, N., Molden, D. C.,
  Papenmeier, F., Rinn, R., Schreiter, M. L., Zimdahl, M., Allen, E.,
  Bahník, S., Baumeister, R. F., Bermeitinger, C., Bickenbach, S. L. C.,
  Blank, P. A., Blower, F. B. N., Bögler, H. L., Boo, F. L.,
  Boruchowicz, C., Bühler, R. L., Burgmer, P., Cheek, N., N., Dohle, S.,
  Dorsch, L., Dück, M. S., Fels, S.-A., Fischer, A. L., Frech, M.-L.,
  Freira, L., Friedinger, K., Genschow, O., Harris, A., Hartig, B.,
  Häusser, J. A., Hedgebeth, M., Henkel, M., Horvath, D., Hügel, J. C.,
  Igna, E. L. E., Imhoff, R., Intelmann, P., Karg, A. H., Klamar, A.,
  Klein, C., Klusmann, B., Knappe, E., Köppel, L.-M., Koßmann, L.,
  Kraft, P., Kroworsch, M. K., Krueger, S. M., Kühling, S., Lagator, S.,
  Lammers, J., Loschelder, D. D., Navajas, J., Norem, J., K., Novak, J.
  Onuki, Y., Page, E., Panse, F., Pavlovic, Z., Pearton, J., Rebholz, T.
  R., Rodgers, S., Röseler, J. J., Rostekova, A., Roßmaier, K. V.,
  Sartorio, M., Scheelje, L., Schindler, S., Schreiner, N. B., Seida,
  C., Shanks, D. R., Siems, M.-C., Stitz, M., Starkulla, M., Stäglich,
  M., Thies, K., Thum, E., Undorf, M., Unger, B. D., Urlichich, D.,
  Vadillo, M. A., Wackershauser-Sablotny, V., Wessel, I., Wolf, H.,
  Zhou, A., & Schütz, A. (2022). OpAQ: Open Anchoring Quest, Version
  1.1.48.95. <https://dx.doi.org/10.17605/OSF.IO/YGNVB>, Shiny app
  accessible [here](https://metaanalyses.shinyapps.io/OpAQ/)

The introductory sample is the CC-BY-4.0 mental-health pool from
Dannheim et al. (2025),
[doi:10.5271/sjweh.4219](https://doi.org/10.5271/sjweh.4219). Its 12
signed Hedges-g effects, CI-derived SEs, membership and changes are
attributed in `inst/examples/dannheim`. Existing Aksayli/Coles data
retain their verified source licences and attribution in
`inst/COPYRIGHTS`.

[Licence
audit](https://github.com/LukasWallrich/metaUI/blob/main/validation/licensing-audit.md)
records the sources and licences of bundled code and data.

## Related projects

- Allbritton et al.’s [A General Tool for Living
  Meta-Analysis](https://dallbrit.shinyapps.io/Meta_regression_app/)
  ([source](https://github.com/davidallbritton/living-meta-analysis-app),
  [doi:10.5281/zenodo.21938551](https://doi.org/10.5281/zenodo.21938551))
  is the closest related tool. Analysts upload their data or use curated
  files, select studies by criteria generated from the data’s columns,
  and fit frequentist and Bayesian models; release 1.5.1 adds multilevel
  models and meta-regression. The app downloads R code that reproduces
  the displayed analyses, and a copy with a saved selection file reopens
  with, for example, an article’s selections. Its model menu and
  interface are those of the shared app, whereas metaUI generates a
  separate app whose models and explanations each author edits. The tool
  is described in:

Allbritton, D., Gómez, P., Angele, B., Vasilev, M., & Perea, M. (2024).
Breathing Life Into Meta-Analytic Methods. *Journal of Cognition*, 7(1),
61. [doi:10.5334/joc.389](https://doi.org/10.5334/joc.389)

Other related tools include [Metapsy](https://www.metapsy.org/)
(analysis workflow inspiration), the [Cooperation
Databank](https://cooperationdatabank.org/) (dataset exploration),
[PsychOpen CAMA](https://cama.psychopen.eu/) (cumulative meta-analysis),
and the [taVNS HRV app](https://vinzentwolf.shinyapps.io/taVNSHRVmeta/)
(a Bayesian living meta-analysis). These are references, not
endorsements or sources of bundled code.

Compared with these projects, metaUI’s intended contribution is an
author-owned app with editable R source.
