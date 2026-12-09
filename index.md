# metaUI

The metaUI package allows users to quickly create powerful and
customisable Shiny web apps that allow visitors to explore a
meta-analytic dataset in depth. They can explore the impact of different
analytical choices, see results for subgroups of particular interest,
and even modify and update the underlying dataset.

The motivation for the package came from the fact that meta-analyses are
based on rich datasets that can be analyzed in numerous ways, and it is
unlikely that authors and readers will always agree on the “best ways”
to analyze the data. Whether it comes to the choice of model (e.g.,
random versus fixed effects), the methods for assessing or adjusting for
publication bias (e.g., z-curve, p-curve, PET/PEESE etc), or the
moderators to be considered, disagreements are likely to arise. This can
lead to the inclusion of lengthy robustness checks and alternative
analyses that are time-consuming and difficult to digest. metaUI, as an
R package that supports researchers in creating interactive Shiny web
apps can help - these apps allow visitors (including reviewers) to
explore meta-analytic datasets in a variety of different ways. Apart
from allowing visitors (including reviewers) to assess the robustness
and trustworthiness of results more comprehensively, metaUI apps allow
visitors to assess the results that are most relevant to them, such as
by filtering the dataset to focus on a specific group of participants,
region, outcome variable, or research method. With the opportunity for
visitors to download the dataset used and to upload alternatives, it
will also facilitate the updating of meta-analyses.

The idea came from researchers who have created similar web apps for
their meta-analyses that have been well received, yet they require
substantial time investment and advanced coding skills to create. With
metaUI, researchers can get a working app very swiftly – while they
still have the flexibility to tailor the display in line with their
interests and requirements. Scientific and licensing limits are
documented below; feedback and contributions are welcome.

## What an app looks like

The screenshots below show an app built with the default models from the
bundled facial-feedback data of Coles et al. (2019;
`inst/extdata/coles2019.csv`, MIT licence), with 286 effects from 138
studies. Visitors narrow the data with the filters on the left and press
**Update results**. The **Summary** leads with the authors’ primary
model and draws each estimator’s 95% interval on a shared axis.

![Summary tab of a metaUI app: the primary multilevel estimate, followed
by robust variance estimation and publication-bias-adjusted estimators
drawn as diamonds on a shared axis](reference/figures/app-summary.png)

The **Forest plot** pages through the studies, combines each study’s
effects into one row that visitors can expand, and offers PDF, PNG and
CSV downloads.

![Forest plot tab: studies with their estimates and 95% intervals, the
summary models at the top, and controls to search, sort and
page](reference/figures/app-forest.png)

**Moderation** tests one moderator at a time in the primary model, with
cluster-robust standard errors; categories with too few studies show
estimates without intervals.

![Moderation tab: an omnibus test for the stimulus type and an estimate
for each category](reference/figures/app-moderation.png)

**Publication bias** collects the funnel plot, Egger’s test, p-curve and
z-curve. Further tabs describe the **Sample** (by effect, study or
source), show **Outlier diagnostics** with leave-one-out influence, and
document the analysis under **About**. In the default design, apps
follow the visitor’s dark-mode setting, and on phones the filters fold
away and wide tables become cards.

![Publication bias tab: a funnel plot of study-level effects with shaded
significance regions](reference/figures/app-publication-bias.png)

## Installation

Once metaUI is released on CRAN, install it with:

``` r

install.packages("metaUI", dependencies = TRUE)
```

Until then, and for the development version, install it from
[GitHub](https://github.com/) with:

``` r

if (!require(remotes)) install.packages("remotes")
remotes::install_github("LukasWallrich/metaUI", dependencies = TRUE)
```

`dependencies = TRUE` also installs the packages that generated apps use
(listed under Suggests);
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
names any that are missing.

## Getting started

With one row per effect size, three calls build an app and open it:

``` r

library(metaUI)
my_data <- prepare_data("effects.csv", study_label = "study", es_field = "g",
                        variance = "v", es_type = "SMD",
                        direction = "unspecified", # or "positive" / "negative"
                        filters = c("Country" = "country", "Publication year" = "year"))
app_folder <- generate_shiny(my_data, dataset_name = "My meta-analysis",
                             save_to_folder = "my-app")
preview_app(app_folder)
```

Numeric filter columns become range sliders, and text, logical and
factor columns become categories.
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
lists in the console what to check before publishing, such as analyses
that cannot run without an expected direction, and
[`preview_app()`](https://lukaswallrich.github.io/metaUI/reference/preview_app.md)
shows the same notes in the app, beside the parts concerned. Published
apps never show them. Run
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
again after a change to rebuild the app in the same folder.

For a guided version, use the metaUI template: in RStudio, go to
`File -> New File -> R Markdown`, select `From Template` and
`Create a metaUI Shiny app`, and switch to the `Visual` editor above the
file. It walks through loading, tidying and mapping your data, building
the app and putting it online.

Outside R Studio, you can run
`file.edit(system.file("rmarkdown/templates/create-a-metaui-shiny-app/skeleton/skeleton.Rmd", package = "metaUI"))`
to open the template file and then take it from there.

The [`Getting started`
vignette](https://lukaswallrich.github.io/metaUI/articles/getting_started.html)
provides a step-by-step example … or you may want to watch this [video
tutorial](https://www.youtube.com/watch?v=iaTMFzWfCe0&ab_channel=ESMARConf)
for a walk-through of the workflow (recorded for an earlier version; the
generated app interface has since been updated).

## Building and launching apps

Apps can be built in R with
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
or headlessly from a versioned JSON configuration with
[`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md);
either way, the generated R/Shiny files stay editable. Schema version 2
adds computation, Bayesian, study-metadata and 2x2-count authoring;
version 1 continues to accept the original configuration fields (plus
`design`, `eff_size_type_label`, `filter_popups`, `primary_model` and
`static_folder`). See [the tiny synthetic
config](https://github.com/LukasWallrich/metaUI/blob/main/inst/examples/tiny.json)
and its [JSON
schema](https://github.com/LukasWallrich/metaUI/blob/main/inst/examples/config.schema.json).
Build and launch are separate:

First copy `tiny.json` and `tiny.csv` from `inst/examples` into a fresh,
empty folder, then run:

``` r

metaUI::build_app("tiny.json")
shiny::runApp("tiny-app")         # separate, blocking launch action
```

[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
also supports this workflow: supply `save_to_folder` and
`launch_app = FALSE`, then launch separately with
`shiny::runApp("<folder>")`, passing the folder you saved to (a bare
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) runs the
current working directory). With `launch_app = TRUE` (the default when
no folder is supplied), interactive printing of the returned app
launches Shiny and blocks the console until you stop the app. Assigning
the app object to a variable postpones launch until you print it.

Building again into the same folder replaces the earlier build, unless a
generated file has been edited since; then the build stops and names it
(`overwrite = TRUE` replaces it). Other nonempty folders are refused.
p/N are optional for the primary models; directional models require
explicit direction. COR takes r-scale and ZCOR Fisher-z variances; with
sample sizes mapped, metaUI checks that the variances fit that scale and
warns otherwise (`variance_scale` confirms it). COR is fitted on Fisher
z by default; `prepare_data(..., fitting_scale = "r")` fits r as
supplied, which keeps correlations of exactly -1 or 1, while the
publication-bias analyses stay on Fisher z. Odds and risk ratios
(`es_type = "OR"` or `"RR"`) take log ratios with log-scale variances,
or 2x2 counts through `counts` (computed with
[`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html));
models are fitted to the log ratios and results are shown as ratios on
log axes. Read the generated validation report before interpreting
results. The introductory Dannheim data use signed Hedges g, not
correlations. No public deployment is automatic.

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

Each model is a
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
call with ordinary R code that fits it and a preset (`extract = "rma"`
or `"robu"`) or explicit expressions that read its estimate and
intervals. Authors combine their own models with the defaults:

``` r

che_cr2 <- metaui_model("CHE Multilevel Model + CR2",
  fit = metafor::robust(
    metafor::rma.mv(yi = metaUI__effect_size,
      V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id,
                         obs = metaUI__effect_id, rho = correlation_dependent, data = df),
      random = ~ 1 | metaUI__study_id / metaUI__effect_id,
      test = "t", dfs = "contain", data = df, method = "REML"),
    cluster = df$metaUI__study_id, clubSandwich = TRUE),
  extract = "rma", interval_type = "95% CI (CR2 cluster-robust)")
generate_shiny(app_data, "My meta-analysis", primary_model = "CHE Multilevel Model + CR2",
  models = dplyr::bind_rows(che_cr2, metaui_default_models()), save_to_folder = "app")
```

The generated app lists the same calls in its editable `models.R`. See
[`vignette("customise_models")`](https://lukaswallrich.github.io/metaUI/articles/customise_models.md).

### Primary model

Authors may name one primary model (`primary_model` in
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
or the JSON config). Apps show it first and label the other rows as
explorations; they never substitute another model when it is
unsupported.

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

Use `options = list(intro = "...")` in
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
(or `"options": {"intro": "..."}` in JSON) to display a short
introduction under the app title. Generated apps also include
leave-one-study-out (and, where sources are mapped,
leave-one-source-out) influence diagnostics under **Outlier
diagnostics** alongside effect distributions, 1.5 IQR outlier lists, and
heterogeneity (*I*² and τ).

### Fit reuse and performance

Generated apps open on results for the default selection that were
fitted when the app was built, so visitors need not wait for the models;
this holds for custom models too. Set
`options = list(opening_results = FALSE)` in
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
if your models draw random numbers or read data that can change, and
every visitor should get a fresh fit. Apps also reuse compatible fitted
objects and retain three recent exact fit selections per visitor
session; `cache_hit` discloses reuse. Custom models default to no
session cache. Pass `options = list(fit_cache_entries = 0)` to
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
(or set `"options": {"fit_cache_entries": 0}` in the build JSON) to
disable it; keep it disabled for random models or code depending on
external state. Uploads are validated, stored in session state, and
clear prior cached results.

After each Update on a non-Summary tab, the visible tab renders first
and the app prepares Summary models in the background. On multi-core
hosts with at least 2 effective vCPUs and ~2 GB of available RAM
(checking Linux container cgroup limits and `/proc/meminfo` as well as
[`parallel::detectCores()`](https://rdrr.io/r/parallel/detectCores.html)),
built-in Summary models run in a clean background `Rscript` subprocess
so interactive switches stay responsive; single-vCPU containers (such as
the Posit Connect Cloud free plan), low-memory (\<2 GB) hosts, custom
models, and webR/Shinylive automatically stay in-process
(`options(metaUI.background_worker = TRUE/FALSE)` overrides the
heuristic). For apps that several people use at once on large dependent
datasets, host on a multi-vCPU plan or multiple R workers (for example,
Posit Connect Cloud Basic+ or self-hosted Posit Connect / Shiny Server),
or publish a static version (experimental; below), where each visitor
computes in their own browser.

### Downloads, uploads and reproduction code

Downloads preserve the full current input dataset and saved filter
selections; the summary sheet describes the selected rows. An empty
selection is restored on re-upload but cannot be analysed: the app says
that no effects match the filters and labels the results still shown as
those for the previous selection.

Visitors can update the data: the workbook’s first sheet,
`instructions`, marks which dataset columns to edit (study, effect ID,
the effect size and variance as supplied, optional p, N and source
fields, and filters) and which are derived. On upload the app recomputes
the derived columns (fitting-scale effect and variance, SE and z-score),
numbers new effects, and adds new categories to their filters.

After an analysis, visitors can download an R script or a Quarto file
that reproduces the applied selection (filters, missing-value choices,
effect-size computation and equivalence bound) and the model rows on the
Summary tab. The code reads the workbook from the same analysis, so it
also works for uploaded data, and it runs without metaUI. It copies the
app’s `models.R`, including author-defined models and their helper
functions, and the fitting functions that the app calls, so it follows
the app’s own code path. If `models.R` has been edited since the app
started, the code contains the loaded models instead and says that any
helper code is missing. It also records the package versions the app
used, with a commented-out [groundhog](https://groundhogr.com/) call
that installs the CRAN versions current on the latest release date among
them, and ends by comparing every row with the values the app reported.
It does not reproduce the plots or diagnostic tabs. Author-defined
models that use random numbers or external state, and other package
versions, can give different results; the comparison shows where they
do. See [the validation
note](https://github.com/LukasWallrich/metaUI/blob/main/validation/code-export.md).

### Shareable selection links

After analysis, the selection link and address bar describe the applied
selection on this exact built dataset. Links validate filters,
missing-value choices, computation and equivalence bound before
restoring and analysing. Invalid links leave a notice and require manual
analysis. Uploaded data require the workbook, which includes all
computation inputs; their session-specific data are not encoded in URLs.

### Practical equivalence and forest exports

Summary includes an interval assessment for a visitor-chosen symmetric
smallest effect size of interest, on the displayed SMD, r or ratio scale
(for ratios, a bound x means 1/x to x). No bound is assumed. The strict
containment criterion uses each model’s 90% interval (two one-sided
tests at .05) without refitting; model assumptions and small-sample
limitations are shown beside the assessment. Downloads record the bound
and classification in an `equivalence` sheet, and uploading the workbook
restores the bound, as selection links do.

Forest plots compare observed-effect intervals and the available summary
intervals (multilevel and RVE, or the random-effects model with one
effect per study). The PNG download is the page on screen. The PDF holds
every selected study over several pages (`max_forest_plot_rows` effects
to a page), and the CSV every selected row, with both fitting and
displayed scales.

### Alternative effect-size computations

Authors can supply up to five alternative computations in
`prepare_data(alternatives = ...)`. Each named entry declares
`es_field`, `variance` or `se`, `es_type`, optionally `variance_scale`,
and a `justification`. `primary_label` names the original computation.
All alternatives use the same effects and fitting scale. Visitors apply
a computation with Update results; the comparison tab fits the
configured effect-level summary models (multilevel and RVE, or the
random-effects model) for the same selection. The descriptive z filter
and source p-values remain anchored to the primary computation.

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
as `generate_shiny(study_info = ...)` or as a `study_info` CSV in a
schema version 2 configuration: one row per study, with a `study` column
matching the study IDs. To fill this from DOIs, call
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

In a schema version 2 configuration for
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

Single-DOI lookups are free on both services and need no key. Two
optional environment variables, best set in `~/.Renviron` so they stay
out of scripts:

    METAUI_MAILTO=you@example.org   # contact address Crossref asks for (its "polite" pool)
    OPENALEX_API_KEY=your-key       # free key: openalex.org, Settings > API key; raises the rate limit

Crossref states that abstracts remain under publisher or author
copyright, unlike the rest of its metadata. By default, the function
therefore keeps an abstract only when the article is published under a
Creative Commons licence (CC BY, with or without SA, ND or NC terms),
CC0 or the Public Domain Mark, as recorded by Crossref or OpenAlex, and
the app shows that licence beside it. All of these allow verbatim copies
of the work in part. NonCommercial licences cover academic,
non-commercial apps; for an app used commercially, set
`abstracts = "exclude_nc"`. `abstracts = "all"` keeps every abstract
found; authors who choose it are responsible for the right to republish
them. Abstracts that authors add to the CSV are likewise their
responsibility. This rule is a conservative default, not legal advice.

The reference is shown in APA style with a button that copies it, and
visitors can download the references of the selected studies as text,
BibTeX or Excel files.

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
metaUI::generate_shiny(dataset, "My meta-analysis", design = design,
                      save_to_folder = "my-app", launch_app = FALSE)
```

For
[`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md),
put the downloaded JSON object in the configuration’s `design` field.
Existing configurations and apps without a design retain their styling
(`design = NULL`). The helper’s default
[`app_design()`](https://lukaswallrich.github.io/metaUI/reference/app_design.md)
is an explicit new design; Reset choices restores the helper’s initial
settings, not legacy CSS. Apps with a design contain an editable
`www/app-design.css` and a `design.json` record. Editing the record does
not restyle an app: rebuild with the settings, or edit the CSS. These
apps do not need the helper or metaUI installed to run. The design
changes interface styling and plot colours, not models or selections.
The default fonts, Source Sans and Source Serif, ship inside each app
under the SIL Open Font License. The other fonts come from each
visitor’s device, with explicit fallbacks; no font files from the
author’s machine are needed for deployment. System sans uses the device
interface font. Named fonts such as Georgia may be substituted on other
devices. These choices do not require font downloads, though the
underlying Bootstrap theme may still request external stylesheets. The
contrast check covers text and accent against page, panel and derived
tinted backgrounds, not an accessibility audit of author-supplied HTML
or arbitrary Bootstrap themes.

## Publishing without a server (experimental)

Generate an editable app and a static website in one step (experimental;
relies on `shinylive`/webR):

``` r

app_data <- metaUI::prepare_data("effects.csv", "study", "d", variance = "vi", direction = "unspecified")
metaUI::generate_shiny(app_data, "My meta-analysis",
  save_to_folder = "my-app", static_folder = "my-site")
```

Omit `save_to_folder` to use temporary source files. With JSON
configurations, add `"static_folder": "my-site"` alongside the editable
app’s `"output"` folder. After editing the generated app files,
re-export with
`metaUI::export_static("my-app", "my-site", overwrite = TRUE)`. Note
that `export_static(..., overwrite = TRUE)` deletes and rewrites the
entire static destination (including hand edits and unrelated files),
while regenerating with `generate_shiny(..., overwrite = TRUE)` replaces
generated app files such as `www/metaui.css` and `www/metaui.js`—keep
hand edits in the editable app folder and re-export from there. Static
export requires the suggested `shinylive` package.

Host the site over HTTPS (for example, on GitHub Pages), or serve it
from localhost to preview it. Opening `index.html` as a file does not
work. The full dataset and code are sent to every visitor, so publish
only material that may be shared. Precomputed results appear at once;
controls work after about a minute on a typical laptop, depending on the
connection and device.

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
