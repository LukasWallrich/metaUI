# Getting started

This vignette shows how to use `metaUI` to generate a Shiny app in a few
simple steps. Firstly, you need to make sure that you have the package
installed, and then load it.

``` r

# To install the package, paste one of these into your Console and remove the #.
# dependencies = TRUE also installs the packages that generated apps use.
# The released version, from CRAN (once metaUI is released there):
# install.packages("metaUI", dependencies = TRUE)
# The development version, from GitHub:
# if (!require(remotes)) install.packages("remotes")
# remotes::install_github("LukasWallrich/metaUI", dependencies = TRUE)

library(metaUI)
library(dplyr)
```

## Prepare the data

In a first step, you will need to load and import data. For metaUI, your
datafile needs to contain:

- a **study label** to identify individual samples (You can include
  multiple effect sizes with the same study label to indicate that they
  are dependent.),
- an **effect size** measure,
- the **variance** or the **standard error** of the effect size (at
  least one; the other is derived)
- optionally, the **sample size** it is based on (shown with each
  effect; p-curve’s effect-size estimate for SMDs needs it, while the
  p-curve itself and the primary fits do not)
- optionally, source **p-values**, retained with their provenance
- data on any **moderators / filters** you want to include

Note that some of the fields can be calculated based on others. If you
have effect sizes and their variance, for instance, you can calculate
the standard error (by taking the square root of the variance), or if
you have effect sizes, sample sizes and *p* values, you can calculate
their standard error using the `se.from.p` function included in this
package.

As a first step towards your metaUI app, **load the data.**

``` r

app_data <- read.csv(system.file("examples", "dannheim", "mental-health.csv", package = "metaUI"))
```

These 12 mental-health effects come from Dannheim et al. (2025),
[doi:10.5271/sjweh.4219](https://doi.org/10.5271/sjweh.4219), licensed
CC-BY-4.0. Each row is the authors’ composite for a distinct study. The
original signed Hedges g is retained; negative means improvement. The
normal 95% CI-width rule provides `se_g`, and variance is its square.
Rounded inputs reproduce the published REML/Hartung–Knapp result
approximately. Read the packaged example’s README and provenance before
interpretation; no sample counts or p-values are inferred. The default
metaUI model rows are explorations with different methods; copy the
example’s `models.R` to include its verified source-reference row.

Map the effect, uncertainty and study/effect identifiers explicitly.
Direction is unspecified because a negative improvement convention does
not itself declare a one-sided selection-model hypothesis. No moderator
coding is invented here. For your own data, map documented moderators
via `filters`: numeric columns become range filters, and text, logical
or factor columns become categories.

``` r

app_data <- prepare_data(app_data,
  study_label = "study", es_label = "study", es_id = "row_uid",
  es_field = "g", se = "se_g", es_type = "SMD",
  direction = "unspecified")
```

## Build and run the app

[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
writes the app to a folder and lists in the console what to check before
publishing.
[`preview_app()`](https://lukaswallrich.github.io/metaUI/reference/preview_app.md)
opens the app in your browser with the same notes beside the parts
concerned, and a switch that shows where each text is set;
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) opens it
as visitors will see it. While the app runs, the R console is busy; stop
the app (the Stop button in RStudio, or Escape) to return to it.

``` r

app_folder <- generate_shiny(app_data,
               dataset_name = "Dannheim et al. (2025) - Mental health",
               eff_size_type_label = "Hedges g (negative = improvement)",
               save_to_folder = "my_app_folder",
               citation = "Dannheim et al. (2025). doi:10.5271/sjweh.4219. CC-BY-4.0. Reanalysis, not author endorsement.")
# add your own contact address via `contact = "..."` if you want visitors to reach you
preview_app(app_folder)
```

Run
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
again whenever you change the data or the options: it rebuilds the app
in the same folder. If you have edited any of the generated files by
hand since the last build, it stops and names them, so that the edits
are not lost; `overwrite = TRUE` replaces them. Without
`save_to_folder`,
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
builds into a temporary folder and opens the app straight away, which is
handy for a first look.

If one model is your primary analysis, name it with `primary_model`,
using the model’s `name` exactly as given in its
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
call or in `models.R` (for example
`primary_model = "Random-Effects Model"` for datasets with one effect
per study like this one, or
`primary_model = "Random-Effects Multilevel Model"` when studies
contribute multiple effects). The app shows that model first and labels
the other rows as explorations. If it cannot be estimated for a
visitor’s selection, the app says why and does not substitute another
model. Without `primary_model`, the app states that it does not choose
between estimators. The declaration is stored in the generated
`labels_and_options.R` and in `validation.json`.

To further customize the app, consider editing:

- `models.R` to adjust the meta-analytic models that are compared on the
  main page. See
  [`vignette("customise_models")`](https://lukaswallrich.github.io/metaUI/articles/customise_models.md)
  for instructions on how to do that.

- `ui.R` to edit the user interface (e.g., labels or the About section)
  or to drop certain parts of the output apart from the main models
  (e.g., to display only a *z*-curve or only a *p*-curve),

- `server.R` to modify other parts of the output (for instance, to use a
  different theme for the graphs),

- `labels_and_options.R` to change the dynamically displayed text (e.g.,
  the welcome message) and some fundamental options (e.g., for
  aggregating dependent effect sizes).

## Other effect-size types

For correlations, the variances must be on the scale of the effects:
`COR` takes raw r with r-scale variances and transforms them once to
Fisher’s z; `ZCOR` takes Fisher z with z-scale variances and uses them
directly. When `sample_size` is mapped,
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
checks the variances against (1 - r²)²/(N - 1) for r and 1/(N - 3) for
z, and warns if they look like the other scale or if too few rows have N
to check. If the variances are right as they are (for example, corrected
for attenuation), confirm the scale with `variance_scale = "r"` (or
`"z"`). Summary estimates back-transform to r, while diagnostics retain
the fitting scale. Correlations of exactly -1 or 1 have no Fisher z, so
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
drops them and says so; `fitting_scale = "r"` keeps them (given a
positive variance) and fits the main and moderator models to r as
supplied. The publication-bias analyses (trim-and-fill, PET-PEESE,
p-uniform\*, selection models, the funnel plot, Egger’s test, p-curve
and z-curve) still use Fisher z, without those correlations, and the app
labels them as such. If a normal Wald approximation is scientifically
appropriate, its two-sided p-value is `2 * pnorm(-abs(effect / se))`;
this is an approximation with declared assumptions, not a recovered
source study p-value.

Binary outcomes can be analysed as odds ratios (`es_type = "OR"`) or
risk ratios (`es_type = "RR"`). Supply log ratios and their log-scale
variances, as
[`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
returns them, or the 2x2 counts:

``` r

# Two authors each report two independent trials, so author and year label each trial.
bcg <- transform(metadat::dat.bcg, study = paste0(author, " (", year, ")"))
bcg <- prepare_data(bcg, "study", es_type = "RR", direction = "negative",
  counts = c(ai = "tpos", bi = "tneg", ci = "cpos", di = "cneg"))
```

Counts are converted with
[`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
and its defaults, which add 0.5 to every cell of a table with a zero
cell. Double-zero tables (no events, or only events, in both groups) are
left out by default, following the Cochrane Handbook, because they carry
almost no information about the ratio; `double_zero = "keep"` keeps them
with the 0.5 correction, as metafor does. N is the total of the counts
unless `sample_size` is given, in which case rows whose N differs from
that total are named in a warning. Models are fitted to the log ratios;
the app shows estimates and intervals as ratios, with 1 as no effect, on
log axes. Moderator slopes, heterogeneity variances and Egger’s test
stay on the log scale. The equivalence bound is a ratio *x*, assessed
against 1/*x* and *x*. P-curve effect estimation remains limited to
standardized mean differences.

## Further authoring options

metaUI supports several optional features that can be passed to
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
or configured headlessly from JSON with
[`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md):

- **Appearance
  ([`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md),
  [`app_design()`](https://lukaswallrich.github.io/metaUI/reference/app_design.md)):**
  Run
  [`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md)
  locally to pick contrast-checked colours, fonts, spacing and corner
  radii, then pass the resulting
  [`app_design()`](https://lukaswallrich.github.io/metaUI/reference/app_design.md)
  list via `generate_shiny(..., design = design)`.
- **Study details
  ([`fetch_study_metadata()`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md)):**
  When `prepare_data(..., url = ...)` maps a DOI column, call
  `fetch_study_metadata(app_data, cache = "study-metadata.csv")` while
  authoring and pass `study_info = info` to
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md).
  Visitors can then expand study rows for APA references, DOI links and
  openly licensed abstracts, and download references as text, BibTeX or
  Excel.
- **Bayesian analysis and alternative computations:** Pass
  `bayesian = list(enabled = TRUE)` to
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  to add a study-level Bayesian normal-normal model (computed via grid
  quadrature, with prior sensitivity), or supply up to five alternative
  effect-size computations via `prepare_data(..., alternatives = ...)`.
- **Reproducible exploration:** Every generated app lets visitors copy a
  shareable selection link, download the data and results as an `.xlsx`
  workbook (which can be edited and uploaded back), download an R script
  or Quarto file that reproduces the applied selection without `metaUI`,
  and inspect leave-one-out influence diagnostics under **Outlier
  diagnostics**.

## Deploy to Posit Connect Cloud or publish as a static website

If you want to host the app on a managed Shiny server, [Posit Connect
Cloud](https://connect.posit.cloud/) (Posit’s successor to shinyapps.io)
offers a free plan to start. Follow Posit’s publishing instructions at
[docs.posit.co/connect-cloud](https://docs.posit.co/connect-cloud/). You
can publish directly from RStudio or Positron, connect a GitHub
repository (after generating a dependency manifest with
`rsconnect::writeManifest(appDir = "my_app_folder")` or
[`renv::snapshot()`](https://rstudio.github.io/renv/reference/snapshot.html)),
or deploy from the R console with `rsconnect`:

``` r

rsconnect::deployApp(appDir = "my_app_folder")
```

Note on compute resources: the Posit Connect Cloud free plan provides 1
CPU and 4 GB RAM, which suits small-to-medium datasets (metaUI
automatically detects container CPU and memory limits and keeps fitting
in-process on 1-vCPU or under-2 GB hosts). For large multi-level
datasets or multiple concurrent visitors, use a plan with at least 2
vCPUs and ~2 GB of available memory (where metaUI automatically offloads
built-in Summary models to a background worker) or self-hosted Posit
Connect / Shiny Server.

Alternatively, you can publish the app as a **static website**
(experimental; no Shiny server needed — runs R in the visitor’s browser
via `shinylive`/WebAssembly). Install the suggested `shinylive` package
first (`install.packages("shinylive")`), then use `static_folder` or
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md):

``` r

# Generate editable app and static site in one step:
generate_shiny(app_data,
               dataset_name = "Dannheim et al. (2025) - Mental health",
               save_to_folder = "my_app_folder",
               static_folder = "my_static_site")

# Or re-export after editing files in my_app_folder
# (overwrite = TRUE deletes and rewrites the entire static destination, including
# hand edits and unrelated files — keep hand edits in my_app_folder):
export_static("my_app_folder", "my_static_site", overwrite = TRUE)
```

Host the static folder over HTTPS (for example, on GitHub Pages) or
preview it from `localhost` (e.g.,
`httpuv::runStaticServer("my_static_site")`). Because the full dataset
and generated app code are sent to every visitor, publish only shareable
material.
