# Getting started

Build a Shiny app from the 12 mental-health effects bundled with metaUI.
The example runs locally. To follow it with your own data, replace the
input file and the column names in
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md).

## Prepare the data

Use one row per effect. Give effects from the same sample the same study
ID. Supply the effect size and either its sampling variance or standard
error. The app can also use sample sizes, reported *p* values, and
moderators. The p-curve estimate of a standardised mean difference needs
sample sizes.

``` r

library(metaUI)
csv <- system.file("examples", "dannheim", "mental-health.csv", package = "metaUI")
raw <- read.csv(csv)
head(raw[c("study", "g", "se_g")], 3)
#>                     study     g      se_g
#> 1               Igu, 2023 -1.45 0.2551067
#> 2            Shonin, 2014 -1.09 0.1760236
#> 3 Zolnierczyk-Zreda, 2016 -0.91 0.1734726
```

These 12 mental-health effects come from Dannheim et al. (2025),
[doi:10.5271/sjweh.4219](https://doi.org/10.5271/sjweh.4219), licensed
CC-BY-4.0. Each row is the authors’ composite for a distinct study. The
original signed Hedges g is retained; negative means improvement. The
normal 95% CI-width rule provides `se_g`, and variance is its square.
Rounded inputs reproduce the published REML/Hartung–Knapp result
approximately. Read the packaged example’s README and provenance before
interpretation; no sample counts or p-values are inferred. The default
metaUI model rows are explorations with different methods; pass the
example’s `models.R` to `generate_shiny(models = ...)` to include its
source-reference row.

Map the effect, uncertainty and study/effect identifiers explicitly.
Direction is unspecified because a negative improvement convention does
not itself declare a one-sided selection-model hypothesis. For your own
data, map documented moderators via `filters`: numeric columns become
range filters, and text, logical or factor columns become categories.

``` r

app_data <- prepare_data(raw,
  study_label = "study", es_label = "study", es_id = "row_uid",
  es_field = "g", se = "se_g", es_type = "SMD",
  direction = "unspecified")
```

## Build and run the app

Save the app in a new folder. The build prints a checklist. In the
preview, the same notes appear beside the parts of the app they refer
to.

``` r

app_folder <- generate_shiny(
  app_data,
  dataset_name = "Dannheim et al. (2025) - Mental health",
  eff_size_type_label = "Hedges g (negative = improvement)",
  save_to_folder = "my_app_folder",
  citation = paste("Dannheim et al. (2025). doi:10.5271/sjweh.4219.",
                   "CC-BY-4.0. Reanalysis, not author endorsement.")
)
preview_app(app_folder)
```

Press **Stop** in RStudio or Escape to return to the console.
`shiny::runApp(app_folder)` shows the visitor view. To try an app
without saving a folder, omit `save_to_folder` and print the returned
app.

After changing data or options, run the build again. If you edited
generated files, metaUI names them and stops. Choose another folder to
keep both versions, or use `overwrite = TRUE` to replace those edits.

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

### Edit the generated files

| File | Edit here to change |
|----|----|
| `models.R` | Summary models and their helper functions (see [`vignette("customise_models")`](https://lukaswallrich.github.io/metaUI/articles/customise_models.md)) |
| `labels_and_options.R` | Welcome message, headings, and plot colours |
| `ui.R` | Layout, tabs, and About content |
| `server.R` | Responses to inputs, calculations, and downloads |

Set `aggregation_method` in the `options` argument to
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
and rebuild to change how the app combines effects within a study. This
keeps the analysis and `validation.json` in sync.

Restart the app after editing. In `server.R`, `df_reactive()` follows
the current controls and `df_filtered()` holds the selection last
applied with **Update results**. Use the latter for outputs that should
agree with the displayed estimates.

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
  When `prepare_data(..., url = ...)` maps a DOI column, run
  `info <- fetch_study_metadata(app_data, cache = "study-metadata.csv")`
  while authoring and pass `study_info = info` to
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
- **Reproducing results.** Under **Data & code**, download **Workbook +
  code (.zip)** and extract all three files together. Run the R script
  from that folder or render the Quarto file to reproduce the selected
  Summary results. If the optional `zip` package is unavailable,
  download the full workbook and code separately before changing the
  selection.

## Share the app

Review `validation.json` and download the full workbook before
publishing. Remove any private columns from the source data and rebuild.
Visitors can download unmapped columns even if they do not appear in the
app.

For a Shiny server, deploy the entire app folder. Check
`dependencies.csv` and any packages you use in custom models. For [Posit
Connect Cloud](https://docs.posit.co/connect-cloud/), follow the host’s
publishing instructions. The app runs without metaUI.

### Static website (experimental)

With the suggested `shinylive` package installed, you can export the
saved app to a separate folder. R runs in the visitor’s browser. The
initial Summary is visible while R loads if you keep the default
`precompute = TRUE`.

``` r

export_static(app_folder, "my_static_site")
```

Host the exported folder over HTTPS or preview it on localhost. Every
visitor receives the app code and data. Keep edits in the original app
folder. Re-exporting with `overwrite = TRUE` replaces **everything** in
the static destination, including unrelated files.
