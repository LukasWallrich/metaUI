# Getting started

In this guide you turn 12 effects bundled with metaUI into an app like
this one:

![The finished app: an introduction under the title, the primary
estimate as a headline, and four models compared in a table and on a
shared axis](../reference/figures/guide-summary.png)

To use your own data, change the input file and the column names in step
1.

## 1. Prepare the data

You need one row per effect, with the effect size and its variance or
standard error.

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

Keep only the columns you want to share, because visitors can download
all of them. Then tell metaUI which column is which:

``` r

shared <- raw[c("row_uid", "study", "g", "se_g")]

app_data <- prepare_data(
  shared,
  study_label = "study",
  es_label = "study",
  es_id = "row_uid",
  es_field = "g",
  se = "se_g",
  es_type = "SMD",
  direction = "unspecified"
)
```

For your own data (keep any extra columns you map in `shared`):

- **Several effects per sample?** Give them the same study ID, and in
  step 2 set `primary_model = "Random-Effects Multilevel Model"`. The
  example’s `"Random-Effects Model"` only works with one effect per
  study.
- **Moderators?** Add `filters = c(Country = "country", Year = "year")`.
  Numeric columns become range sliders; text, logical and factor columns
  become categories.
- **Sample sizes, *p* values or DOIs?** Map them with `sample_size`,
  `pvalue` and `url`.
- **A directional hypothesis?** Set `direction` to `"positive"` or
  `"negative"`. With `"unspecified"`, the app omits p-curve, p-uniform\*
  and the selection model, and PET is two-sided.
- **Correlations, odds ratios or risk ratios?** See [Correlations, odds
  ratios and risk
  ratios](https://lukaswallrich.github.io/metaUI/articles/effect_size_types.md).

## 2. Build and preview the app

``` r

app_folder <- generate_shiny(
  app_data,
  dataset_name = "Dannheim et al. (2025) - Mental health",
  eff_size_type_label = "Hedges g (negative = improvement)",
  primary_model = "Random-Effects Model",  # your main analysis, shown first
  options = list(
    intro = paste("How well do stress management interventions aimed at leaders",
                  "improve mental health? Negative values mean improvement.")
  ),
  contact = "you@example.org",
  save_to_folder = "my-app",
  citation = paste("Dannheim et al. (2025). doi:10.5271/sjweh.4219.",
                   "CC-BY-4.0. Reanalysis, not author endorsement.")
)

preview_app(app_folder)
```

To link to your data and materials, add `osf_link`.
[`?generate_shiny`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
describes every argument.

The preview marks what to check before publishing in purple. Visitors
never see these notes. Here, the unspecified direction is deliberate and
`row_uid` is safe to share.

![The author preview: the same app with a purple note above the tabs
that opens a list of two points to check before
publishing](../reference/figures/guide-preview.png)

Press **Stop** in RStudio, or Escape, to return to the console. To see
the app as visitors do, run `shiny::runApp(app_folder)`.

## 3. Choose your main analysis

The app leads with the model named in `primary_model` and labels the
rest as explorations. Use the name exactly as it appears in `models.R`.
Without `primary_model`, no model is marked as your main analysis.

If the model cannot be estimated for a selection, the app says why and
does not substitute another. To add or change models, see [Customising
the models to
compare](https://lukaswallrich.github.io/metaUI/articles/customise_models.md).

## 4. Edit the app

After changing data or settings, run
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
again. For anything else, edit the files in the app folder and restart
the app:

| File                   | Edit here to change                                |
|------------------------|----------------------------------------------------|
| `models.R`             | Summary models and their helper functions          |
| `labels_and_options.R` | Welcome message, headings and plot colours         |
| `ui.R`                 | Layout, filters, tabs and About content            |
| `server.R`             | How selections update results, plots and downloads |
| `global.R`             | Startup checks, data loading and shared caches     |

In `server.R`, `df_filtered()` is the selection last applied with
**Update results**; use it for outputs that should match the displayed
estimates. `df_reactive()` follows the current controls.

> **Warning: `overwrite = TRUE` discards your edits.** Without it, a
> rebuild stops and names the files you edited. Use a new folder to keep
> both versions.

## 5. Share it

> **Warning: visitors can download every column in your data**, even
> columns you did not map. Remove private columns from the source data
> and rebuild before publishing.

You can deploy the app folder to a Shiny server or export it as a static
website. [Publishing your
app](https://lukaswallrich.github.io/metaUI/articles/publishing.md)
covers both, with a short checklist.

## Where next

- [Customising the models to
  compare](https://lukaswallrich.github.io/metaUI/articles/customise_models.md)
- [Optional
  features](https://lukaswallrich.github.io/metaUI/articles/optional_features.md):
  study references, design, a Bayesian model
- [App
  walkthrough](https://lukaswallrich.github.io/metaUI/articles/app_walkthrough.md):
  each tab and what visitors can do there

## About the example data

The effects are from Dannheim et al. (2025),
[doi:10.5271/sjweh.4219](https://doi.org/10.5271/sjweh.4219), licensed
CC-BY-4.0. Each row is the authors’ composite for one study, and
negative values mean improvement. `se_g` is derived from rounded 95%
intervals, so results match the published ones only approximately. The
default models are explorations; the example’s `models.R` has the
source-reference model. Read the README and `provenance.json` in
`system.file("examples", "dannheim", package = "metaUI")` before
interpreting the results.
