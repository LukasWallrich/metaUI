# metaUI <img src="man/figures/logo.png" align="right" style="height:200px; padding: 10px;" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/LukasWallrich/metaUI/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/LukasWallrich/metaUI/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:Maturing](https://img.shields.io/badge/Lifecycle-Maturing-007EC6)](https://github.com/LukasWallrich/metaUI)
<!-- badges: end -->

metaUI turns a meta-analytic dataset into an editable Shiny app. Readers can
filter studies, compare models, inspect influential results, and download the
data and R code behind a selection. Authors choose the analyses and can identify
the model used in their paper.

[Try the live demo](https://lukaswallrich.github.io/metaUI/articles/live_demo.html) ·
[Build your first app](#getting-started) ·
[Choose models](https://lukaswallrich.github.io/metaUI/articles/customise_models.html) ·
[Edit the app](https://lukaswallrich.github.io/metaUI/articles/getting_started.html#edit-the-app) ·
[Publish it](https://lukaswallrich.github.io/metaUI/articles/publishing.html)

## What an app looks like

A metaUI app is an interactive website that people open in their browser, with no need to
install R. They choose which studies to include and see how the results change.

The app has tabs for the summary estimates, sample, moderators, forest plot, publication bias,
outliers, and details of the analysis. Visitors can also download the data and code, or share
a link to their selection.

**[Try the live demo](https://lukaswallrich.github.io/metaUI/articles/live_demo.html)** in your browser, or
**[see every tab in the app walkthrough](https://lukaswallrich.github.io/metaUI/articles/app_walkthrough.html)**.

<p><img src="man/figures/app-summary.png" alt="Summary tab of a metaUI app: the primary multilevel estimate, followed by robust variance estimation and publication-bias-adjusted estimators drawn as diamonds on a shared axis" width="100%"></p>

<sub>Data: Coles et al. (2019), 286 effects from 138 studies; `inst/extdata/coles2019.csv`, MIT licence.</sub>

<!-- Regenerate the screenshots with tools/readme-fixture.R and tools/readme-screenshots.cjs. -->

## Installation

Use R 4.1 or later. To install the development version and the packages used
by generated apps, run

```r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("LukasWallrich/metaUI", dependencies = TRUE)
```

## Getting started

Build an app from a small bundled dataset:

```r
library(metaUI)
csv <- system.file("examples", "tiny.csv", package = "metaUI")
app_data <- prepare_data(csv, study_label = "study", es_id = "effect",
                         es_field = "yi", variance = "vi", es_type = "SMD",
                         direction = "unspecified")
app_folder <- generate_shiny(app_data, "Synthetic example", save_to_folder = "my-app")
preview_app(app_folder)
```

The preview marks what to check before publishing. Stop it with Escape or RStudio's
**Stop** button. Nothing is published.

For your own data, use one row per effect, with the effect size and its variance or
standard error. The **[Getting started guide](https://lukaswallrich.github.io/metaUI/articles/getting_started.html)** takes you through
it step by step. In RStudio, you can also choose **File → New File → R Markdown → From
Template → Create a metaUI Shiny app** for a script to adapt.

> **Before you publish:** visitors can download every column in your data, even columns the
> app does not show. Remove private columns first.

## Guides

| Guide | Read it to |
| --- | --- |
| [App walkthrough](https://lukaswallrich.github.io/metaUI/articles/app_walkthrough.html) | See each tab and what visitors can do there |
| [Getting started](https://lukaswallrich.github.io/metaUI/articles/getting_started.html) | Build, preview and edit your first app |
| [Customising models](https://lukaswallrich.github.io/metaUI/articles/customise_models.html) | See the default models and add your own |
| [Effect-size types](https://lukaswallrich.github.io/metaUI/articles/effect_size_types.html) | Use correlations, odds ratios or risk ratios |
| [Optional features](https://lukaswallrich.github.io/metaUI/articles/optional_features.html) | Add study references, a design or a Bayesian model |
| [Publishing](https://lukaswallrich.github.io/metaUI/articles/publishing.html) | Put the app on a server or a static website |
| [Background](https://lukaswallrich.github.io/metaUI/articles/background.html) | See sources, related projects and what is left out |

Two complete examples are bundled:
[mental health](https://github.com/LukasWallrich/metaUI/tree/main/inst/examples/dannheim) and
[correlations](https://github.com/LukasWallrich/metaUI/tree/main/inst/examples/correlations).

## Credits

metaUI builds on two interactive meta-analysis apps by Röseler and colleagues:
[Dynamic Meta-Analysis](https://metaanalyses.shinyapps.io/bodypositions/) and
[OpAQ](https://metaanalyses.shinyapps.io/OpAQ/). See the
[full references](https://lukaswallrich.github.io/metaUI/articles/background.html#sources) and the
[licence audit](https://github.com/LukasWallrich/metaUI/blob/main/validation/licensing-audit.md).

Questions and suggestions are welcome as
[issues](https://github.com/LukasWallrich/metaUI/issues).
