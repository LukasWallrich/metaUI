# Generate Shiny app

This function generates the Shiny app. It is the main function of the
package. The app can either be launched directly, or saved to a folder.
If saved, that folder will contain all the code and data needed to run
the app. The app can then be launched using
[`shiny::shinyAppDir()`](https://rdrr.io/pkg/shiny/man/shinyApp.html) on
that folder, or modified by editing server.R, ui.R, global.R and
models.R in the folder.

## Usage

``` r
generate_shiny(
  dataset,
  dataset_name,
  eff_size_type_label = NA,
  models = metaui_default_models,
  primary_model = NULL,
  filter_popups = list(),
  save_to_folder = NA,
  launch_app = is.na(save_to_folder) && is.null(static_folder),
  ...,
  options = list(),
  overwrite = FALSE,
  bayesian = NULL,
  design = NULL,
  study_info = NULL,
  static_folder = NULL
)
```

## Arguments

- dataset:

  Dataframe as returned from
  [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)

- dataset_name:

  Name of the dataset

- eff_size_type_label:

  The label to be used to describe the effect size. If NA, uses
  `"Standardized mean difference"` for SMDs, `"Correlation r"` for
  correlations, and `"Odds ratio"` or `"Risk ratio"` for ratios.

- models:

  The models to compare in the app:
  [`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
  rows combined with [`rbind()`](https://rdrr.io/r/base/cbind.html) or
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
  (for example with
  [`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md)),
  a function returning them, or the path to an R file that assigns them
  to `models_to_run`, such as the `models.R` of an earlier build. A file
  is copied into the app as it is, so it keeps helper functions defined
  above `models_to_run`; it runs in the app without metaUI, so call
  [`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
  without the `metaUI::` prefix. See
  [`vignette("customise_models")`](https://lukaswallrich.github.io/metaUI/articles/customise_models.md).
  An app whose models are all unchanged rows of
  [`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md)
  (not given as an author's file) runs without dplyr and the other
  tidyverse packages and fits only the mapped (`metaUI__`) columns;
  downloads still hold every column. Apps with the authors' own models,
  or their own `models.R`, attach dplyr, as earlier versions did, and
  fit every column.

- primary_model:

  Optional name of the one model (a `name` in `models`) that the authors
  treat as their primary analysis. Generated apps show it first and
  label the other rows as explorations. If it cannot be estimated for a
  visitor's selection, the app reports why and does not substitute
  another model. The default, `NULL`, declares no primary model, and the
  app then says that it does not choose between estimators. To attach a
  short label to a default model without duplicating it (for example
  `"as in paper"`), pass `options = list(primary_note = "as in paper")`
  alongside `primary_model`.

- filter_popups:

  Named list of expandable filter-help content. Plain text is escaped;
  wrap trusted HTML in
  [`htmltools::HTML()`](https://rstudio.github.io/htmltools/reference/HTML.html),
  for example
  `list(Year = htmltools::HTML("<i>Note:</i> Data collection year."))`.

- save_to_folder:

  Folder for the generated code and data. Defaults to NA, which uses a
  temporary folder. Running `generate_shiny()` again with the same
  folder rebuilds the app there, as long as none of the generated files
  has been edited since; otherwise a nonempty destination is refused
  unless overwrite = TRUE.

- launch_app:

  Should the app be launched? Defaults to TRUE if save_to_folder is NA
  and static_folder is NULL, FALSE otherwise. Interactive auto-printing
  of the returned app launches it and blocks the R console until the app
  stops. Use launch_app = FALSE to build without launching, then run
  shiny::runApp() separately when ready.

- ...:

  Arguments passed on to
  [`create_about`](https://lukaswallrich.github.io/metaUI/reference/create_about.md)

  `date`

  :   Date of the last update. Defaults to the current date.

  `citation`

  :   Citation requested by the author. Defaults to an empty string.
      Inserted into About as HTML, so it can contain markup such as
      `<i>`; write `&amp;` and `&lt;` for a literal `&` or `<`.

  `osf_link`

  :   Link to the OSF (or similar) project where data and materials are
      available. Defaults to an empty string. Inserted into About as a
      link (HTML).

  `contact`

  :   Contact information, typically email. Defaults to an empty string.
      Inserted into About as HTML.

  `list_packages`

  :   Should all packages used by the app be listed on the About page?
      If TRUE, it lists the packages used in the default configuration.
      To display different packages (e.g., because you added/removed
      models), pass a character vector with all packages to display.

- options:

  List of more detailed options to customise your app. They all have
  sensible defaults and are thus rarely needed.

  - `max_forest_plot_rows` Numeric. How many effects fit on one page of
    the forest plot's PDF download, which holds every selected study?
    Defaults to 60; a study with more effects gets a page of its own.
    The plot on screen shows 50 studies to a page, and its PNG download
    the page shown.

  - `shiny_theme` Character. One of the shinythemes that style the app.
    Defaults to "yeti", see
    [`?shinythemes::shinythemes`](https://rdrr.io/pkg/shinythemes/man/shinythemes.html)
    for all options.

  - `intro` Optional HTML shown under the title: one or two sentences
    stating the question and, for visitors new to the scale, what
    positive values mean.

  - `fit_cache_entries` Integer 0 to 3. How many recent selections each
    visitor session keeps fitted, so that returning to one does not fit
    the models again; 0 turns this off. Defaults to 3 for the package's
    models, including any selection of rows from
    [`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md),
    and 0 for custom code, which may draw random numbers or read
    external data.

  - `opening_results` Logical. Fit the default selection when the app is
    built, so that visitors see its results as soon as the app opens;
    with alternative effect-size computations, this includes their
    comparison under the package's multilevel, RVE and random-effects
    models. Defaults to TRUE, for custom models too. Set it to FALSE if
    your models draw random numbers or read data that can change after
    the build, and visitors should see a fresh fit instead; with
    `static_folder` this also leaves out the static site's saved
    Summary, which
    [`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
    otherwise adds unless `precompute = FALSE`.

  - `prediction_level` Numeric. The level, in percent, of the prediction
    intervals that intercept-only metafor models give (where true
    effects in a comparable new study are expected to lie), shown in the
    Summary, the leave-one-out diagnostics and the downloads. Defaults
    to 95, as in metafor; 80 is common in some fields.

  - `primary_note` Character. Optional short label shown next to
    `primary_model` in the Summary, tables, forest plot and Methods (for
    example `"as in paper"`), without renaming or duplicating a default
    model. Requires `primary_model` to be set. The model keeps its
    canonical name for Methods help, known-interval checks and code
    export.

  - `selection_list_threshold` Numeric. From how many filter levels
    should a selection box be shown instead of check boxes? Defaults to
    6.

  - `correlation_dependent` Numeric, at least 0 and below 1. The assumed
    correlation between the sampling errors of effects from the same
    study, used to compute the sampling variance of study-level
    averages, in the multilevel (CHE) model and for the RVE weights.
    Defaults to .6.

  - `aggregation_method` Character. How multiple effects from the same
    study are combined for study-level models (bias analyses, the opt-in
    Bayesian model) and combined forest-plot rows: `"unweighted"`
    (default; unweighted study-level mean with correlated sampling
    variance, Borenstein et al., 2009, matching
    `metafor::aggregate.escalc(..., weighted = FALSE)`), `"gls"`
    (inverse-covariance GLS average, matching
    `metafor::aggregate.escalc(..., weighted = TRUE)`; assumes zero
    within-study heterogeneity and warns when negative weights arise),
    or `"first"` (first selected effect per study).

- overwrite:

  Explicit opt-in to replace generated files in a nonempty destination,
  including files edited since the last build. Unrelated files are
  retained.

- bayesian:

  NULL (default), or list(enabled = TRUE, tau_scale = .5). Adds a
  deterministic study-level normal-normal model with a flat prior on the
  mean and a half-normal heterogeneity prior, computed by grid
  quadrature over the heterogeneity (no extra package needed).
  Correlation default tau_scale is .25, on Fisher z or r. An optional
  `max_studies` (integer, at least 2) caps the number of studies; by
  default there is no cap. Sensitivity analyses use half and double the
  scale. Cannot be combined with a `models` file path; supply
  [`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
  rows or
  [metaui_default_models](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md)
  instead.

- design:

  Optional appearance settings: either a single main colour string — one
  of the curated presets (`"forest"`, `"teal"`, `"blue"`, `"navy"`,
  `"plum"`, `"burgundy"`, `"terracotta"`, `"slate"`), a hex colour
  (`"#69429A"` or `"#257"`), or an R colour name (`"steelblue4"`) — or a
  full settings list from
  [`app_design()`](https://lukaswallrich.github.io/metaUI/reference/app_design.md).
  Keeping the default light canvas automatically adapts the chosen
  colour for system dark mode. Use
  [`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md)
  to preview and export designs interactively.

- study_info:

  Optional study information shown to visitors: a data frame (or CSV
  path) with one row per study and a `study` column matching the study
  IDs, as returned by
  [`fetch_study_metadata()`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md)
  or written by the authors. Recognised columns: `doi`, `url`, `title`,
  `authors` (separated by "; "), `year`, `journal`, `volume`, `issue`,
  `pages`, `reference` (the full reference as text), `bibtex` (a BibTeX
  entry), `abstract` (paragraphs separated by blank lines),
  `abstract_licence` (licence URL), `abstract_note`, `metadata_source`,
  `retrieved`, plus `status` and `abstract_policy` from the lookup.
  Studies in the effect-size list then open a details row, and visitors
  can download the references for their selection. It is stored in the
  app; the app never fetches metadata. Include only abstracts you may
  republish.

- static_folder:

  Optional destination folder for a static shinylive site. Requires the
  suggested shinylive package. The app is generated in save_to_folder
  first (a temporary folder when NA), then exported with precomputed
  results. Must be outside save_to_folder. Static generation never
  launches the app.

## Value

With static_folder supplied, invisibly returns the static site path.
Otherwise, with launch_app = FALSE, invisibly returns the generated app
folder path. With launch_app = TRUE, returns a Shiny app object;
printing it launches the app and blocks the console until it stops.

## Details

Use `generate_shiny(static_folder = ...)` to generate and publish static
files in one step. After editing the generated app files, use
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
to re-export them; regenerating the app would overwrite those edits.
With `overwrite = TRUE`, the existing static site folder is deleted
entirely and rewritten, including unrelated files. Keep hand edits in
the editable app folder and re-export it with
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md).

## Examples

``` r
raw <- data.frame(study = letters[1:6], d = c(.1, .3, -.1, .4, .2, .5),
                  vi = c(.02, .03, .02, .04, .01, .05))
app_data <- prepare_data(raw, "study", "d", variance = "vi", direction = "positive")
folder <- tempfile("metaui-example-")
generate_shiny(app_data, dataset_name = "Example",
               primary_model = "Random-Effects Model",
               options = list(primary_note = "as in paper"),
               save_to_folder = folder, launch_app = FALSE)
#> Every study has one effect, so the default models use one random-effects model (metafor::rma.uni, REML, Hartung-Knapp interval) instead of the multilevel model and robust variance estimation. To keep those, pass models = metaui_default_models().
#> Built the app in /tmp/RtmpXJgSGz/metaui-example-1cbd782f153c (6 effects from 6 studies).
#> 
#> Before publishing, check:
#> - Hedges-Vevea Selection Model gives a warning on the full data: Few studies fall in
#>   one of the p-value ranges the model compares, so its estimate may be unstable.
#> - There is no introduction under the title. Say in one or two sentences what question
#>   the app answers and what positive values mean, with options = list(intro = "...") in
#>   generate_shiny().
#> - About gives no citation or contact. Add citation = "..." and contact = "..." to
#>   generate_shiny(); osf_link adds a link to your data and materials.
#> 
#> Worth considering:
#> - The effect-size label is the default, "Standardized mean difference". If your effects
#>   are a specific index, such as Hedges' g, set eff_size_type_label in generate_shiny().
#> - No sample sizes are mapped, so the effect lists show no N. Map sample_size in
#>   prepare_data() if you have them.
#> - Studies have no references for visitors to open. Map DOIs with url in prepare_data(),
#>   then add study_info = fetch_study_metadata(data) to generate_shiny().
#> 
#> See these notes in the app with metaUI::preview_app("/tmp/RtmpXJgSGz/metaui-example-1cbd782f153c").
unlink(folder, recursive = TRUE)
```
