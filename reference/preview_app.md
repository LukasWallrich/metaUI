# Preview an app with notes for its authors

Runs a generated app as
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) does,
with notes for its authors: a panel above the results lists what to
check before publishing (the same list that
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
prints), notes beside the parts concerned say how to change them, and a
switch shows where each author-set text is edited. The notes exist only
while `preview_app()` runs: they are not written into the app folder, so
published apps never show them.

## Usage

``` r
preview_app(app_dir, ...)
```

## Arguments

- app_dir:

  The app folder written by
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  or
  [`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md).

- ...:

  Passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html), such
  as `port` or `launch.browser`.

## Value

Invisibly, what
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) returns
once the app stops.

## Examples

``` r
raw <- data.frame(study = letters[1:6], d = c(.1, .3, -.1, .4, .2, .5),
                  vi = c(.02, .03, .02, .04, .01, .05))
app_data <- prepare_data(raw, "study", "d", variance = "vi")
folder <- tempfile("metaui-example-")
generate_shiny(app_data, dataset_name = "Example", save_to_folder = folder,
               launch_app = FALSE)
#> Every study has one effect, so the default models use one random-effects model (metafor::rma.uni, REML, Hartung-Knapp interval) instead of the multilevel model and robust variance estimation. To keep those, pass models = metaui_default_models().
#> Built the app in /tmp/RtmpLovgxF/metaui-example-1c1a42447c79 (6 effects from 6 studies).
#> 
#> Before publishing, check:
#> - No expected direction is set, so P-uniform star, Hedges-Vevea Selection Model and
#>   p-curve are not estimated, and PET-PEESE tests two-sided. If your hypothesis predicts
#>   the direction of the effects, set direction = "positive" or "negative" in
#>   prepare_data().
#> - No primary model is set, so the Summary leads with no headline estimate. To lead with
#>   your main analysis, add primary_model = "Random-Effects Model" (or another model name
#>   from models.R) to generate_shiny().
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
#> See these notes in the app with metaUI::preview_app("/tmp/RtmpLovgxF/metaui-example-1c1a42447c79").
if (interactive()) preview_app(folder)
unlink(folder, recursive = TRUE)
```
