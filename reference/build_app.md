# Build an app from a JSON file

Start with the bundled `examples/tiny.json`. Set `data` to your CSV
file, `mapping` to your column names and analysis settings,
`dataset_name` to the app title, and `output` to the app folder.
Relative paths start in the JSON file's folder or, for a named list, the
working directory. See `examples/config.schema.json` for all accepted
fields. Building the app does not launch or publish it.

## Usage

``` r
build_app(config, overwrite = FALSE)
```

## Arguments

- config:

  Path to JSON, or a named list with the same schema.

- overwrite:

  Replace generated files in a nonempty output folder, including edited
  ones, as in
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md).
  Unrelated files are retained. Checked before any lookup.

## Value

Invisibly, the static site directory when static_folder is supplied;
otherwise the generated app directory.

## Details

`study_info` is either the path to a CSV of study details or a lookup
object,
`{"cache": "study-metadata.csv", "abstracts": "open_licence", "openalex": true}`,
which runs
[`fetch_study_metadata()`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md)
on the mapped `url` column and writes its result to the cache CSV. Only
the cache path is required. Cached matches are reused. The generated app
reads study details locally. A static export also needs network access
to fetch the browser runtime and packages.

Set the optional `static_folder` string to generate a static shinylive
site in one step, using the same semantics as
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md).
The `output` folder retains the editable app. With `overwrite = TRUE`,
the existing static site folder is deleted entirely and rewritten,
including unrelated files. Keep hand edits in the editable app folder
and use
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
after editing; regenerating the app replaces edits to its generated
files.

## Examples

``` r
root <- tempfile("metaui-build-")
dir.create(root)
file.copy(
  system.file("examples", c("tiny.csv", "tiny.json"), package = "metaUI"),
  root
)
#> [1] TRUE TRUE
# \donttest{
build_app(file.path(root, "tiny.json"))
#> direction = "unspecified" in prepare_data(), so P-uniform star, Hedges-Vevea Selection Model, and P-curve are omitted and PET-PEESE uses a two-sided intercept test. If your hypothesis predicts a direction, set direction = "positive" or "negative".
#> Built the app in /tmp/RtmptD89sI/metaui-build-1a3440fb6de8/tiny-app (12 effects from 6 studies).
#> 
#> Before publishing, check:
#> - Direction is set to "unspecified", so P-uniform star, Hedges-Vevea Selection Model
#>   and p-curve are omitted, and PET-PEESE tests two-sided. If your hypothesis predicts
#>   the direction of the effects, set direction = "positive" or "negative" in
#>   prepare_data().
#> - No primary model is set, so the Summary leads with no headline estimate. To lead with
#>   your main analysis, add primary_model = "Random-Effects Multilevel Model" (or another
#>   model name from models.R) to generate_shiny().
#> - There is no introduction under the title. Say in one or two sentences what question
#>   the app answers and what positive values mean, with options = list(intro = "...") in
#>   generate_shiny().
#> - About gives no contact. Add contact = "..." to generate_shiny(); osf_link adds a link
#>   to your data and materials.
#> - The app keeps 1 column that you did not map ("effect"), and visitors can download
#>   them with the data. Remove any you do not want to share before prepare_data().
#> 
#> Worth considering:
#> - The effect-size label is the default, "Standardized mean difference". If your effects
#>   are a specific index, such as Hedges' g, set eff_size_type_label in generate_shiny().
#> - No sample sizes are mapped, so the effect lists show no N. Map sample_size in
#>   prepare_data() if you have them.
#> - Studies have no references for visitors to open. Map DOIs with url in prepare_data(),
#>   then add study_info = fetch_study_metadata(data) to generate_shiny().
#> 
#> See these notes in the app with metaUI::preview_app("/tmp/RtmptD89sI/metaui-build-1a3440fb6de8/tiny-app").
# }
unlink(root, recursive = TRUE)
```
