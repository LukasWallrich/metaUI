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
if (FALSE) { # \dontrun{
app_folder <- generate_shiny(my_data, dataset_name = "My meta-analysis", save_to_folder = "my-app")
preview_app(app_folder)
} # }
```
