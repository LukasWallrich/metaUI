# Maintaining the generated app

For an individual app, see [Editing the app](../README.md#editing-the-app).
To change what future builds produce, start in the package source.

| Change | Source |
| --- | --- |
| File copying, build checks, dependencies and startup code | [R/create_app.R](../R/create_app.R) |
| Text, settings, palettes, tabs and filter controls | [R/template_app.R](../R/template_app.R) |
| Per-session state, fits, outputs, downloads and uploads | [inst/template_code/server.R](../inst/template_code/server.R) |
| Browser events and layout | [metaui.js](../inst/template_code/metaui.js) and [metaui.css](../inst/template_code/metaui.css) |
| Model fitting, caches and plot calculations | [R/analysis.R](../R/analysis.R) |
| Sliders, sample summaries, study details and outlier controls | [R/helpers.R](../R/helpers.R) |

The server is a single Shiny function. In it, `df_reactive()` follows the
controls and `df_filtered()` holds the selection used for the displayed results.
Use the applied selection for exports. Reset, workbook uploads and selection
links all use `restore_filters()` to wait for the browser before fitting.

Shared modules have identical copies in `R/` and `inst/template_code/` so apps
can run without metaUI. Edit the package copy, then copy it to the template.
[The sync test](../tests/testthat/test-template-sync.R) lists the shared files
and checks both the source copies and the installed definitions. The server
lives only in the template directory.

## Checking a change

From the repository root, install the current source before testing. App builds
read template files from the installed package. Use an R library with the
package's suggested dependencies installed.

```sh
R CMD INSTALL .
NOT_CRAN=true Rscript --vanilla -e 'testthat::test_dir("tests/testthat", package = "metaUI", load_package = "installed", stop_on_failure = TRUE)'
```

For a focused run, add `filter = "app|template-sync"` to `test_dir()`.
Set `METAUI_TEST_SHINYLIVE=1` to include the static export, which can download
the webR package repository. For browser changes, follow the
[browser job](../.github/workflows/R-CMD-check.yaml) to build fresh fixtures
and run the Chromium checks. They exercise downloads, workbook restoration,
light and dark designs, and mobile outlier controls.

For the optional static browser check, use the same Playwright installation
as the browser job. From the repository root, build and serve a fresh fixture.

```sh
fixture=$(mktemp -d)
Rscript --vanilla tools/browser-fixture.R "$fixture/smoke"
Rscript --vanilla -e 'metaUI::export_static(commandArgs(TRUE)[1], commandArgs(TRUE)[2])' "$fixture/smoke/app" "$fixture/site"
python3 -m http.server 8768 --bind 127.0.0.1 --directory "$fixture/site"
```

In a second terminal, run `node tools/browser-static.cjs http://127.0.0.1:8768/`
from the repository root. The check blocks outside connections and exercises
the live app, including filters, Reset and downloads. Stop the server with Ctrl+C.
