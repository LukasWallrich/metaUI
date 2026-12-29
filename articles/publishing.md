# Publishing your app

## Check before you share

> **Warning: visitors can download every column in your data**,
> including columns you did not map and that never appear in the app.
> Remove private columns before
> [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md),
> then rebuild.

1.  Download the full workbook from the app and check every column.
2.  Review `validation.json`, which records column mappings and
    exclusions.
3.  Compare the default results with your own analysis.
4.  Test a filtered selection.

## On a Shiny server

Deploy the entire app folder using your host’s instructions, for example
those for [Posit Connect Cloud](https://docs.posit.co/connect-cloud/).
The host needs the packages in `dependencies.csv` and any that your own
model code uses. It does not need metaUI.

## As a static website (experimental)

With the `shinylive` package installed, export the app so that R runs in
the visitor’s browser:

``` r

export_static(app_folder, "my-site")
```

Serve the folder over HTTPS, or preview it on localhost. Every visitor
receives the app code and data. The saved Summary shows while R loads;
controls work once it has loaded. The default app needs only files from
the site, but custom models and external links may need other network
access. Models fit more slowly than on a server.

Install [Node.js](https://nodejs.org) 18 or later on the computer that
exports the app.
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
then prepares the page and, unless you built the app with
`opening_results = FALSE`, the default analysis. Without Node.js, each
visitor’s browser does this work, and the app takes longer to open.

Prepared this way, the default app downloads about 40 MB at the first
visit and typically opens in 10 to 30 seconds, depending on the
visitor’s computer and connection. More packages add to both.

To build both folders at once, pass `static_folder = "my-site"` to
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md).

To customise the site, edit `www/app-design.css` (if you built the app
with `design`), `www/metaui.css` or `www/metaui.js` in the **app**
folder and export again.

> **Warning: overwriting deletes files.**
> `export_static(overwrite = TRUE)` replaces the entire static
> destination, including unrelated files.
> `generate_shiny(overwrite = TRUE)` replaces your edits to generated
> app files, including `www/app-design.css`, `www/metaui.css` and
> `www/metaui.js`.

## Speed and saved results

The defaults suit most apps. Change them if your models use random draws
or external data:

| Option | Effect |
|----|----|
| `opening_results = FALSE` | Each visitor gets a fresh fit instead of results saved at build time. With `static_folder`, this also skips the Summary preview. |
| `fit_cache_entries = 0` | Turns off fit caches within a session. This is already the default for custom models. |

Set both in `options = list(...)`. For a separate
[`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
call, use `precompute = FALSE` to skip the preview.

With built-in models, a session caches up to three recent Summary
selections and 16 MiB of moderator results. Sessions in the same R
process can reuse built-in fits of the published data. Tabs render on
demand, so the visible tab updates first. Hosts with at least two
effective CPUs and about 2 GB of memory can fit built-in models in a
separate R process; smaller hosts and browser-based apps use the current
one.
