# Optional features

Each feature here is off until you ask for it. Pick the ones you need.
The examples assume you have run
[`library(metaUI)`](https://lukaswallrich.github.io/metaUI/).

| To | Use |
|----|----|
| Show references and abstracts | [`fetch_study_metadata()`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md) |
| Change colours and fonts | [`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md) |
| Add a Bayesian model | `bayesian = list(enabled = TRUE)` |
| Compare ways of computing effect sizes | `prepare_data(alternatives = ...)` |
| Build from a configuration file | [`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md) |

## Study references and abstracts

If your data has a DOI column, look up the details while building:

``` r

app_data <- prepare_data(
  "effects.csv",
  study_label = "study",
  es_field = "d",
  variance = "vi",
  url = "doi",
  direction = "unspecified"
)

study_info <- fetch_study_metadata(app_data, cache = "study-metadata.csv")

generate_shiny(
  app_data,
  dataset_name = "My meta-analysis",
  study_info = study_info,
  save_to_folder = "my-app"
)
```

Visitors can then open a study to see its reference and, where
permitted, its abstract. They can download references as text, BibTeX or
Excel.

> **Before publishing:** review the cached CSV and the permissions for
> any abstracts.

- **Sources:** Crossref is queried once per DOI, then OpenAlex for
  missing licences and abstracts. The generated app contacts neither.
- **Unmatched DOIs:** missing, malformed or unknown DOIs are listed and
  left without details. Nothing is matched by title.
- **Abstracts:** only those with a recognised open licence are included,
  with the licence shown. Use `abstracts = "none"` for references only,
  or `"exclude_nc"` to exclude non-commercial licences.
- **Credentials:** set `METAUI_MAILTO` and, if you have one,
  `OPENALEX_API_KEY` in your R environment.

To supply details yourself, pass `study_info` a data frame with one row
per study and a `study` column matching the study IDs. See
[`?fetch_study_metadata`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md)
for all options.

## Colours, fonts and spacing

Run
[`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md)
to choose a design with a live preview. Low-contrast choices cannot be
exported. Copy the R settings it gives you into your build:

``` r

design <- app_design(
  accent = "#69429A",
  font = "georgia",
  spacing = "compact",
  radius = 4
)

generate_shiny(
  app_data,
  dataset_name = "My meta-analysis",
  design = design,
  save_to_folder = "my-app"
)
```

To restyle an app later, rebuild it or edit `www/app-design.css`
(`www/metaui.css` if you built it without `design`). Source Sans and
Source Serif are bundled; other fonts depend on visitors’ devices.

## Bayesian model

`generate_shiny(..., bayesian = list(enabled = TRUE))` adds a
study-level normal-normal model and a **Bayesian sensitivity** tab. It
needs no extra packages (no Stan or JAGS) and takes well under a second,
even in the browser.

|  | Setting |
|----|----|
| Prior on the mean | Flat |
| Prior on heterogeneity | Half-normal, scale 0.5 (SMD, log OR, log RR) or 0.25 (Fisher’s *z*, *r*); change with `tau_scale` |
| Reported | Posterior median and central 95% credible interval |
| Sensitivity tab | Half and double the prior scale |
| Study limit | None; set one with `max_studies` |

It does not adjust for publication bias. It uses one combined effect per
study (see [how effects are
combined](https://lukaswallrich.github.io/metaUI/articles/customise_models.html#how-effects-within-a-study-are-combined)).
See [Röver et al.](https://doi.org/10.1002/jrsm.1475) for the prior
rationale and the [validation
report](https://github.com/LukasWallrich/metaUI/blob/main/validation/bayesian-grid.md)
for how the posterior is computed and checked.

## Alternative effect-size computations

Supply up to five alternatives in `prepare_data(alternatives = ...)`.
Each named entry gives `es_field`, `variance` or `se`, `es_type`, a
`justification` and, optionally, `variance_scale`. Use `primary_label`
and `primary_justification` to describe the original.

All alternatives must use the same effects and fitting scale. Visitors
switch with **Update results**, and a comparison tab fits the
effect-level summary models to each. The *z* filter and source *p*
values stay tied to the primary computation.

## Build from a JSON file

Paths in the configuration are relative to the JSON file. To try the
bundled example:

``` r

ex <- system.file("examples", package = "metaUI")
file.copy(file.path(ex, c("tiny.json", "tiny.csv")), ".")
build_app("tiny.json")
```

The [JSON
schema](https://github.com/LukasWallrich/metaUI/blob/main/inst/examples/config.schema.json)
lists every setting.

- **Design:** put the JSON exported by
  [`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md)
  in the `design` field.
- **Study details:** give `study_info` a CSV path, or look up the mapped
  `url` column:

``` json
"study_info": {"cache": "study-metadata.csv", "abstracts": "open_licence", "openalex": true}
```

Only `cache` is required. Rebuilding with
`build_app("config.json", overwrite = TRUE)` reuses the details you
reviewed. It queries a DOI again only if the last lookup failed or you
changed `abstracts` or `openalex`.
