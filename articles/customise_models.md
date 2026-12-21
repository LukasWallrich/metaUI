# Customising the models to compare

Most authors only need the first two sections: the default models, and
how to mark one as your paper’s main analysis. Read on to add your own
model. The [Advanced](#advanced) section is a reference for fitting
code, editing `models.R` and caching.

In the examples, `app_data` is the result of
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/articles/getting_started.html#prepare-the-data).

``` r

library(metaUI)
```

## The default models

| Dataset | Average effect | Publication bias |
|----|----|----|
| Several effects per study | Random-effects multilevel model; robust variance estimation | Trim-and-fill, PET-PEESE |
| One effect per study | One random-effects model ([`metafor::rma.uni`](https://wviechtb.github.io/metafor/reference/rma.uni.html), REML, Hartung-Knapp interval) | Trim-and-fill, PET-PEESE |

With `direction` set to `"positive"` or `"negative"`, the app adds
p-uniform\* and a selection model. With one effect per study, pass
`models = metaui_default_models()` to keep the multilevel model and
robust variance estimation.

The multilevel model follows the correlated and hierarchical effects
(CHE) approach. It assumes that sampling errors within a study correlate
at .6; change this with `options = list(correlation_dependent = ...)`.

### How effects within a study are combined

Trim-and-fill, PET-PEESE, p-uniform\*, the selection model, the Bayesian
model and combined forest-plot rows use one effect per study. Set how
with `options = list(aggregation_method = ...)` in
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md),
not in the app’s files:

- `"unweighted"` (default): the unweighted average, as in Borenstein et
  al. (2009).
- `"gls"`: a generalised least squares average.
- `"first"`: the first effect.

`validation.json` records the choice and any GLS diagnostics.

## Marking a default model as the paper’s primary analysis

When your paper’s main analysis matches one of the built-in models (for
example, the default CHE multilevel model at
`options = list(correlation_dependent = 0.6)` for a multi-effect
dataset, or `"Random-Effects Model"` for datasets with one effect per
study), you do **not** need to add a custom copy of it. Point
`primary_model` at the built-in model and attach a short display label
with `options = list(primary_note = ...)`:

``` r

generate_shiny(
  app_data,
  dataset_name = "Team diversity and performance",
  primary_model = "Random-Effects Multilevel Model",
  options = list(primary_note = "as in paper"),
  save_to_folder = "my-app"
)
```

This shows `"Random-Effects Multilevel Model (as in paper)"` in the
Summary, tables, forest plot and Methods while keeping its canonical
name internally for Methods help, known-interval checks, session caching
and code export — without fitting the model twice or triggering a
duplicate-model warning.

## One model, one `metaui_model()` call

Every model that an app compares is a
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
call. It names the model, gives the R code that fits it, and says how to
read the estimate, the 95% interval, the count and the 90% interval from
the fitted object. The same calls appear in three places:

- in your build script, where you pass models to
  `generate_shiny(models = ...)`;
- in
  [`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md),
  which returns the default models (print the function to read their
  code);
- in the generated app’s `models.R`, which lists the app’s models so
  that you can edit them later.

For example, this model pairs a correlated and hierarchical effects
(CHE) model with CR2 cluster-robust standard errors:

``` r

che_cr2 <- metaui_model(
  "CHE Multilevel Model + CR2",
  fit = metafor::robust(
    metafor::rma.mv(
      yi = metaUI__effect_size,
      V = metafor::vcalc(
        vi = metaUI__variance,
        cluster = metaUI__study_id,
        obs = metaUI__effect_id,
        rho = correlation_dependent,
        data = df
      ),
      random = ~ 1 | metaUI__study_id / metaUI__effect_id,
      test = "t",
      dfs = "contain",
      data = df,
      method = "REML"
    ),
    cluster = df$metaUI__study_id,
    clubSandwich = TRUE
  ),
  extract = "rma",
  interval_type = "95% CI (CR2 cluster-robust)"
)
```

Combine model rows with [`rbind()`](https://rdrr.io/r/base/cbind.html)
or
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html).
For example, compare the new estimate with the default multilevel model
and trim-and-fill.

``` r

defaults <- metaui_default_models()
keep <- defaults$name %in% c("Random-Effects Multilevel Model", "Trim-and-fill")
models <- rbind(che_cr2, defaults[keep, ])
models$name
#> [1] "CHE Multilevel Model + CR2"      "Random-Effects Multilevel Model"
#> [3] "Trim-and-fill"
```

``` r

generate_shiny(
  app_data,
  dataset_name = "My meta-analysis",
  models = models,
  primary_model = "CHE Multilevel Model + CR2",
  save_to_folder = "my-app"
)
```

## A worked example: a custom CHE model as the primary analysis

When your paper’s primary analysis differs from the default multilevel
model (for example, using a different within-study correlation, a
different random-effects structure or cluster-robust variance
estimation), define it with
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
and bind it ahead of the default models:

``` r

che <- metaui_model(
  "Correlated and Hierarchical Effects Model (rho = 0.8)",
  fit = metafor::rma.mv(
    yi = metaUI__effect_size,
    V = metafor::vcalc(
      vi = metaUI__variance,
      cluster = metaUI__study_id,
      obs = metaUI__effect_id,
      rho = 0.8,
      data = df
    ),
    random = ~ 1 | metaUI__study_id / metaUI__effect_id,
    test = "t",
    dfs = "contain",
    data = df,
    method = "REML",
    sparse = TRUE
  ),
  extract = "rma",
  interval_type = "95% confidence interval",
  description = "The paper's main analysis: random effects for studies and for effects within studies, with sampling errors of effects from the same study assumed to correlate at 0.8."
)

generate_shiny(
  app_data,
  dataset_name = "Diversity and team performance",
  models = dplyr::bind_rows(che, metaui_default_models()),
  primary_model = che$name,
  options = list(primary_note = "as in paper"),
  save_to_folder = "my-app"
)
```

The **Moderation** tab extends this model too, because it is an
effect-level
[`metafor::rma.mv()`](https://wviechtb.github.io/metafor/reference/rma.mv.html)
call (optionally wrapped in
[`metafor::robust()`](https://wviechtb.github.io/metafor/reference/robust.html)):
it adds the moderator to that call. A primary model whose fit hides
`rma.mv()` inside a helper function cannot be extended this way, and
moderation then uses the default CHE model.

If you add an author model that is your primary analysis (such as the
Dannheim example’s source-reference row), pass its name as
`generate_shiny(primary_model = ...)`. Renaming that model later
requires the same change in `labels_and_options.R`; the app reports a
primary model it cannot find instead of picking another.

## Labels for readers

- `interval_type` states what the interval is and what it covers, such
  as `"95% CI (cluster-robust)"`. The app shows it as written, in the
  Summary headline and, when models’ intervals differ, beside the
  model’s row. metaUI cannot tell what a custom model’s interval covers,
  so without a label the app calls it an “Author-defined interval (type
  and coverage unknown)”. The checklist after each build names custom
  models whose label gives no coverage.
- `description` is a sentence that the app’s Methods section shows for
  the model.

## Advanced

### Fitting code

`fit` is ordinary R code, written without quotes. metaUI does not run it
when you call
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md);
the app runs it for every selection a visitor makes, with that selection
as `df`. The columns you mapped in
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
carry a `metaUI__` prefix: `metaUI__effect_size`, `metaUI__variance`,
`metaUI__se`, `metaUI__study_id` and `metaUI__effect_id`, plus your
filters as `metaUI__filter_<label>`. With `aggregated = TRUE`, `df` has
one row per study, combined as set by
`options = list(aggregation_method = ...)` (`"unweighted"` by default,
`"gls"` or `"first"`). Aggregation does not infer p-values or sample
sizes. Custom models must return estimates on the fitting scale
(Fisher’s *z* for correlations, log ratios for odds and risk ratios);
the app back-transforms them for display.

Because the code runs later, names in it are looked up in the app:

- `correlation_dependent` is the within-study correlation set by
  `options = list(correlation_dependent = ...)`; it lives in the app’s
  `labels_and_options.R`, so changing it there changes every model that
  uses it.
- Helper functions defined above `models_to_run` in `models.R` are
  available (see below), as are the functions in the app’s `analysis.R`,
  such as `metaUI_multilevel_fit()` and `metaUI_trimfill()`.
- A value from your own R session is not. To insert one, write `!!`, as
  in `rho = !!my_rho`; the value then appears in `models.R` as a number.

Longer code can be a braced block whose last value is the fitted model.
This model computes study composites at a correlation of .5 and fits
REML trim-and-fill to them:

``` r

bhhr_tf <- metaui_model(
  "Trim-and-fill (BHHR unweighted, r = .5)",
  fit = {
    agg <- metafor::aggregate.escalc(
      metafor::escalc(yi = metaUI__effect_size, vi = metaUI__variance, data = df),
      cluster = metaUI__study_id,
      rho = 0.5,
      struct = "CS",
      weighted = FALSE
    )
    metafor::trimfill(metafor::rma(yi = yi, vi = vi, data = agg, method = "REML"))
  },
  extract = "rma",
  k = mod$k - mod$k0,  # count observed studies only
  interval_type = "95% CI (model-based, BHHR study composites)"
)
```

Here `yi` and `vi` are the columns that
[`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
creates, not mapped columns.

### Reading results: presets and explicit fields

The app needs six values from the fitted model `mod`: the estimate
(`es`), the 95% interval (`LCL`, `UCL`), the count (`k`) and the 90%
interval (`LCL90`, `UCL90`). The 90% interval serves only the
equivalence assessment, where a 90% interval inside the reader’s bounds
corresponds to two one-sided tests at .05.

Two presets cover intercept-only models:

- `extract = "rma"` reads a `metafor` model: `mod$b`, `mod$ci.lb`,
  `mod$ci.ub`, `mod$k` and the 90% interval from
  `predict(mod, level = 90)`.
- `extract = "robu"` reads a
  [`robumeta::robu()`](https://rdrr.io/pkg/robumeta/man/robu.html) model
  from `mod$reg_table`, with `k = sum(mod$k)` (the number of effects,
  not studies).

A preset assumes one coefficient. A model with moderators returns
several, and the app then reports the model as failed rather than show
its first coefficient.

Any field you name replaces the preset’s expression, as
`k = mod$k - mod$k0` does above so that trim-and-fill counts observed
studies only. `LCL90 = NA, UCL90 = NA` removes the 90% interval, and the
model is then not assessed for equivalence.

Without a preset, give `es`, `LCL`, `UCL` and `k` yourself, and `LCL90`
and `UCL90` if the model should be assessed for equivalence. metaUI
never fills them in from the model’s class. This is how the default PET
row reads its intercept:

``` r

pet <- metaui_model(
  "Precision Effect Test",
  aggregated = TRUE,
  fit = lm(
    metaUI__effect_size ~ sqrt(metaUI__variance),
    data = df,
    weights = 1 / metaUI__variance
  ),
  es = as.numeric(mod$coefficients[1]),
  LCL = confint(mod)[1, 1],
  UCL = confint(mod)[1, 2],
  k = mod$df + 2,
  LCL90 = confint(mod, level = .9)[1, 1],
  UCL90 = confint(mod, level = .9)[1, 2]
)
```

`LCL = NA, UCL = NA` declares a model without an interval. A model whose
interval code returns `NA` otherwise fails, so that a missing interval
is never shown by accident.

### Editing `models.R` later

The generated `models.R` contains one
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
call per model. Presets are written out there: each call lists `es`,
`LCL`, `UCL`, `k` and, where the model has one, the 90% interval, so you
can read and edit every expression in place. Comments in `fit` code are
kept when R kept your script’s source, which it does when you
[`source()`](https://rdrr.io/r/base/source.html) the build script in an
interactive session (RStudio’s *Source* button) and for braced blocks
run at the console; otherwise the code appears without them.
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
is defined in the app’s `analysis.R`, which is how the app and the R and
Quarto scripts that readers download run without metaUI.

To remove a model, delete its call. To change one, edit its code; the
app picks up the change when it restarts. Helper functions go above
`models_to_run`:

``` r

my_fit <- function(df) {
  metafor::rma(df$metaUI__effect_size, df$metaUI__variance, method = "REML")
}

models_to_run <- rbind(
  metaui_model(
    "My random-effects model",
    fit = my_fit(df),
    es = mod$b,
    LCL = mod$ci.lb,
    UCL = mod$ci.ub,
    k = mod$k,
    LCL90 = predict(mod, level = 90)$ci.lb,
    UCL90 = predict(mod, level = 90)$ci.ub,
    interval_type = "95% confidence interval (Wald)"
  ),
  ...
)
```

To rebuild an app using an edited model file, pass it back to the
builder.

``` r

generate_shiny(
  app_data,
  dataset_name = "My meta-analysis",
  models = "my-app/models.R",
  save_to_folder = "my-app"
)
```

The builder copies the file with its helpers. The only metaUI function
you can call in the file is
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md).
Call it without the `metaUI::` prefix. Use only files you trust because
they run during the build. To add the Bayesian model, pass a model table
instead of a file. If you pass a function, the builder saves only its
return value.

Rebuild after changing dependencies. Unchanged built-in models can run
without dplyr and use only mapped columns for fits. An author’s model
file can use additional columns and packages. Verify the deployment
includes these packages. `dependencies.csv` records the packages metaUI
checks and does not cover arbitrary calls in your own code.

The default multilevel and RVE specifications call helpers in the
generated `analysis.R`, as does study-level aggregation
(`metaUI_aggregate()`). Editing those helpers requires restarting the
app. Building again into the same folder stops when generated files such
as `analysis.R` have been edited, and names them;
`generate_shiny(overwrite = TRUE)` replaces them, so build into a fresh
folder and compare changes to preserve hand edits. It never clears
unrelated files from the folder.

### Saved results and caching

Every app fits the default selection once when it is built, custom
models included, and visitors see these opening results as soon as the
app opens. The app stops using them once its R files other than `ui.R`
(`models.R` among them), its data, or the versions of R and the default
models’ packages change, and fits the default selection when it opens
until you build it again. Other packages that your model code loads are
not checked, so build the app again after updating them. If your models
draw random numbers or read data that can change after the build, either
say in their `description` that visitors see the results from the build,
or set `options = list(opening_results = FALSE)` so that every visitor
gets a fresh fit. With `static_folder`, that also leaves out the static
site’s saved Summary, so visitors wait for the app to load before they
see any results.

Other selections are fitted while the visitor waits. Custom models
default to `options = list(fit_cache_entries = 0)`, so each visitor’s
session keeps none of these fits. Opt deterministic code into a session
cache of 1 to 3 selections; random models or code that reads external
state must leave it disabled. A cache hit preserves the original fit
times, warnings, and status, and is disclosed as `cache_hit`. Models
that are all unchanged rows of
[`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md)
or `metaui_default_models(one_effect_per_study = TRUE)`, such as a
selection of them, count as the package’s models and keep the package
defaults.
