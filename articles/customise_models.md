# Customising the models to compare

``` r

library(metaUI)
```

## Adding, editing and removing models

You might wish to show different models. For now, the easiest way to do
that is to save the app into a folder, as shown in the
vignette(“getting_started”). Then open models.R to edit the models.

## Removing models

To remove models, you can add a comment (`#`) in front of the line where
it is *first* defined in upper part of the file where `models_to_run`
are defined … and ignore the longer part in the `models_code` below. So
to remove the Trim-and-fill model, you simply need to add the `#` shown
below - or alternatively to delete that line.

``` r
   "Robust Variance Estimation",                      FALSE,       "as.numeric(mod$reg_table$b.r)",      ... 
#   "Trim-and-fill",                                   TRUE,        "mod$b",                              ...
   "P-uniform star",                                  TRUE,        "mod$est",                            ...  
```

## Add or edit models

To add or edit models, you need to understand a bit more about the
structure of the file. It contains two parts - firstly, the
`models_to_run` which has the names of the models and the details on how
to extract summary data, and then the `models_code` that contains the
code to estimate them.

For `models_to_run`, you need to provide the following details for each
model:

- `name` of the model to be displayed
- `aggregated` TRUE/FALSE value whether it needs to be estimated with
  the dataset aggregated by sample (i.e. without dependent effect sizes)

And then code within “” that allows you to export the following from the
model object, called `mod`:

- `es`: the effect size
- `LCL` & `UCL`: the lower and upper bounds of the 95% confidence
  intervals for the effect size
- `k`: the model-specific count (state whether effects, studies, or
  imputed effects)
- `LCL90` & `UCL90` (optional): the bounds of the 90% interval, used
  only by the equivalence assessment, where a 90% interval inside the
  bounds corresponds to two one-sided tests at .05. A model without them
  is not assessed there.
- `interval_type` (optional): what the interval is and what it covers,
  such as `"95% confidence interval"` or `"95% CI (cluster-robust)"`.
  The app shows this label as written, in the Summary headline and, when
  models’ intervals differ, beside the model’s row, so state the
  coverage: metaUI cannot tell what a custom model’s `LCL` and `UCL`
  cover. Without it, the app labels a custom model’s interval
  “Author-defined interval (type and coverage unknown)”. The checklist
  after each build names custom models whose label gives no coverage.
- `description` (optional): a sentence that the app’s Methods section
  shows for the model.

For `models_code`, you need to provide code, again in ““, that estimates
the model based on fields available in the dataset produced by
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
(for models where `aggregated = FALSE`) or aggregated by
`metaUI_aggregate()` in the generated `analysis.R`. Aggregation retains
the first row’s metadata but does not infer aggregate p-values or N; do
not interpret retained metadata as a new scientific aggregation rule.

If your model code is complicated, it might be worthwhile to create
helper functions to call from within the `models_code` entry. Add them
above the final `models_to_run` expression in `models.R`, e.g.,
`my_meta_fun <- function(...)`. The app sources model code in its own
environment. Declare and install any extra dependencies yourself; the
default manifest does not infer them. Custom models must return the
declared fitting scale. `NA` intervals are allowed only when explicitly
specified; failed fits are reported.

The default multilevel and RVE specifications call helpers in the
generated `analysis.R`. Study-level aggregation also happens there
through `metaUI_aggregate` (unweighted averages by default, configurable
with `options = list(aggregation_method = ...)` using one of
`"unweighted"`, `"gls"`, or `"first"` in
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
or
[`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md));
`df_agg` is exposed by the server but does not infer N or p-values.
Editing those helpers requires restarting the app. Building again into
the same folder stops when generated files such as `analysis.R` have
been edited, and names them; `generate_shiny(overwrite = TRUE)` replaces
them, so build into a fresh folder and compare changes to preserve hand
edits. It never clears unrelated files from the folder.

## A worked example: a correlated and hierarchical effects model

The meta-analysis of team diversity and performance (Wallrich et al.,
2024) used a correlated and hierarchical effects (CHE) model. The
default multilevel model is also a CHE model, with the app’s
`options$correlation_dependent`; this adds the paper’s exact
specification as a named primary analysis, next to the default models:

``` r

models <- get_model_tibble()
che <- models[models$name == "Random-Effects Multilevel Model", ]
che$name <- "Correlated and Hierarchical Effects Model (as in paper)"
che$code <- 'metafor::rma.mv(
  yi = metaUI__effect_size,
  V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id,
                     obs = metaUI__effect_id, rho = 0.6, data = df),
  random = ~ 1 | metaUI__study_id/metaUI__effect_id,
  test = "t", dfs = "contain", data = df, method = "REML", sparse = TRUE)'
che$interval_type <- "95% confidence interval"
che$description <- "The paper's main analysis: random effects for studies and for effects within studies, with sampling errors of effects from the same study assumed to correlate at 0.6."
models <- dplyr::bind_rows(che, models)

generate_shiny(my_data, dataset_name = "Diversity and team performance",
               models = models, primary_model = che$name, save_to_folder = "app")
```

Copying the multilevel row keeps its extraction code (`mod$b`,
`mod$ci.lb`, …) and its 90% interval, so only the name, the model code,
`interval_type` and `description` change. Moderator tests extend this
model too, because it is an effect-level
[`metafor::rma.mv`](https://wviechtb.github.io/metafor/reference/rma.mv.html)
model.

If you add an author model that is your primary analysis (such as the
Dannheim example’s source-reference row), pass its name as
`generate_shiny(primary_model = ...)`. Renaming that model later
requires the same change in `labels_and_options.R`; the app reports a
primary model it cannot find instead of picking another.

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
times, warnings, and status, and is disclosed as `cache_hit`. A models
table whose rows are all unchanged rows of
[`get_model_tibble()`](https://lukaswallrich.github.io/metaUI/reference/get_model_tibble.md)
or `get_model_tibble(one_effect_per_study = TRUE)`, such as a selection
of them, counts as the package’s models and keeps the package defaults.
