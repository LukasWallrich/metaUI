# Define a model for the app

Describes one model that a generated app fits to each selection: how to
fit it and how to read its estimate, 95% interval, count and 90%
interval. Combine models with
[`rbind()`](https://rdrr.io/r/base/cbind.html) or
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html),
for example with
[`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md),
and pass them to
[`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md).
The generated app's `models.R` lists its models as `metaui_model()`
calls with every extraction field written out, which authors can edit;
the function is copied into the app, so the app and its exported R and
Quarto scripts run without metaUI.

## Usage

``` r
metaui_model(
  name,
  fit,
  extract = NULL,
  es,
  LCL,
  UCL,
  k,
  LCL90,
  UCL90,
  aggregated = FALSE,
  interval_type = NA,
  description = NA
)
```

## Arguments

- name:

  The model's name, shown in the app. Names must be unique.

- fit:

  R code (not a string) that fits the model to `df`, the visitor's
  current selection. Mapped columns carry the `metaUI__` prefix:
  `metaUI__effect_size`, `metaUI__variance`, `metaUI__se`,
  `metaUI__study_id` and `metaUI__effect_id`. The code may be a braced
  block whose last value is the fitted model. It is not evaluated here:
  names such as `correlation_dependent` (set in the app's
  `labels_and_options.R`) and helper functions defined in the app's
  `models.R` are found when the app fits the model. To insert a value
  from your own session, write `!!value`, for example `rho = !!my_rho`.
  Comments in the code are kept in the app's `models.R` when R kept the
  script's source (see
  [`vignette("customise_models")`](https://lukaswallrich.github.io/metaUI/articles/customise_models.md)).

- extract:

  `"rma"` or `"robu"` reads all six values as for an intercept-only
  `metafor` model (`mod$b`, `mod$ci.lb`, `mod$ci.ub`, `mod$k` and the
  90% interval from `predict(mod, level = 90)`) or an intercept-only
  [`robumeta::robu()`](https://rdrr.io/pkg/robumeta/man/robu.html) model
  (from `mod$reg_table`; `k` is `sum(mod$k)`, the number of effects).
  `NULL` (the default) means that `es`, `LCL`, `UCL` and `k` are given
  explicitly. A model with moderators fails rather than report its first
  coefficient.

- es, LCL, UCL, k:

  R code that reads the estimate, the lower and upper limits of the 95%
  interval, and the count from the fitted model `mod` (and `df`). With
  `extract`, any of them replaces the preset's expression, for example
  `k = mod$k - mod$k0` for trim-and-fill. `LCL = NA, UCL = NA` declares
  a model without an interval.

- LCL90, UCL90:

  R code for the 90% interval, used only by the equivalence assessment.
  Give both or neither. Without them, and with `LCL90 = NA, UCL90 = NA`
  after a preset, the model is not assessed for equivalence.

- aggregated:

  `TRUE` fits the model to one row per study (combined as set by
  `options$aggregation_method` in
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md));
  `FALSE` (the default) to every effect.

- interval_type:

  What the interval is and what it covers, such as
  `"95% CI (cluster-robust)"`. The app shows it as written; without it,
  the app says that the interval's type and coverage are unknown.

- description:

  Optional sentence that the app's Methods section shows for the model.

## Value

A one-row model table (a data frame of class `metaui_models`) to combine
with other models.

## Examples

``` r
che_cr2 <- metaui_model("CHE Multilevel Model + CR2",
  fit = metafor::robust(metafor::rma.mv(yi = metaUI__effect_size,
      V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id,
                         obs = metaUI__effect_id, rho = correlation_dependent, data = df),
      random = ~ 1 | metaUI__study_id / metaUI__effect_id,
      test = "t", dfs = "contain", data = df, method = "REML"),
    cluster = df$metaUI__study_id, clubSandwich = TRUE),
  extract = "rma", interval_type = "95% CI (CR2 cluster-robust)")
models <- rbind(che_cr2, metaui_default_models())
models$name
#> [1] "CHE Multilevel Model + CR2"                    
#> [2] "Random-Effects Multilevel Model"               
#> [3] "Robust Variance Estimation"                    
#> [4] "Trim-and-fill"                                 
#> [5] "P-uniform star"                                
#> [6] "Hedges-Vevea Selection Model"                  
#> [7] "Precision Effect Test"                         
#> [8] "Precision Effect Estimate using Standard Error"
```
