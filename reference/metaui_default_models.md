# Default models

The models that a generated app compares unless the authors choose
others: a random-effects multilevel model and robust variance estimation
for the average effect, and trim-and-fill, p-uniform\*, a selection
model and PET-PEESE to explore publication bias. Each is a
[`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
row, so authors can filter them by `name`, combine them with their own
models through
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html),
and read their code by printing this function.

## Usage

``` r
metaui_default_models(one_effect_per_study = FALSE)
```

## Arguments

- one_effect_per_study:

  If `TRUE`, the multilevel model and robust variance estimation are
  replaced by one standard random-effects model
  ([`metafor::rma.uni`](https://wviechtb.github.io/metafor/reference/rma.uni.html),
  REML, Hartung-Knapp interval).
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  uses this when every study in the data has one effect, and refuses it
  for data in which a study has several effects.

## Value

A model table (class `metaui_models`) with one row per model.

## Examples

``` r
models <- metaui_default_models()
models$name
#> [1] "Random-Effects Multilevel Model"               
#> [2] "Robust Variance Estimation"                    
#> [3] "Trim-and-fill"                                 
#> [4] "P-uniform star"                                
#> [5] "Hedges-Vevea Selection Model"                  
#> [6] "Precision Effect Test"                         
#> [7] "Precision Effect Estimate using Standard Error"
# Keep the average-effect models only, and add your own model first
mine <- metaui_model("Random-effects model (REML)", extract = "rma",
  fit = metafor::rma(yi = metaUI__effect_size, vi = metaUI__variance, data = df),
  interval_type = "95% confidence interval (Wald)")
models <- dplyr::bind_rows(mine, dplyr::filter(models, !aggregated))
if (exists("app_data")) {
  generate_shiny(app_data, dataset_name = "Your meta-analysis", models = models,
    primary_model = "Random-effects model (REML)")
}
```
