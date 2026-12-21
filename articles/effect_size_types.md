# Correlations, odds ratios and risk ratios

Set `es_type` in
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
to match your effects. Variances must be on the scale shown here.

| `es_type` | Supply | Models are fitted to | The app displays |
|----|----|----|----|
| `"SMD"` | Standardised mean differences | The values supplied | The values supplied |
| `"COR"` | Raw *r*, *r*-scale variances | Fisher’s *z* (default) | *r* |
| `"ZCOR"` | Fisher’s *z*, *z*-scale variances | Fisher’s *z* | *r* |
| `"OR"`, `"RR"` | Log ratios, log-scale variances, or 2×2 counts | Log ratios | Ratios |

## Correlations

Estimates and plots are shown as *r*. Numerical diagnostics
(heterogeneity variances, moderator slopes and Egger’s test) stay on the
fitting scale.

**Check the variance scale.** When `sample_size` is mapped,
[`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
compares the variances with (1 - r²)²/(N - 1) for *r* and 1/(N - 3) for
*z*. It warns if they look like the other scale. It also warns if it
cannot check, because `sample_size` is not mapped or too few rows have N
above 3. If your variances are right as they are (for example, corrected
for attenuation), confirm with `variance_scale = "r"` or `"z"`.

**Correlations of exactly -1 or 1** have no Fisher’s *z*, so they are
dropped with a message. To keep them, set `fitting_scale = "r"` and give
them a positive variance. The main and moderator models then use *r* as
supplied. Publication-bias analyses still use Fisher’s *z* without those
correlations, and the app labels them as such.

## Odds and risk ratios

Supply log ratios and their variances, as
[`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
returns them, or the 2×2 counts:

``` r

# Two authors each report two independent trials, so author and year label each trial.
bcg <- transform(metadat::dat.bcg, study = paste0(author, " (", year, ")"))

app_data <- prepare_data(
  bcg,
  study_label = "study",
  es_type = "RR",
  direction = "negative",
  counts = c(ai = "tpos", bi = "tneg", ci = "cpos", di = "cneg")
)
```

- **Zero cells:**
  [`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
  adds 0.5 to every cell of a table with a zero cell.
- **Double-zero tables** (no events, or only events, in both groups)
  carry almost no information about the ratio, so they are left out,
  following the Cochrane Handbook. `double_zero = "keep"` keeps them
  with the 0.5 correction.
- **Sample size** is the total of the counts unless you map
  `sample_size`. A warning names rows where the two differ.
- **On the log scale:** moderator slopes, heterogeneity variances and
  Egger’s test.
- **Equivalence bounds** are ratios: *x* is assessed against 1/*x* and
  *x*.

## *P* values and p-curve

The p-curve plot and evidential-value test in the **Publication bias**
tab work with every effect-size type. P-curve effect *estimation* is off
by default: it gives Cohen’s *d* for standardised mean differences only,
signed by the declared direction. To add it, uncomment the p-curve lines
in the app’s `models.R` (see [customising
models](https://lukaswallrich.github.io/metaUI/articles/customise_models.md)).
It needs `direction` set to `"positive"` or `"negative"`, and a sample
size above 2 for every effect it uses.

If you have no reported *p* values and a normal Wald approximation is
appropriate, the two-sided value is `2 * pnorm(-abs(effect / se))`. This
is an approximation, not the *p* value reported by the source study.
