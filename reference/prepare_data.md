# Import data from a file and return a data frame

You may want to use the
[`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
function in the metafor package to calculate effect sizes and their
variances in preparation for this function.

## Usage

``` r
prepare_data(
  data,
  study_label,
  es_field = NULL,
  se = NULL,
  pvalue = NULL,
  sample_size = NULL,
  variance = NULL,
  filters = character(),
  url = NA,
  es_type = "SMD",
  article_label = NA,
  es_label = NA,
  na.rm = "es_related",
  arrange_filters = c("given", "alphabetical", "leave"),
  keep_missing_level = FALSE,
  es_id = NULL,
  variance_scale = NULL,
  direction,
  categorical_filters = character(),
  alternatives = list(),
  primary_label = "As supplied",
  counts = NULL,
  double_zero = c("exclude", "keep"),
  fitting_scale = NULL,
  primary_justification = NULL
)
```

## Arguments

- data:

  path to the .csv file to read OR a data frame

- study_label:

  Character. Name of the field to use as the id/study label

- es_field:

  Character. Name of the field to use as the effect size

- se:

  Character. Name of the field to use as the standard error for the
  effect size.

- pvalue:

  Character. Name of the field to use as the p-value for the effect
  size.

- sample_size:

  Character. Name of the field to use as the sample size

- variance:

  Character. Name of the field to use as the sampling variances.

- filters:

  Character. List of fields to use as filters - can be named if
  different labels should be displayed, as in
  `c("Publication year" = "year")`. Numeric columns become range
  filters; text, logical and factor columns become categories. Labels
  must be distinct, contain no backticks, and stay distinct when spaces
  and symbols are replaced by underscores (as in Shiny input IDs); a
  numeric filter needs at least one value.

- url:

  Character. Field with URLs or DOIs to link to. DOIs can be in the
  format "10.1234/5678" or full links. Defaults to NA.

- es_type:

  Character. Input scale: SMD, COR (raw r), ZCOR (Fisher z), OR (log
  odds ratio) or RR (log risk ratio). COR needs r-scale variance and
  uses delta-method variance conversion; ZCOR needs z-scale variance. OR
  and RR take effects and variances on the log scale, as
  [`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
  returns them, or 2x2 counts (`counts`); models are fitted on the log
  scale and results shown as ratios.

- article_label:

  Character. Field with article labels. Only used to report number of
  references in addition to number of independent samples.

- es_label:

  Character. Label for individual effect sizes - only needed when there
  are multiple effect sizes per study/sample. Defaults to NA, in which
  case multiple effect sizes are simply numbered.

- na.rm:

  Should rows with any missing values be removed? Can be TRUE, FALSE or
  "es_related" - the last is the default and drops rows with missing
  values for any of the variables used in the standard meta-analysis
  models, namely `study_label`, `es_field`, `variance`, and `se`.
  Optional p/N never remove rows under this default. Setting this to
  TRUE also drops rows with a missing value in any filter (categorical
  filters then get no `(Missing)` level) or in the p-value or sample
  size when these are given; other columns of `data` are ignored. This
  might often be unnecessary. Conversely, setting this to FALSE might
  lead to issues in the model - unless you post-process the data or
  change the models and analyses to be included in the app. Invalid
  required inputs with FALSE cause an error.

- arrange_filters:

  Character. How should the filters be arranged in the app? Options are
  "given" by the `filters` argument, "alphabetical" (by label) or
  "leave" (as they are in the dataset). Defaults to "given".

- keep_missing_level:

  Logical. Should a `(Missing)`-level be kept even for filters that do
  not have missing values? Might be advisable when you expect visitors
  to upload new data with missing values. Defaults to FALSE.

- es_id:

  Optional column with unique effect IDs within each study. Defaults to
  input row IDs.

- variance_scale:

  The scale of the supplied variances or SEs. Each `es_type` has one:
  "SMD" for SMD, "r" for COR, "z" for ZCOR and "log" for OR and RR,
  which is used when this is left empty. For correlations, metaUI checks
  the variances against the sample sizes, where these are mapped:
  r-scale variances are close to (1 - r^2)^2 / (N - 1), Fisher's z
  variances to 1 / (N - 3). It warns when they look like the other
  scale, or when too few rows have N for the check. Stating the scale
  confirms it and silences these warnings.

- direction:

  Required. Expected effect direction for one-sided publication-bias
  methods: `"positive"`, `"negative"`, or `"unspecified"`. Setting
  `"positive"` or `"negative"` enables directional methods (p-curve,
  p-uniform\*, the Hedges-Vevea selection model, and one-sided
  PET-PEESE); `"unspecified"` omits them and uses two-sided PET-PEESE.

- categorical_filters:

  Filter columns to convert to factors with radix-sorted (alphabetical)
  levels. Text and logical filter columns are converted in this way
  without being named here; naming a factor here re-sorts its levels.

- alternatives:

  Named list of up to five author-defined effect computations. Each
  entry supplies es_field, variance or se, es_type, optionally
  variance_scale, and a nonempty justification. Every computation must
  retain the same effects and converge on the same fitting scale.

- primary_label:

  Label for the primary computation when alternatives are provided.

- counts:

  For OR and RR: named character vector mapping 2x2 count columns, as in
  [`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html):
  `ai` and `ci` (events in the first and second group) with either `n1i`
  and `n2i` (group totals) or `bi` and `di` (non-events). The log ratio
  and its variance are computed with
  [`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
  and its defaults: 0.5 is added to every cell of a table that has a
  zero cell. Separately, metaUI leaves out tables without events (or
  without non-events) in both groups by default, which `escalc()` would
  keep (see `double_zero`). Leave `es_field`, `variance` and `se` empty.
  The count columns become editable in downloaded workbooks. Without
  `sample_size`, N is the total of the four cells; with it, N is checked
  against that total and rows that differ are named in a warning (N may
  legitimately count, say, everyone randomised).

- double_zero:

  For `counts` only: what to do with tables that have no events in
  either group, or only events (a "double-zero" table, `ai = ci = 0` or
  `bi = di = 0`). `"exclude"` (the default, following the Cochrane
  Handbook for odds and risk ratios) leaves both kinds out with a
  reason, as `escalc(drop00 = TRUE)` does: such tables carry essentially
  no information about the ratio. `"keep"` (metafor's default) adds 0.5
  to every cell of such a table instead. A table without events then
  gives a ratio set mainly by the group sizes, and with unequal groups
  this can pull the pooled estimate; for risk ratios, a table with
  events in everyone gives a ratio near 1 whose variance can be small.
  The app's Methods state the choice and the count.

- fitting_scale:

  For `es_type = "COR"` only: the scale the models fit correlations on.
  `"z"` (the default) converts them to Fisher's z with delta-method
  variances and shows results as r; correlations of exactly -1 or 1 are
  then left out, since their z is infinite. `"r"` fits the correlations
  and their r-scale variances as supplied, without transformation, as
  when a meta-analysis pooled raw or attenuation-corrected r; it keeps
  correlations of -1 and 1 with a positive variance. The
  publication-bias analyses (trim-and-fill, p-uniform\*, the selection
  model, PET-PEESE, the funnel plot, Egger's test, p-curve and z-curve)
  still use Fisher's z, because they assume standard errors that do not
  depend on the effect; they leave out correlations of -1 and 1.

- primary_justification:

  Optional sentence describing the primary computation, shown in the app
  when visitors choose it, as each alternative's justification is.
  Without it, the app says the effects are as supplied by the authors.

## Value

tibble with the data from the file/input reformatted for metaUI

## Details

HTML escapes in text and factor columns, such as `&amp;` or `&#8211;`
left by reference managers and web exports, are decoded (to `&` and an
en dash) so that apps show plain text; a message names the columns
changed.

## Examples

``` r
raw <- data.frame(study = letters[1:4], d = c(.1, .3, -.1, .4), vi = rep(.02, 4))
prepare_data(raw, "study", "d", variance = "vi", direction = "positive")
#> # A tibble: 4 × 14
#>   metaUI__study_id metaUI__effect_size metaUI__variance metaUI__se
#>   <chr>                          <dbl>            <dbl>      <dbl>
#> 1 a                                0.1             0.02      0.141
#> 2 b                                0.3             0.02      0.141
#> 3 c                               -0.1             0.02      0.141
#> 4 d                                0.4             0.02      0.141
#> # ℹ 10 more variables: metaUI__pvalue <dbl>, metaUI__N <dbl>,
#> #   metaUI__es_type <chr>, metaUI__es_label <int>, metaUI__effect_id <int>,
#> #   metaUI__input_effect <dbl>, metaUI__input_variance <dbl>,
#> #   metaUI__display_scale <chr>, metaUI__direction <chr>, metaUI__es_z <dbl>
```
