# Model constructor parity

`metaui_model()` replaced tables in which every field was a string of R code. Its
extraction presets expand to the expressions the default models used before, and
`fit` is stored as canonical R text, so a model written with the constructor should
give exactly the results of the explicit row it replaces.

`model-constructor/compare.R` checks this for the three custom models of the Coles et
al. (2019) worked example (bundled as `inst/extdata/coles2019.csv`): correlated-effects
RVE without small-sample correction (`extract = "robu"`), CHE with CR2 standard errors
(`extract = "rma"`) and REML trim-and-fill on BHHR study composites (a braced `fit`
block, `extract = "rma"` with `k = mod$k - mod$k0`). It fits the old string rows and the
constructor rows with `metaUI_fit_models()` at a within-study correlation of .8 on the
full data, a filtered selection (emotional experience, published: 203 effects from 102
studies) and the affective-judgement subset, each with unweighted and GLS aggregation.

In every case the result tables (estimates, 95% and 90% intervals, k and its unit,
interval labels, status, prediction intervals and τ) are identical, as are the
equivalence assessments at bounds of .1, .2 and .3. The CHE + CR2 code remains a direct
`rma.mv()` call that the moderator analysis extends, with identical moderator results;
the RVE row falls back to the default CHE working model, as before. `compare.log` holds
the output (R 4.6.1, metafor 5.2.1, robumeta 2.1, clubSandwich 0.7.0).

Round trips through the generated `models.R`, the code export in a fresh R process
without metaUI, and refusal of string tables are covered by
`tests/testthat/test-model-constructor.R` and `tests/testthat/test-code-export.R`.
