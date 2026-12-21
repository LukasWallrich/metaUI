# App walkthrough

This is what visitors see and can do in a metaUI app. The example uses
286 effects from 138 studies of facial feedback (Coles et al., 2019; MIT
licence). Your app’s filters, models and tabs depend on your data and
settings. To try the same app yourself, open the [live
demo](https://lukaswallrich.github.io/metaUI/articles/live_demo.html).

On phones, the filters fold away and wide tables become cards. Apps
follow the visitor’s system colours, and a menu in the header switches
to light or dark mode. Apps with a custom background, panel or text
colour keep their fixed colours and have no menu.

## Side panel: choose the studies

![The whole app: filters for year, proportion of women, stimulus,
procedure, design and file drawer on the left, and the Summary tab on
the right](../reference/figures/app-summary.png)

The panel on the left stays in place on every tab. Visitors set the
filters, then press **Update results** to apply them to the whole app.
**Reset** brings back the full dataset. If no effects match, the
previous results stay, labelled as such.

### Share a selection

**Copy link** shares the applied selection on the published dataset. If
the dataset has changed since, the app shows a notice with the restored
filters. A link cannot carry uploaded data; share the full workbook
instead.

### Download data and code

Under **Data & code**, visitors can choose:

| Download | Contains |
|----|----|
| Excel or CSV | The selected rows |
| **Full workbook** | All rows, including unselected ones, plus settings and results |
| **Workbook + code (.zip)** | The full workbook, an R script and a Quarto file |

Unzip the three files together, then run the script or render the Quarto
file from that folder. The code reruns the Summary models for the
selection without metaUI and checks that the results agree. It omits
plots and diagnostic tabs. It records package versions and includes an
optional [groundhog](https://CRAN.R-project.org/package=groundhog)
setup. Randomness, external data and package versions can still affect
the results.

The zip needs the `zip` package when the app is built and hosted.
Without it, download the workbook and code separately, before changing
the selection.

### Reanalyse edited data

Edit the full workbook by following its `instructions` sheet, then
upload it. The app recalculates derived values. Uploaded data stay in
the visitor’s session.

## Summary

The Summary, shown above, leads with the authors’ primary model if they
named one. The other models appear below it, with every 95% interval on
a shared axis.

**Assess practical equivalence** lets visitors enter a symmetric
smallest effect size of interest on the displayed scale. For ratios, a
bound *x* means 1/*x* to *x*. There is no default. The app checks
whether each model’s 90% interval lies strictly inside the bounds (two
one-sided tests at .05), without refitting, and shows assumptions and
small-sample limitations beside the result. Workbooks and selection
links keep the bound, and downloads record the classification in an
`equivalence` sheet.

## Sample

![Sample tab: counts of studies and effects, then histograms and
category shares for each filter](../reference/figures/app-sample.png)

This tab describes the selected studies, with a breakdown for each
filter. Below it is a searchable table with one row per effect or per
study. If the authors supplied [study
details](https://lukaswallrich.github.io/metaUI/articles/optional_features.html#study-references-and-abstracts),
visitors can open a row to read the reference and any abstract.

## Moderation

![Moderation tab: an overall test for the stimulus type and an estimate
for each category](../reference/figures/app-moderation.png)

Visitors pick one moderator at a time. Categories get an estimate each;
numeric moderators get a slope and a plot. This tab appears when the
data has filters.

With several effects per study, the app extends the primary model if it
can and otherwise uses the default multilevel model. It reports whether
cluster-robust inference was possible. With one effect per study, it
uses a random-effects model with Hartung-Knapp adjustment.

## Forest plot

![Forest plot tab: studies with their estimates and 95% intervals, the
summary models at the top, and controls to search, sort and
page](../reference/figures/app-forest.png)

Each study’s effects are combined into one row that visitors can expand.
They can search for a study, change the order and page through the
results, 50 studies at a time.

- **PNG:** the current page.
- **A4 PDF:** the full selection, with at most `max_forest_plot_rows`
  effects per page (default 60). Long studies continue on the next page.
- **CSV:** the full selection, on the fitting and display scales.

## Publication bias

![Publication bias tab: a funnel plot of study-level effects with shaded
significance regions](../reference/figures/app-publication-bias.png)

This tab has a funnel plot, Egger’s test, p-curve and z-curve. P-curve
appears only when the authors declared a
[direction](https://lukaswallrich.github.io/metaUI/articles/getting_started.html#prepare-the-data).
P-curve and z-curve use one effect per study, and visitors can switch
between the first and the last.

## Outlier diagnostics

![Outlier diagnostics tab: a histogram of effect sizes with dots marking
effects beyond 1.5 interquartile
ranges](../reference/figures/app-outliers.png)

Dots mark effects more than 1.5 interquartile ranges beyond the
quartiles. Visitors can click one for its details. The tab also reports
heterogeneity.

Leave-one-out results show what changes without each study or, where
mapped, each source. The app labels approximations and exact refits. It
refits where possible when an approximate interval ends within a tenth
of its width of no effect. Visitors can start slower checks.

## About

This tab gives the citation, software versions, data mapping and
analysis settings.

## Optional tabs

Authors can add a [Bayesian
sensitivity](https://lukaswallrich.github.io/metaUI/articles/optional_features.html#bayesian-model)
tab and a comparison of [alternative effect-size
computations](https://lukaswallrich.github.io/metaUI/articles/optional_features.html#alternative-effect-size-computations).

## Not included, and why

Some analyses are left out on purpose. Suggestions and arguments are
welcome as [issues](https://github.com/LukasWallrich/metaUI/issues).

- **Meta-regression with several moderators.** Moderation takes one
  moderator at a time. With sparse categories and correlated moderators,
  a visitor-built model with several of them invites searching for a
  significant combination, and fair use would need model-building
  controls and warnings beyond the scope of an exploration app.
- **Cumulative meta-analysis.** Showing how the estimate changed as
  studies accumulated mainly serves the history of a literature rather
  than visitors’ questions about subsets of it.
