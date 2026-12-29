# Changelog

## metaUI 0.2.0.9056

- Apps exported with
  [`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
  open several times faster, most of all in Safari. Visitors first
  download only the packages that the opening view needs, in one file;
  the others follow in the background. The page, the compiled code and
  (unless the app was built with `opening_results = FALSE`) the default
  analysis are prepared during the export. This needs Node.js 18 or
  later on the computer that exports; without it, the export works as
  before and says so. To speed up an existing static app, generate it
  again and then export it.
- Downloading a forest PNG in a static app uses the bundled PNG device
  when ragg is absent. This avoids a request to a package repository.
- All apps start with one request fewer: the names for the study search
  are sent when the Forest plot tab opens.
- The colour-mode menu in the header no longer cuts off its label in
  Safari.

## metaUI 0.2.0.9055

- Apps exported with
  [`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
  now run in Safari on Macs. They used to stop while loading because
  Safari gives R less room for nested function calls. To fix an existing
  app, generate it again and then export it; if you edited its files,
  build into a new folder and copy your edits across. In the browser,
  Summary models are now fitted one at a time, with their progress
  shown.
- When a package that
  [`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
  needs is missing, the error names it and says how to install it.
- Shaheed Azaad is now listed as an author.

## metaUI 0.2.0.9054

- Visitors can choose light mode, dark mode or their system’s colours
  from a menu in the app header. The browser remembers the choice.
  Designs with custom background, panel or text colours keep their fixed
  colours and have no menu.
- The README is now a short introduction. Getting started has
  screenshots and numbered steps, an app walkthrough shows each tab, and
  separate guides cover effect-size types, optional features,
  publishing, and background.

## metaUI 0.2.0.9053

- **Workbook + code (.zip)** downloads the full workbook and both
  reproduction files together when `zip` 2.1.0 or later is available.
- The default static app recognises its built-in models across R and
  webR and uses local fonts. It can load without reaching an external
  package or font server.
- Missing-value counts reuse one count of exclusions per row. Each
  session limits the number and total size of cached moderator results.
  The app loads up to 16 MiB of saved moderator results for the initial
  selection and fits the rest on demand.
- The JSON example accepts all configuration options. The help starts
  with the example and explains which fields to edit.

## metaUI 0.2.0.9052

- Reset waits for the restored filters before applying the full
  selection, including new categories and values outside the original
  range in uploaded workbooks.
- The calculation status now follows the Summary fit without starting
  one, avoiding conflicting Shiny progress messages in static apps.
- Generated apps use a standalone `server.R` that can be read and
  checked directly. Plot colours and server settings are in
  `labels_and_options.R`. Each Sample breakdown uses the same renderer
  for its filter type.
- Columns with `metaUI__filter_` in the middle of their names no longer
  create unwanted filter controls. The builder also catches labels that
  conflict with a numeric filter’s missing-value checkbox. The JSON
  schema now documents `primary_justification`.
- The README starts with a runnable example. The authoring template,
  guides, and function help explain which files to edit, what visitors
  can download, and how the app reuses fits.

## metaUI 0.2.0.9051

- Leave-one-out rows checked by an exact refit say so in grey after
  their effect count (“42 effects · exact refit”), instead of in the
  orange used for changes such as “95% CI now includes 0”.

## metaUI 0.2.0.9050

- Leave-one-out sensitivity now checks approximate intervals that end
  within a tenth of their width of no effect (on the log scale for
  ratios). If checking all these intervals is expected to take more than
  10 seconds, visitors can start the checks with a button. The table and
  download keep every approximation until all checks succeed, then mark
  the checked rows as exact refits. In the diversity and team
  performance app, excluding articles and book chapters selected 2 of
  142 studies for refitting. The largest estimate rose from 0.015 to
  0.016. Every interval still included zero.

## metaUI 0.2.0.9049

- Generated apps include `deploy_packages.R`, which names ragg and
  systemfonts (those of the two installed when the app is built; without
  either, no file is written) for deployment tools that find an app’s
  packages by scanning its code (rsconnect for shinyapps.io and Posit
  Connect, renv). Since 0.2.0.9046, plots have loaded these packages by
  name only, so that static exports do not bundle them; as a result,
  deployed apps drew plots in a fallback font with another graphics
  device. The app never runs the file, and
  [`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
  leaves it out.

## metaUI 0.2.0.9048

- Phone layouts: the outlier distribution plot enlarges its text when it
  is narrower than 560px (about 10px on a 390px phone instead of 5px),
  with wider left and bottom margins for the larger labels and a short
  “median” label that keeps clear of the outlier dots; the forest plot
  wraps a single effect’s description under the study name instead of
  running it into the plot; and the funnel plot keeps the 0 tick label
  on phones (every fourth tick below 330px when that still leaves
  three).

## metaUI 0.2.0.9047

- The Hedges-Vevea selection model among the default models is fitted by
  metaUI’s own `metaUI_weightfunct_fit()` instead of
  [`weightr::weightfunct()`](https://rdrr.io/pkg/weightr/man/weightfunct.html),
  so Summary no longer loads weightr and, through it, ggplot2 and scales
  (about 75 MiB of memory and 0.7 s when first loaded, measured after
  metafor). Estimates, standard errors and intervals are identical to
  weightr 2.0.2 (same likelihood, starting values, bounds and
  optimiser), and its warnings about empty or sparse p-value intervals
  are kept. A fit is now reported as failed, without an interval, when
  either optimisation does not converge (for example optim code 52, an
  abnormal line search), when a Hessian is not positive definite or
  gives a non-finite standard error, or when the selection weight
  reaches its lower bound of 0.01; weightr reports estimates and Wald
  intervals in these cases. In simulations, about 4% of fits that
  weightr completed with finite standard errors are now failed, mostly
  for code 52. The default row reads the estimate as `mod$est` and its
  intervals from `mod$ci.lb`, `mod$ci.ub` and `mod$se`. Apps with only
  metaUI’s models no longer list or bundle weightr; apps whose models
  call
  [`weightr::weightfunct()`](https://rdrr.io/pkg/weightr/man/weightfunct.html)
  themselves, and apps with the authors’ own `models.R`, still list it,
  and such rows still run weightr.
- Egger’s test (funnel plot, trim-and-fill side) is computed directly by
  weighted least squares, bit for bit as
  `metafor::regtest(model = "lm")` computes it, instead of through
  [`metafor::rma.uni()`](https://wviechtb.github.io/metafor/reference/rma.uni.html)
  and
  [`metafor::regtest()`](https://wviechtb.github.io/metafor/reference/regtest.html).
  It now stops with a clear message for non-positive or non-finite
  standard errors (negative standard errors were previously treated as
  positive).
- Exported R and Quarto code copies these functions and names the
  package versions they were checked against.

## metaUI 0.2.0.9046

- Apps whose models are all metaUI’s own (unchanged rows of
  [`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md),
  not an author’s `models.R`) no longer call or bundle dplyr, tidyr,
  purrr, stringr or tibble (and no longer call glue directly; shiny
  still imports glue), and fit only the mapped (`metaUI__`) columns;
  workbook and selected-data downloads, uploads and exported R/Quarto
  scripts still use every column. Apps with the authors’ own models or
  `models.R` attach dplyr and analyse every column, as before. Estimates
  are unchanged. In a browser session of a default app, dplyr, tibble,
  purrr, pillar and vctrs are no longer loaded at start-up, and ragg and
  systemfonts load only when a plot is drawn. A static (webR) export of
  a default app bundles 59 instead of 71 packages (43.0 instead of 62.4
  MiB of packages), mainly because the `@import stringr` tag in
  `dmetar_contributions.R` no longer pulls stringi (13.4 MiB) into the
  bundle; robumeta, which default apps no longer call, is no longer
  listed in their dependencies either.
- Forest plot PNG downloads, the funnel plot and the p-curve are drawn
  with base graphics, with the same rows, labels, intervals, contours
  and values as before; only the z-curve plot still uses ggplot2.
- Sessions of one app process share their fits of the published data
  with metaUI’s models (Summary and moderator tests), so a second
  visitor to the same selection gets results at once. The shared store
  belongs to the app, holds at most `fit_cache_entries` fits (moderator
  tests: that number per moderator) and 64 MiB (16 MiB), and keys each
  fit by the selected rows in order, the data, the effect-size
  computation and every model setting. Uploaded data and other models
  never enter it; `fit_cache_entries = 0` turns it off.
- The cache of p-uniform\*’s 90% interval now belongs to each fit
  instead of an R option shared by every session of the process.
- [`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
  returns a data frame of class `metaui_models` (previously a tibble);
  combine rows with [`rbind()`](https://rdrr.io/r/base/cbind.html) or
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html).
  The generated `models.R` uses
  [`rbind()`](https://rdrr.io/r/base/cbind.html).

## metaUI 0.2.0.9045

- Fixed a quoting bug in `generate_global.R()` that emitted one copy of
  `global.R` per dependency package (28 copies on default apps),
  reducing cold boot on the 2,638-effect diversity app from ~23 s / 212
  MiB to ~1.8 s / 121 MiB.
- Bound [`baseenv()`](https://rdrr.io/r/base/environment.html) on the
  `ml = y ~ 1` formula returned by `metaUI_rve_ce()`, preventing RVE
  fits from capturing ~11.8 MiB of local arrays in `opening_results.rds`
  (shrinking it from 1.81 MiB to ~117 KiB) and in session fit caches.
- Default P-uniform\* fits now use a vectorized pure-R ML implementation
  (`metaUI_puni_star_fit()` / `metaUI_puni_star_ll()`), and
  `metaUI_puni_star_interval()` uses the same vectorized log-likelihood
  instead of calling unexported `puniform` internals. Estimates, 95%
  profile-likelihood intervals, and likelihood-ratio tests match
  `puniform::puni_star(..., method = "ML", boot = FALSE)` bit-for-bit
  (`0.000e+00`), while metaUI’s 90% profile-likelihood intervals match
  the previous implementation using the same vectorized likelihood; on
  the 646-study diversity dataset, P-uniform\* runs ~29× faster (~5.9 s
  → ~0.20 s). Generated apps no longer depend on `puniform` unless
  author model code calls it directly.

## metaUI 0.2.0.9044

- Numeric moderation plots now render as lightweight inline interactive
  SVG (`metaUI_moderation_svg_html()`) with hover tooltips, uniform
  y-axis decimal formatting, crisp bottom x-axis lines and ticks, and
  automatic light/dark palette support. Generated apps no longer depend
  on or load `plotly`, saving ~30–40 MiB of server memory and ~6 MB in
  static webR exports.
- Numeric distribution histograms on the **Sample** tab now render with
  base graphics (`metaUI_hist_base()`, 24 bins, full-width x-axis line
  and ticks, and `"Effects"` y-axis label), avoiding eager `ggplot2`
  rendering when visitors open **Sample**.

## metaUI 0.2.0.9043

- Forest plot PDF downloads now draw directly with base graphics
  (`metaUI_forest_pdf_write()`) onto ISO A4 pages — portrait (210 ×
  297 mm) for short labels and landscape (297 × 210 mm) when
  90th-percentile effect labels exceed 48 characters — using Cairo PDF
  with a plain PDF fallback. Multi-effect studies show a bold study
  header with indented, word-wrapped effect labels (middle-eliding only
  when even two lines cannot fit, keeping distinguishing endings
  visible), split oversized studies cleanly with `(continued)`, and stop
  vertical gridlines and the x-axis right beneath the final row on short
  pages. On the 2,638-effect diversity dataset (88 A4 landscape pages),
  PDF generation drops from ~19.8 s / +148 MiB (`ggplot2`) to ~2.8 s /
  +7 MiB.

## metaUI 0.2.0.9042

- Generated apps no longer preload hidden result tabs in the background
  after Summary finishes. Each tab renders on demand when opened
  (keeping the `"Preparing <Tab>…"` status message), avoiding
  speculative Sample, Forest, Moderation, Heterogeneity, and Publication
  bias renders on shared single-process hosts and static webR exports.
- Generated apps source template code with `keep.source = FALSE`
  (sourcing `models.R` with `keep.source = TRUE` so author comments and
  helpers survive reproduction export), byte-compile the small per-study
  numeric kernels once at startup on native R, and disable R’s runtime
  JIT while a native Shiny server is running (restoring the previous JIT
  level via
  [`shiny::onStop()`](https://rdrr.io/pkg/shiny/man/onStop.html)). This
  eliminates the synchronous ~3–5 s stall and ~25–45 MiB memory bump
  when the second visitor triggers JIT compilation of `server()`.

## metaUI 0.2.0.9041

- Generated apps start much lighter and retain less memory per session
  without changing any estimates. `opening_results.rds` and session
  caches now hash selection keys, drop raw `rma.mv` objects once their
  variance components and leave-one-out blocks are extracted, keep only
  core analysis columns in built-in study-level aggregates, and no
  longer clone the full source dataset onto every filtered selection.
  Startup checks verify dependencies without eagerly loading `Matrix`,
  `metafor`, or `ggplot2` before the first request. On the diversity
  reference app (2,638 effects), `opening_results.rds` shrank from 8.2
  MiB to 105 KiB on disk (~33 MiB to \<1 MiB in memory) and RSS before
  the first request dropped from ~402 MiB to ~141 MiB, with
  bit-identical results across all workbook sheets.

## metaUI 0.2.0.9040

- Moderator tests on supported inverse-variance multilevel fits compute
  CR2 small-sample degrees of freedom study by study. In the diversity
  app, filtered Country moderation peaked at 617 MiB, down from 938 MiB,
  and Year peaked at 656 MiB, down from 1,082 MiB in isolated native R
  runs. Point estimates, standard errors and the overall tests matched
  exactly. Regression tests compare estimable degrees of freedom with
  clubSandwich to a relative tolerance of 1e-8 and confidence limits to
  1e-10. Other CR2 fits, including models with custom weights (`W`), use
  clubSandwich’s calculation.

## metaUI 0.2.0.9039

- **Effect calculations** opens at once for the default selection. With
  alternative effect-size computations and the package’s multilevel, RVE
  and random-effects models,
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  now also saves that selection’s comparison table in
  `opening_results.rds`, so visitors who open the tab, or switch
  computation, do not fit it again. The saved table is used only for the
  default selection, while the app’s files, R and model package
  versions, models and settings match the build; a changed filter, an
  uploaded dataset or a model with author-written extractions is fitted
  as before, and so is a table in which a model failed at build. It also
  answers with `fit_cache_entries = 0`, like the rest of the opening
  results; `opening_results = FALSE` leaves it out, and static (webR)
  apps fit it in the browser.

## metaUI 0.2.0.9038

- **Effect calculations** fits fewer models and holds less memory, with
  the same results. Each computation’s multilevel, RVE and
  random-effects rows are taken from models the session has already
  fitted on the same data (Summary, other tabs or the opening analysis)
  and fitted only where none exists. The session stores comparison
  tables for its last six selections. With built-in comparison models,
  switching computations reuses the selection’s table. Custom
  extractions use a computation-specific cache key, so a switch can
  trigger a refit. With the diversity dataset (2,638 effects), opening
  the tab and then switching computation fitted 2 comparison models
  instead of 6 and used 42 s of CPU instead of 62 s; tables and
  downloaded workbooks are identical apart from `fit_seconds` and
  `cache_hit`. With `fit_cache_entries = 0` no tables are kept.

## metaUI 0.2.0.9037

- Multilevel fits on more than 250 effects build the sampling covariance
  directly for ordinary positive within-study correlations. On 2,638
  effects, building the matrix in native R took 0.006–0.026 seconds,
  down from 1.65–2.57 seconds. Other specifications, including nearly
  singular correlations, retain metafor’s checks and warnings.

## metaUI 0.2.0.9036

- Apps with study details (`study_info`) start faster, including static
  (webR) apps.
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  now formats each study’s reference and abstract card at build and
  saves them in `study_details.rds`, so the app no longer formats them
  every time it starts: for 646 studies this took about 1 second
  natively, and longer in webR. The saved cards are used only while
  `study_info.rds` and `helpers.R` are unchanged since the build;
  otherwise, or if the file is missing or unreadable, the app formats
  them afresh as before.

## metaUI 0.2.0.9035

- Robust variance estimation fits in a fraction of the memory.
  [`robumeta::robu()`](https://rdrr.io/pkg/robumeta/man/robu.html)
  builds several effects-by-effects matrices, so with 2,638 effects one
  fit needed over 600 MB and crashed apps on 1 GB hosts such as
  shinyapps.io’s free plan (Summary refits, **Effect calculations** and
  computation switches). metaUI now computes the same correlated-effects
  model with Tipton’s (2015) small-sample correction study by study:
  estimates, standard errors, degrees of freedom, tau² and I² match
  [`robumeta::robu()`](https://rdrr.io/pkg/robumeta/man/robu.html) to
  1e-10 in the tests, the fit adds about 1 MB instead of 570 MB, it runs
  several times faster, and its stored result is 0.2 MB instead of 58
  MB. A full Summary refit of that dataset now peaks at about 860 MB in
  a 1 GB container, down from out of memory. Custom models can still use
  [`robumeta::robu()`](https://rdrr.io/pkg/robumeta/man/robu.html) with
  `extract = "robu"`.

## metaUI 0.2.0.9034

- P-curve value labels sit beside their points at every plot width. The
  space each label needs is now computed from the drawn plot’s size, so
  labels no longer drift away from their points to avoid lines they
  would not touch. A label may cover a reference curve, whose line its
  background masks, but never the observed curve or another label.
- The z-curve **Compute bootstrap 95% CIs** button sits directly under
  the z-curve table instead of at the far right of the page.
- The funnel plot’s note names the primary model without nesting its
  parentheses (“…the primary Summary estimate of the Random-Effects
  Multilevel Model (as in paper)”).

## metaUI 0.2.0.9033

- [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  gains `primary_justification`, a sentence describing the primary
  computation that the app shows when visitors choose it, as it shows
  each alternative’s justification. Without it, the app still says the
  effects are as supplied by the authors.
- With author-defined computations, the line under the **Summary**
  headline names the computation the results use (“Effect-size
  computation: …”), as applied rather than as currently chosen in the
  sidebar. An effect-size label of “Correlation (r)” no longer produces
  “Effects are correlations: Correlation (r)”.

## metaUI 0.2.0.9032

- **Outlier diagnostics** opens faster: the details of the flagged
  effects are built once and shared by the plot and the list, cleaned
  and escaped a column at a time, and sent to the browser with the
  moderator names listed once. With 205 flagged effects out of 2,638,
  the tab’s own work fell from about 4 seconds to under 1.
- Removed the “Viewed k of N” count and the **Clear marks** button;
  viewed dots are still marked.
- The formula of the **Exclude extreme effects** filter, with the
  dataset’s mean and SD, now sits in that filter’s help instead of under
  the outlier list.
- The leave-one-out reading says that a refit could mark intervals
  differently only when some interval actually ends close to no effect,
  and says how many.
- In the outlier list, the inline details no longer repeat the study
  name in their header, moderator labels and values align, numbers and
  intervals stay on one line, and stacked cards on phones drop the
  redundant “Details” label.

## metaUI 0.2.0.9031

- Cleaned up the narrow **Outlier diagnostics** layout (below about
  1,360 px and on phones):
  - The readout that names the effect under the pointer now sits in its
    own row above the plot instead of over it, so it no longer covers
    the axis labels. It never repeats the effect already open in the
    card: with no other dot under the pointer it only says what to do
    next, and over another dot it says “Click to switch to this effect”.
  - The histogram is hidden, not dimmed, while the card is open, so no
    axis labels or bar slivers show around the card.
  - The key hint appears once, above the plot, and is hidden on
    touch-only devices. After a tap on a phone the page scrolls so the
    top of the card is on screen.
- The copy button sits in the top-right corner of a reference, and long
  links break after a slash rather than mid-identifier.

## metaUI 0.2.0.9030

- Rebuilt **Outlier diagnostics** point exploration for fast, accurate
  inspection across desktop and mobile:
  - Replaced the Plotly outlier plot and floating hover tooltip with a
    responsive inline SVG distribution plot and coordinate-based
    hit-testing (`metaUI_outlier_plot_html()`), eliminating
    stale/mismatched labels on rapid moves and clicks and ensuring zero
    dots are ever covered by an overlay.
  - On wide screens (≥ 1,010 px main column, ~1,360 px window with
    sidebar), a sticky right-hand panel previews the dot under the
    pointer and pins on click (`‹ N of total ›` and `×`) while letting
    the pointer cross back to the panel’s DOI link and copy button
    without losing the pinned effect. On narrower windows and phones, a
    fixed two-line readout sits directly under the dots and
    clicking/tapping opens full details in place of the histogram with
    large **Previous**/**Next** controls.
  - Added selected-dot ring/halo, visited-dot marks with
    `"Viewed k of N · Clear marks"` legend, click-away closing (empty
    plot area, background, sidebar), non-toggling re-click/double-click,
    single-tab-stop roving keyboard navigation (`←`/`→`, `Enter`, `Esc`)
    replacing the per-dot keyboard button overlay, and zero-scroll
    inline row expansion in the outlier list with stacked mobile cards
    on narrow screens.
  - Collapsed embedded newlines in effect/study labels so literal
    `<br />` tags never appear, updated the **Leave-one-out** heading
    and subtitle to reflect **source** mode, and placed the **Show all**
    / collapse and CSV download controls above the leave-one-out table
    so they remain reachable after expanding hundreds of rows.

## metaUI 0.2.0.9029

- Made background **Summary** subprocess detection
  (`metaUI_bg_worker_supported()`) container- and memory-aware:
  - Reads Linux cgroup v2 and v1 CPU quotas (`cpu.max`,
    `cpu.cfs_quota_us`/`cpu.cfs_period_us`,
    `cpuset.cpus.effective`/`cpuset.cpus`), cgroup memory limits
    (`memory.max`, `memory.limit_in_bytes`), and `/proc/meminfo`
    `MemTotal`, requiring at least 2 effective vCPUs and ~2 GB of
    available memory before spawning an `Rscript` worker so single-vCPU
    containers (such as Posit Connect Cloud Free) and low-memory hosts
    stay safely in-process.
  - Added an `options(metaUI.background_worker = TRUE/FALSE)` override
    for explicit control.
- Updated deployment documentation in `README.md` and
  `vignettes/getting_started.Rmd` from `shinyapps.io` to **Posit Connect
  Cloud** (including `rsconnect::writeManifest()` /
  `rsconnect::deployApp()` workflows and container resource guidance).

## metaUI 0.2.0.9028

- Made non-Summary tab filter updates fast and non-blocking on large
  datasets:
  - Fixed hidden-tab preloading in `metaui.js` so switching tabs or
    clicking **Update results** immediately cancels and re-suspends any
    preloading hidden pane (preventing hidden **Forest plot** or other
    tabs from running synchronously during a **Moderation** update).
  - Made the **Moderation** overall-effect reference line
    (`moderation_reference()`) non-blocking so **Moderation** renders
    immediately at its inherent fit cost and adds the overall reference
    line as soon as the primary model finishes once in the background,
    sharing that fit with **Summary**.
  - On multi-core native R hosts, built-in **Summary** models run in a
    clean `Rscript` subprocess (with single-threaded BLAS and
    primary-model-first ordering; P-uniform\* runs last unless it is the
    primary model), while custom models and extractors remain
    in-process; webR, single-core hosts, and `testServer` fall back to
    in-process
    [`later::later()`](https://later.r-lib.org/reference/later.html)
    ticks.
  - Vectorized `metaUI_aggregate()`, made `metaUI_fit_prepare()` study
    aggregations lazy, and cached paired `metaUI_puni_star_interval()`
    `LCL90`/`UCL90` calls to eliminate redundant profile-likelihood
    optimizations.

## metaUI 0.2.0.9027

- Improved **Sample** table column sizing and mobile stacked-card
  alignment:
  - Widened the desktop first column (`Source` / `Study`) minimum width
    (`14rem` from 768 px, `16rem` from 1024 px) so typical author–year
    names stay on a single line alongside the quote-mark reference
    trigger while genuinely long labels still wrap with the icon
    attached.
  - Scoped the extra spacing between right-aligned numeric columns and
    following text columns (`td.dt-right + td:not(.dt-right)`) to
    desktop widths (`min-width: 768px`) so stacked mobile cards at 390
    px no longer indent rows that follow numeric columns (such as
    `Domain`, `p`, or `Country`) across source, study, and effect views.

## metaUI 0.2.0.9026

- Redesigned the **Sample** table reference trigger across effect,
  study, and source views:
  - Replaced the boxed `ref` pill with a borderless quote-mark icon
    button (`.metaui-ref-toggle`) that sits faint at rest
    (`--metaui-bars`), turns accent-coloured on row hover and keyboard
    focus, shows a subtle tint when hovered directly or open, and
    remains slate on devices without hover (`@media (hover: none)`).
  - Wrapped the final word of each name (including any trailing
    `[source 1]` suffix) together with the button in a
    `white-space: nowrap` span (`.metaui-ref-nw`) so the icon never
    wraps onto a line of its own while keeping a 24 px minimum hit area,
    accessible `"Reference for <name>"` label, `Esc` focus return,
    resize-repositioning popover, and clean DataTables search (searching
    `"ref"` does not match every row).
  - Updated the Sample table helper line to *“Point at a row and select
    \[quote icon\] to view and copy the full reference.”*

## metaUI 0.2.0.9025

- After updating filters on any non-Summary tab, **Summary** models now
  fit incrementally in the background right after the visible tab
  flushes:
  - Preserves fast visible-tab updates while fitting one Summary model
    per [`later::later()`](https://later.r-lib.org/reference/later.html)
    tick so the single R worker stays responsive to moderator switches,
    tab navigation, and further filter edits, reusing single-model fits
    already computed for the active tab.
  - Supersedes and cancels any stale background fit cleanly if filters
    change again, and reuses already-finished models without duplicate
    fitting if the visitor opens **Summary** midway.
  - Updates `#calculation_status` truthfully from *“Summary models are
    fitting in the background…”* to *“Fitted in X.XX s.”* once complete,
    making a subsequent switch to **Summary** near-instant.

## metaUI 0.2.0.9024

- Reworked **Outlier diagnostics** point inspection so dense stacked
  clusters remain fully reachable:
  - Hovering an outlier dot now shows a compact `pointer-events: none`
    tooltip (study, effect label, effect size \[95% CI\], and *N*)
    offset away from neighbouring dots, tracking whichever dot is
    hovered even while a details panel is open.
  - Full outlier details (formatted reference with DOI/URL link and copy
    button, study, effect, effect size with truncated 95% CI, *z*-score,
    *N*, and all moderators) now open only on click, tap, or keyboard
    activation in a docked panel below the distribution plot so it never
    covers the plot; clicking another dot switches details immediately,
    and `Esc` or the close button dismisses it.
  - Disambiguated effect labels across outlier tooltips, details panels,
    outlier lists, and forest plots/CSV downloads: auto-numbered effects
    without an author `es_label` now display as `effect <n>` rather than
    a bare number after a dash, and author-supplied `es_label` values
    display as `Effect: <label>`.
  - Responsive Plotly resizing now adapts cleanly to viewport changes on
    narrow screens.

## metaUI 0.2.0.9023

- Expanded appearance customisation in
  [`app_design()`](https://lukaswallrich.github.io/metaUI/reference/app_design.md),
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md),
  [`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md),
  and
  [`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md):
  - `design` now accepts a single main-colour shorthand
    (e.g. `design = "burgundy"`, `design = "steelblue4"`,
    `design = "#257"`, or `design = "#69429A"`) alongside full
    [`app_design()`](https://lukaswallrich.github.io/metaUI/reference/app_design.md)
    lists and JSON configuration objects.
  - Added 8 WCAG-verified curated main-colour presets (`forest`, `teal`,
    `blue`, `navy`, `plum`, `burgundy`, `terracotta`, `slate`) with
    automatic light- and dark-mode gradation across UI elements and
    plots, plus nearest-accessible-shade suggestions when custom colours
    fall below 4.5:1 contrast.
  - Added curated bundled typography pairings (`source`, `sans`, and
    `editorial`, using the shipped Source Sans 3 and Source Serif 4
    fonts) featured alongside device fonts (`system`, `arial`,
    `verdana`, `georgia`) in
    [`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md),
    with a Light/Dark preview toggle, inherited switch-button
    typography, and non-breaking short CI labels on mobile.

## metaUI 0.2.0.9022

- In **Outlier diagnostics**, hovering, tapping, or inspecting outlier
  points via keyboard now opens a rich HTML details popover showing the
  formatted source reference (with clickable DOI/URL link and copy
  button), study, effect label, effect size with truncated 95% CI,
  *z*-score, sample size (*N*), and all moderator values; coincident
  outlier points are stacked vertically so every point is individually
  accessible, and the collapsible outlier table includes per-row
  **Details** triggers.

## metaUI 0.2.0.9021

- Updating filters on **Moderation**, **Sample**, **Forest plot**,
  **Publication bias**, **Outlier diagnostics**, or **Bayesian
  sensitivity** now updates only the active tab without eagerly
  refitting all **Summary** models; Summary models fit on demand when
  the visitor opens the Summary tab (or downloads the full workbook or
  reproduction code), with sidebar status indicating *“Summary models
  fit when you open Summary.”* until then.
- Switching to an uncached moderator now clears the inline progress
  banner cleanly and keeps **Update results** responsive, and no-op
  **Update results** clicks no longer discard already-preloaded
  background tabs.

## metaUI 0.2.0.9020

- In the **Sample** table, the **by source** view now displays full
  references (title, citation, DOI/URL link, copy button, and abstract
  when supplied), deduplicated across studies sharing a source.
- Replaced the misleading `▸` study expander in the Sample table with an
  explicit `ref` trigger button opening an accessible floating reference
  popover across effect, study, and source views while keeping `Study`
  and `Source` cells plain text for server-side DataTables search and
  sorting.

## metaUI 0.2.0.9019

- In the **Moderation** forest table, levels with too few studies for a
  reliable 95% CI now use a distinct vertical tick mark with a subtle
  halo (`.metaui-track-bare`) instead of a small outlined diamond,
  keeping them unmistakable from hollow diamonds (95% CI includes zero)
  and individual-effect dots; the legend displays matching glyphs for
  every mark.

## metaUI 0.2.0.9018

- In the **Sample** breakdown, zero-count `(Missing)` entries are no
  longer counted as empty substantive categories in the *“N
  category/categories have no selected effects”* note, while still
  appearing as a dedicated `(Missing)` row whenever selected effects
  have missing values.

## metaUI 0.2.0.9017

- Added `options = list(primary_note = ...)` (and matching JSON
  configuration support) to attach a short display label (such as
  `"as in paper"`) next to `primary_model` across the Summary headline,
  model and equivalence tables, interactive and downloadable forest
  plots, Methods, and exported code prose, without duplicating a default
  model or changing its canonical internal name.

## metaUI 0.2.0.9016

- Added **Selected data (.xlsx)** and **Selected data (.csv)** downloads
  alongside **All data, filters and results (.xlsx)**, exporting only
  the currently selected rows with clean, scale-explicit column headers
  and a clear note distinguishing the selected-rows exports from the
  full workbook.

## metaUI 0.2.0.9015

- Model fitting now displays an inline progress banner with a spinner
  and per-model step updates directly above the results headline
  (replacing the stale-filters notice while an update is running and
  suppressing the duplicate corner notification shell).

## metaUI 0.2.0.9014

- Narrow-screen layout fixes: Publication bias plots no longer overflow
  horizontally after resizing to 390 px, and the Forest plot **Order
  by** control (`study` / `largest` / `smallest`) stays on a single row
  at 390 px.
- **p-curve** point percentage labels now avoid all three curves and
  stagger cleanly so adjacent low-percentage labels do not collide or
  overlap on narrow plots.

## metaUI 0.2.0.9013

- Forest plot CSV downloads now include combined study rows
  (`kind = "Combined study"`) for multi-effect studies, matching the
  interactive forest plot while preserving computed limits and
  truncation notes.

## metaUI 0.2.0.9012

- BibTeX exports now decode common HTML entities (including
  Crossref/Zotero ampersand artifacts and numeric entities) and escape
  unescaped LaTeX special characters (`&`, `%`, `#`, `_`, and unpaired
  or HTML-encoded `$`) in text fields while keeping entry keys,
  `@comment`/`@preamble`/`@string` directives, URL/DOI/cross-reference
  fields, `\url`/`\href` targets, and balanced math spans intact.

## metaUI 0.2.0.9011

- Multi-select filter pickers now open reliably on both Enter and Space,
  and Space toggles the currently focused option cleanly without
  double-toggling or hijacking multi-word typeahead.

## metaUI 0.2.0.9010

- **Copy link** now visibly confirms a successful copy on the button
  (“Copied”) as well as in the screen-reader status region, tries
  synchronous copy fallbacks on plain `http://` origins where the
  Clipboard API is unavailable, and shows a focused, preselected text
  field to copy by hand whenever clipboard access is blocked.

## metaUI 0.2.0.9009

- Methods lists only the package’s default models that an app contains,
  and names the models that estimate the average effect.
- Numbers read more easily: counts and the heterogeneity *Q* use
  thousands separators; the sample overview adds the total sample size
  when sample sizes are mapped (each study counted once, at its largest
  N); the outlier filter’s formula shows the mean to enough decimals
  that it does not read as 0.00; trim-and-fill states when it imputes no
  studies; and leave-one-out shows the decimals needed to check a “now
  includes/excludes” mark against the interval.
- Leave-one-out by source says so throughout: the baseline row reads
  “None (all sources)”, and the download is `leave-one-source-out.csv`
  with a `source` column.

## metaUI 0.2.0.9008

- Correlations fitted on r (`fitting_scale = "r"`) can have intervals
  (such as Wald intervals, symmetric around the estimate) that pass -1
  or 1. The app now shows such confidence and prediction limits
  truncated at -1 or 1 wherever visitors read them (the Summary, the
  model table, the forest plot and its image downloads, moderation,
  leave-one-out and the computation comparison), with a note saying so.
  The workbook, the forest-plot and leave-one-out CSVs keep the computed
  limits, with an `interval_note` column, whenever any row is truncated,
  that marks those rows; and the exported code says that it prints the
  computed limits.

## metaUI 0.2.0.9007

- Visitors no longer see R’s error messages when a model cannot be
  fitted. Known messages are put in plain words, a warning that explains
  the failure is preferred, and any other message becomes a general
  sentence (too few studies or effects, or too little variation, for
  that model). The downloaded workbook keeps R’s messages, and authors
  see them in the app preview and the build checklist.
- The data download is labelled “All data, filters and results (.xlsx)”,
  matching the note that the workbook holds every row, not only the
  selection.

## metaUI 0.2.0.9006

- Exported reproduction code copies only the fitting functions and
  packages its models use. Code that metaUI quotes as data, such as the
  default estimators’ code it uses to recognise renamed models, no
  longer counts, so apps without a P-curve model export no longer
  include
  [`pcurve()`](https://lukaswallrich.github.io/metaUI/reference/pcurve.md)
  or require poibin and stringr (or puniform and weightr without those
  models).

## metaUI 0.2.0.9005

- **Breaking: models are defined with
  [`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md).**
  Each model is one call with ordinary R code that fits it (`fit`,
  captured unevaluated, so shared settings such as
  `correlation_dependent` and helpers in `models.R` resolve in the app)
  and either an extraction preset for intercept-only fits
  (`extract = "rma"` or `"robu"`, with named overrides such as
  `k = mod$k - mod$k0`) or explicit `es`, `LCL`, `UCL`, `k`, `LCL90` and
  `UCL90` expressions. `LCL90 = NA, UCL90 = NA` leaves a model out of
  the equivalence assessment; intervals are never filled in by model
  class.
  [`metaui_default_models()`](https://lukaswallrich.github.io/metaUI/reference/metaui_default_models.md)
  replaces `get_model_tibble()`, and generated apps’ `models.R` lists
  the models as
  [`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
  calls with every extraction field written out and comments in `fit`
  kept where R kept the author’s source
  ([`metaui_model()`](https://lukaswallrich.github.io/metaUI/reference/metaui_model.md)
  and the presets ship in the app’s `analysis.R`, so apps and exported
  scripts still run without metaUI).
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  no longer accepts tables of code strings, and a models file may not
  call other metaUI functions.

## metaUI 0.2.0.9004

- [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  gains `fitting_scale` for `es_type = "COR"`. The default, `"z"`, fits
  Fisher’s z as before and now explains, when it drops correlations of
  exactly -1 or 1, that their z is infinite and that
  `fitting_scale = "r"` keeps them. With `"r"`, the main and moderator
  models fit the correlations as supplied, keeping -1 and 1 and dropping
  only values outside \[-1, 1\] (and, as on any scale, rows without a
  positive variance); the publication-bias analyses stay on Fisher’s z,
  without correlations of -1 or 1, and the app, technical record and
  code export say so.

## metaUI 0.2.0.9003

- [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  and
  [`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md)
  gain the option `prediction_level` (default 95), which sets the level,
  in percent and strictly between 1 and 100, of the prediction intervals
  of the intercept-only metafor models. The Summary, the leave-one-out
  diagnostics, the technical record and the code export use and state
  it; the code export also prints the prediction intervals and checks
  them against the app.

## metaUI 0.2.0.9002

- The build checklist flags a custom primary model that gives the same
  estimate and interval as another effect-level model, such as the
  default multilevel model, since every update then fits the same model
  twice.

## metaUI 0.2.0.9001

- The Sample table labels the mapped p-value column “p” rather than
  “Reported p”, since authors may have computed the p-values themselves.

## metaUI 0.2.0.9000

- Apps with custom models open on results fitted at build, as apps with
  the package’s models do.
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  gains `options = list(opening_results = FALSE)`, which fits the
  default selection afresh for each visitor instead, for models that
  draw random numbers or read data that can change; static sites built
  with it have no saved Summary. Custom models still default to no
  per-visitor cache (`fit_cache_entries = 0`).
- A models table made only of unchanged rows of the default models or
  their one-effect-per-study variant, such as a selection of them, keeps
  the package-model defaults.
- The documentation and the build checklist suggest custom
  `interval_type` labels that state their coverage, such as “95%
  confidence interval”, since the app shows them as written; the
  suggested “Confidence interval” left the Summary headline without one.
  The checklist names custom models whose label states no coverage.

## metaUI 0.2.0

This release consolidates all changes since 0.1.1, including the
unreleased 0.1.2 development versions.

### Breaking changes

- Packages used only by generated apps (`clubSandwich`, `DT`, `ggplot2`,
  `meta`, `plotly`, `puniform`, `readxl`, `robumeta`, `shinycssloaders`,
  `shinyjs`, `weightr`, `writexl`, and `zcurve`) moved from `Imports` to
  `Suggests`.
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  checks them up front and prints the install command for any that are
  missing.
- [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  and
  [`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md)
  protect hand edits to generated apps. Building again into a folder
  that holds an earlier build replaces it when none of the generated
  files has been edited since (recorded in `.metaui-generated.json`);
  otherwise the build stops and names the edited files. Any other
  nonempty folder is refused. With `overwrite = TRUE`, generated files
  (including `www/metaui.css` and `www/metaui.js`) are replaced, edited
  or not, while unrelated files are kept.
- Generated apps verify their dependencies at startup and record build
  versions in `dependencies.csv`, but no longer install packages
  automatically.
- [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  enforces effect-size and variance-scale contracts: `COR` takes r-scale
  variances (transformed once to Fisher’s *z* with delta-method
  variance), `ZCOR` takes Fisher-*z* variances (not transformed twice),
  and directional bias models require an explicit `direction`
  (`"positive"` or `"negative"`). `variance_scale` follows from
  `es_type` and may be left out. For correlations with mapped sample
  sizes,
  [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  checks the variances against (1 − *r*²)²/(*N* − 1) and 1/(*N* − 3) and
  warns when they look like the other scale, or when too few rows have
  *N* for the check; stating `variance_scale` confirms the scale and
  silences the warning.
- Multilevel models nest effects within genuine per-effect IDs (`es_id`,
  defaulting to input row numbers); display labels may repeat. Summed
  sample sizes are no longer inferred.
- Generated apps no longer use `shinyBS` or `waffle`, and `metaUI` no
  longer depends on `forcats`, `psych`, or `bayesmeta`. Filter help uses
  accessible inline disclosures, and categorical breakdowns use inline
  count bars.
- Study-level aggregation for bias models, the opt-in Bayesian model,
  and combined forest-plot rows now defaults to unweighted study
  averages with correlated sampling variances (Borenstein et al., 2009;
  `metafor::aggregate.escalc(..., weighted = FALSE)`) instead of
  inverse-covariance GLS. Choose `"unweighted"` (default), `"gls"`, or
  `"first"` via `options = list(aggregation_method = ...)` in
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  or
  [`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md).
  The legacy `"aggregate"` method name has been removed.
- The Barroso et al. (2021) CSV (`inst/extdata/barroso2021.csv`), whose
  redistribution terms could not be verified, has been replaced with a
  stub pointing to the bundled licensed examples (`coles2019.csv` and
  `inst/examples/dannheim`).

### New features

- **Odds and risk ratios:**
  [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  supports `es_type = "OR"` and `"RR"`, from log ratios with log-scale
  variances or 2x2 counts (`counts`, converted with
  [`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)).
  Double-zero tables are excluded by default (`double_zero = "exclude"`,
  following the Cochrane Handbook) or kept with `double_zero = "keep"`.
  Models fit on the log scale; estimates, intervals, plots, equivalence
  bounds (*x* vs 1/*x* and *x*), and forest exports display ratios on
  log axes, while slopes, variances, and Egger’s test remain on the log
  scale and are labelled as such. Count columns are editable in
  downloaded workbooks and recomputed on upload.
- **Static (serverless) website export (experimental):**
  `generate_shiny(static_folder = ...)`, JSON `static_folder`, and
  [`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
  publish generated apps as static `shinylive`/webR sites that run in
  the visitor’s browser without a Shiny server. Precomputed Summary
  results appear immediately while webR loads; selection links,
  downloads, and mobile layout work inside the static frame;
  `include_sources = TRUE` bundles copyleft source archives for deposits
  such as Zenodo. Every visitor downloads the full dataset and app code,
  so publish only shareable material; with `overwrite = TRUE`, the
  static site folder is deleted and rewritten. Requires the suggested
  `shinylive` package.
- **Headless JSON builds
  ([`build_app()`](https://lukaswallrich.github.io/metaUI/reference/build_app.md)):**
  Create apps from a versioned JSON configuration
  (`inst/examples/config.schema.json`). Schema version 2 adds
  alternative effect-size computations, Bayesian analysis, build-time
  `study_info`, and 2x2 `counts` / `double_zero`; both versions support
  `design`, `primary_model`, `static_folder`, `eff_size_type_label`,
  `filter_popups`, `options`, and `about`.
- **Author checklist and preview
  ([`preview_app()`](https://lukaswallrich.github.io/metaUI/reference/preview_app.md)):**
  After each build,
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  lists what to check before publishing: analyses that cannot run (no
  expected direction, models failing on the full data), a missing
  primary model, introduction, citation or contact, study labels that
  look like ID numbers, effects left out, filters with one value, many
  missing values or single-study categories, unmapped columns that
  visitors can download, and defaults worth confirming.
  [`preview_app()`](https://lukaswallrich.github.io/metaUI/reference/preview_app.md)
  runs the app with the same notes beside the parts concerned and a
  switch that shows where each text is set; published apps never show
  them.
- **Author design helper
  ([`design_app()`](https://lukaswallrich.github.io/metaUI/reference/design_app.md),
  [`app_design()`](https://lukaswallrich.github.io/metaUI/reference/app_design.md)):**
  Preview WCAG AA contrast-checked colour palettes, fonts (including
  bundled open-licensed subsets of Source Sans 3 and Source Serif 4,
  renamed metaUI Sans and metaUI Serif as their licence requires), text
  size, spacing, and corner radii, and pass them via
  `generate_shiny(design = ...)` or JSON `design`. Apps in the default
  design also follow dark mode (`prefers-color-scheme: dark` or
  `data-theme="dark"`), including dark server-rendered plots.
- **Primary model declaration:** Pass `primary_model` to
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  or JSON configs to lead the Summary and Forest plot with the authors’
  primary analysis and label other estimators as explorations. If the
  primary model cannot be estimated for a selection, the app reports why
  and never substitutes another model.
- **Opt-in Bayesian analysis by grid quadrature:** Enable a study-level
  normal-normal model
  (`bayesian = list(enabled = TRUE, tau_scale = ...)`) with a flat mean
  prior, half-normal heterogeneity prior (default scale 0.5 for SMD and
  log OR/RR, 0.25 for Fisher’s *z*), posterior medians, 95% central
  credible intervals, and half/double prior sensitivity. Computed
  directly via 2,000-point grid quadrature over between-study SD (no
  `bayesmeta` required, sub-second even at 646 studies natively and in
  webR, no default study cap; `validation/bayesian-grid.md`).
- **Leave-one-out influence diagnostics:** Under **Outlier
  diagnostics**, visitors can inspect the average effect leaving out
  each study (or source, when `article_label` is provided) in turn, with
  changes in standard errors, flags when the CI crosses the null or the
  estimate crosses a chosen equivalence bound, CSV export, fast WLS
  updates for large selections, and automatic or on-demand full refits
  reporting changes in the prediction interval or τ
  (`validation/leave-one-out.md`).
- **Reproducible code export:** Visitors can download a standalone R
  script or Quarto (`.qmd`) file that reproduces the applied selection
  (filters, missing-value choices, effect computation, and equivalence
  bound) and Summary model rows from the downloaded workbook without
  `metaUI`, recording package versions (with an optional commented-out
  `groundhog` call) and comparing reproduced values against the app
  (`validation/code-export.md`).
- **Study details
  ([`fetch_study_metadata()`](https://lukaswallrich.github.io/metaUI/reference/fetch_study_metadata.md),
  `study_info`):** Look up Crossref/OpenAlex metadata from DOIs at build
  time (with CSV caching and open-licence filtering for abstracts) or
  supply your own table via `study_info`. Studies in the Sample table
  expand to show APA-formatted references (with copy buttons), DOI
  links, and permitted abstracts, and visitors can download selected
  references as `.txt`, `.bib`, or `.xlsx`. Generated apps never query
  external services.
- **Alternative effect-size computations:** Supply up to five
  author-defined computations via `prepare_data(alternatives = ...)`,
  compared on a dedicated tab with shared effect identities, provenance,
  and workbook/link restoration.
- **Practical equivalence assessment:** Visitors can enter a symmetric
  smallest effect size of interest on the displayed scale (no default)
  to assess each model’s 90% interval (matching two one-sided tests at
  .05 for frequentist intervals, or at least 90% posterior probability
  within the bounds for Bayesian credible intervals; custom models can
  supply `LCL90` and `UCL90`) without refitting; bounds are recorded in
  workbooks and shareable links.
- **Shareable selection links:** Short, readable, build-validated query
  links (`?metaui=...`) restore filters, missing-value choices,
  computation, and equivalence bound. Links made for earlier data
  versions still apply as far as they fit and report what changed.
- **Forest plot pagination and exports:** Interactive paginated forest
  table (50 studies per page, expandable multi-effect studies, Find a
  study search, sorting by name or estimate) paired with multi-page PDF
  (`max_forest_plot_rows`, default 60 effects per page, with plain-PDF
  fallback when Cairo cannot load), current-page PNG, and full CSV
  downloads.
- **Additional authoring options:**
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  gains `options` (`intro`, `shiny_theme`, `max_forest_plot_rows`,
  `selection_list_threshold`, `correlation_dependent`,
  `aggregation_method`, `fit_cache_entries`) and validates them up
  front. Without `eff_size_type_label`, SMD apps are labelled
  “Standardized mean difference” rather than “SMD”.
  [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  turns text and logical filter columns into categories (alphabetical
  levels; make them factors first for another order), and gains
  `arrange_filters`, `categorical_filters`, `es_id`, `counts`,
  `double_zero`, and HTML entity decoding (`&amp;`, `&#8211;`, etc.).
  Apps can be built without any filters or moderators. Custom models can
  supply `interval_type`, `LCL90`/`UCL90`, and `description`.

### Statistical improvements

- **Unweighted study-level aggregation and GLS diagnostics:** Bias
  models, the opt-in Bayesian model, and combined forest-plot rows
  default to unweighted study averages with correlated sampling
  variances (`options$aggregation_method = "unweighted"`, matching
  `metafor::aggregate.escalc(..., weighted = FALSE)`), avoiding negative
  weights and attenuation bias under within-study heterogeneity. Authors
  opting into `options$aggregation_method = "gls"` receive build-time
  warnings, `validation.json` diagnostics, and notes for visitors in
  Methods and the Forest plot whenever negative GLS weights occur.
  Numeric study IDs now sort numerically in the Forest plot and study
  search. Univariate ML/REML helpers retry once with damped Fisher
  scoring on convergence failure, and leave-one-out shortcuts reject
  trim-and-fill fits even when zero studies are imputed.
- **Correlated and hierarchical effects (CHE) default multilevel
  model:** The default multilevel model correlates sampling errors
  within studies at `options$correlation_dependent` (default 0.6) via
  [`metafor::vcalc()`](https://wviechtb.github.io/metafor/reference/vcalc.html),
  matching the within-study correlation used for study-level aggregation
  and RVE. Multilevel *t* tests use containment degrees of freedom
  (`dfs = "contain"`), and RVE uses Tipton’s (2015) small-sample
  correction (`small = TRUE`, flagging df \< 4).
- **One effect per study default:** When every study has a single
  effect,
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
  defaults to a single standard random-effects model
  ([`metafor::rma.uni`](https://wviechtb.github.io/metafor/reference/rma.uni.html),
  REML, Hartung-Knapp interval;
  `metaui_default_models(one_effect_per_study = TRUE)`), replacing the
  multilevel/RVE pair and refusing uploads with multiple effects per
  study. Pass `models = metaui_default_models()` to retain the
  multilevel/RVE pair.
- **Dependent-effect moderator tests:** Moderator models extend the
  primary
  [`metafor::rma.mv`](https://wviechtb.github.io/metafor/reference/rma.mv.html)
  model (or default CHE model) with cluster-robust CR2 standard errors
  (`clubSandwich`) and a fast equivalent HTZ omnibus test (sub-second on
  33 categories / 2,628 effects). Single-study categories and categories
  below 4 small-sample df omit unstable intervals; single-study
  categories are excluded from the omnibus test; numeric moderators
  require at least three studies; one-effect-per-study selections use
  REML with Hartung-Knapp intervals. Missing/excluded moderator values
  are dropped before testing rather than tested as a level.
- **Heterogeneity and prediction intervals:** Intercept-only `metafor`
  models report 95% prediction intervals (`PI_LCL`, `PI_UCL`).
  Heterogeneity reports *I*² (using the CHE sampling covariance, split
  between and within studies where identified), τ, and plain caveats on
  *Q* test power and *I*² interpretation.
- **Publication bias refinements:** Generated apps use `metafor` for
  trim-and-fill (reporting observed-study *k* and imputed count, noting
  when filling moves estimates away from the null), funnel plots, and
  Egger’s test (`meta` is only needed when author model code calls it).
  The Summary marks the conditional PET-PEESE estimate (Stanley &
  Doucouliagos, 2014; Stanley, 2017). P-curve runs on Fisher’s *z* for
  correlations and log ratios for OR/RR (effect estimation stays
  SMD-only and rejects negative estimates instead of flipping their
  sign).

### Generated app interface and accessibility

- **Redesigned visitor interface:** Generated apps open directly on
  build-time precomputed results (`opening_results.rds`, invalidated
  automatically if app files or R/model package versions change) with
  **Update results** quiet until filters change. The Summary leads with
  one headline sentence and draws all model intervals as diamonds on a
  shared axis (clipping extreme broken intervals with edge arrows so
  other rows stay readable).
- **Phone and mobile support:** Filters collapse behind a toggle on
  phones, wide tables reflow into labelled cards, forest labels wrap,
  plots scale to fit, and static previews render at phone width.
- **Sample and Outlier views:** Sample tables switch between one row per
  effect, study, or source, showing effect-size ranges rather than
  averages for grouped rows; breakdowns preserve author factor ordering
  and keep `(Missing)` distinct. Outlier diagnostics show an interactive
  histogram with 1.5 IQR points and an accessible table of flagged
  effects with *N*, 95% CI, and *z*.
- **Workbooks and uploads:** Downloaded workbooks lead with an
  `instructions` sheet marking Edit, Derived, Fixed, and Other columns.
  Uploads validate sheets and types by row, recompute derived columns
  (including 2x2 counts and z-scores), number added effect IDs, keep
  ordered factors and leading/trailing whitespace, widen full-extent
  ranges outward to keep added extreme values, restore saved equivalence
  bounds, and clear cached fits.
- **Accessibility:** WCAG AA contrast, single top-level heading, skip
  link, keyboard-accessible dual-handle sliders with typed range
  editing, accessible names on pickers/inputs/iframes, descriptive plot
  alt text, and screen-reader status announcements.

### Performance

- **Dense vs sparse multilevel fits:** Multilevel and moderator fits use
  dense matrices up to 250 effects (2–10x faster on small datasets
  natively and in webR) and sparse matrices above 250 effects (20x
  faster at 2,600 effects), with identical estimates.
- **Single-threaded BLAS:** Generated apps set BLAS to one thread via
  `RhpcBLASctl` when installed on a server (avoiding ~60x OpenBLAS
  contention slowdowns); build-time precomputation restores the author’s
  BLAS setting afterwards.
- **Fit caching and background tabs:** Compatible fits are reused across
  diagnostics and cached per session (up to 3 entries for default
  models; 0 by default for custom models). After each update, remaining
  tabs pre-render one at a time in the background; moderator tests for
  the default selection are saved at build time.
- **P-curve deduplication:** Identical noncentrality solves in
  [`pcurve()`](https://lukaswallrich.github.io/metaUI/reference/pcurve.md)
  are deduplicated without changing results.

### Bug fixes

- [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  reads CSV headers as written, so `"Study ID"` maps directly; mappings
  written for R’s syntactic names (`"Study.ID"`) still work. It always
  returns a tibble, and leaves out 2x2 tables with an empty group
  instead of giving them a continuity-corrected ratio.
- Categorical moderators use treatment coding whatever the session’s
  `options(contrasts = ...)`, so each category’s estimate is its own.
- A custom primary model’s headline names the interval its authors
  declared (such as an 80% confidence interval) instead of calling it
  95%; prediction intervals are requested at 95%.
- Building an app no longer leaves `shiny` and `dplyr` attached to the
  author’s session.
  [`export_static()`](https://lukaswallrich.github.io/metaUI/reference/export_static.md)
  keeps the previous site until the new export is complete, and names
  files in the app folder that metaUI did not write, since they are
  published too.
- Generated apps need `ggplot2` 3.5.0 or later; the build and the app’s
  startup check say so.
- The bundled font subsets are renamed “metaUI Sans” and “metaUI Serif”,
  as the SIL Open Font License requires for modified versions of fonts
  with a reserved name.
- Fixed
  [`prepare_data()`](https://lukaswallrich.github.io/metaUI/reference/prepare_data.md)
  handling of `na.rm = TRUE` (ignores unmapped columns),
  `arrange_filters = "alphabetical"` (sorts by label), `NULL` optional
  mapping arguments (`url`, `article_label`, `es_label`), DOI
  prefix/whitespace normalisation, and non-ASCII/punctuation filter
  labels.
- Fixed
  [`se.from.p()`](https://lukaswallrich.github.io/metaUI/reference/se.from.p.md)
  handling of `NA` inputs and inverted CIs for negative effect sizes,
  [`pcurve()`](https://lukaswallrich.github.io/metaUI/reference/pcurve.md)
  restoration of graphical `par(mar)` and global options, and
  `metaUI_parse_crossref()` / `metaUI_normalise_doi()` edge cases.
- Fixed
  [`create_about()`](https://lukaswallrich.github.io/metaUI/reference/create_about.md)
  handling of custom `list_packages` character vectors (including 1–2
  packages) and `NULL` metadata fields, added input guards in
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md),
  and handled equal-SE selections cleanly in Egger’s test.
- Eliminated temporary-file leaks in code export and app warm-up.
- Fixed forest PDF clipping of top summary diamonds, non-converging
  funnel/Egger error handling, single-effect and empty-selection
  messaging, double-escaping on the leave-one-out refit button, and
  Reset behaviour after uploads.
- Corrected the `Effect computations` comparison table formatting to
  match the Summary and Bayesian sensitivity tables.

### Examples and testing

- Added the CC-BY-4.0 Dannheim et al. (2025) mental-health example
  (`inst/examples/dannheim`) with a verified source-reference
  REML/Hartung-Knapp model, a synthetic correlation example
  (`inst/examples/correlations`), and updated
  `inst/extdata/coles2019.csv` with the `paq` outcome-type column.
- Expanded automated tests to over 2,600 assertions covering statistical
  contracts against `metafor`, headless server tests, static export, and
  Chromium browser smoke checks on Linux, macOS, and Windows.

## metaUI 0.1.1

- Fixed issue where k was not displayed for moderators with spaces in
  names
- Simplified implementation of
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md) -
  it is now always saved, either to provided path or to temporary files,
  and launched from file. This should increase robustness. Also, removed
  unnecessary `app.R` so that `globals.R` does not need to be called
  explicitly.
- Added a `NEWS.md` file to track changes to the package.
- Added explicit option to include or exclude NAs on filters and report
  NA share in Sample descriptives
- Added `Reset` button to reset all filters
- Added option to add popups to filter, by specifying `filter_popups` in
  [`generate_shiny()`](https://lukaswallrich.github.io/metaUI/reference/generate_shiny.md)
