# Build the two app files that depend on the author's data and presentation choices.
# labels_and_options.R holds text and settings. ui.R lays out the selected controls
# and tabs. The session logic lives in inst/template_code/server.R as ordinary R.

labels_and_options <- function(
    dataset_name, correlation = .6, primary_model = NULL, primary_note = NULL,
    bayesian = FALSE, scale = "SMD", custom_models = FALSE,
    model_descriptions = character(), model_codes = character(),
    effects = NA, studies = NA, strip = "", citation = "", intro = "",
    random_default = FALSE, aggregation = "unweighted", prediction_level = 95,
    defaults = NULL, multi_effect = TRUE, builtin_weightfunct = TRUE) {
  forest_combined_code <- if (multi_effect) {
    'paste0(" Combined rows show ", if (aggregation_method[1] == "first") "the first selected effect from each study." else if (aggregation_method[1] == "gls") "inverse-covariance GLS study-level averages; with correlated effects of unequal precision they can assign negative weights and lie outside a study&rsquo;s observed effects." else "unweighted study-level averages (Borenstein et al., 2009).")'
  } else '""'
  glue::glue('

      # Study-level aggregation: "unweighted" (Borenstein et al., 2009), "gls", or "first"
      aggregation_method <- {paste(deparse(aggregation), collapse = "")}
      correlation_dependent <- {correlation}
      # Level (%) of the prediction intervals of intercept-only metafor models
      prediction_level <- {prediction_level}

      ci_width <- "95%"

      # Name of the authors\' primary model, exactly as in models.R, or NULL for none.
      # It is shown first; other rows are labelled explorations. Never substituted.
      primary_model <- {if (is.null(primary_model)) "NULL" else paste(deparse(primary_model), collapse = "")}
      # Optional short display note shown next to primary_model (e.g. "as in paper"), or NULL.
      primary_note <- {if (is.null(primary_note)) "NULL" else paste(deparse(primary_note), collapse = "")}

      # Fixed texts
      # Optional introduction shown under the title; leave empty for none.
      welcome_text <- HTML({paste(deparse(intro), collapse = "\n")})
      # Names the download files; the title shown in the app is set in ui.R.
      dataset_name <- {paste(deparse(as.character(dataset_name)), collapse = "\n")}
      not_analysed <- HTML(paste0("<p class=\'metaui-empty-title\'>{effects} effects from {studies} studies</p>", {paste(deparse(strip), collapse = "\n")}, "<p class=\'metaui-fitting\'>Each dot is one effect. Fitting the models&hellip;</p>", {paste(deparse(if (nzchar(citation)) paste0("<p class=\'metaui-note\'>", citation, "</p>") else ""), collapse = "\n")}))

      fitting_note <- HTML("<p class=\'metaui-fitting\'>Fitting the models&hellip;</p>")

      summary_overview_main <- HTML("<h3>Selected sample</h3>")
      summary_table_main <- HTML("<h3>Effect size estimates</h3>")
       # Confidence level needs to be changed in all entries in models.R if you want to adjust it
      summary_table_notes <- HTML(paste0("<p>", ci_width, " confidence interval coverage depends on each model\\\'s assumptions.{if (bayesian) " Bayesian rows show 95% central credible intervals." else ""}</p>"))
      model_help <- HTML("{metaUI_default_model_help(random_default, bayesian, defaults, primary_model, primary_note, builtin_weightfunct)}{metaUI_custom_model_help(custom_models, model_descriptions, primary_model, primary_note, model_codes)}")

      sample_overview_main <- HTML("<h3>Sample breakdown</h3>")
      sample_table <- HTML("<h3>Effects and studies</h3>")
      study_details_hint <- HTML("<p class=\'metaui-note\'>Select <span class=\'metaui-ref-hint-icon\' aria-hidden=\'true\'><svg viewBox=\'0 0 16 16\' fill=\'currentColor\' focusable=\'false\'><path d=\'M1.6 9.6C1.6 6.3 3.2 4.2 6.2 3.4l.5 1.2C5.1 5.2 4.4 6.1 4.3 7a2.6 2.6 0 1 1-2.7 2.6z\'/><path d=\'M8.6 9.6c0-3.3 1.6-5.4 4.6-6.2l.5 1.2c-1.6.6-2.3 1.5-2.4 2.4a2.6 2.6 0 1 1-2.7 2.6z\'/></svg></span><span class=\'sr-only\'>the quote mark</span> on any row to view or copy its full reference.</p>")
      sample_moderation_main <- HTML("<h3>Single-moderator tests</h3>")
      sample_moderation_notes <- HTML("<p class=\'metaui-note\'>Exploratory single-moderator tests with no multiple-testing adjustment; correlations between moderators are ignored.{if (random_default) "" else " Overall tests use HTZ small-sample corrections across categories with at least two studies, and categories with fewer than 4 degrees of freedom omit intervals."} <i>k</i> is the number of effects.</p>")

      qrppb_main <- HTML("<h3>Publication bias and selective reporting</h3><p class=\'metaui-note\'>Exploratory small-study and selection diagnostics. Non-significant results do not rule out bias, as these tests often have low power.</p>")
      funnel_main <- HTML("<h4>Funnel plot{if (multi_effect) " (study-level)" else ""}</h4>")

      eggers_main <- HTML("<h4>Egger\'s test of funnel plot asymmetry</h4>")

      pcurve_main <- HTML("<h4>P-curve</h4>")

      zcurve_main <- HTML("<h4>Z-curve</h4>")

      diagnostics_main <- HTML("<h3>Distribution of effect sizes</h3><p class=\'metaui-note metaui-outlier-help\'>Dots mark effects more than 1.5 interquartile ranges (IQR) beyond the middle 50%. Use <kbd>&#8592;</kbd> <kbd>&#8594;</kbd> to step between effects and <kbd>Esc</kbd> to close.</p>")
      diagnostics_het <- HTML("<h3>Heterogeneity</h3>")

      forest_note <- HTML(paste0("<p class=\'metaui-note\'>Effects show observed values with unshrunk normal 95% sampling intervals.",
        {forest_combined_code},
        "<span class=\'metaui-forest-numbering\'> Effect numbering follows the full dataset.</span>{if (scale == "ZCOR") " Correlations are shown as r; the CSV export also includes fitting-scale values." else if (scale %in% c("OR", "RR")) " Ratios use a log axis around 1; the CSV export also includes log values." else ""}</p>"))
      zscore_help <- tagList(HTML("<p class=\'metaui-help-text\'>Calculated as (effect \\u2212 mean) / SD across the full dataset on the fitting scale. This is a descriptive standardization, not a model-based outlier test.</p>"), uiOutput("distribution_note"))
      # Result tabs show not_analysed until the first analysis has finished. A tab with
      # precomputed content (opening = TRUE) shows it from the first paint instead.
      # Only the Summary tab carries the strip of effects, so the page holds it once.
      results_panel <- function(..., opening = FALSE, placeholder = fitting_note) if (opening) tagList(...) else tagList(
        conditionalPanel("!output.metaui_ready", div(class = "metaui-empty", role = "status", placeholder)),
        conditionalPanel("output.metaui_ready && output.no_effects", div(class = \'metaui-empty\', role = \'status\', p(class = \'metaui-empty-title\', \'No effects match this selection\'), p(\'Adjust or reset the filters to include effects.\'))),
        conditionalPanel("output.metaui_ready && !output.no_effects", ...))
      data_help <- HTML("<p class=\'metaui-help-text\'>To reanalyze edited data, modify a downloaded full workbook (see its <i>instructions</i> sheet) and upload it here.{if (bayesian) " Downloading the full workbook also runs two prior-sensitivity fits, so it may take a moment." else ""}</p><p class=\'metaui-help-text\'>The R script and Quarto file reproduce the Summary models from that full workbook, but not the plots or diagnostic tabs.</p>")


  ')
}

# Write plain R values once per app. The server reads these settings from
# labels_and_options.R, so its source is identical for every dataset and design.
server_settings <- function(opts) {
  design <- opts$design
  light <- if (is.null(design)) {
    metaUI_plot_colours(shade = "#f0f2f4")
  } else {
    mix <- function(weight) design_mix(design$text, design$surface, weight)
    metaUI_plot_colours(accent = design$accent, ink = design$text, grid = mix(.14),
      background = design$surface, slate = mix(.75), shade = mix(.07),
      bars = mix(.32), attention = design$accent)
  }
  dark <- light
  if (is.null(design) || design_supports_dark(design)) {
    tokens <- if (is.null(design)) c(accent = "#6cc4a1", attention = "#f0a765") else design_dark_tokens(design$accent)
    dark <- metaUI_plot_colours(accent = tokens[["accent"]], ink = "#e3e7ea",
      grid = "#2c333a", background = "#191c20", slate = "#a1acb6",
      shade = "#23292f", bars = "#5f6a75", attention = tokens[["attention"]])
  }
  settings <- list(
    selection_list_threshold = opts$selection_list_threshold,
    max_forest_plot_rows = opts$max_forest_plot_rows,
    fit_cache_entries = opts$fit_cache_entries,
    bayesian = opts$bayesian,
    forestmap = opts$forestmap,
    known_interval_models = opts$known_interval_models
  )
  assignment <- function(name, value) {
    lines <- deparse(value, width.cutoff = 90)
    lines[1] <- paste(name, "<-", lines[1])
    lines
  }
  c("# Server settings and plot colours",
    assignment("metaUI_server_options", settings),
    assignment("plot_colours", light),
    if (identical(light, dark)) "plot_colours_dark <- plot_colours" else
      assignment("plot_colours_dark", dark))
}

# Methods' entries for the package's models that this app uses (`present`: their names; NULL for all of them).
# With one effect per study, the standard random-effects model replaces the multilevel model and RVE.
metaUI_default_model_help <- function(random_default = FALSE, bayesian = FALSE, present = NULL, primary_model = NULL, primary_note = NULL, builtin_weightfunct = TRUE) {
  if (is.null(present)) present <- c(if (random_default) "Random-Effects Model" else c("Random-Effects Multilevel Model", "Robust Variance Estimation"),
    "Trim-and-fill", "P-uniform star", "Precision Effect Test")
  entries <- c(
    "Random-Effects Model" = paste0("<dt>Random-Effects Model</dt><dd>What is the average effect if true effects differ between studies? One effect per study. ",
      "<span class='metaui-spec'>metafor::rma.uni, REML; Hartung-Knapp interval.</span></dd>"),
    "Random-Effects Multilevel Model" = paste0("<dt>Random-Effects Multilevel Model</dt><dd>What is the average effect if true effects differ both between and within studies? ",
      "<span class='metaui-spec'>metafor::rma.mv, REML (correlated and hierarchical effects using &rho; above); <i>t</i>-based intervals with containment degrees of freedom.</span></dd>"),
    "Robust Variance Estimation" = paste0("<dt>Robust Variance Estimation</dt><dd>What is the average effect allowing for unknown correlations between effects from the same study? ",
      "<span class='metaui-spec'>Correlated-effects weights (using &rho; above) and the small-sample correction of Tipton (2015), computed one study at a time with the estimates of robumeta::robu.</span></dd>"),
    "Trim-and-fill" = "<dt>Trim-and-fill</dt><dd>What would the average be if the funnel plot were symmetric? Imputes mirror-image studies on the sparse side (chosen from Egger&rsquo;s test sign). Asymmetry can have causes other than publication bias. <span class='metaui-spec'>Duval-Tweedie L0 estimator with common-effect trimming; random-effects model (ML) with Hartung-Knapp intervals.</span></dd>",
    "P-uniform star" = paste0("<dt>P-uniform* and the Hedges-Vevea selection model</dt><dd>What would the average effect be under a model where significant results in the expected direction are more likely to be published? Requires a declared expected direction. <span class='metaui-spec'>P-uniform* (ML), matching puniform::puni_star; the Vevea-Hedges step-function model with one step at one-sided <i>p</i> = .025 and random effects (ML), matching weightr::weightfunct",
      if (isTRUE(builtin_weightfunct)) "; when fitted by metaUI_weightfunct_fit(), a fit whose optimisation fails, whose Hessian is not positive definite, or whose selection weight reaches its bound is not shown" else "",
      ".</span></dd>"),
    "Precision Effect Test" = "<dt>Precision Effect Test (PET); PEESE</dt><dd>What average effect would a study with no sampling error show? <span class='metaui-spec'>Weighted regressions of study-level effects on standard error (PET) or variance (PEESE); the intercept is reported.</span> Conditional PET-PEESE (<a href='https://doi.org/10.1002/jrsm.1095'>Stanley &amp; Doucouliagos, 2014</a>; <a href='https://doi.org/10.1177/1948550617693062'>Stanley, 2017</a>) selects PEESE when PET&rsquo;s intercept differs from zero (<i>p</i> &lt; .10, one-sided if direction is stated, else two-sided), and PET otherwise. Performs poorly with few studies, uniformly small studies, or high heterogeneity.</dd>",
    "Bayesian" = "<dt>Bayesian normal-normal model</dt><dd>What is the average effect given the studies and a stated prior on heterogeneity? <span class='metaui-spec'>One combined effect per study; flat prior on the mean and half-normal prior on the between-study SD (scale on the Bayesian sensitivity tab). Posterior median and central 95% credible interval via 2,000-point numerical integration.</span></dd>")
  # P-uniform* shares its entry with the Hedges-Vevea model, and PET with PEESE.
  covers <- list("P-uniform star" = c("P-uniform star", "Hedges-Vevea Selection Model"), "Precision Effect Test" = c("Precision Effect Test", "Precision Effect Estimate using Standard Error"))
  shown <- c(Filter(function(name) any((if (name %in% names(covers)) covers[[name]] else name) %in% present), setdiff(names(entries), "Bayesian")), if (bayesian) "Bayesian")
  if (!is.null(primary_model) && !is.null(primary_note) && nzchar(primary_note)) {
    esc <- function(x) gsub("\\\\", "&#92;", htmltools::htmlEscape(x, attribute = TRUE))
    note_tag <- paste0(" <span class='metaui-primary-note'>(", esc(primary_note), ")</span>")
    if ("P-uniform star" %in% shown && primary_model == "P-uniform star" && "P-uniform star" %in% present) {
      entries["P-uniform star"] <- sub("P-uniform*", paste0("P-uniform*", note_tag), entries["P-uniform star"], fixed = TRUE)
    } else if ("P-uniform star" %in% shown && primary_model == "Hedges-Vevea Selection Model" && "Hedges-Vevea Selection Model" %in% present) {
      entries["P-uniform star"] <- sub("</dt>", paste0(note_tag, "</dt>"), entries["P-uniform star"], fixed = TRUE)
    } else if ("Precision Effect Test" %in% shown && primary_model == "Precision Effect Test" && "Precision Effect Test" %in% present) {
      entries["Precision Effect Test"] <- sub("Precision Effect Test (PET)", paste0("Precision Effect Test (PET)", note_tag), entries["Precision Effect Test"], fixed = TRUE)
    } else if ("Precision Effect Test" %in% shown && primary_model == "Precision Effect Estimate using Standard Error" && "Precision Effect Estimate using Standard Error" %in% present) {
      entries["Precision Effect Test"] <- sub("</dt>", paste0(note_tag, "</dt>"), entries["Precision Effect Test"], fixed = TRUE)
    } else if (primary_model %in% present && primary_model %in% shown) {
      entries[primary_model] <- sub("</dt>", paste0(note_tag, "</dt>"), entries[primary_model], fixed = TRUE)
    } else if ("Bayesian" %in% shown && identical(primary_model, "Bayesian normal-normal model")) {
      entries["Bayesian"] <- sub("</dt>", paste0(note_tag, "</dt>"), entries["Bayesian"], fixed = TRUE)
    }
  }
  if (!length(shown)) return("")
  paste0("<h4>Default models</h4><dl>", paste(entries[shown], collapse = ""), "</dl>")
}

metaUI_custom_model_help <- function(custom_models, descriptions, primary_model = NULL, primary_note = NULL, model_codes = character()) {
  if (!custom_models) return("")
  # Escaped for a double-quoted R string inside labels_and_options.R (escape quotes, backslashes, newlines).
  esc_text <- function(x) gsub("\r?\n", "&#10;", gsub("\\\\", "&#92;", htmltools::htmlEscape(x, attribute = TRUE)))
  has_note <- !is.null(primary_model) && !is.null(primary_note) && nzchar(primary_note)
  note_for <- function(nm) if (has_note && identical(nm, primary_model))
    paste0(" <span class='metaui-primary-note'>(", esc_text(primary_note), ")</span>") else ""
  all_names <- union(names(descriptions), names(model_codes))
  if (!length(all_names)) return("<p>Additional models were added by the authors.</p>")
  items <- vapply(all_names, function(nm) {
    desc <- if (nm %in% names(descriptions) && !is.na(descriptions[[nm]]) && nzchar(trimws(descriptions[[nm]])))
      esc_text(descriptions[[nm]]) else "Added by the authors."
    code_html <- if (nm %in% names(model_codes) && !is.na(model_codes[[nm]]) && nzchar(trimws(model_codes[[nm]])))
      paste0("<details class='metaui-help metaui-model-code'><summary>Show model code</summary><pre><code>", esc_text(model_codes[[nm]]), "</code></pre></details>") else ""
    paste0("<dt>", esc_text(nm), note_for(nm), "</dt><dd>", desc, code_html, "</dd>")
  }, character(1))
  paste0("<h4>Models added by the authors</h4><dl>", paste(items, collapse = ""), "</dl>")
}

# Build calls as R expressions. deparse() quotes labels and choices (including
# backslashes and newlines) once, when writing the editable ui.R file.
generate_ui_filters <- function(data, filter_cols, filter_popups, threshold) {
  if (!length(filter_cols)) return("")
  controls <- lapply(seq_along(filter_cols), function(index) {
    col <- filter_cols[index]
    values <- data[[col]]
    id <- metaUI_filter_id(col)
    name <- sub("^metaUI__filter_", "", col)
    label <- name
    panel <- NULL
    if (name %in% names(filter_popups)) {
      help_id <- paste0("metaui-help-", index)
      button <- tags$button(type = "button", class = "metaui-filter-help",
        `aria-expanded` = "false", `aria-controls` = help_id,
        `aria-label` = paste("Help for", name), "?")
      help <- tags$div(id = help_id, class = "metaui-filter-help-panel", hidden = NA,
        filter_popups[[name]])
      label <- call("tagList", name, call("HTML", as.character(button)))
      panel <- call("HTML", as.character(help))
    }

    missing_toggle <- NULL
    if (is.numeric(values)) {
      control <- call("metaUI_slider_input", id, label, spec = metaUI_slider_spec(values))
      # An upload may introduce missing values even when the original data have none.
      missing_toggle <- call("metaUI_missing_toggle", paste0(id, "_include_NA"), sum(is.na(values)))
    } else if (is.factor(values)) {
      choices <- as.character(stats::na.omit(levels(values)))
      if (length(choices) < threshold) {
        control <- call("checkboxGroupInput", id, label, choices = choices, selected = choices)
      } else {
        control <- bquote(shinyWidgets::pickerInput(.(id), .(label),
          choices = .(choices), selected = .(choices), multiple = TRUE,
          options = list(`actions-box` = TRUE, `dropup-auto` = FALSE,
            `selected-text-format` = "count", `count-selected-text` = "{0} of {1} selected",
            `none-selected-text` = "None selected")))
      }
    } else {
      stop("Filter/moderator variables must be numeric or factors. This check failed first for ", col)
    }
    parts <- list(control, call("metaUI_author_note", paste0("filter:", name)), panel, missing_toggle)
    vapply(Filter(Negate(is.null), parts), function(part) {
      paste(deparse(part, width.cutoff = 88), collapse = "\n          ")
    }, character(1))
  })
  paste0(paste(unlist(controls), collapse = ",\n          "), ",")
}

generate_sample_description_ui <- function(data, filter_cols) {
  if (!length(filter_cols)) return("")
  items <- vapply(filter_cols, function(col) {
    id <- metaUI_filter_id(col)
    name <- metaUI_r_string(sub("^metaUI__filter_", "", col))
    if (is.numeric(data[[col]])) {
      glue::glue('
        div(class = "metaui-breakdown-item", h4({name}),
          div(class = "metaui-breakdown-numeric",
            tableOutput("summary_{id}_table"),
            shinycssloaders::withSpinner(plotOutput("summary_{id}_plot", height = 170))))')
    } else {
      glue::glue('div(class = "metaui-breakdown-item", h4({name}), htmlOutput("summary_{id}_table"))')
    }
  }, character(1))
  paste0('div(class = "metaui-breakdowns",\n', paste(items, collapse = ",\n"), "),")
}

# A string as R source, for labels written into generated code.
metaUI_r_string <- function(x) paste(deparse(as.character(x)), collapse = "")

generate_moderator_selection <- function(filter_cols) {
  choices <- stats::setNames(filter_cols, sub("^metaUI__filter_", "", filter_cols))
  glue::glue('
    selectInput("moderator", "Moderator",
      choices = {paste(deparse(choices), collapse = "\n")},
      selected = {metaUI_r_string(filter_cols[1])}
    )')
}

metaUI_asset_version <- function(file) substr(unname(tools::md5sum(system.file("template_code", file, package = "metaUI"))), 1, 8)

get_favicon_tag <- function(dataset_name) {
  favicon <- paste(readLines(system.file("template_code", "favicon.svg", package = "metaUI")), collapse = "")
  glue::glue('tagList(
    tags$head(tags$link(rel="icon", href="data:image/svg+xml,{utils::URLencode(favicon, reserved = TRUE)}", type="image/svg+xml")),
    tags$span({paste(deparse(dataset_name), collapse = "\n")}))')

}

generate_mod_tab <- function(filter_cols) {
  if (!length(filter_cols)) return("")
  glue::glue('
    tabPanel(
      "Moderation",
      results_panel(
      sample_moderation_main,
      {generate_moderator_selection(filter_cols)},
      uiOutput("moderation_author"),
      uiOutput("moderation_panel"),
      sample_moderation_notes
      )
    ),
    ')
}

generate_ui <- function(data, dataset_name, about, filter_popups, opts = list()) {

  filter_cols <- grep("^metaUI__filter_", names(data), value = TRUE)
  any_filters <- length(filter_cols) > 0L
  # The equivalence bound: symmetric around 0, or for ratios around 1 on the log scale (as R code).
  sesoi_text <- if (metaUI_scale(data$metaUI__es_type[1])$ratio) c('"Smallest ratio of interest, x (bounds 1/x and x):"',
    '"Bounds of 1/x and x are symmetric around 1 on the log scale (e.g., 1.25 gives 0.8 to 1.25). "') else
    c('"Smallest effect size of interest: \\u00b1"', '""')
  sample_note_parts <- c(
    if ("metaUI__article_label" %in% names(data)) "Sources are papers or reports, and studies are the independent samples within them.",
    if ("metaUI__N" %in% names(data) && any(is.finite(data$metaUI__N))) "Total N sums each study\u2019s largest sample size once (studies without N are excluded)."
  )
  sample_note_code <- if (length(sample_note_parts)) paste0("p(class = \"metaui-note\", ", paste(deparse(paste(sample_note_parts, collapse = " ")), collapse = ""), "),") else ""
  sample_jump_code <- if (any_filters) 'tags$p(class = "metaui-note", tags$a(class = "metaui-jump", href = "#metaui_sample_table", "Jump to study table \\u2193")),' else ""
  sesoi_extra_code <- paste0(
    if (!is.null(opts$bayesian)) ', " For Bayesian models, a 90% credible interval inside the bounds reflects at least 90% posterior probability within them (prior-dependent, not TOST)."' else "",
    if (isTRUE(opts$has_custom_models)) ', " Custom model intervals have unknown coverage unless specified by the authors."' else ""
  )
  multi_effect_ui <- anyDuplicated(data$metaUI__study_id) > 0L
  direction_unspecified <- identical(data$metaUI__direction[1], "unspecified")
  primary_calc_label <- names(metaUI_computations(data))[1]
  bias_switch_code <- if (multi_effect_ui) 'p(class = "metaui-note metaui-key metaui-forest-controls", HTML(metaUI_switch("Effect per study", "metaui-bias-effect", c(first = "first", last = "last"), "first"))),' else ""
  pcurve_ui_code <- if (direction_unspecified) {
    'metaUI_author_note("pcurve"),'
  } else {
    paste0(bias_switch_code, 'pcurve_main, metaUI_author_note("pcurve"), uiOutput("pcurve_selection"), uiOutput("pcurve_reading"), div(class = "metaui-scroll metaui-plot", shinycssloaders::withSpinner(plotOutput("pcurve", height = "auto"))), uiOutput("pcurve_notes"),')
  }
  zcurve_switch_code <- if (direction_unspecified) bias_switch_code else ""

  out <- glue::glue('

  fluidPage(lang = "en",
    theme = metaUI_theme("{opts$shiny_theme}"),
    # The version in each address makes browsers fetch a changed file rather than reuse a cached one.
    tags$head(tags$link(rel = "stylesheet", href = "metaui.css?v={metaUI_asset_version("metaui.css")}"), tags$script(src = "metaui.js?v={metaUI_asset_version("metaui.js")}")),
    {if (!is.null(opts$design)) if (design_supports_dark(opts$design)) \'tags$head(tags$link(rel = "stylesheet", href = "app-design.css", `data-metaui-dark` = "auto")),\' else \'tags$head(tags$link(rel = "stylesheet", href = "app-design.css")),\' else ""}
    shinyjs::useShinyjs(),
    tags$a(class = "metaui-skip", href = "#metaui_results", "Skip to results"),
    # Application title
    div(class = "metaui-header",
    # The app name is the one top-level heading of the page.
    tags$head(tags$title({paste(deparse(paste0(dataset_name, " - metaUI")), collapse = "\n")})),
    tags$h1(class = "metaui-app-title", {get_favicon_tag(dataset_name)}),
    {if (is.null(opts$design) || design_supports_dark(opts$design)) \'tags$select(class = "metaui-theme form-control", `aria-label` = "Colour mode", tags$option(value = "", "System colours"), tags$option(value = "light", "Light mode"), tags$option(value = "dark", "Dark mode")),\' else ""}
    metaUI_author_tag("Title: `dataset_name` in `generate_shiny()`. Introduction: `options = list(intro = ...)` in `generate_shiny()`, or `welcome_text` in `labels_and_options.R`."),
    if (nzchar(welcome_text)) div(class = "metaui-intro", welcome_text) else metaUI_author_note("intro")),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        tags$h2(class = "metaui-panel-title", "Selection"),
        # States which selection and data the visible results use, under its heading and above the filters that change it.
        conditionalPanel(if (is.null(metaUI_opening$html)) "output.metaui_ready" else "true",
        div(id = "metaui_basis", class = "metaui-basis", role = "status", `aria-live` = "polite",
          metaUI_opening_output(textOutput("selection_overview"), metaUI_opening$html$selection_overview),
          tags$details(class = "metaui-selection-details", tags$summary("Selection details"), textOutput("selection_status"), textOutput("calculation_status")))),
        # Phones collapse the filters so that results follow closely; metaui.js toggles them.
        tags$button(type = "button", class = "btn metaui-filters-toggle", `aria-expanded` = "false",
          `aria-controls` = "metaui_filter_panel", "Filters and downloads"),
        div(id = "metaui_filter_panel", class = "metaui-filter-panel",
        {if (length(metaUI_computation_specs(data))) paste0(
          \'selectInput("computation", "Effect-size calculation", choices = \',
          paste(deparse(metaUI_computations(data)), collapse = "\n"), \', selected = "primary"),\ndiv(class = "metaui-computation-note", uiOutput("computation_note")),\') else ""}
        tags$h3(class = "metaui-filters-title", "Filters"),
        metaUI_author_tag("Filters, their names and categories: `filters` in `prepare_data()`. Help texts: `filter_popups` in `generate_shiny()`."),
        div(id = "filters",
          {generate_ui_filters(data, filter_cols, filter_popups, opts$selection_list_threshold)}
        tags$details(class = "metaui-help metaui-advanced", tags$summary("Exclude extreme effects"), div(id = "z_score_filter"), zscore_help))),
        div(class = "metaui-actions",
          div(id = "apply_state_box", class = "metaui-apply-state", role = "status", `aria-live` = "polite",
            textOutput("apply_state")),
          shinyjs::disabled(actionButton("go", "Update results", class = "btn-primary")),
          actionButton("resetFilters", "Reset")),
        uiOutput("share_selection"), textOutput("link_notice"),
        tags$details(class = "metaui-help metaui-data-tools",
        tags$summary("Data & code"),
        metaUI_author_note("download"),
        div(class = "metaui-code-actions", tags$span(class = "metaui-code-label", "Selected data"),
          actionButton("downloadSelectedXlsx", "Excel (.xlsx)", icon = icon("download")),
          actionButton("downloadSelectedCsv", "CSV (.csv)", icon = icon("download"))),
        div(class = "metaui-code-actions", tags$span(class = "metaui-code-label", "Full workbook (for reanalysis or code)"),
          actionButton("downloadData", "Full workbook (.xlsx)", icon = icon("download")),
          if (!is.null(metaUI_zip)) actionButton("downloadBundle", "Workbook + code (.zip)", icon = icon("download"))),
        div(class = "metaui-code-actions", tags$span(class = "metaui-code-label", "Reproduction code"),
          actionButton("downloadCode", "R script", icon = icon("download")),
          actionButton("downloadQuarto", "Quarto file", icon = icon("download"))),
        conditionalPanel("false",
          downloadButton("executeSelectedXlsx", "Execute the selected data Excel download"),
          downloadButton("executeSelectedCsv", "Execute the selected data CSV download"),
          downloadButton("executeDownload", "Execute the download"),
          if (!is.null(metaUI_zip)) downloadButton("executeBundleDownload", "Download workbook and code together"),
          downloadButton("executeCodeDownload", "Execute the R script download"),
          downloadButton("executeQuartoDownload", "Execute the Quarto download")
        ),
      fileInput("uploadData", "Upload workbook (.xlsx)",
                multiple = FALSE,
                accept = c(".xlsx")
      ),
      actionButton("executeUpload", "Upload and analyze", icon = icon("upload")),
      data_help)
      ),
      mainPanel(
        width = 9,
        div(id = "metaui_results",
        metaUI_author_panel(),
        # Shown while the filters differ from the displayed results, or while a link or upload is applied.
        div(id = "metaui_stale_banner", class = "metaui-stale-banner", role = "status",
          textOutput("stale_banner", inline = TRUE),
          tags$button(type = "button", class = "btn btn-default metaui-banner-go", "Update results")),
        # A link that cannot be restored says so above the results, which then show every effect.
        uiOutput("link_banner"),
        tabsetPanel(
          id = "metaui_tabs",
          type = "tabs",
          tabPanel(
            "Summary",
            results_panel(opening = !is.null(metaUI_opening$html), placeholder = not_analysed,
            summary_table_main,
            metaUI_author_tag("Models: `models.R`. Primary model: `primary_model` in `generate_shiny()`. Headings and notes on every tab: `labels_and_options.R`."),
            metaUI_author_note("summary"),
            metaUI_opening_output(uiOutput("primary_estimate"), metaUI_opening$html$primary_estimate),
            conditionalPanel("!output.no_effects",
            div(id = "effectestimate_box", role = "region", `aria-label` = "Model estimates", metaUI_opening_output(htmlOutput("effectestimate"), metaUI_opening$html$effectestimate)),
            tags$details(class = "metaui-help metaui-methods", tags$summary("Methods and assumptions"),
              summary_table_notes,
              uiOutput("scale_note"),
              model_help),
            tags$details(class = "metaui-help metaui-equivalence", tags$summary("Assess practical equivalence"),
            htmltools::tagAppendAttributes(numericInput("sesoi", {sesoi_text[1]},
              value = NULL, min = 0), class = "metaui-sesoi"),
            p(class = "metaui-note", {sesoi_text[2]}, "Choose a substantively justified bound. Equivalence is assessed from each model\\u2019s 90% interval around the estimated effect (two one-sided tests at \\u03b1 = .05)."{sesoi_extra_code}),
            uiOutput("equivalence_verdict"),
            div(class = "metaui-scroll", tableOutput("equivalence")),
            uiOutput("equivalence_note")))
            )
          ),
          tabPanel(
            "Sample",
            results_panel(
            summary_overview_main,
            div(class = "metaui-scroll metaui-sample-note", tableOutput("sample_overview")),
            {sample_note_code}
            {sample_jump_code}
            {if (any_filters) "sample_overview_main," else ""}
            {generate_sample_description_ui(data, filter_cols)}
            div(id = "metaui_sample_table", sample_table),
            if (!is.null(metaUI_study_info)) div(class = "metaui-export-actions metaui-reference-actions",
              tags$span(class = "metaui-export-label", "Export references:"),
              downloadButton("references_txt", "Text (.txt)"), downloadButton("references_bib", "BibTeX (.bib)"), downloadButton("references_xlsx", "Excel (.xlsx)")),
            p(class = "metaui-note metaui-key metaui-forest-controls", HTML(metaUI_switch("One row per", "metaui-sample-view", {if ("metaUI__article_label" %in% names(data)) \'c(effects = "effect", studies = "study", sources = "source")\' else \'c(effects = "effect", studies = "study")\'}, "effects"))),
            if (!is.null(metaUI_study_info)) study_details_hint,
            DT::dataTableOutput("sample_table")
            )
          ),
          {if (!is.null(opts$bayesian)) \'tabPanel("Bayesian sensitivity", results_panel(p(class = "metaui-note", "Study-level normal-normal model with a flat prior on the mean and a half-normal prior on between-study SD (\\\\u03c4, on the fitting scale) at half, baseline, and double its scale. Intervals are prior-dependent 95% central credible intervals."), tableOutput("bayesian_sensitivity"))),\' else ""}
          {if (length(metaUI_computation_specs(data))) paste0(\'tabPanel("Effect calculations", results_panel(p(class = "metaui-note", \', paste(deparse(paste0("Effect-level summary models under each author-defined effect-size calculation. The Exclude extreme effects filter always uses the default calculation (", primary_calc_label, ").")), collapse = ""), \'), div(class = "metaui-scroll", tableOutput("computation_comparison")))),\') else ""}
          {generate_mod_tab(filter_cols)}
          tabPanel("Forest plot", results_panel(div(class = "metaui-forest-tab", metaUI_author_note("labels"), tags$h3("Effects by study"), uiOutput("forest_panel"),
            # Visitors looking for one study jump to its page, where it is marked.
            div(class = "metaui-forest-find", selectizeInput("forest_find", "Find a study", choices = NULL,
              options = list(placeholder = "Search study\\u2026", maxOptions = 50)),
              htmltools::tagAppendAttributes(uiOutput("forest_found"), `aria-live` = "polite")),
            shiny::htmlOutput("foreststudies"), forest_note, uiOutput("forest_aggregation_note")))),
          {if (!is.null(opts$forestmap)) \'tabPanel("Forestmap", results_panel(tags$h3("Effects and study properties"), p(class = "metaui-note", "Each study\\u2019s effect is shown with its 95% interval, sorted by size, beside a heatmap of its moderators. Studies with several effects are combined as in the forest plot; a moderator that differs between them shows as Mixed (or the mean, for numbers)."), uiOutput("forestmap_download"), div(class = "metaui-plot", shinycssloaders::withSpinner(plotOutput("forestmap", width = "100%", height = "auto"))))),\' else ""}
          tabPanel(
            "Publication bias", results_panel(qrppb_main, uiOutput("bias_power_note"), funnel_main, uiOutput("funnel_key"), div(class = "metaui-plot", shinycssloaders::withSpinner(plotOutput("funnel", width = "100%", height = 400))),
            eggers_main, uiOutput("eggers_reading"), div(class = "metaui-scroll", tableOutput("eggers")),
            {pcurve_ui_code}
            # A warning qualifies the reading, so it comes first.
            {zcurve_switch_code}
            zcurve_main, uiOutput("zcurve_selection"), div(class = "metaui-note metaui-warning-text", textOutput("zcurve_warnings")), uiOutput("zcurve_reading"), div(class = "metaui-scroll metaui-plot", shinycssloaders::withSpinner(plotOutput("zcurve", height = "auto"))),
            uiOutput("zcurve_statistics"), uiOutput("zcurve_bootstrap_ui"))
          ),
          tabPanel(
            "Outlier diagnostics",
            results_panel(
            div(class = "metaui-outlier-grid", id = "metaui-outlier-grid",
              div(class = "metaui-outlier-left",
                diagnostics_main,
                div(class = "metaui-plot metaui-dist-host", shinycssloaders::withSpinner(uiOutput("violin"), proxy.height = "400px")),
                uiOutput("outlier_list")),
              tags$aside(class = "metaui-outlier-rcol", id = "metaui-outlier-rcol",
                div(class = "metaui-ocard metaui-ocard-idle", id = "metaui-outlier-rpanel", `data-card` = "1", hidden = NA))),
            uiOutput("loo_heading"),
            {if ("metaUI__article_label" %in% names(data)) "p(class = \\"metaui-note metaui-key\\", HTML(metaUI_switch(\\"Leave out one\\", \\"metaui-loo-unit\\", c(study = \\"study\\", source = \\"source\\"), \\"study\\"))),"  else ""}
            shinycssloaders::withSpinner(uiOutput("loo_panel")),
            diagnostics_het,
            uiOutput("heterogeneity_reading"),
            div(class = "metaui-scroll", shinycssloaders::withSpinner(tableOutput("heterogeneity"))))
          ),
          tabPanel("About", div(class = "metaui-about", metaUI_author_note("about"),
            metaUI_author_tag("About: `citation`, `contact`, `osf_link` and `date` in `generate_shiny()`."), HTML({paste(deparse(as.character(about)), collapse = "\n")})))
        ))
      )
    )
  )
  ')
  out
}
