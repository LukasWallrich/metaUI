# Wrap in function so that it can be saved more easily

labels_and_options <- function(dataset_name, correlation = .6, primary_model = NULL, primary_note = NULL, bayesian = FALSE, scale = "SMD", custom_models = FALSE, model_descriptions = character(), effects = NA, studies = NA, strip = "", citation = "", intro = "", random_default = FALSE, aggregation = "unweighted", prediction_level = 95, defaults = NULL) {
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
      summary_table_notes <- HTML(glue::glue("<p>CI = <<ci_width>> confidence interval; its actual coverage depends on each model\\\'s assumptions. <i>k</i> is the number of effects or studies the model reports.{if (bayesian) " Bayesian rows show central credible intervals." else ""}</p>", .open = "<<", .close = ">>"))
      model_help <- HTML("{metaUI_default_model_help(random_default, bayesian, defaults, primary_model, primary_note)}{metaUI_custom_model_help(custom_models, model_descriptions, primary_model, primary_note)}")

      sample_overview_main <- HTML("<h3>Sample breakdown</h3>")
      sample_table <- HTML("<h3>Effects and studies</h3>")
      study_details_hint <- HTML("<p class=\'metaui-note\'>Point at a row and select <span class=\'metaui-ref-hint-icon\' aria-hidden=\'true\'><svg viewBox=\'0 0 16 16\' fill=\'currentColor\' focusable=\'false\'><path d=\'M1.6 9.6C1.6 6.3 3.2 4.2 6.2 3.4l.5 1.2C5.1 5.2 4.4 6.1 4.3 7a2.6 2.6 0 1 1-2.7 2.6z\'/><path d=\'M8.6 9.6c0-3.3 1.6-5.4 4.6-6.2l.5 1.2c-1.6.6-2.3 1.5-2.4 2.4a2.6 2.6 0 1 1-2.7 2.6z\'/></svg></span><span class=\'sr-only\'>the quote mark</span> to view and copy the full reference.</p>")
      sample_moderation_main <- HTML("<h3>Simple tests of moderation</h3>")
      sample_moderation_notes <- HTML("<p class=\'metaui-note\'>One moderator at a time; correlations between moderators are ignored. {if (random_default) "Each moderator is added to the random-effects model, and tests and intervals use the Hartung-Knapp adjustment, as on the Summary." else "Each moderator is added to the primary model where that is a multilevel metafor model, and otherwise to the random-effects multilevel model; tests and intervals are cluster-robust by study (CR2, with small-sample degrees of freedom), so they allow for dependent effects. The overall test uses the matching small-sample correction (HTZ) and compares the categories with at least two studies; with many categories that hold few studies it has little power. Categories with fewer than 4 small-sample degrees of freedom show no interval. In a selection where every study contributes one effect, the random-effects model with the Hartung-Knapp adjustment is used instead, as on the Summary."} These are exploratory tests without adjustment for multiple testing: trying many moderators or selections makes some false positives likely. <i>k</i> = number of effects.</p>")

      pcurve_selection <- HTML("<p class=\'metaui-note\'>P-curve uses the first effect per study, an exploratory selection rule applied before direction screening. It excludes and counts effects that are zero or opposite to the expected direction, and uses normal Wald statistics, not the source p-values.{if (scale %in% c("ZCOR", "COR")) " For correlations these are computed on Fisher&rsquo;s z." else if (scale %in% c("OR", "RR")) " For ratios these are computed on the log scale, and effects at no difference (a ratio of 1) count as zero." else ""}</p>")
      zcurve_selection <- HTML("<p class=\'metaui-note\'>Z-curve uses the first effect per study, an exploratory selection rule, and normal Wald statistics, not the source p-values.</p>")

      qrppb_main <- HTML("<h3>Publication bias and selective reporting</h3><p class=\'metaui-note\'>Exploratory small-study and selection diagnostics. A non-significant result does not show that there is no bias: these tests often have little power.</p>")
      funnel_main <- HTML("<h4>Funnel plot of study-level effects</h4>")

      eggers_main <- HTML("<h4>Egger\'s test of funnel plot asymmetry</h4>")

      pcurve_main <- HTML("<h4>P-curve of effects</h4>")

      zcurve_main <- HTML("<h4>Z-curve of effects</h4>")

      diagnostics_main <- HTML("<h3>Distribution of effect sizes</h3><p class=\'metaui-note\'>Dots mark effects more than 1.5 interquartile ranges (IQR) beyond the middle 50%. Hover over a dot for a summary, or click or tap it to open full details below the plot; the list below gives them all.</p>")
      diagnostics_loo <- HTML("<h3>How much does the average change without one study?</h3><p class=\'metaui-note\'>The average effect with each study left out in turn, largest change first.</p>")
      diagnostics_het <- HTML("<h3>Heterogeneity (REML {if (random_default) "random-effects" else "multilevel"} model)</h3>")

      forest_note <- HTML(paste0("<p class=\'metaui-note\'>Effects: observed, with normal 95% sampling intervals and no shrinkage. Combined rows: ",
        if (aggregation_method[1] == "first") "the first selected effect from each study, as used by the study-level models (see Methods)."
        else if (aggregation_method[1] == "gls") "the inverse-covariance GLS study-level averages used by the study-level models (see Methods); with correlated effects of unequal precision they can assign negative weights and lie outside a study&rsquo;s observed effects."
        else "the unweighted study-level averages (Borenstein et al., 2009) used by the study-level models (see Methods).",
        " Summaries: the primary model, where the authors chose one, with {if (random_default) "the random-effects model" else "multilevel and robust variance estimation (RVE)"}.<span class=\'metaui-forest-numbering\'> Effects keep their numbers from the full dataset, so a selection can leave gaps.</span>{if (scale == "ZCOR") " Correlations are shown as r; the plot data also include fitting-scale values." else if (scale %in% c("OR", "RR")) " Ratios are drawn on a log scale, around 1, so that each interval is symmetric around its estimate; the plot data also include the log values the models use." else ""}</p>"))
      zscore_help <- HTML("<p class=\'metaui-help-text\'>z = (effect \\u2212 mean of all effects in the full dataset) / their SD, on the fitting scale. This is a simple standardization, not a model-based outlier test; Outlier diagnostics gives the values used.</p>")
      # Result tabs show not_analysed until the first analysis has finished. A tab with
      # precomputed content (opening = TRUE) shows it from the first paint instead.
      # Only the Summary tab carries the strip of effects, so the page holds it once.
      results_panel <- function(..., opening = FALSE, placeholder = fitting_note) if (opening) tagList(...) else tagList(
        conditionalPanel("!output.metaui_ready", div(class = "metaui-empty", role = "status", placeholder)),
        conditionalPanel("output.metaui_ready && output.no_effects", div(class = \'metaui-empty\', role = \'status\', p(class = \'metaui-empty-title\', \'No effects match this selection\'), p(\'Change the filters, or reset them to select every effect again.\'))),
        conditionalPanel("output.metaui_ready && !output.no_effects", ...))
      data_help <- HTML("<p class=\'metaui-help-text\'><b>Selected data (.csv / .xlsx)</b> downloads only the rows in the last applied selection, with readable column names. <b>All data, filters and results (.xlsx)</b> holds the full dataset (not only the selection), the last applied filters and the last results.{if (bayesian) " With Bayesian models, it waits for two extra prior-sensitivity fits." else ""}<br/>Upload is for reanalysis: edit a downloaded full workbook and upload it to analyze your version. Its first sheet, instructions, marks the columns you can edit; the others are recomputed from them. Rows may be edited, added or removed, and new categories join their filter. Saved filters and the equivalence bound are restored and analyzed.</p><p class=\'metaui-help-text\'>The R script and Quarto file reproduce the applied selection and its model rows from the full workbook of the same analysis, without metaUI. They do not reproduce the plots or diagnostic tabs.</p>")


  ')
}



# Methods text for models the authors added: their own descriptions, then a pointer for the rest.
# Escaped for an HTML string inside a double-quoted R string in labels_and_options.R.
# Methods' entries for the package's models that this app uses (`present`: their names; NULL for all of them).
# With one effect per study, the standard random-effects model replaces the multilevel model and RVE.
metaUI_default_model_help <- function(random_default = FALSE, bayesian = FALSE, present = NULL, primary_model = NULL, primary_note = NULL) {
  if (is.null(present)) present <- c(if (random_default) "Random-Effects Model" else c("Random-Effects Multilevel Model", "Robust Variance Estimation"),
    "Trim-and-fill", "P-uniform star", "Precision Effect Test")
  entries <- c(
    "Random-Effects Model" = paste0("<dt>Random-Effects Model</dt><dd>What is the average effect, if true effects differ between studies? Each study contributes one effect. ",
      "<span class='metaui-spec'>metafor::rma.uni, REML; Hartung-Knapp interval (a <i>t</i> distribution with <i>k</i> &minus; 1 degrees of freedom and an adjusted standard error).</span></dd>"),
    "Random-Effects Multilevel Model" = paste0("<dt>Random-Effects Multilevel Model</dt><dd>What is the average effect, if true effects differ both between studies and between effects within a study? ",
      "<span class='metaui-spec'>metafor::rma.mv, REML; random effects for studies and for effects within studies; sampling errors of effects from the same study correlated at the within-study correlation given above (a correlated and hierarchical effects model); <i>t</i>-based intervals with containment degrees of freedom (based on the number of studies).</span></dd>"),
    "Robust Variance Estimation" = paste0("<dt>Robust Variance Estimation</dt><dd>What is the average effect, allowing for unknown correlations between effects from the same study? ",
      "<span class='metaui-spec'>robumeta::robu with correlated-effects weights, which use the within-study correlation given above to estimate between-study variation, and the small-sample correction of Tipton (2015). Below 4 small-sample degrees of freedom its interval is flagged as unreliable.</span></dd>"),
    "Trim-and-fill" = "<dt>Trim-and-fill</dt><dd>What would the average be if the funnel plot were symmetric? Studies are added as mirror images on the sparse side and the average is estimated again. The side to fill is chosen from the funnel plot&rsquo;s asymmetry (the sign of Egger&rsquo;s test), not from the direction the authors expected. Asymmetry can have causes other than publication bias. <span class='metaui-spec'>Duval-Tweedie L0 estimator with common-effect trimming; random-effects model (ML) with Hartung-Knapp intervals. <i>k</i> counts the observed studies; the number added is shown beside the model.</span></dd>",
    "P-uniform star" = "<dt>P-uniform* and the Hedges-Vevea selection model</dt><dd>What would the average be if significant results in the expected direction were more likely to be published? Both model this selection directly, so they need the direction the authors expected and are reported as unsupported without one. <span class='metaui-spec'>puniform::puni_star (ML); weightr::weightfunct with one step at one-sided <i>p</i> = .025 and random effects.</span></dd>",
    "Precision Effect Test" = "<dt>Precision Effect Test (PET); PEESE</dt><dd>What average effect would a study with no sampling error show, extending the link between effect size and its standard error (PET) or variance (PEESE)? <span class='metaui-spec'>Weighted regressions of study-level effects on their standard error or variance; the intercept is reported.</span> Both rows are shown. The table also marks the conditional PET-PEESE estimate (<a href='https://doi.org/10.1002/jrsm.1095'>Stanley &amp; Doucouliagos, 2014</a>): PEESE when PET&rsquo;s intercept differs from zero, PET otherwise. Following <a href='https://doi.org/10.1177/1948550617693062'>Stanley (2017)</a>, the test is one-sided at the 10% level in the direction the authors expected, or two-sided at the 10% level when they stated none. The rule performs poorly when there are few studies, when all studies are small, or when effects vary a lot between studies (Stanley, 2017).</dd>",
    "Bayesian" = "<dt>Bayesian normal-normal model</dt><dd>What is the average effect, given the studies and a stated prior belief about how much true effects differ between studies? <span class='metaui-spec'>One combined effect per study; flat prior on the average and half-normal prior on the between-study SD (its scale is on the Bayesian sensitivity tab). The posterior is computed by numerical integration over the between-study SD (2,000-point grid; the average given that SD is exactly normal). The estimate is the posterior median; the interval is the central 95% credible interval, which depends on the prior.</span></dd>")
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
  average <- intersect(c("Random-Effects Model", "Random-Effects Multilevel Model", "Robust Variance Estimation"), shown)
  if (!length(shown)) return("")
  bias <- setdiff(shown, c(average, "Bayesian"))
  paste0("<h4>Default models</h4><p>The models make different assumptions, so their estimates need not agree. ",
    if (length(average)) paste0(paste(average, collapse = " and "), if (length(average) == 1L) " estimates" else " estimate", " the average effect from every selected effect. ") else "",
    if (length(bias)) if (random_default) "The bias analyses explore possible publication or reporting bias, each in its own way. " else "The bias analyses use one combined effect per study to explore possible publication or reporting bias, each in its own way. " else "",
    if (bayesian) "The Bayesian model also uses one combined effect per study, to estimate the average effect under a stated prior. " else "",
    "Each entry gives the question first, then the specification.</p><dl>", paste(entries[shown], collapse = ""), "</dl>")
}

metaUI_custom_model_help <- function(custom_models, descriptions, primary_model = NULL, primary_note = NULL) {
  if (!custom_models) return("")
  esc <- function(x) gsub("\\\\", "&#92;", htmltools::htmlEscape(x, attribute = TRUE))
  described <- descriptions[!is.na(descriptions) & nzchar(descriptions)]
  has_note <- !is.null(primary_model) && !is.null(primary_note) && nzchar(primary_note)
  if (has_note && primary_model %in% names(descriptions) && !primary_model %in% names(described)) {
    described <- c(stats::setNames("Primary model added by the authors; its code is in models.R in the app source.", primary_model), described)
  }
  note_for <- function(nm) if (has_note && identical(nm, primary_model))
    paste0(" <span class='metaui-primary-note'>(", esc(primary_note), ")</span>") else ""
  undescribed_left <- setdiff(names(descriptions), names(described))
  paste0(if (length(described)) paste0("<h4>Models added by the authors</h4><dl>", paste0("<dt>", esc(names(described)), vapply(names(described), note_for, character(1)), "</dt><dd>", esc(described), "</dd>", collapse = ""), "</dl>") else "",
    if (length(undescribed_left) || !length(descriptions)) "<p>Rows not described here were added by the authors; their code is in models.R in the app source.</p>" else "")
}

# Wrapped in function so that it is only created once custom variables are set

generate_ui_filters <- function(data, filter_popups, any_filters, opts = opts) {
  if (!any_filters) return("")
  filter_cols <- colnames(data) %>% stringr::str_subset("metaUI__filter_")

  purrr::map_chr(filter_cols, function(filter_col) {
    add_popup <- stringr::str_remove(filter_col, "metaUI__filter_") %in% names(filter_popups)
    rm_prefix <- "metaUI__filter_"
    help <- if (add_popup) {
      name <- stringr::str_remove(filter_col, rm_prefix)
      # Serialise the complete tag as an R string, preserving author HTML and quotes.
      help_id <- paste0("metaui-help-", match(filter_col, filter_cols))
      tag <- tags$button(type = "button", class = "metaui-filter-help",
        `aria-expanded` = "false", `aria-controls` = help_id,
        `aria-label` = paste("Help for", name), "?")
      panel <- tags$div(id = help_id, class = "metaui-filter-help-panel", hidden = NA,
        filter_popups[[name]])

      paste0("HTML(", paste(deparse(as.character(tag)), collapse = "\n"), ")")
    } else ""

    if (is.numeric(data[[filter_col]])) {
      # Bounds round outward to a tick interval, so the default range retains every row.
      spec <- metaUI_slider_spec(data[[filter_col]])
      out <- glue::glue('
      metaUI_slider_input({metaUI_r_string(metaUI_filter_id(filter_col))},
      tagList({metaUI_r_string(stringr::str_remove(filter_col, "metaUI__filter_"))},
      {help}),
          spec = list(min = {spec$min}, max = {spec$max}, step = {spec$step}, ticks = {spec$ticks})
      )
                 ')

    } else if (is.factor(data[[filter_col]])) {

      # Serialise as R code so levels containing quotes or backslashes stay valid
      levels_ <- levels(data[[filter_col]]) %>% na.omit() %>% as.character()
      choices <- paste(deparse(levels_), collapse = "\n")

      out <- glue::glue('{if (length(levels_) < opts$selection_list_threshold) "checkboxGroupInput(" else "shinyWidgets::pickerInput(multiple = TRUE, options = list(`actions-box` = TRUE, `dropup-auto` = FALSE, `selected-text-format` = \\"count\\", `count-selected-text` = \\"{0} of {1} selected\\", `none-selected-text` = \\"None selected\\"), "} {metaUI_r_string(metaUI_filter_id(filter_col))},
      tagList({metaUI_r_string(stringr::str_remove(filter_col, rm_prefix))},
      {help}),
          choices = {choices},
        selected = {choices}
        )')
    } else {
      stop("Filter/moderator variables must be numeric or factors. This check failed first for ", filter_col)
    }

    out <- paste0(out, ",\nmetaUI_author_note(", metaUI_r_string(paste0("filter:", stringr::str_remove(filter_col, rm_prefix))), ")")
    if (add_popup) out <- paste0(out, ",\nHTML(",
      paste(deparse(as.character(panel)), collapse = "\n"), ")")

    if (is.numeric(data[[filter_col]])) {
    # Add option to exclude/include NA values if there are any
    if (TRUE) { # Always available for later uploads with missing values
      out <- glue::glue('
          {out},
          metaUI_missing_toggle({metaUI_r_string(paste0(metaUI_filter_id(filter_col), "_include_NA"))}, {sum(is.na(data[[filter_col]]))})
        ')
    }
    }
    out
  }) %>% glue::glue_collapse(sep = ",\n") %>% paste0(",\n")
}


generate_sample_description_ui <- function(data, any_filters) {
  if (!any_filters) return("")

  filter_ids <- colnames(data) %>%
    stringr::str_subset("metaUI__filter_")
  filter_names <- stringr::str_remove(filter_ids, "metaUI__filter_")

  filter_ids <-  metaUI_filter_id(filter_ids)

  numeric <- vapply(colnames(data)[stringr::str_detect(colnames(data), "metaUI__filter_")], function(col) is.numeric(data[[col]]), logical(1))
  items <- purrr::pmap_chr(list(filter_ids, filter_names, numeric), \(fid, fn, is_numeric) {
    if (is_numeric) glue::glue('
            div(class = "metaui-breakdown-item", h4({metaUI_r_string(fn)}), div(class = "metaui-breakdown-numeric",
              tableOutput("summary_{fid}_table"),
              shinycssloaders::withSpinner(plotOutput("summary_{fid}_plot", height = 170))))
                ')
    else glue::glue('
            div(class = "metaui-breakdown-item", h4({metaUI_r_string(fn)}), htmlOutput("summary_{fid}_table"))
                ')
  }) %>% glue::glue_collapse(sep = ",\n")
  paste0('div(class = "metaui-breakdowns",\n', items, "),\n")


}

# A string as R source, for labels written into generated code (quotes and backslashes escaped).
metaUI_r_string <- function(x) paste(deparse(as.character(x)), collapse = "")

generate_moderator_selection <- function(data) {
  filter_cols <- colnames(data) %>%
    stringr::str_subset("metaUI__filter_") %>%
    setNames(., stringr::str_remove(., "metaUI__filter_"))

  filter_vector <- purrr::imap_chr(filter_cols, \(fc, fn) {
    paste0(metaUI_r_string(fn), " = ", metaUI_r_string(fc))
  })  %>% glue::glue_collapse(sep = ", ")

  # Create a selection drop-down with filter_cols as values
  glue::glue('
    selectInput("moderator", "Moderator",
      choices = c({filter_vector}),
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

generate_mod_tab <- function(data, any_filters) {
  if (!any_filters) return("")
  glue::glue('
    tabPanel(
      "Moderation",
      results_panel(
      sample_moderation_main,
      {generate_moderator_selection(data)},
      uiOutput("moderation_author"),
      uiOutput("moderation_panel"),
      sample_moderation_notes
      )
    ),
    ')
}

generate_ui <- function(data, dataset_name, about, filter_popups, opts = list()) {

  # Check whether data contains any filters
  filter_cols <- colnames(data) %>% stringr::str_subset("metaUI__filter_")
  if (length(filter_cols) == 0) any_filters <- FALSE else any_filters <- TRUE
  any_cat_filters <- any(vapply(data[filter_cols], is.factor, logical(1)))
  # The equivalence bound: symmetric around 0, or for ratios around 1 on the log scale (as R code).
  sesoi_text <- if (metaUI_scale(data$metaUI__es_type[1])$ratio) c('"Smallest ratio of interest, x (bounds 1/x and x):"',
    '"Bounds of 1/x and x, symmetric around 1 on the log scale: 1.25 and 0.8 give the same pair (0.8 to 1.25)."') else
    c('"Smallest effect size of interest: \\u00b1"', '"A symmetric bound, on the scale of the estimates."')

  out <- glue::glue('

  fluidPage(lang = "en",
    theme = shinythemes::shinytheme("{opts$shiny_theme}"),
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
          \'selectInput("computation", "Effect-size computation", choices = \',
          paste(deparse(metaUI_computations(data)), collapse = "\n"), \', selected = "primary"),\nuiOutput("computation_note"),\') else ""}
        tags$h3(class = "metaui-filters-title", "Filters"),
        metaUI_author_tag("Filters, their names and categories: `filters` in `prepare_data()`. Help texts: `filter_popups` in `generate_shiny()`."),
        div(id = "filters",
        {generate_ui_filters(data, filter_popups, any_filters, opts = opts)}
        tags$details(class = "metaui-help metaui-advanced", tags$summary("Exclude extreme effects"), div(id = "z_score_filter"), zscore_help))),
        div(class = "metaui-actions",
          div(id = "apply_state_box", class = "metaui-apply-state", role = "status", `aria-live` = "polite",
            textOutput("apply_state")),
          shinyjs::disabled(actionButton("go", "Update results", class = "btn-primary", title = "Applies the filters; stays quiet while the results already match them")),
          actionButton("resetFilters", "Reset")),
        uiOutput("share_selection"), textOutput("link_notice"),
        tags$details(class = "metaui-help metaui-data-tools",
        tags$summary("Download data or code, upload data"),
        metaUI_author_note("download"),
        div(class = "metaui-code-actions", tags$span(class = "metaui-code-label", "Selected rows only"),
          actionButton("downloadSelectedXlsx", "Selected data (.xlsx)", icon = icon("download")),
          actionButton("downloadSelectedCsv", "Selected data (.csv)", icon = icon("download"))),
        div(class = "metaui-code-actions", tags$span(class = "metaui-code-label", "Full workbook (for upload or code)"),
          actionButton("downloadData", "All data, filters and results (.xlsx)", icon = icon("download"))),
        div(class = "metaui-code-actions", tags$span(class = "metaui-code-label", "Code for the applied selection"),
          actionButton("downloadCode", "R script", icon = icon("download")),
          actionButton("downloadQuarto", "Quarto file", icon = icon("download"))),
        conditionalPanel("false",
          downloadButton("executeSelectedXlsx", "Execute the selected data Excel download"),
          downloadButton("executeSelectedCsv", "Execute the selected data CSV download"),
          downloadButton("executeDownload", "Execute the download"),
          downloadButton("executeCodeDownload", "Execute the R script download"),
          downloadButton("executeQuartoDownload", "Execute the Quarto download")
        ),
      fileInput("uploadData", "Upload a metaUI .xlsx",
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
              tags$p("The downloaded summary also holds fitting-scale values and fit times."),
              model_help),
            tags$details(class = "metaui-help metaui-equivalence", tags$summary("Assess practical equivalence"),
            htmltools::tagAppendAttributes(numericInput("sesoi", {sesoi_text[1]},
              value = NULL, min = 0), class = "metaui-sesoi"),
            p(class = "metaui-note", {sesoi_text[2]}, " There is no universal default; justify it substantively. The assessment uses each model\\u2019s 90% interval, not the 95% interval shown elsewhere: a 90% interval inside the bounds is the usual equivalence test, two one-sided tests at .05 (TOST). The last column gives the narrowest bound that each 90% interval lies within."),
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
            p(class = "metaui-note", {paste(deparse(paste0(if ("metaUI__article_label" %in% names(data)) "Sources are papers or reports. " else "",
              "Studies are the samples that the models treat as independent of each other. Effects are the individual effect sizes; one study can report several.",
              if ("metaUI__N" %in% names(data) && any(is.finite(data$metaUI__N))) " Total N adds each study\\u2019s largest sample size once, since a study\\u2019s effects can share participants; studies without a sample size are not counted." else "")), collapse = "")}),
            tags$p(class = "metaui-note", tags$a(class = "metaui-jump", href = "#metaui_sample_table", "Go to the table of effects and studies")),
            {if (any_filters) paste0("sample_overview_main,", if (any_cat_filters) " p(class = \\"metaui-note\\", \\"Hollow bars: effects without a value.\\")," else "") else ""}
            {generate_sample_description_ui(data, any_filters)}
            div(id = "metaui_sample_table", sample_table),
            if (!is.null(metaUI_study_info)) div(class = "metaui-export-actions metaui-reference-actions",
              tags$span(class = "metaui-export-label", "References for this selection:"),
              downloadButton("references_txt", "Text (.txt)"), downloadButton("references_bib", "BibTeX (.bib)"), downloadButton("references_xlsx", "Excel (.xlsx)")),
            p(class = "metaui-note metaui-key metaui-forest-controls", HTML(metaUI_switch("One row per", "metaui-sample-view", {if ("metaUI__article_label" %in% names(data)) \'c(effects = "effect", studies = "study", sources = "source")\' else \'c(effects = "effect", studies = "study")\'}, "effects"))),
            if (!is.null(metaUI_study_info)) study_details_hint,
            DT::dataTableOutput("sample_table")
            )
          ),
          {if (!is.null(opts$bayesian)) paste0(\'tabPanel("Bayesian sensitivity", results_panel(p(class = "metaui-note", "Study-level normal-normal model: flat prior on the mean; half-normal prior on heterogeneity at half, baseline and double its scale. \', if (anyDuplicated(data$metaUI__study_id)) "Effects are combined within studies by the within-study correlation the authors set or by the first effect per study." else "Each study contributes one effect.", \' \\\\u03c4 is the between-study SD, on the fitting scale. Intervals are 95% central credible intervals and depend on the prior."), tableOutput("bayesian_sensitivity"))),\') else ""}
          {if (length(metaUI_computation_specs(data))) \'tabPanel("Effect computations", results_panel(p(class = "metaui-note", "The selected effects under each author-defined computation, from the effect-level summary models only (multilevel and RVE, or the random-effects model). The z-score filter uses the primary computation."), div(class = "metaui-scroll", tableOutput("computation_comparison")))),\' else ""}
          {generate_mod_tab(data, any_filters)}
          tabPanel("Forest plot", results_panel(div(class = "metaui-forest-tab", metaUI_author_note("labels"), tags$h3("Effects by study"), uiOutput("forest_panel"),
            # Visitors looking for one study jump to its page, where it is marked.
            div(class = "metaui-forest-find", selectizeInput("forest_find", "Find a study", choices = NULL,
              options = list(placeholder = "Type part of a name", maxOptions = 50)),
              htmltools::tagAppendAttributes(uiOutput("forest_found"), `aria-live` = "polite")),
            shiny::htmlOutput("foreststudies"), forest_note, uiOutput("forest_aggregation_note")))),
          tabPanel(
            "Publication bias", results_panel(qrppb_main, uiOutput("bias_power_note"), funnel_main, uiOutput("funnel_key"), div(class = "metaui-plot", plotOutput("funnel", width = "100%", height = 400) %>% shinycssloaders::withSpinner()),
            eggers_main, uiOutput("eggers_reading"), div(class = "metaui-scroll", tableOutput("eggers")),
            pcurve_main, metaUI_author_note("pcurve"), pcurve_selection, uiOutput("pcurve_reading"), div(class = "metaui-scroll metaui-plot", plotOutput("pcurve", height = "auto") %>% shinycssloaders::withSpinner()), uiOutput("pcurve_notes"),
            # A warning qualifies the reading, so it comes first.
            zcurve_main, zcurve_selection, div(class = "metaui-note metaui-warning-text", textOutput("zcurve_warnings")), uiOutput("zcurve_reading"), div(class = "metaui-scroll metaui-plot", plotOutput("zcurve", height = "auto") %>% shinycssloaders::withSpinner()),
            uiOutput("zcurve_statistics"))
          ),
          tabPanel(
            "Outlier diagnostics",
            results_panel(
            diagnostics_main,
            div(class = "metaui-plot", plotly::plotlyOutput("violin", height = 400)) %>% shinycssloaders::withSpinner(),
            div(id = "metaui-outlier-details", class = "metaui-outlier-panel", role = "region", `aria-label` = "Selected outlier details", hidden = NA,
              div(class = "metaui-outlier-panel-header",
                tags$span(class = "metaui-outlier-panel-title"),
                tags$button(type = "button", class = "metaui-outlier-panel-close", `aria-label` = "Close outlier details", HTML("&times;"))),
              div(class = "metaui-outlier-panel-body")),
            uiOutput("outlier_list"),
            uiOutput("distribution_note"),
            diagnostics_loo,
            {if ("metaUI__article_label" %in% names(data)) "p(class = \\"metaui-note metaui-key\\", HTML(metaUI_switch(\\"Leave out one\\", \\"metaui-loo-unit\\", c(study = \\"study\\", source = \\"source\\"), \\"study\\"))),"  else ""}
            uiOutput("loo_panel") %>% shinycssloaders::withSpinner(),
            diagnostics_het,
            uiOutput("heterogeneity_reading"),
            div(class = "metaui-scroll", tableOutput("heterogeneity") %>% shinycssloaders::withSpinner()))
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


generate_server <- function(metaUI__df, opts = list()) {

  # Check whether data contains any filters
  filter_cols <- colnames(metaUI__df) %>% stringr::str_subset("metaUI__filter_")
  if (length(filter_cols) == 0) any_filters <- FALSE else any_filters <- TRUE


glue_string <- ('
    function(input, output, session) {

  metaui_plotly_font <- "\\"metaUI Sans\\", Arial, sans-serif"
  plot_colours <- metaUI_plot_colours(accent = "<<if (is.null(opts$design)) "#1d5c48" else opts$design$accent>>",
    ink = "<<if (is.null(opts$design)) "#1a2530" else opts$design$text>>",
    grid = "<<if (is.null(opts$design)) "#e3e7ea" else design_mix(opts$design$text, opts$design$surface, .14)>>",
    background = "<<if (is.null(opts$design)) "#FFFFFF" else opts$design$surface>>",
    slate = "<<if (is.null(opts$design)) "#55626e" else design_mix(opts$design$text, opts$design$surface, .75)>>",
    shade = "<<if (is.null(opts$design)) "#f0f2f4" else design_mix(opts$design$text, opts$design$surface, .07)>>",
    bars = "<<if (is.null(opts$design)) "#b4bcc4" else design_mix(opts$design$text, opts$design$surface, .32)>>",
    attention = "<<if (is.null(opts$design)) "#8a4b00" else opts$design$accent>>")
  # Visitors whose browser asks for dark colours (metaui.js sends metaui_dark) see plots drawn dark.
  plot_colours_dark <- <<if (is.null(opts$design)) \'metaUI_plot_colours(accent = "#6cc4a1", ink = "#e3e7ea", grid = "#2c333a", background = "#191c20", slate = "#a1acb6", shade = "#23292f", bars = "#5f6a75", attention = "#f0a765")\' else if (design_supports_dark(opts$design)) { dk <- design_dark_tokens(opts$design$accent); paste0(\'metaUI_plot_colours(accent = "\', dk[["accent"]], \'", ink = "#e3e7ea", grid = "#2c333a", background = "#191c20", slate = "#a1acb6", shade = "#23292f", bars = "#5f6a75", attention = "\', dk[["attention"]], \'")\') } else "plot_colours">>
  plot_palette <- reactive(if (isTRUE(input$metaui_dark)) plot_colours_dark else plot_colours)
  # Odds and risk ratios are fitted as logs and shown as ratios, on log axes around 1.
  ratio_scale <- metaUI_scale(metaUI__df$metaUI__es_type[1])$ratio
  # Correlations fitted on r can have interval limits beyond -1 or 1; displays truncate them there (metaUI_truncate).
  value_bounds <- if (identical(as.character(metaUI__df$metaUI__es_type[1]), "COR")) c(-1, 1)

  # Set app states
    state_values <- reactiveValues(
      uploaded_data = NULL,
      upload_info = NULL,
      ever_analyzed = FALSE,
      restore_source = "upload",
      link_notice = NULL
    )

  # Create slider to filter by z-scores

  insertUI(
    selector = "#z_score_filter",
    where = "beforeEnd",
    ui = metaUI_slider_input("outliers_z_scores", "z-score range",
      metaUI_slider_spec(metaUI__df$metaUI__es_z, integer = FALSE))
  )
  filters <- list()
 <FILTER>
  filters <- list(<<
    filter_cols <- colnames(metaUI__df) %>% stringr::str_subset("metaUI__filter_")
    filter_ids <- metaUI_filter_id(filter_cols)
    filters_types <- purrr::map_chr(filter_cols, \\(x) {
      if (is.numeric(metaUI__df[[x]])) "numeric" else "selection"
    })
   filters <- purrr::pmap(list(filter_cols, filter_ids, filters_types), ~list(col = ..1, id = ..2, type =  ..3))
       purrr::pmap(list(filter_cols, filter_ids, filters_types), ~ paste0("list(col = ", metaUI_r_string(..1), ", id = ", metaUI_r_string(..2), ", type = ", metaUI_r_string(..3), ")"))  %>%
        glue::glue_collapse(sep = ",\n")
      >>)
 </FILTER>

  # Apply reactive filtering of dataset when clicking on the button
  df_filtered <- eventReactive(input$go, {
    df <- df_reactive()
    if (nrow(df)) state_values$ever_analyzed <- TRUE
    df
  })

  # Reset filters
       observeEvent(input$resetFilters, {
        shinyjs::reset("filters")
        # Categories that uploaded data added are selected too, once the reset (a round trip
        # through the browser) has run.
        shinyjs::delay(600, for (id in ls(changed_choices)) if (isTRUE(changed_choices[[id]])) {
          f <- Filter(function(i) i$id == id, filters)[[1]]
          if (length(levels(metaUI__df[[f$col]])) >= <<opts$selection_list_threshold>>) shinyWidgets::updatePickerInput(session, inputId = id, selected = levels(shiny::isolate(state_values$uploaded_data)[[f$col]]))
          else updateCheckboxGroupInput(inputId = id, selected = levels(shiny::isolate(state_values$uploaded_data)[[f$col]]))
        })
        # Ranges that uploaded data extends widen again, as on upload, so that Reset keeps every uploaded row.
        uploaded <- shiny::isolate(state_values$uploaded_data)
        if (!is.null(uploaded)) shinyjs::delay(600, {
          full <- metaUI_full_selection(metaUI__df, filters)
          columns <- c(outliers_z_scores = "metaUI__es_z", stats::setNames(vapply(filters, function(i) i$col, character(1)), vapply(filters, function(i) i$id, character(1))))
          for (id in intersect(names(columns), names(full))) if (length(full[[id]]) == 2L && is.numeric(uploaded[[columns[[id]]]])) {
            range <- metaUI_widen_range(full[[id]], uploaded[[columns[[id]]]], if (id == "outliers_z_scores") FALSE)
            if (!identical(range, full[[id]])) {
              whole <- id != "outliers_z_scores" && all(uploaded[[columns[[id]]]] == round(uploaded[[columns[[id]]]]), na.rm = TRUE) && all(range == round(range))
              step <- if (whole) 1 else diff(range) / 1000
              updateSliderInput(inputId = id, min = range[1], max = range[2], step = step, value = range)
            }
          }
        })
        if (length(metaUI_computation_specs(metaUI__df))) updateSelectInput(session, "computation", selected = "primary")
      })


  # An empty selection cannot be applied: every tab would have nothing to show.
  pending_rows <- reactive(tryCatch(nrow(df_reactive()), error = function(e) NA_integer_))
  observe({
    shinyjs::toggleState("go", condition = length(input[["outliers_z_scores"]]) == 2L && !identical(pending_rows(), 0L))
  })

  # Visitors land on results: the default analysis starts once the inputs are ready.
  # Restored links and uploads run their own analysis after restoring their filters.
  opening_run <- reactiveVal(FALSE)
  observeEvent(input[["outliers_z_scores"]], {
    if (isTruthy(input$go) || !is.null(state_values$pending_upload_filters)) return()
    opening_run(TRUE)
    shinyjs::runjs("$(\'#go\').trigger(\'click\', [{auto: true}]);")
  }, once = TRUE, priority = -1)

  capture_filters <- function() {
    req(length(input[["outliers_z_scores"]]) == 2L)
    filter_selections <- tibble::tibble(id = "outliers_z_scores", selection = input[["outliers_z_scores"]])
    <FILTER>
    for (i in filters) {
      values <- input[[i$id]]
      filter_selections <- rbind(filter_selections, tibble::tibble(id = i$id, selection = if (length(values)) as.character(values) else NA_character_))
      if (i$type == "numeric") filter_selections <- rbind(filter_selections,
        tibble::tibble(id = paste0(i$id, "_include_NA"), selection = as.character(!identical(input[[paste0(i$id, "_include_NA")]], FALSE))))
    }
    </FILTER>
    if (length(metaUI_computation_specs(metaUI__df))) filter_selections <- rbind(filter_selections,
      tibble::tibble(id = "computation", selection = if (is.null(input$computation)) "primary" else input$computation))
    filter_selections
  }

  <FILTER>
  # The count beside "Include missing values" is for the effects that the other filters, as now set, keep.
  missing_counts <- shiny::debounce(reactive({
    df <- if (is.null(state_values$uploaded_data)) metaUI__df else state_values$uploaded_data
    z <- input[["outliers_z_scores"]]
    keep <- if (length(z) == 2L) (df$metaUI__es_z >= z[1] & df$metaUI__es_z <= z[2]) %in% TRUE else rep(TRUE, nrow(df))
    kept_by <- lapply(filters, function(i) {
      value <- df[[i$col]]; set <- input[[i$id]]
      if (i$type != "numeric") return(value %in% set)
      if (length(set) != 2L) return(rep(TRUE, nrow(df)))
      (!is.na(value) & value >= set[1] & value <= set[2]) | (is.na(value) & !identical(input[[paste0(i$id, "_include_NA")]], FALSE))
    })
    numeric <- which(vapply(filters, function(i) i$type == "numeric", logical(1)))
    counts <- vapply(numeric, function(j) sum(is.na(df[[filters[[j]]$col]]) & keep & Reduce(`&`, kept_by[-j], TRUE)), integer(1))
    stats::setNames(counts, vapply(filters[numeric], function(i) i$id, character(1)))
  }), 300)
  observe({
    counts <- missing_counts()
    for (id in names(counts)) updateCheckboxInput(inputId = paste0(id, "_include_NA"), label = paste0("Include missing values (", counts[[id]], ")"))
  })
  </FILTER>

  df_reactive <- reactive({
    applied_filters <- capture_filters()
    df <- if (is.null(state_values$uploaded_data)) metaUI__df else state_values$uploaded_data


    source_df <- df
    available_rows <- nrow(df)
    counts <- list()
    <FILTER>
    for (i in filters) {
      before <- nrow(df)
      if (i$type == "numeric") {
        value <- df[[i$col]]; bounds <- input[[i$id]]
        keep <- (!is.na(value) & value >= bounds[1] & value <= bounds[2]) |
          (is.na(value) & !identical(input[[paste0(i$id, "_include_NA")]], FALSE))
      } else {
        keep <- df[[i$col]] %in% input[[i$id]]
      }
      df <- df[keep, , drop = FALSE]
      counts[[i$id]] <- before - nrow(df)
    }
    </FILTER>

    metaUI_validate_prepared(df)
    # Filter by zscore
    before <- nrow(df)
    df <- df[df$metaUI__es_z >= input$outliers_z_scores[1] & df$metaUI__es_z <= input$outliers_z_scores[2], ]
    counts$outliers_z_scores <- before - nrow(df)
    if (length(metaUI_computation_specs(metaUI__df))) df <- metaUI_select_computation(df,
      if (is.null(input$computation)) "primary" else input$computation, contract = source_df)
    attr(df, "metaUI_source_data") <- source_df
    attr(df, "metaUI_author_es_label") <- metaUI_has_author_es_label(source_df)
    attr(df, "metaUI_applied_filters") <- applied_filters
    attr(df, "metaUI_upload_info") <- state_values$upload_info # label results with the data they used
    attr(df, "metaUI_filter_report") <- list(available_rows = available_rows,
      retained_rows = nrow(df), total_excluded = available_rows - nrow(df), successive_filter_exclusions = counts)
    df
  })

  # The browser asks after showing a tab; the answer arrives once the outputs in that tab are under way.
  observeEvent(input$metaui_drawn, session$sendCustomMessage("metaui_drawn", input$metaui_drawn))

  output$selection_overview <- renderText({
    req(isTruthy(input$go))
    df <- df_filtered()
    counts <- attr(df, "metaUI_filter_report")
    studies <- length(unique(df$metaUI__study_id))
    n <- function(x) format(x, big.mark = ",")
    if (filters_changed()) paste0("Results show the previous selection: ", n(counts$retained_rows), " of ", n(counts$available_rows),
      " effects.")
    else paste0("Results use ", n(counts$retained_rows), " of ", n(counts$available_rows), " effects (", n(studies), if (studies == 1L) " study)" else " studies)")
  })

  output$selection_status <- renderText({
    if (!is.null(state_values$pending_upload_filters)) return("Restoring saved filters.")
    validate(need(isTruthy(input$go), "No analysis yet."))
    df <- df_filtered()
    counts <- attr(df, "metaUI_filter_report")
    # Input IDs replace spaces with underscores; show the column labels instead
    filter_cols <- grep("^metaUI__filter_", names(metaUI__df), value = TRUE)
    labels <- c(stats::setNames(sub("^metaUI__filter_", "", filter_cols), metaUI_filter_id(filter_cols)),
      outliers_z_scores = "z-score range")
    filter_names <- unname(labels[names(counts$successive_filter_exclusions)])
    excluded <- unlist(counts$successive_filter_exclusions)
    # Only filters that removed effects are listed.
    details <- paste(paste(filter_names[excluded > 0], excluded[excluded > 0], sep = ": "), collapse = "; ")
    upload <- attr(df, "metaUI_upload_info")
    paste(if (is.null(upload)) "Built dataset (as published with this app)." else paste0("Uploaded data: ", upload$file,
      " (", upload$rows, " rows), not the authors\' dataset. ", upload$z_rule,
      "; supplied z disagreements: ", upload$z_disagreements, ". ", upload$changes, upload$checkbox_note),
      if (length(metaUI_computation_specs(metaUI__df))) paste0("Computation: ",
        names(metaUI_computations(metaUI__df))[match(attr(df, "metaUI_computation"), metaUI_computations(metaUI__df))], ".") else "",
      "Selected", format(counts$retained_rows, big.mark = ","), "of", format(counts$available_rows, big.mark = ","),
      "rows.", if (counts$total_excluded == 0) "No effects excluded." else paste("Excluded", format(counts$total_excluded, big.mark = ","), paste0("by successive filters (", details, ").")))
  })

  outputOptions(output, "selection_status", suspendWhenHidden = FALSE)

  # Compare live inputs with the selections behind the displayed results
  filters_changed <- reactive({
    if (!isTruthy(input$go) || !is.null(state_values$pending_upload_filters)) return(FALSE)
    !identical(capture_filters(), attr(df_filtered(), "metaUI_applied_filters")) ||
      !identical(state_values$upload_info, attr(df_filtered(), "metaUI_upload_info"))
  })

  observe({
    changed <- filters_changed()
    shinyjs::toggleClass("go", "metaui-needs-run", condition = changed)
    shinyjs::toggleClass("metaui_basis", "metaui-stale", condition = changed)
    shinyjs::toggleClass("apply_state_box", "metaui-stale", condition = changed)
  })

  output$stale_banner <- renderText({
    if (!is.null(state_values$pending_upload_filters)) return(paste0("Applying the ", if (state_values$restore_source == "upload") "uploaded" else "linked", " selection\\u2026"))
    if (!isTruthy(input$go) || !filters_changed()) return("")
    if (identical(pending_rows(), 0L)) "No effects match the new filters; these results are for the previous selection."
    else "These results are for the previous selection."
  })
  outputOptions(output, "stale_banner", suspendWhenHidden = FALSE)
  observe({
    restoring <- !is.null(state_values$pending_upload_filters)
    shinyjs::toggleClass("metaui_stale_banner", "metaui-visible", condition = restoring || filters_changed())
    shinyjs::toggleClass("metaui_stale_banner", "metaui-restoring", condition = restoring || identical(pending_rows(), 0L))
  })

  output$apply_state <- renderText({
    if (!is.null(state_values$pending_upload_filters)) return(paste("Restoring", state_values$restore_source, "filters, then analyzing."))
    if (isTruthy(input$go) && filters_changed()) {
      pending <- pending_rows()
      if (identical(pending, 0L)) "No effects match these filters. Widen them to update the results."
      else if (is.na(pending)) "New selection. Update results to apply it." else paste0("New selection: ", format(pending, big.mark = ","), if (pending == 1L) " effect" else " effects", ". Update results to apply it.")
    }
    else ""
  })
  # The status box is hidden while empty; keep it rendering so the notice can appear.
  outputOptions(output, "apply_state", suspendWhenHidden = FALSE)

  # Data for forest plot and table ------------------------------------------
  # Starts with the default analysis precomputed at build (metaUI_opening), if still valid.
  fit_cached <- metaUI_fit_cache(<<opts$fit_cache_entries>>, seed = metaUI_opening$fit)
  # Shared cache for single- or subset-model fits used by non-Summary tabs (Moderation,
  # Forest plot, Publication bias, Outlier diagnostics) and background Summary seeding.
  subset_fit_cache <- metaUI_fit_cache(<<opts$fit_cache_entries>>)
  fit_status_state <- reactiveVal(NULL)
  bg_part_tick <- reactiveVal(0L)

  # Background fitting of Summary models when updating filters on a non-Summary tab.
  # On multi-core native R, runs a clean Rscript subprocess in parallel so long estimators
  # (such as P-uniform*) never block the Shiny worker; webR, single-core hosts, and
  # shiny::testServer() fall back to one-model-per-later-tick stepping.
  bg_state <- new.env(parent = emptyenv())
  bg_state$gen <- 0L
  bg_state$active <- FALSE
  bg_state$df <- NULL
  bg_state$ctx <- NULL
  bg_state$parts <- NULL
  bg_state$agg <- NULL
  bg_state$compute_seconds <- 0
  bg_state$latest <- NULL
  bg_state$proc <- NULL
  bg_state$old_dirs <- character()
  bg_state$order <- metaUI_bg_order(models_to_run, primary_model)
  bg_state$builtin_order <- bg_state$order[bg_state$order %in% metaUI_bg_builtin_indices(models_to_run)]
  bg_state$app_dir <- if (exists("metaUI_app_dir", inherits = TRUE)) metaUI_app_dir else "."

  bg_cleanup_dirs <- function(force = FALSE) {
    if (!length(bg_state$old_dirs)) return(invisible(NULL))
    keep <- character()
    for (d in bg_state$old_dirs) {
      if (!dir.exists(d)) next
      dead <- isTRUE(force) || file.exists(file.path(d, "exited.txt")) ||
        !metaUI_bg_alive(list(dir = d, started = 0, pid = NULL))
      if (isTRUE(dead)) {
        try(unlink(d, recursive = TRUE, force = TRUE), silent = TRUE)
      } else {
        keep <- c(keep, d)
      }
    }
    bg_state$old_dirs <- keep
    invisible(NULL)
  }

  bg_schedule_cleanup <- function(attempt = 1L) {
    if (length(bg_state$old_dirs) && attempt <= 20L &&
        !isTRUE(session$isClosed()) && !inherits(session, "MockShinySession")) {
      later::later(function() {
        bg_cleanup_dirs(force = FALSE)
        if (length(bg_state$old_dirs) && attempt < 20L && !isTRUE(session$isClosed())) {
          bg_schedule_cleanup(attempt + 1L)
        }
      }, delay = 0.5)
    }
    invisible(NULL)
  }

  bg_peek_part <- function(df, i) {
    if (identical(bg_state$df, df) && !is.null(bg_state$parts) &&
        length(bg_state$parts) >= i && !is.null(bg_state$parts[[i]])) {
      return(bg_state$parts[[i]])
    }
    NULL
  }

  bg_peek_subset <- function(df, idx) {
    if (!length(idx)) return(NULL)
    parts <- lapply(idx, function(i) bg_peek_part(df, i))
    if (any(vapply(parts, is.null, logical(1)))) return(NULL)
    list(
      table = dplyr::bind_rows(lapply(parts, `[[`, "row")),
      fits = lapply(parts, `[[`, "fit"),
      components = lapply(parts, `[[`, "component"),
      loo = lapply(parts, `[[`, "loo"),
      fit_data = df,
      precomputed = FALSE
    )
  }

  bg_cancel <- function(clear_parts = FALSE, clear_latest = FALSE, force_cleanup = FALSE) {
    bg_state$gen <- bg_state$gen + 1L
    bg_state$active <- FALSE
    if (!is.null(bg_state$proc)) {
      proc_dir <- bg_state$proc$dir
      metaUI_bg_stop(bg_state$proc, remove_dir = isTRUE(force_cleanup))
      if (!isTRUE(force_cleanup) && !is.null(proc_dir)) bg_state$old_dirs <- unique(c(bg_state$old_dirs, proc_dir))
      bg_state$proc <- NULL
    }
    bg_cleanup_dirs(force = force_cleanup)
    if (!isTRUE(force_cleanup)) bg_schedule_cleanup()
    if (isTRUE(clear_parts)) {
      bg_state$df <- NULL
      bg_state$ctx <- NULL
      bg_state$parts <- NULL
      bg_state$agg <- NULL
      bg_state$compute_seconds <- 0
    }
    if (isTRUE(clear_latest)) bg_state$latest <- NULL
  }
  session$onSessionEnded(function() bg_cancel(clear_parts = TRUE, clear_latest = TRUE, force_cleanup = TRUE))

  # Cancel any queued in-process background tick so an interactive non-Summary fit runs and flushes
  # first, then resume remaining models from bg_state$parts once the visible response has flushed.
  # When a separate OS subprocess is active, polling never blocks the Shiny worker, so keep it running.
  bg_yield <- function() {
    if (!isTRUE(bg_state$active)) return(invisible(NULL))
    if (!is.null(bg_state$proc)) return(invisible(NULL))
    bg_state$gen <- bg_state$gen + 1L
    gen <- bg_state$gen
    session$onFlushed(function() {
      if (!isTRUE(session$isClosed()) && isTRUE(bg_state$active) && identical(bg_state$gen, gen)) {
        later::later(function() bg_step(gen), delay = 0.05)
      }
    }, once = TRUE)
    invisible(NULL)
  }

  bg_seed_from_subset <- function(df, i) {
    sub_spec <- models_to_run[i, , drop = FALSE]
    sub_hit <- attr(subset_fit_cache, "peek_model")(df, sub_spec, correlation_dependent, aggregation_method[1])
    if (is.null(sub_hit) || is.null(sub_hit$row) || nrow(sub_hit$row) != 1L) return(NULL)
    row <- sub_hit$row
    row$cache_hit <- NULL
    row$pet_peese_selected <- NULL
    row$role <- metaUI_model_role(sub_spec, NA_character_)
    list(row = row, fit = sub_hit$fit, component = sub_hit$component, loo = sub_hit$loo)
  }

  bg_finish_assembled <- function(df, parts, seconds, agg = NULL, ctx = NULL) {
    if (is.null(ctx)) ctx <- metaUI_fit_prepare(df, correlation_dependent, aggregation_method[1])
    res <- metaUI_fit_assemble(ctx, parts, models_to_run, agg = agg)
    res$table$cache_hit <- FALSE
    res$cache_hit <- FALSE
    res$calculation_seconds <- seconds
    attr(fit_cached, "put")(df, models_to_run, correlation_dependent, aggregation_method[1], res)
    bg_state$latest <- list(df = df, result = res)
    bg_state$active <- FALSE
    if (!is.null(bg_state$proc)) {
      proc_dir <- bg_state$proc$dir
      metaUI_bg_stop(bg_state$proc, remove_dir = FALSE)
      if (!is.null(proc_dir)) bg_state$old_dirs <- unique(c(bg_state$old_dirs, proc_dir))
      bg_state$proc <- NULL
    }
    bg_cleanup_dirs(force = FALSE)
    bg_schedule_cleanup()
    bg_part_tick(isolate(bg_part_tick()) + 1L)
    fit_status_state(list(df = df, status = "done", precomputed = FALSE, cache_hit = FALSE, seconds = seconds))
    res
  }

  bg_poll <- function(gen) {
    if (isTRUE(session$isClosed()) || !isTRUE(bg_state$active) || !identical(bg_state$gen, gen) || is.null(bg_state$proc)) {
      return(invisible(NULL))
    }
    df <- bg_state$df
    if (is.null(df) || !nrow(df)) { bg_cancel(clear_parts = TRUE); return(invisible(NULL)) }
    if (!is.null(attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1]))) {
      bg_cancel(clear_parts = FALSE)
      return(invisible(NULL))
    }
    h <- metaUI_bg_harvest(bg_state$proc, nrow(models_to_run), bg_state$parts)
    if (!is.null(h$pid)) bg_state$proc$pid <- h$pid
    bg_state$parts <- h$parts
    bg_state$compute_seconds <- bg_state$compute_seconds + h$added_seconds
    if (!is.null(h$agg)) bg_state$agg <- h$agg
    if (length(h$new_idx) > 0L) bg_part_tick(isolate(bg_part_tick()) + 1L)
    if (!is.null(h$error)) {
      bg_cancel(clear_parts = TRUE, clear_latest = TRUE)
      bg_part_tick(isolate(bg_part_tick()) + 1L)
      fit_status_state(list(df = df, status = "deferred", precomputed = FALSE, cache_hit = FALSE, seconds = NA_real_))
      return(invisible(NULL))
    }
    pending <- which(vapply(bg_state$parts, is.null, logical(1)))
    if (!length(pending) && (isTRUE(h$done) || !is.null(bg_state$agg) || !metaUI_bg_alive(bg_state$proc))) {
      ok <- tryCatch({
        bg_finish_assembled(df, bg_state$parts, bg_state$compute_seconds, agg = bg_state$agg, ctx = bg_state$ctx)
        TRUE
      }, error = function(e) FALSE)
      if (!isTRUE(ok)) {
        bg_cancel(clear_parts = TRUE, clear_latest = TRUE)
        bg_part_tick(isolate(bg_part_tick()) + 1L)
        fit_status_state(list(df = df, status = "deferred", precomputed = FALSE, cache_hit = FALSE, seconds = NA_real_))
      }
      return(invisible(NULL))
    }
    # If the subprocess finished all built-in models and only custom author models remain,
    # hand off seamlessly to in-process bg_step() so custom models run with full parent context.
    if (isTRUE(h$done) && length(pending)) {
      proc_dir <- bg_state$proc$dir
      metaUI_bg_stop(bg_state$proc, remove_dir = FALSE)
      if (!is.null(proc_dir)) bg_state$old_dirs <- unique(c(bg_state$old_dirs, proc_dir))
      bg_state$proc <- NULL
      bg_cleanup_dirs(force = FALSE)
      bg_schedule_cleanup()
      later::later(function() bg_step(gen), delay = 0.02)
      return(invisible(NULL))
    }
    if (!metaUI_bg_alive(bg_state$proc)) {
      # Final harvest in case files landed right as the process exited.
      h2 <- metaUI_bg_harvest(bg_state$proc, nrow(models_to_run), bg_state$parts)
      bg_state$parts <- h2$parts
      bg_state$compute_seconds <- bg_state$compute_seconds + h2$added_seconds
      if (!is.null(h2$agg)) bg_state$agg <- h2$agg
      if (length(h2$new_idx) > 0L) bg_part_tick(isolate(bg_part_tick()) + 1L)
      if (!any(vapply(bg_state$parts, is.null, logical(1)))) {
        ok <- tryCatch({
          bg_finish_assembled(df, bg_state$parts, bg_state$compute_seconds, agg = bg_state$agg, ctx = bg_state$ctx)
          TRUE
        }, error = function(e) FALSE)
        if (isTRUE(ok)) return(invisible(NULL))
      }
      if (isTRUE(h2$done)) {
        proc_dir <- bg_state$proc$dir
        metaUI_bg_stop(bg_state$proc, remove_dir = FALSE)
        if (!is.null(proc_dir)) bg_state$old_dirs <- unique(c(bg_state$old_dirs, proc_dir))
        bg_state$proc <- NULL
        bg_cleanup_dirs(force = FALSE)
        bg_schedule_cleanup()
        later::later(function() bg_step(gen), delay = 0.02)
        return(invisible(NULL))
      }
      bg_cancel(clear_parts = TRUE, clear_latest = TRUE)
      bg_part_tick(isolate(bg_part_tick()) + 1L)
      fit_status_state(list(df = df, status = "deferred", precomputed = FALSE, cache_hit = FALSE, seconds = NA_real_))
      return(invisible(NULL))
    }
    later::later(function() bg_poll(gen), delay = 0.15)
    invisible(NULL)
  }

  bg_step <- function(gen) {
    if (isTRUE(session$isClosed()) || !isTRUE(bg_state$active) || !identical(bg_state$gen, gen)) return(invisible(NULL))
    df <- bg_state$df
    if (is.null(df) || !nrow(df)) { bg_state$active <- FALSE; return(invisible(NULL)) }
    if (!is.null(attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1]))) {
      bg_state$active <- FALSE
      return(invisible(NULL))
    }
    step_outcome <- tryCatch({
      t0 <- proc.time()[["elapsed"]]
      if (is.null(bg_state$ctx)) {
        bg_state$ctx <- metaUI_fit_prepare(df, correlation_dependent, aggregation_method[1])
      }
      # Check subset_fit_cache before each tick so models fitted by other tabs mid-job are reused.
      seeded_any <- FALSE
      for (j in which(vapply(bg_state$parts, is.null, logical(1)))) {
        seeded <- bg_seed_from_subset(df, j)
        if (!is.null(seeded)) {
          bg_state$parts[[j]] <- seeded
          seeded_any <- TRUE
        }
      }
      pending <- bg_state$order[vapply(bg_state$order, function(idx) is.null(bg_state$parts[[idx]]), logical(1))]
      fitted_any <- FALSE
      if (length(pending)) {
        i <- pending[1]
        bg_state$parts[[i]] <- metaUI_fit_one_model(models_to_run[i, , drop = FALSE], bg_state$ctx, correlation_dependent, prediction_level)
        fitted_any <- TRUE
      }
      bg_state$compute_seconds <- bg_state$compute_seconds + (proc.time()[["elapsed"]] - t0)
      remaining <- which(vapply(bg_state$parts, is.null, logical(1)))
      if (length(remaining)) {
        list(state = "more", updated = seeded_any || fitted_any)
      } else {
        res <- metaUI_fit_assemble(bg_state$ctx, bg_state$parts, models_to_run)
        res$table$cache_hit <- FALSE
        res$cache_hit <- FALSE
        res$calculation_seconds <- bg_state$compute_seconds
        list(state = "done", result = res, updated = TRUE)
      }
    }, error = function(e) {
      list(state = "error", message = conditionMessage(e))
    })
    if (!identical(bg_state$gen, gen)) return(invisible(NULL))
    if (identical(step_outcome$state, "error")) {
      bg_cancel(clear_parts = TRUE, clear_latest = TRUE)
      fit_status_state(list(df = df, status = "deferred", precomputed = FALSE, cache_hit = FALSE, seconds = NA_real_))
      return(invisible(NULL))
    }
    if (isTRUE(step_outcome$updated)) bg_part_tick(isolate(bg_part_tick()) + 1L)
    if (identical(step_outcome$state, "more")) {
      later::later(function() bg_step(gen), delay = 0.02)
      return(invisible(NULL))
    }
    res <- step_outcome$result
    attr(fit_cached, "put")(df, models_to_run, correlation_dependent, aggregation_method[1], res)
    bg_state$latest <- list(df = df, result = res)
    bg_state$active <- FALSE
    fit_status_state(list(df = df, status = "done", precomputed = FALSE, cache_hit = FALSE, seconds = bg_state$compute_seconds))
    invisible(NULL)
  }

  bg_start <- function(df, use_proc = NULL) {
    bg_cancel(clear_parts = TRUE, clear_latest = TRUE)
    if (is.null(df) || !nrow(df) || !nrow(models_to_run)) return(invisible(NULL))
    if (!is.null(attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1]))) return(invisible(NULL))
    parts <- vector("list", nrow(models_to_run))
    for (j in seq_len(nrow(models_to_run))) {
      seeded <- bg_seed_from_subset(df, j)
      if (!is.null(seeded)) parts[[j]] <- seeded
    }
    done_idx <- which(!vapply(parts, is.null, logical(1)))
    if (length(done_idx) == nrow(models_to_run)) {
      ok <- tryCatch({
        bg_finish_assembled(df, parts, 0)
        TRUE
      }, error = function(e) FALSE)
      if (isTRUE(ok)) return(invisible(NULL))
      parts <- vector("list", nrow(models_to_run))
      done_idx <- integer()
    }
    gen <- bg_state$gen
    bg_state$df <- df
    bg_state$ctx <- NULL
    bg_state$parts <- parts
    bg_state$agg <- NULL
    bg_state$compute_seconds <- 0
    bg_state$active <- TRUE
    fit_status_state(list(df = df, status = "fitting", precomputed = FALSE, cache_hit = FALSE, seconds = NA_real_))
    spawn_proc <- if (is.null(use_proc)) metaUI_bg_worker_supported(session, bg_state$app_dir) else isTRUE(use_proc)
    todo_builtin <- setdiff(bg_state$builtin_order, done_idx)
    if (isTRUE(spawn_proc) && length(todo_builtin) > 0L) {
      proc <- tryCatch(metaUI_bg_spawn(df, models_to_run, correlation_dependent, aggregation_method[1],
        prediction_level, order_idx = todo_builtin, done_idx = done_idx, app_dir = bg_state$app_dir),
        error = function(e) NULL)
      if (!is.null(proc)) {
        bg_state$proc <- proc
        later::later(function() bg_poll(gen), delay = 0.15)
        return(invisible(NULL))
      }
    }
    later::later(function() bg_step(gen), delay = 0.05)
    invisible(NULL)
  }

  estimatesreactive <- reactive({
    df <- df_filtered()

    # Check if there are any studies left after filtering
    if (nrow(df) == 0) return(NULL)

    state_values$ever_analyzed <- TRUE

    peeked <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(peeked)) {
      bg_cancel(clear_parts = FALSE)
      res <- fit_cached(df, models_to_run, correlation_dependent, aggregation_method[1], prediction_level)
      prev_st <- isolate(fit_status_state())
      if (is.null(prev_st) || !identical(prev_st$df, df) || !identical(prev_st$status, "done")) {
        fit_status_state(list(df = df, status = "done", precomputed = isTRUE(res$precomputed), cache_hit = isTRUE(res$cache_hit), seconds = res$calculation_seconds))
      }
      go_now <- as.integer(if (is.null(isolate(input$go))) 0L else isolate(input$go))
      session$onFlushed(function() session$sendCustomMessage("metaui_fit_done", list(go = go_now)), once = TRUE)
      return(res)
    }
    if (!is.null(bg_state$latest) && identical(bg_state$latest$df, df)) {
      bg_cancel(clear_parts = FALSE)
      res <- bg_state$latest$result
      res$cache_hit <- FALSE
      prev_st <- isolate(fit_status_state())
      if (is.null(prev_st) || !identical(prev_st$df, df) || !identical(prev_st$status, "done")) {
        fit_status_state(list(df = df, status = "done", precomputed = FALSE, cache_hit = FALSE, seconds = res$calculation_seconds))
      }
      go_now <- as.integer(if (is.null(isolate(input$go))) 0L else isolate(input$go))
      session$onFlushed(function() session$sendCustomMessage("metaui_fit_done", list(go = go_now)), once = TRUE)
      return(res)
    }

    # If a background subprocess is actively fitting Summary models for this exact selection,
    # never block the Shiny event loop with a synchronous wait: harvest any just-finished parts,
    # subscribe to bg_part_tick(), and yield a live progress message so other visitors and session
    # disconnects stay responsive while bg_poll() completes assembly asynchronously.
    if (identical(bg_state$df, df) && !is.null(bg_state$parts) && length(bg_state$parts) == nrow(models_to_run) &&
        !is.null(bg_state$proc) && isTRUE(bg_state$active)) {
      bg_part_tick()
      h <- metaUI_bg_harvest(bg_state$proc, nrow(models_to_run), bg_state$parts)
      if (!is.null(h$pid)) bg_state$proc$pid <- h$pid
      bg_state$parts <- h$parts
      bg_state$compute_seconds <- bg_state$compute_seconds + h$added_seconds
      if (!is.null(h$agg)) bg_state$agg <- h$agg
      if (is.null(h$error) && !any(vapply(bg_state$parts, is.null, logical(1))) &&
          (isTRUE(h$done) || !is.null(bg_state$agg) || !metaUI_bg_alive(bg_state$proc))) {
        res <- bg_finish_assembled(df, bg_state$parts, bg_state$compute_seconds, agg = bg_state$agg, ctx = bg_state$ctx)
        go_now <- as.integer(if (is.null(isolate(input$go))) 0L else isolate(input$go))
        session$onFlushed(function() session$sendCustomMessage("metaui_fit_done", list(go = go_now)), once = TRUE)
        return(res)
      }
      if (is.null(h$error) && !isTRUE(h$done) && metaUI_bg_alive(bg_state$proc)) {
        n_total <- nrow(models_to_run)
        done_n <- sum(!vapply(bg_state$parts, is.null, logical(1)))
        next_idx <- bg_state$order[vapply(bg_state$order, function(idx) is.null(bg_state$parts[[idx]]), logical(1))]
        detail_name <- if (length(next_idx)) models_to_run$name[next_idx[1]] else "Summary models"
        shiny::validate(shiny::need(FALSE, sprintf("Finishing %s (%d of %d models complete)\\u2026", detail_name, done_n, n_total)))
      }
    }

    # If background fitting already finished some models for this exact selection, reuse them and finish only the rest.
    if (identical(bg_state$df, df) && !is.null(bg_state$parts) && length(bg_state$parts) == nrow(models_to_run)) {
      ctx <- bg_state$ctx
      parts <- bg_state$parts
      agg <- bg_state$agg
      prior_seconds <- bg_state$compute_seconds
      if (!is.null(bg_state$proc)) {
        h <- metaUI_bg_harvest(bg_state$proc, nrow(models_to_run), parts)
        parts <- h$parts
        prior_seconds <- prior_seconds + h$added_seconds
        if (!is.null(h$agg)) agg <- h$agg
      }
      bg_cancel(clear_parts = TRUE)
      prog_state <- new.env(parent = emptyenv())
      on.exit(if (!is.null(prog_state$prog)) prog_state$prog$close(), add = TRUE)
      if (isTRUE(session$isClosed())) return(NULL)
      # Only count in-process fallback fitting and assembly; subprocess time is already in prior_seconds.
      started <- proc.time()[["elapsed"]]
      if (is.null(ctx)) ctx <- metaUI_fit_prepare(df, correlation_dependent, aggregation_method[1])
      for (j in seq_len(nrow(models_to_run))) {
        if (is.null(parts[[j]])) {
          seeded <- bg_seed_from_subset(df, j)
          if (!is.null(seeded)) parts[[j]] <- seeded
        }
      }
      pending <- bg_state$order[vapply(bg_state$order, function(idx) is.null(parts[[idx]]), logical(1))]
      if (length(pending)) {
        for (k_idx in seq_along(pending)) {
          i <- pending[k_idx]
          if (is.null(prog_state$prog)) {
            prog_state$prog <- shiny::Progress$new(session, min = 0, max = length(pending))
            prog_state$prog$set(message = "Updating results")
          }
          prog_state$prog$set(value = k_idx - 1, detail = sprintf("Fitting %s (%d of %d)", models_to_run$name[i], k_idx, length(pending)))
          parts[[i]] <- metaUI_fit_one_model(models_to_run[i, , drop = FALSE], ctx, correlation_dependent, prediction_level)
        }
      }
      total_seconds <- prior_seconds + (proc.time()[["elapsed"]] - started)
      res <- metaUI_fit_assemble(ctx, parts, models_to_run, agg = agg)
      res$table$cache_hit <- FALSE
      res$cache_hit <- FALSE
      res$calculation_seconds <- total_seconds
      attr(fit_cached, "put")(df, models_to_run, correlation_dependent, aggregation_method[1], res)
      bg_state$latest <- list(df = df, result = res)
      bg_part_tick(isolate(bg_part_tick()) + 1L)
      fit_status_state(list(df = df, status = "done", precomputed = FALSE, cache_hit = FALSE, seconds = total_seconds))
      go_now <- as.integer(if (is.null(isolate(input$go))) 0L else isolate(input$go))
      session$onFlushed(function() session$sendCustomMessage("metaui_fit_done", list(go = go_now)), once = TRUE)
      return(res)
    }

    bg_cancel(clear_parts = TRUE)
    prog_state <- new.env(parent = emptyenv())
    on.exit(if (!is.null(prog_state$prog)) prog_state$prog$close(), add = TRUE)
    res <- fit_cached(df, models_to_run, correlation_dependent, aggregation_method[1], prediction_level,
      progress = function(i, total, name) {
        if (is.null(prog_state$prog)) {
          prog_state$prog <- shiny::Progress$new(session, min = 0, max = total)
          prog_state$prog$set(message = "Updating results")
        }
        prog_state$prog$set(value = i - 1, detail = sprintf("Fitting %s (%d of %d)", name, i, total))
      })
    bg_state$latest <- list(df = df, result = res)
    fit_status_state(list(df = df, status = "done", precomputed = isTRUE(res$precomputed), cache_hit = isTRUE(res$cache_hit), seconds = res$calculation_seconds))
    go_now <- as.integer(if (is.null(isolate(input$go))) 0L else isolate(input$go))
    session$onFlushed(function() session$sendCustomMessage("metaui_fit_done", list(go = go_now)), once = TRUE)
    res
  })

  # Clear any prior background job or status before visible-tab reactives run for this update.
  observeEvent(input$go, {
    bg_cancel(clear_parts = TRUE, clear_latest = TRUE)
    fit_status_state(NULL)
  }, priority = 10)

  # On multi-core hosts, start the background Summary subprocess immediately when updating on tabs
  # that do not fit Summary models themselves (Moderation, Sample, Bayesian, Effect computations, About)
  # so Summary runs on a second core in parallel with the visible tab with zero duplicate fitting.
  observeEvent(input$go, {
    tab_now <- isolate(input$metaui_tabs)
    if (!is.null(tab_now) &&
        !tab_now %in% c("Summary", "Forest plot", "Publication bias", "Outlier diagnostics") &&
        metaUI_bg_worker_supported(session, bg_state$app_dir)) {
      df_now <- tryCatch(df_filtered(), error = function(e) NULL)
      if (!is.null(df_now) && nrow(df_now)) bg_start(df_now, use_proc = TRUE)
    }
  }, priority = 5)

  # Yield queued background Summary ticks behind interactive moderator, leave-one-out, and tab actions
  # so the single R worker serves the interactive request first, then resumes without losing completed models.
  observeEvent(input$loo_refit, bg_yield(), ignoreInit = TRUE, priority = 10)
  observeEvent(input$metaui_tabs, {
    if (!identical(input$metaui_tabs, "Summary")) bg_yield()
  }, ignoreInit = TRUE, priority = 10)
  <FILTER>
  observeEvent(input$moderator, bg_yield(), ignoreInit = TRUE, priority = 10)
  </FILTER>

  # Tell the browser when the visible tab finishes flushing for this update, then start background
  # Summary fitting if not already running (covers Forest/PubBias/Outliers after subset_fit_cache
  # seeding, plus the later::later() fallback on webR, single-core hosts, and testServer).
  observeEvent(input$go, {
    go_val <- as.integer(input$go)
    session$onFlushed(function() {
      session$sendCustomMessage("metaui_fit_done", list(go = go_val))
      tab_now <- isolate(input$metaui_tabs)
      if (!is.null(tab_now) && !identical(tab_now, "Summary") && !isTRUE(bg_state$active)) {
        df_now <- tryCatch(isolate(df_filtered()), error = function(e) NULL)
        if (!is.null(df_now) && nrow(df_now) &&
            is.null(attr(fit_cached, "peek")(df_now, models_to_run, correlation_dependent, aggregation_method[1])) &&
            !(identical(bg_state$latest$df, df_now))) {
          bg_start(df_now)
        }
      }
    }, once = TRUE)
  }, priority = -10)

  # Results replace the opening view only when they exist, so visitors never see empty sections.
  output$metaui_ready <- reactive({
    req(isTruthy(input$go))
    if (!isTRUE(state_values$ever_analyzed) && nrow(df_filtered()) &&
        (is.null(input$metaui_tabs) || identical(input$metaui_tabs, "Summary"))) {
      try(estimatesreactive(), silent = TRUE)
    }
    TRUE
  })
  outputOptions(output, "metaui_ready", suspendWhenHidden = FALSE)

  output$calculation_status <- renderText({
    df <- df_filtered()
    if (!nrow(df)) return("")
    st <- fit_status_state()
    if (!is.null(st) && identical(st$df, df)) {
      if (identical(st$status, "fitting")) return("Summary models are fitting in the background\\u2026")
      if (identical(st$status, "deferred")) return("Summary models fit when you open Summary.")
      if (isTRUE(st$precomputed)) return("Precomputed when this app was built.")
      if (isTRUE(st$cache_hit)) return("Reused identical earlier fits.")
      return(sprintf("Fitted in %.2f s.", st$seconds))
    }
    peeked <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(peeked)) {
      return(if (isTRUE(peeked$precomputed)) "Precomputed when this app was built." else "Reused identical earlier fits.")
    }
    if (!is.null(bg_state$latest) && identical(bg_state$latest$df, df)) {
      return(sprintf("Fitted in %.2f s.", bg_state$latest$result$calculation_seconds))
    }
    if (is.null(input$metaui_tabs) || identical(input$metaui_tabs, "Summary")) {
      result <- estimatesreactive()
      req(result)
      return(if (isTRUE(result$precomputed)) "Precomputed when this app was built." else if (result$cache_hit) "Reused identical earlier fits." else sprintf("Fitted in %.2f s.", result$calculation_seconds))
    }
    "Summary models are fitting in the background\\u2026"
  })
  outputOptions(output, "calculation_status", suspendWhenHidden = FALSE)

  estimatesfiltered <- reactive({
    req(isTruthy(input$go))
    estimatesreactive()$table
  })

  # Complete any missing Summary models synchronously for `df` (used both when estimatesreactive()
  # finishes an in-process partial run and when an explicit download is requested mid-fit).
  estimates_complete_sync <- function(df, with_progress = TRUE) {
    peeked <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(peeked)) {
      bg_cancel(clear_parts = FALSE)
      res <- fit_cached(df, models_to_run, correlation_dependent, aggregation_method[1], prediction_level)
      prev_st <- isolate(fit_status_state())
      if (is.null(prev_st) || !identical(prev_st$df, df) || !identical(prev_st$status, "done")) {
        fit_status_state(list(df = df, status = "done", precomputed = isTRUE(res$precomputed), cache_hit = isTRUE(res$cache_hit), seconds = res$calculation_seconds))
      }
      bg_part_tick(isolate(bg_part_tick()) + 1L)
      return(res)
    }
    if (!is.null(bg_state$latest) && identical(bg_state$latest$df, df)) {
      bg_cancel(clear_parts = FALSE)
      res <- bg_state$latest$result
      res$cache_hit <- FALSE
      prev_st <- isolate(fit_status_state())
      if (is.null(prev_st) || !identical(prev_st$df, df) || !identical(prev_st$status, "done")) {
        fit_status_state(list(df = df, status = "done", precomputed = FALSE, cache_hit = FALSE, seconds = res$calculation_seconds))
      }
      bg_part_tick(isolate(bg_part_tick()) + 1L)
      return(res)
    }
    ctx <- NULL
    parts <- vector("list", nrow(models_to_run))
    agg <- NULL
    prior_seconds <- 0
    if (identical(bg_state$df, df) && !is.null(bg_state$parts) && length(bg_state$parts) == nrow(models_to_run)) {
      ctx <- bg_state$ctx
      parts <- bg_state$parts
      agg <- bg_state$agg
      prior_seconds <- bg_state$compute_seconds
      if (!is.null(bg_state$proc)) {
        h <- metaUI_bg_harvest(bg_state$proc, nrow(models_to_run), parts)
        parts <- h$parts
        prior_seconds <- prior_seconds + h$added_seconds
        if (!is.null(h$agg)) agg <- h$agg
      }
    }
    bg_cancel(clear_parts = TRUE)
    prog_state <- new.env(parent = emptyenv())
    on.exit(if (!is.null(prog_state$prog)) prog_state$prog$close(), add = TRUE)
    if (isTRUE(session$isClosed())) return(NULL)
    started <- proc.time()[["elapsed"]]
    if (is.null(ctx)) ctx <- metaUI_fit_prepare(df, correlation_dependent, aggregation_method[1])
    for (j in seq_len(nrow(models_to_run))) {
      if (is.null(parts[[j]])) {
        seeded <- bg_seed_from_subset(df, j)
        if (!is.null(seeded)) parts[[j]] <- seeded
      }
    }
    pending <- bg_state$order[vapply(bg_state$order, function(idx) is.null(parts[[idx]]), logical(1))]
    if (length(pending)) {
      for (k_idx in seq_along(pending)) {
        i <- pending[k_idx]
        if (isTRUE(with_progress)) {
          if (is.null(prog_state$prog)) {
            prog_state$prog <- shiny::Progress$new(session, min = 0, max = length(pending))
            prog_state$prog$set(message = "Updating results")
          }
          prog_state$prog$set(value = k_idx - 1, detail = sprintf("Fitting %s (%d of %d)", models_to_run$name[i], k_idx, length(pending)))
        }
        parts[[i]] <- metaUI_fit_one_model(models_to_run[i, , drop = FALSE], ctx, correlation_dependent, prediction_level)
      }
    }
    total_seconds <- prior_seconds + (proc.time()[["elapsed"]] - started)
    res <- metaUI_fit_assemble(ctx, parts, models_to_run, agg = agg)
    res$table$cache_hit <- FALSE
    res$cache_hit <- FALSE
    res$calculation_seconds <- total_seconds
    attr(fit_cached, "put")(df, models_to_run, correlation_dependent, aggregation_method[1], res)
    bg_state$latest <- list(df = df, result = res)
    bg_part_tick(isolate(bg_part_tick()) + 1L)
    fit_status_state(list(df = df, status = "done", precomputed = FALSE, cache_hit = FALSE, seconds = total_seconds))
    res
  }

  # Explicit full-workbook and reproduction-code downloads need a complete table even if triggered
  # while a background Summary subprocess is still running. Finishing directly via
  # estimates_complete_sync() avoids reusing a cached validation error from estimatesreactive()
  # and bumps bg_part_tick() so an open Summary tab also updates to the finished results.
  estimates_table_sync <- function() {
    df <- df_filtered()
    if (!nrow(df)) return(NULL)
    # Only bypass estimatesfiltered() when an active background subprocess is mid-fit and would
    # otherwise yield a progress validation message; completed Summary results (including with
    # fit_cache_entries = 0) are reused directly without refitting.
    if (identical(bg_state$df, df) && !is.null(bg_state$proc) && isTRUE(bg_state$active)) {
      res <- estimates_complete_sync(df, with_progress = FALSE)
      return(if (is.null(res)) NULL else res$table)
    }
    estimatesfiltered()
  }

  # Aggregated values meta-analysis ----------------------------------------------


  # Six entries cover all computations of one selection; 0 keeps the cache opt-out.
  comparison_cache <- metaUI_fit_cache(if (<<opts$fit_cache_entries>> == 0) 0L else 6L, limit = 6L)
  comparison_models <- models_to_run[models_to_run$code %in% metaUI_summary_codes, , drop = FALSE]
  computations_comparison <- eventReactive(input$go, {
    df <- df_filtered()
    if (!nrow(df)) return(data.frame(status = "unsupported", reason = "No eligible rows selected"))
    if (!nrow(comparison_models)) return(data.frame(status = "unsupported", reason = "No multilevel, RVE or random-effects specification is present."))
    choices <- metaUI_computations(metaUI__df)
    do.call(rbind, lapply(seq_along(choices), function(i) {
      result <- comparison_cache(metaUI_select_computation(df, unname(choices[i]), contract = attr(df, "metaUI_source_data")), comparison_models,
        correlation_dependent, aggregation_method[1], prediction_level)$table
      data.frame(computation = names(choices)[i], result, row.names = NULL)
    }))
  })
  # Shown like the Summary table; downloads keep all raw columns.
  output$computation_comparison <- renderText({
    table <- metaUI_truncate(computations_comparison(), value_bounds, c("LCL", "UCL"))
    esc <- function(x) htmltools::htmlEscape(as.character(x))
    if (!"es" %in% names(table))
      return(paste0(\'<table class="table"><thead><tr><th>Note</th></tr></thead><tbody>\',
        paste0("<tr><td>", esc(vapply(table$reason, metaUI_visitor_message, character(1))), "</td></tr>", collapse = ""),
        "</tbody></table>"))
    ok <- table$status == "ok"
    digits <- metaUI_digits(table$LCL[ok], table$UCL[ok])
    f <- function(x) metaUI_minus(formatC(x, format = "f", digits = digits))
    types <- unique(stats::na.omit(table$interval_type[ok]))
    default_ci <- length(types) == 1L && identical(types, "Confidence interval (coverage model-dependent)")
    interval_head <- if (default_ci) ci_label else "Interval"
    warn_raw <- if ("warnings" %in% names(table)) ifelse(is.na(table$warnings), "", as.character(table$warnings)) else rep("", nrow(table))
    note_text <- vapply(seq_len(nrow(table)), function(i) metaUI_visitor_footnote(table$reason[i], warn_raw[i], !ok[i]), character(1))
    warned <- which(nzchar(note_text))
    num <- \' style="text-align:right;white-space:nowrap;"\'
    rows <- vapply(seq_len(nrow(table)), function(i) {
      mark <- if (i %in% warned) paste0(\'<sup class="metaui-note-mark">\', match(i, warned), "</sup>") else ""
      type_note <- if (ok[i] && !default_ci && !is.na(table$interval_type[i]) && !identical(table$interval_type[i], "Confidence interval (coverage model-dependent)"))
        paste0(\'<span class="metaui-row-note">\', esc(table$interval_type[i]), "</span>") else ""
      model_cell <- paste0(esc(table$Model[i]),
        if (!is.null(primary_model) && !is.null(primary_note) && nzchar(primary_note) && identical(table$Model[i], primary_model)) paste0(\' <span class="metaui-primary-note">(\', esc(primary_note), ")</span>"),
        mark, type_note)
      if (ok[i]) {
        est_cell <- paste0("<td", num, ">", f(table$es[i]), "</td>")
        ci_cell <- if (is.finite(table$LCL[i]) && is.finite(table$UCL[i]))
          paste0("<td", num, ">[", f(table$LCL[i]), ", ", f(table$UCL[i]), "]</td>") else "<td></td>"
        k_cell <- if (is.finite(table$k[i]))
          paste0("<td", num, ">", format(table$k[i], big.mark = ",", trim = TRUE), "</td>") else "<td></td>"
      } else {
        est_cell <- paste0("<td>Not estimated: ", esc(metaUI_visitor_reason(table$reason[i], warn_raw[i])), "</td>")
        ci_cell <- "<td></td>"
        k_cell <- "<td></td>"
      }
      paste0("<tr><td>", esc(table$computation[i]), "</td><td>", model_cell, "</td>", est_cell, ci_cell, k_cell, "</tr>")
    }, character(1))
    notes <- if (length(warned)) paste0(\'<ol class="metaui-warnings">\',
      paste0("<li>", esc(table$computation[warned]), " \\u2014 ", esc(table$Model[warned]), ": ", esc(note_text[warned]), "</li>", collapse = ""), "</ol>") else ""
    paste0(\'<table class="table"><thead><tr><th>Computation</th><th>Model</th><th\', num, \'>Estimate</th><th\', num, \'>\',
      esc(interval_head), \'</th><th\', num, \'><i>k</i></th></tr></thead><tbody>\',
      paste(rows, collapse = ""), "</tbody></table>", notes, metaUI_truncation_note(table))
  })
  output$computation_note <- renderUI({
    id <- if (is.null(input$computation)) "primary" else input$computation
    specs <- metaUI_computation_specs(metaUI__df)
    spec <- Filter(function(x) x$id == id, specs)
    p(class = "metaui-note", if (length(spec)) spec[[1]]$justification else "As supplied by the authors.",
      "The z-score filter uses the primary computation.")
  })

  bayesian_options <- <<paste(deparse(opts$bayesian), collapse = "\n")>>
  bayesian_sensitivity <- eventReactive(input$go, {
    df <- df_filtered()
    if (!nrow(df)) return(data.frame(status = "unsupported", reason = "No eligible rows selected"))
    cached <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    idx <- if (is.null(bayesian_options)) integer() else which(models_to_run$code == metaUI_bayesian_spec(bayesian_options)$code)
    primary <- if (!is.null(cached) && length(idx)) cached$fits[[idx[1]]] else NULL
    metaUI_bayesian_sensitivity(if (!is.null(cached)) cached$df_agg else df_agg(), bayesian_options, primary)
  })
  # Shown like the Summary; the downloads keep the raw columns.
  output$bayesian_sensitivity <- renderText({
    table <- bayesian_sensitivity()
    esc <- function(x) htmltools::htmlEscape(as.character(x))
    if (!"median" %in% names(table))
      return(paste0(\'<table class="table"><thead><tr><th>Note</th></tr></thead><tbody>\',
        paste0("<tr><td>", esc(vapply(table$reason, metaUI_visitor_message, character(1))), "</td></tr>", collapse = ""),
        "</tbody></table>"))
    df <- df_filtered()
    digits <- metaUI_digits(table$LCL, table$UCL)
    f <- function(x) metaUI_minus(formatC(x, format = "f", digits = digits))
    ok <- table$status == "ok"
    fit <- metaUI_scale(df$metaUI__es_type[1])$fit
    tau_head <- paste0("\\u03c4, posterior median", if (nzchar(fit)) paste0(" (", fit, ")") else "")
    num <- \' style="text-align:right;white-space:nowrap;"\'
    rows <- vapply(seq_len(nrow(table)), function(i) {
      prior <- paste0(format(signif(table$tau_prior_scale[i], 3)), if (abs(table$tau_prior_scale[i] - bayesian_options$tau_scale) < 1e-12) " (baseline)" else "")
      if (ok[i]) {
        est <- paste0("<td", num, ">", f(table$median[i]), " [", f(table$LCL[i]), ", ", f(table$UCL[i]), "]</td>")
        tau <- paste0("<td", num, ">", metaUI_minus(formatC(table$tau_median[i], format = "f", digits = 3)), "</td>")
      } else {
        est <- paste0("<td>Not estimated: ", esc(metaUI_visitor_message(table$reason[i])), "</td>")
        tau <- "<td></td>"
      }
      paste0("<tr><td>", esc(prior), "</td>", est, tau, "</tr>")
    }, character(1))
    paste0(\'<table class="table"><thead><tr><th>Prior scale for \\u03c4</th><th\', num, \'>Estimate [95% credible interval]</th><th\', num, \'>\',
      tau_head, "</th></tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")
  })

  df_agg <- reactive({
    df <- df_filtered()
    if (!nrow(df)) return(df)
    cached <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(cached)) return(cached$df_agg)
    metaUI_aggregate(df, correlation_dependent, aggregation_method[1])
  })

  sample_overview <- reactive({
    df <- df_filtered()

    count <- function(x) format(x, big.mark = ",", scientific = FALSE)
    overview <- data.frame(Sources = if ("metaUI__article_label" %in% names(df)) count(length(unique(df$metaUI__article_label))) else NA,
      Studies = count(length(unique(df$metaUI__study_id))), Effects = count(nrow(df)), check.names = FALSE)
    if (is.na(overview$Sources)) overview$Sources <- NULL
    # Effects from one study can share participants, so each study counts once, at its largest N.
    if ("metaUI__N" %in% names(df) && any(is.finite(df$metaUI__N)))
      overview[["Total N"]] <- count(sum(tapply(df$metaUI__N, as.character(df$metaUI__study_id), function(n) if (any(is.finite(n))) max(n, na.rm = TRUE) else 0)))
    overview
  })

  output$sample_overview <- renderTable(sample_overview())

  known_interval_models <- <<paste(deparse(opts$known_interval_models), collapse = "\n")>>
  chosen_bound <- reactive({
    value <- input$sesoi
    if (is.null(value) || is.na(value)) return(NULL)
    # Validate the bound alone; empty selections have no estimates table.
    metaUI_interval_assessment(data.frame(Model = character(), status = character(), LCL = numeric(), UCL = numeric()),
      value, metaUI__df$metaUI__display_scale[1])
    # For ratios, 0.8 and 1.25 name the same bounds; the larger is kept.
    if (ratio_scale) max(value, 1 / value) else value
  })
  interval_assessment <- reactive({
    if (is.null(estimatesfiltered())) return(data.frame(assessment = "Not assessed", reason = "No eligible rows selected"))
    tryCatch(metaUI_interval_assessment(estimatesfiltered(), chosen_bound(),
      metaUI__df$metaUI__display_scale[1], known_interval_models),
      error = function(e) data.frame(assessment = "Not assessed", reason = conditionMessage(e), bound = input$sesoi))
  })
  # Downloads keep every column; the visitor sees what the chosen bound decides.
  output$equivalence <- renderTable({
    req(is.null(input$metaui_tabs) || identical(input$metaui_tabs, "Summary"))
    table <- interval_assessment()
    # Without a valid bound there is nothing to tabulate; the reason is given below.
    if (!"threshold" %in% names(table)) return(NULL)
    bound <- tryCatch(chosen_bound(), error = function(e) NULL)
    # Rounded up, so that the shown bound still contains the interval; downloads keep every digit.
    # Where rounding up would reach a bound the interval lies strictly inside, more digits are shown.
    threshold <- vapply(table$threshold, function(x) {
      if (is.na(x)) return("")
      for (digits in 3:12) {
        shown <- ceiling(x * 10^digits + 1e-9) / 10^digits
        if (is.null(bound) || x >= bound || shown < bound) break
      }
      formatC(shown, format = "f", digits = digits)
    }, character(1))
    within <- if (ratio_scale) "90% interval lies within 1/x to x, x =" else "90% interval lies within \\u00b1"
    shown_model <- metaUI_primary_label(table$Model, primary_model, primary_note)
    if (is.null(bound)) return(stats::setNames(data.frame(shown_model, threshold), c("Model", within)))
    stats::setNames(data.frame(shown_model, table$assessment, threshold), c("Model", "Assessment", within))
  }, align = "?")
  # The answer leads, directly under the bound it answers.
  output$equivalence_verdict <- renderUI({
    req(is.null(input$metaui_tabs) || identical(input$metaui_tabs, "Summary"))
    table <- interval_assessment()
    bound <- tryCatch(chosen_bound(), error = function(e) NULL)
    req(!is.null(bound), "assessment" %in% names(table))
    # Only models with an interval are assessed; the others are counted separately.
    assessed <- table$assessment != "Not assessed"
    p(class = "metaui-reading", HTML(paste0("<b>", sum(grepl("within bounds", table$assessment, fixed = TRUE)), " of ", sum(assessed), "</b> 90% ", if (sum(assessed) == 1L) "interval lies" else "intervals lie", " within ", if (ratio_scale) paste0(format(signif(min(bound, 1 / bound), 3)), " to ", format(signif(max(bound, 1 / bound), 3))) else paste0("\\u00b1", format(bound)), ".",
      if (any(!assessed)) paste0(" ", sum(!assessed), if (sum(!assessed) == 1L) " model was" else " models were", " not estimated or gave no 90% interval, so ", if (sum(!assessed) == 1L) "it is" else "they are", " not assessed.") else "")))
  })
  # The small-sample corrections of the default models that this app fits (see Methods).
  small_sample_text <- paste(c(
    if (any(models_to_run$code == metaUI_code_multilevel)) "The multilevel model\\u2019s intervals use a t distribution with containment degrees of freedom.",
    if (any(models_to_run$code == metaUI_code_rve)) "RVE uses Tipton\\u2019s small-sample correction.",
    if (any(models_to_run$code == metaUI_code_random)) "The random-effects model uses the Hartung-Knapp adjustment."), collapse = " ")
  output$equivalence_note <- renderUI({
    req(is.null(input$metaui_tabs) || identical(input$metaui_tabs, "Summary"))
    table <- interval_assessment()
    tagList(
      if ("reason" %in% names(table)) p(class = "metaui-reason", table$reason),
      # Defines the labels in the table, which the downloads keep word for word.
      if (!"reason" %in% names(table) && any(table$assessment %in% c("Interval within bounds", "Exceeds positive bound", "Exceeds negative bound", "Exceeds upper bound", "Exceeds lower bound", "Inconclusive")))
        p(class = "metaui-note", if (ratio_scale) "Interval within bounds: the whole 90% interval lies between the lower and the upper bound. Exceeds upper (lower) bound: the whole interval lies above the upper bound (below the lower one). Inconclusive: the interval crosses a bound."
          else "Interval within bounds: the whole 90% interval lies between the negative and the positive bound. Exceeds positive (negative) bound: the whole interval lies above the positive bound (below the negative one). Inconclusive: the interval crosses a bound."),
      tags$details(class = "metaui-help", tags$summary("How to read this assessment"), tags$p(if (ratio_scale) "An interval that lies strictly inside the bounds rejects, at .05 each, both an effect at or below the lower bound and one at or above the upper bound." else "An interval that lies strictly inside the bounds rejects, at .05 each, both an effect at or below the negative bound and one at or above the positive bound.", " This pair of one-sided tests (TOST) is the usual equivalence test, and its 90% interval matches it; requiring the 95% interval would make the test stricter than its stated level. For default models, the intervals rest on the model assumptions. Custom intervals have unknown coverage. For Bayesian rows, a 90% credible interval inside the bounds means at least 90% posterior probability within them; it depends on the prior and is not a TOST. ", small_sample_text, " Bias-adjusted models rest on their own assumptions. This assesses the average effect; individual true effects can still exceed the bound.")))
  })

  # MODEL COMPARISON -----------------------------------------------------
  # Authors may declare one primary model (labels_and_options.R). It is listed first
  # and never replaced by another model when it cannot be estimated.
  primary_index <- function(table) if (is.null(primary_model)) integer() else which(table$Model == primary_model)
  display_order <- function(table) { first <- primary_index(table); c(first, setdiff(seq_len(nrow(table)), first)) }
  ci_label <- paste(gsub(" ", "", ci_width), "CI")

  output$no_effects <- reactive(isTruthy(input$go) && !nrow(df_filtered()))
  outputOptions(output, "no_effects", suspendWhenHidden = FALSE)

  output$primary_estimate <- renderUI({
    req(is.null(input$metaui_tabs) || identical(input$metaui_tabs, "Summary"))
    if (!nrow(df_filtered())) {
      counts <- attr(df_filtered(), "metaUI_filter_report")$successive_filter_exclusions
      filter_cols <- grep("^metaUI__filter_", names(metaUI__df), value = TRUE)
      labels <- c(stats::setNames(sub("^metaUI__filter_", "", filter_cols), metaUI_filter_id(filter_cols)), outliers_z_scores = "z-score range")
      last <- names(counts)[max(which(unlist(counts) > 0), 0)]
      return(div(class = "metaui-empty", role = "status", tags$p(class = "metaui-empty-title", "No effects match this selection"),
        tags$p(if (length(last)) paste0("The ", unname(labels[last]), " filter removed the last remaining effects. "), "Change it, or ", tags$button(type = "button", class = "metaui-reset-link", "reset the filters"), " to select every effect again.")))
    }
    computed <- estimatesfiltered()
    req(computed)
    table <- metaUI_truncate(computed, value_bounds)
    # Small selections are where the caveat matters most, with or without a declared primary model.
    few_studies <- function(estimated) {
      studies <- length(unique(df_filtered()$metaUI__study_id))
      if (estimated && studies < 10L) tags$p(class = "metaui-primary-warning", paste0("With only ", studies, if (studies == 1L) " study" else " studies",
        ", these estimates are fragile: the variation between studies is poorly estimated, intervals can be too narrow or very wide, and bias-adjusted estimates are unstable."))
    }
    if (is.null(primary_model)) return(div(class = "metaui-primary metaui-primary-none",
      tags$p("The authors have not marked a primary model. The rows below are alternative estimators for the same selection; they answer different questions and the app does not choose between them."),
      few_studies(any(table$status == "ok")), metaUI_author_note("primary")))
    index <- primary_index(table)
    if (!length(index)) return(div(class = "metaui-primary metaui-primary-missing", role = "alert",
      tags$p(tags$b("Primary model not found: "), primary_model, ". Check the name in labels_and_options.R against models.R.")))
    row <- table[index[1], ]
    digits <- metaUI_digits(table$LCL[table$status == "ok"], table$UCL[table$status == "ok"])
    fmt <- function(x) metaUI_minus(formatC(x, format = "f", digits = digits))
    # Default models give 95% intervals; custom models are labelled as their authors declared them.
    type <- if (is.na(row$interval_type)) "" else row$interval_type
    interval <- if (startsWith(type, "Confidence interval (coverage model-dependent)")) ci_label else
      if (startsWith(type, "95% central credible")) "95% credible interval" else
      if (!nzchar(type) || grepl("unknown", type, fixed = TRUE)) "interval (coverage unknown)" else htmltools::htmlEscape(type)
    unit <- metaUI_count_unit(row, length(unique(df_filtered()$metaUI__study_id)))
    if (isTRUE(as.numeric(row$k) == 1)) unit <- c(studies = "study", effects = "effect", "")[[if (unit %in% c("studies", "effects")) unit else 3L]]
    div(class = "metaui-primary", role = "region", `aria-label` = "Primary analysis",
      if (row$status == "ok") tags$p(class = "metaui-primary-value", HTML(paste0("Estimated effect: ", metaUI_label_html(if (metaUI__df$metaUI__es_type[1] %in% c("ZCOR", "COR")) "r" else metaUI_eff_size_type_label), " = <b>", fmt(row$es), "</b>, ",
        if (is.na(row$LCL) || is.na(row$UCL)) "no interval reported"
        else if (nchar(interval) <= 10L) paste0(\'<span class="metaui-ci-nowrap">\', interval, " [", fmt(row$LCL), ", ", fmt(row$UCL), "]</span>")
        else paste0(interval, \' <span class="metaui-ci-nowrap">[\', fmt(row$LCL), ", ", fmt(row$UCL), "]</span>"))))
      else tags$p(class = "metaui-primary-gap", tags$b("Not estimated for this selection: "), metaUI_visitor_reason(row$reason, row$warnings), " The app does not substitute another model.", HTML(metaUI_author_reason(row$reason))),
      # The headline already gives the sign and the interval; this adds what it cannot.
      { reading <- if (row$status == "ok") trimws(paste0(
          { others <- table[-index[1], , drop = FALSE]; others <- others[others$status == "ok", , drop = FALSE]
            if (nrow(others) > 1L) paste0("Across the ", nrow(others), " other estimators, estimates range from ", fmt(min(others$es)), " to ", fmt(max(others$es)), ".") else "" },
          # An introduction from the authors states the direction in their own words.
          if (nzchar(welcome_text)) "" else switch(metaUI__df$metaUI__direction[1], positive = if (ratio_scale) " Ratios above 1 are in the direction the authors expected." else " Positive values are in the direction the authors expected.",
            negative = if (ratio_scale) " Ratios below 1 are in the direction the authors expected." else " Negative values are in the direction the authors expected.", ""))) else ""
        if (nzchar(reading)) tags$p(class = "metaui-primary-reading", reading) },
      # How far true effects spread around the average, where the model gives a prediction interval.
      # With fewer than three studies the spread between studies is barely estimable, so no interval is given.
      if (row$status == "ok" && isTRUE(is.finite(row$PI_LCL)) && isTRUE(is.finite(row$PI_UCL)) && length(unique(df_filtered()$metaUI__study_id)) >= 3L) tags$p(class = "metaui-primary-reading",
        paste0("In a comparable new study, the effect is expected to lie between ", fmt(row$PI_LCL), " and ", fmt(row$PI_UCL), " (", prediction_level, "% prediction interval).")),
      # A limit shown here that was truncated at -1 or 1 is named as such.
      { shown_limits <- intersect(c("LCL", "UCL", if (length(unique(df_filtered()$metaUI__study_id)) >= 3L) c("PI_LCL", "PI_UCL")), names(row))
        if (row$status == "ok" && any(unlist(row[shown_limits]) != unlist(computed[index[1], shown_limits]), na.rm = TRUE))
          tags$p(class = "metaui-primary-reading metaui-truncation-note", metaUI_truncation_text) },
      # The tinted first row of the table below names the model and its k; the line here names it when no estimate is shown or when the authors attached a primary note.
      { primary_shown <- metaUI_primary_label(row$Model, primary_model, primary_note)
        label <- trimws(paste0(if (row$status != "ok") paste0(primary_shown, ". Primary analysis, chosen by the authors.") else if (!is.null(primary_note) && nzchar(primary_note)) paste0("Primary analysis: ", primary_shown, ".") else "",
          if (grepl("hedges|cohen|standardi[sz]ed mean|^smd$", metaUI_eff_size_type_label, ignore.case = TRUE)) " Effects are standardized mean differences, in standard deviations." else
          # The headline names r alone; a qualified label (adjusted for attenuation, say) is given here.
          if (metaUI__df$metaUI__es_type[1] %in% c("ZCOR", "COR") && !tolower(metaUI_eff_size_type_label) %in% c("r", "correlation r", "correlation")) paste0(" Effects are correlations: ", metaUI_eff_size_type_label, ".") else
          if (ratio_scale) paste0(" Effects are ", metaUI_scale(metaUI__df$metaUI__es_type[1])$name, "s: 1 means no difference between the groups.") else ""))
        if (nzchar(label)) tags$p(class = "metaui-primary-label", label) },
      if (row$status == "ok" && nzchar(row$warnings)) tags$p(class = "metaui-primary-warning", paste("Warnings:", metaUI_visitor_warnings(row$warnings))),
      few_studies(row$status == "ok"))
  })

  observe({
    fit_status_state()
    df <- df_filtered()
    peeked <- if (nrow(df)) attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1]) else NULL
    has_primary <- if (!is.null(peeked)) length(primary_index(peeked$table)) > 0 else !is.null(primary_model) && primary_model %in% models_to_run$name && nrow(df) > 0
    shinyjs::toggleClass("effectestimate_box", "metaui-has-primary", condition = isTRUE(has_primary))
  })

  output$scale_note <- renderUI({
    metric <- metaUI__df$metaUI__es_type[1]
    direction <- metaUI__df$metaUI__direction[1]
    scale_text <- if (metric == "ZCOR") paste("Correlations are fitted as Fisher z and shown as r.",
      "Slopes of numeric moderators, heterogeneity variances and the Egger test have no r equivalent and stay on the Fisher z scale.") else
      if (metric == "COR") paste("Correlations are fitted on the r scale, as the authors supplied them, without transformation.",
        "The publication-bias analyses (trim-and-fill, p-uniform*, the selection model, PET-PEESE, the funnel plot, Egger\\u2019s test, p-curve and z-curve)",
        "are fitted on Fisher z instead, because they assume standard errors that do not depend on the effect; their estimates are shown as r,",
        "correlations of \\u22121 or 1 (which have no z) are left out of them, and the Egger test stays on the Fisher z scale.") else
      if (ratio_scale) { name <- metaUI_scale(metric)$name
        paste0(if (length(metaUI_count_columns(metaUI__df))) paste0("Each ", name, " was computed from the study&rsquo;s 2&times;2 table of counts (metafor::escalc), adding 0.5 to every cell of a table with a zero cell. ", metaUI_double_zero_text(metaUI__df)) else "",
          "Models are fitted to log ", name, "s, on which sampling errors are roughly normal; estimates, confidence and prediction intervals are shown as ", name, "s by exponentiating. ",
          if (metric == "OR") "An " else "A ", name, " of 1 means no difference; plots use a log axis, so that ratios such as 0.5 and 2 lie equally far from 1. ",
          "Slopes of numeric moderators (change in the log ", name, " per unit), heterogeneity variances and the Egger test have no ratio equivalent and stay on the log scale. ",
          "Downloads give es, LCL, UCL and the prediction and 90% intervals as ", name, "s; fit_es, fit_LCL and fit_UCL, and the effect sizes and variances in the dataset, are log ", name, "s.") } else
      paste0("Effects are fitted and shown on the scale the authors chose: ", metaUI_label_html(metaUI_eff_size_type_label), ".")
    direction_text <- if (direction == "unspecified") paste("The authors stated no expected direction. Methods that need one (by default p-uniform*,",
      "the Hedges-Vevea selection model and p-curve) are reported as unsupported rather than guessed.") else
      paste0("Direction the authors expected: ", direction, if (ratio_scale) (if (direction == "positive") " (ratios above 1)" else " (ratios below 1)") else "", ". Direction-dependent methods (p-uniform*, the Hedges-Vevea selection model, p-curve) analyze effects in that direction",
        if (direction == "negative") "; their inputs are sign-flipped for fitting and their estimates flipped back for display" else "", ". PET-PEESE tests PET\'s intercept one-sided in that direction. Other models are two-sided.")
    # With one effect per study there is no within-study dependence to describe.
    dependence_text <- if (!anyDuplicated(df_filtered()$metaUI__study_id)) paste("In this selection every study contributes one effect, and studies are assumed independent.",
        if (any(models_to_run$code == metaUI_code_multilevel)) paste("Effect-level and study-level models therefore use the same data, and the multilevel model is the standard random-effects model (REML).",
          "Its interval uses a t distribution with k \\u2212 1 degrees of freedom; trim-and-fill uses the Hartung-Knapp adjustment, so their intervals can differ slightly.") else
          "Effect-level and study-level models therefore use the same data.") else
      paste0("Effects from the same study are assumed to correlate at ", correlation_dependent, ". ",
      if (aggregation_method[1] == "first") "Study-level models use only the first selected effect from each study; the multilevel model uses the correlation for the sampling errors, and RVE for its weights." else
      if (aggregation_method[1] == "gls") "Study-level models use it to combine the effects within each study (inverse-covariance GLS average), the multilevel model for the sampling errors, and RVE for its weights." else
      "Study-level models combine the effects within each study as an unweighted average (Borenstein et al., 2009) and use this correlation for its sampling variance. The multilevel model uses it for the sampling errors, and RVE for its weights.",
      " Effect-level models (by default multilevel and RVE) use every selected effect. Studies are assumed independent.")
    gls_note <- if (anyDuplicated(df_filtered()$metaUI__study_id) && aggregation_method[1] == "gls")
      metaUI_gls_note(attr(df_agg(), "metaUI_aggregation_diagnostics")) else ""
    tagList(tags$h4("Scale, direction and dependence"), tags$p(HTML(scale_text)), tags$p(direction_text), tags$p(dependence_text),
      if (nzchar(gls_note)) tags$p(class = "metaui-note metaui-warning-text", gls_note))
  })

  # MODEL COMPARISON TABLE -------------------------------------------------------------------
  # Display formatting only: downloads keep the full estimatesfiltered() table.
  # Summary rows are back-transformed to r for correlations; say so on the axis.
  output$effectestimate <- renderText({
    req(is.null(input$metaui_tabs) || identical(input$metaui_tabs, "Summary"))
    table <- metaUI_truncate(estimatesfiltered(), value_bounds, c("LCL", "UCL"))
    req(table)
    paste0(metaUI_estimates_html(table, primary_index(table),
      axis_title = metaUI_eff_size_type_label,
      bound = tryCatch(chosen_bound(), error = function(e) NULL),
      studies = length(unique(df_filtered()$metaUI__study_id)), independent = !anyDuplicated(df_filtered()$metaUI__study_id), ratio = ratio_scale, primary_note = primary_note),
      metaUI_truncation_note(table))
  })


  <FILTER>
  # Sample overview per filter/moderator -----------------------------------------------------------

       <FILTER>
    <<purrr::map_chr(filters, \\(f) {
      if (f$type == "numeric") {
        glue::glue("
    output$`summary_{f$id}_table` <- renderTable({{ # {{ escapes the glue syntax
    df <- df_filtered()
    summary <- summarise_numeric(df[[{metaUI_r_string(f$col)}]], {metaUI_r_string(stringr::str_remove(f$col, \'metaUI__filter_\'))})
    summary$Value <- sub(\'[.]00$\', \'\', summary$Value)
    summary[summary$Statistic != \'Var\', , drop = FALSE]
  }})

  output$`summary_{f$id}_plot` <- renderPlot({{
    plot_colours <- plot_palette() # light or dark, as the browser asks; downloads stay light
    df <- df_filtered()
    ggplot2::ggplot(df, ggplot2::aes(x = .data[[{metaUI_r_string(f$col)}]])) +
      ggplot2::geom_histogram(na.rm = TRUE, bins = 24, fill = plot_colours$bars, colour = plot_colours$background, linewidth = .3) +
      ggplot2::scale_y_continuous(limits = function(x) range(pretty(c(0, x), 3)), breaks = function(x) unique(floor(pretty(x, 3))), name = \'Effects\', expand = ggplot2::expansion(mult = 0)) +
      metaUI_plot_theme(plot_colours) +
      ggplot2::theme(axis.title.x = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank())
  }}, bg = \'transparent\', alt = paste0(\'Histogram of \', {metaUI_r_string(stringr::str_remove(f$col, \'metaUI__filter_\'))}, \' in the selected effects; the table beside it gives the summary values.\'))
  ")
      } else {
        glue::glue("
          output$`summary_{f$id}_table` <- renderText({{
    df <- df_filtered()
    metaUI_bars_html(summarise_categorical(df[[{metaUI_r_string(f$col)}]], {metaUI_r_string(stringr::str_remove(f$col, \'metaUI__filter_\'))}), {metaUI_r_string(stringr::str_remove(f$col, \'metaUI__filter_\'))})
  }})
        ")
      }
    }) %>% paste(collapse = "\n")>>

  </FILTER>

  # Sample table -----------------------------------------------------------

  selected_references <- reactive(metaUI_selected_references(metaUI_study_info, df_filtered()$metaUI__study_id))
  output$references_txt <- downloadHandler(filename = function() download_name("references.txt"), content = function(file) {
    references <- selected_references()$Reference
    writeLines(enc2utf8(paste0(references[nzchar(references)], "\n")), file, useBytes = TRUE)
  })
  output$references_bib <- downloadHandler(filename = function() download_name("references.bib"), content = function(file) {
    refs <- selected_references()
    missing <- refs$Reference[is.na(refs$bibtex)]
    writeLines(enc2utf8(c(unique(stats::na.omit(refs$bibtex)), if (length(missing)) c("", "% References without a BibTeX entry:", paste("%", missing)))), file, useBytes = TRUE)
  })
  output$references_xlsx <- downloadHandler(filename = function() download_name("references.xlsx"), content = function(file) {
    writexl::write_xlsx(selected_references()[c("Study", "Reference", "Link")], file)
  })

  output$sample_table <- DT::renderDataTable({
    df <- df_filtered()

    out <- df %>%
      dplyr::select(dplyr::any_of("metaUI__article_label"),
        Study =
          "metaUI__study_id", metaUI__key = "metaUI__study_id", N = "metaUI__N",
        "Effect size" = "metaUI__effect_size", "metaUI__pvalue",
        dplyr::starts_with("metaUI__filter_"), dplyr::any_of("metaUI__url")
      ) %>%
      dplyr::rename_with(~ stringr::str_replace(.x, "metaUI__filter_", "") %>%
        stringr::str_replace("metaUI__article_label", "Source") %>%
        stringr::str_replace("metaUI__url", "URL")) %>%
      dplyr::mutate(metaUI__pvalue = fmt_p(.data$metaUI__pvalue, include_equal = FALSE),
        `Effect size` = metaUI_show(.data[["Effect size"]], df)) %>%
      dplyr::arrange(.data$Study)

    # Study labels that already name their source make the Source column a repeat.
    source <- if ("Source" %in% names(out)) as.character(out$Source) else NULL
    if (!is.null(source) && all(is.na(source) | startsWith(as.character(out$Study), source))) out$Source <- NULL
    view <- if (identical(input$sample_view, "sources") && !is.null(source)) "sources" else if (identical(input$sample_view, "studies")) "studies" else "effects"
    if (view == "studies") out <- metaUI_study_rows(out)
    source_studies <- NULL
    if (view == "sources") {
      # One row per source: its studies are counted, and the source label stands in the first column.
      source[is.na(source)] <- "(Missing)"
      study_count <- tapply(out$Study, source, function(x) length(unique(x)))
      source_studies <- split(as.character(out$metaUI__key), source)
      out$Source <- NULL
      out$Study <- source; out$metaUI__key <- source
      out <- metaUI_study_rows(out)
      out <- cbind(out[1], Studies = as.vector(study_count[out$Study]), out[-1])
    }
    unit <- view

    if ("URL" %in% names(out)) {
      # Only web addresses become links; a study with several shows "several" as text.
      out$URL <- vapply(out$URL, function(url) if (is.na(url) || url == "") "" else if (!grepl("^https?://", url)) htmltools::htmlEscape(url) else
        as.character(tags$a(href = url, target = "_blank", rel = "noopener", url)), character(1))
    }

    # Columns with no values for this dataset only take room from the others.
    out <- out[, c(TRUE, vapply(out[-1], function(x) !length(x) || !all(is.na(x) | x == ""), logical(1))), drop = FALSE]

    # Studies and sources keep plain text for server-side DataTables search and sort; the display
    # renderer appends an explicit "ref" popover trigger when hidden details exist.
    # The year stays with the last word of the title.
    out$Study <- sub(" [(]([0-9]{4}[a-z]?)[)]$", "\\u00a0(\\\\1)", out$Study)
    ref_ids <- if (view == "sources") lapply(as.character(out$metaUI__key), function(src) unique(source_studies[[src]])) else out$metaUI__key
    cells <- metaUI_study_cells(out$Study, ref_ids, metaUI_study_info, metaUI_study_details_html, metaUI_study_reference_text)
    out$Study <- cells$label
    out$metaUI__ref_title <- cells$ref_title
    out$metaUI__details <- cells$details
    out$metaUI__key <- NULL
    ref_col <- if (view == "sources") "Source" else "Study"
    if (view == "sources") names(out)[names(out) == "Study"] <- "Source"

    # Non-integer numeric columns show 2 decimals where a value needs them (whole numbers such as
    # sample sizes and years stay whole), with true minus signs; sorting stays on the numbers.
    decimals <- setdiff(names(out)[vapply(out, function(x) is.numeric(x) && any(x != round(x), na.rm = TRUE), logical(1))], "Effect size")
    # Study rows give their range of effect sizes as text, already formatted.
    three_decimals <- DT::JS("function(data, type) { return type === \'display\' && typeof data === \'number\' ? data.toFixed(3).replace(\'-\', \'\\u2212\') : data; }")
    two_decimals <- DT::JS("function(data, type) { if (type !== \'display\' || data === null || data === \'\') return data; var x = Number(data); return String(Number(x.toFixed(2))).replace(\'-\', \'\\u2212\'); }")
    ref_render <- DT::JS("function(data, type, row) { if (window.metaUI_render_ref) return window.metaUI_render_ref(data, type, row); return type === \'display\' ? $(\'<div>\').text(data == null ? \'\' : data).html() : data; }")
    targets <- function(columns) match(intersect(columns, names(out)), names(out)) - 1

    # Named only now, so that a filter labelled "p" keeps its own column.
    names(out)[names(out) == "metaUI__pvalue"] <- if ("p" %in% names(out)) "p-value" else "p"

    table <- out %>% DT::datatable(
      rownames = FALSE, style = "default", class = "compact",
      options = list(autoWidth = FALSE, dom = \'<"metaui-dt-top"lfp>r<"metaui-dt-scroll"t><"metaui-dt-bottom"ip>\', columnDefs = list(
          list(targets = c(ncol(out) - 2, ncol(out) - 1), visible = FALSE, searchable = FALSE),
          list(targets = targets(ref_col), render = ref_render),
          list(targets = targets(decimals), render = two_decimals, className = "dt-right"),
          list(targets = targets("Effect size"), render = three_decimals, className = "dt-right"),
          list(targets = union(unname(which(vapply(out, is.numeric, logical(1)))) - 1, targets(c("N", "Effects", "Studies"))), className = "dt-right"),
          list(targets = "_all", defaultContent = "(Missing)")),
        language = list(search = paste("Search", unit), lengthMenu = "Show _MENU_ per page", info = paste("_START_ to _END_ of _TOTAL_", unit), infoFiltered = "(from _MAX_)",
          infoEmpty = paste("0", unit), zeroRecords = paste("No", unit, "match this search."), emptyTable = paste("No", unit, "selected."))),
      escape = setdiff(names(out), c("URL", ref_col, "metaUI__ref_title", "metaUI__details")), # URL and ref_col escaped in render/HTML above
      caption = tags$caption(
        style = "caption-side: bottom; text-align: left; margin: 8px 0;",
        HTML(paste0(if (view != "effects") paste0("One row per ", if (view == "sources") "source" else "study", ". Values that differ between its effects show their range, or \\u201cseveral\\u201d. "), "Effect size: ", metaUI_label_html(metaUI_eff_size_type_label), "."))
      )
    )
    table
  })

 <FILTER>

  # Moderators  -----------------------------------------------------------


  # Categorical moderators are drawn in their table; numeric ones get a scatter beside theirs.
  # The finding stands over its table; the plot of a numeric moderator has its key beneath it.
  output$moderation_author <- renderUI(metaUI_author_note(paste0("moderation:", sub("^metaUI__filter_", "", input$moderator))))

  output$moderation_panel <- renderUI({
    # The finding states a failed fit once; nothing else is shown then.
    model <- tryCatch(moderator_model(), error = function(e) NULL)
    if (is.null(model) || isTRUE(model$constant)) shiny::htmlOutput("moderation_text")
    else if (is.numeric(df_filtered()[[input$moderator]])) div(class = "metaui-moderation-grid",
      div(shiny::htmlOutput("moderation_text"), shiny::htmlOutput("moderation_table")),
      div(shinycssloaders::withSpinner(plotly::plotlyOutput("moderation_plot", height = 340)),
        p(class = "metaui-note metaui-key", "Dots: selected effects, larger when more precise; whole-number moderators are spread slightly so that dots do not stack. Line and band: the moderator model named above, with its 95% CI.")))
    else div(class = "metaui-moderation-wide", shiny::htmlOutput("moderation_text"), shiny::htmlOutput("moderation_table"))
  })

  output$moderation_plot <- plotly::renderPlotly({
    plot_colours <- plot_palette() # light or dark, as the browser asks; downloads stay light
    df <- df_filtered()
    req(is.numeric(df[[input$moderator]]))
    df$mod <- df[[input$moderator]]
    # The line and band are the moderator model tested above; dots follow precision.
    model <- moderator_model()
    fitted <- model$grid
    # Ratios stay on the log scale they are fitted on, with the axis labelled in ratios.
    if (!ratio_scale) fitted[c("pred", "ci.lb", "ci.ub")] <- lapply(fitted[c("pred", "ci.lb", "ci.ub")], metaUI_show, df)
    df$shown <- if (ratio_scale) df$metaUI__effect_size else metaUI_show(df$metaUI__effect_size, df)
    df$hover <- paste0(df$metaUI__study_id, ": ", round(metaUI_show(df$metaUI__effect_size, df), 2))
    p <- ggplot2::ggplot(data = df, ggplot2::aes(y = shown, x = mod)) +
      ggplot2::geom_hline(yintercept = 0, colour = plot_colours$slate, linewidth = .3) +
      ggplot2::geom_ribbon(data = fitted, ggplot2::aes(x = mod, ymin = ci.lb, ymax = ci.ub), inherit.aes = FALSE, fill = plot_colours$accent, alpha = .14) +
      # Whole-number moderators (years, say) stack their dots: spread them a little, for sight only.
      suppressWarnings(ggplot2::geom_point(ggplot2::aes(size = 1 / metaUI__se, text = hover), shape = 21, fill = plot_colours$slate, colour = plot_colours$background, stroke = .3, alpha = .65, na.rm = TRUE,
        position = ggplot2::position_jitter(width = if (all(df$mod == round(df$mod), na.rm = TRUE)) .3 else 0, height = 0, seed = 1))) +
      ggplot2::geom_line(data = fitted, ggplot2::aes(x = mod, y = pred), inherit.aes = FALSE, colour = plot_colours$accent, linewidth = .7) +
      ggplot2::scale_size(range = c(1.8, 3.6), guide = "none") +
      ggplot2::scale_x_continuous(breaks = { span <- range(df$mod, na.rm = TRUE); ticks <- pretty(span, 8); ticks[ticks >= span[1] & ticks <= span[2]] }) +
      { span <- range(df$shown, fitted$ci.lb, fitted$ci.ub)
        if (ratio_scale) { ticks <- metaUI_ratio_ticks(span, 7); ggplot2::scale_y_continuous(breaks = log(ticks), labels = metaUI_tick_labels(ticks)) }
        else { ticks <- pretty(span, 8); ggplot2::scale_y_continuous(breaks = ticks[ticks >= span[1] & ticks <= span[2]]) } } +
      ggplot2::xlab(input$moderator %>% stringr::str_remove("metaUI__filter_")) +
      ggplot2::ylab(metaUI_eff_size_type_label) +
      metaUI_plot_theme(plot_colours, family = "") +
      ggplot2::theme(legend.position = "none")
    built <- plotly::ggplotly(p, tooltip = "text")
    built$x$layout$yaxis$ticktext <- metaUI_minus(built$x$layout$yaxis$ticktext)
    built$x$layout$xaxis$ticktext <- metaUI_minus(built$x$layout$xaxis$ticktext)
    built %>%
      plotly::config(displayModeBar = FALSE) %>%
      plotly::layout(xaxis = list(fixedrange = TRUE, showgrid = FALSE, tickfont = list(size = 13, color = plot_colours$slate), title = list(font = list(size = 13.5))),
        yaxis = list(fixedrange = TRUE, tickfont = list(size = 13, color = plot_colours$slate), title = list(text = metaUI_label_html(metaUI_eff_size_type_label), font = list(size = 13.5)), nticks = 8), font = list(family = metaui_plotly_font), margin = list(t = 6),
        paper_bgcolor = plot_colours$background, plot_bgcolor = plot_colours$background)
  })


  # While the visitor has not picked a moderator, the default moves to the first one that varies in the selection.
  moderator_default <- <<paste(deparse(filter_cols[1]), collapse = "")>>
  moderator_picked <- reactiveVal(FALSE)
  observeEvent(input$moderator, if (!identical(input$moderator, moderator_default) && !identical(input$moderator, isolate(moderator_auto()))) moderator_picked(TRUE), ignoreInit = TRUE)
  moderator_auto <- reactiveVal(NULL)
  observeEvent(df_filtered(), {
    df <- df_filtered()
    if (moderator_picked() || !nrow(df)) return()
    varies <- vapply(filters, function(f) length(unique(stats::na.omit(df[[f$col]]))) >= 2L, logical(1))
    if (!any(varies)) return()
    first <- filters[[which(varies)[1]]]$col
    if (!identical(first, input$moderator)) { moderator_auto(first); updateSelectInput(session, "moderator", selected = first) }
  })

  # A fit that fails (no convergence on a small selection, say) is reported with its reason.
  moderator_model <- reactive({
    model <- tryCatch(moderator_fit(), error = function(e) e)
    if (inherits(model, "shiny.silent.error")) stop(model)
    if (inherits(model, "error")) shiny::validate(shiny::need(FALSE, paste("Moderator model could not be estimated for this selection:", conditionMessage(model))))
    model
  })

  # One moderator test, kept as the few numbers and the text that the tab shows, so that it
  # can be saved at build for the default selection and reused within a session.
  moderator_primary <- if (!is.null(primary_model) && sum(models_to_run$name == primary_model) == 1L &&
    !models_to_run$aggregated[models_to_run$name == primary_model]) list(name = primary_model, code = models_to_run$code[models_to_run$name == primary_model]) else NULL
  # Variance components of the model that the moderator extends, reused only when already cached
  # so fitting a moderator never triggers a full Summary refit first.
  moderator_start <- function(df) {
    i <- if (!is.null(moderator_primary)) which(models_to_run$name == moderator_primary$name) else which(models_to_run$code == metaUI_code_multilevel & !models_to_run$aggregated)
    if (!length(i)) return(NULL)
    results <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (is.null(results) && !is.null(bg_state$latest) && identical(bg_state$latest$df, df)) results <- bg_state$latest$result
    if (!is.null(results)) return(results$components[[i[1]]]$sigma2)
    part <- bg_peek_part(df, i[1])
    if (!is.null(part) && !is.null(part$component)) return(part$component$sigma2)
    NULL
  }
  moderator_summary <- function(df, moderator, start = NULL) {
    name <- stringr::str_remove(moderator, "metaUI__filter_")
    # Effects without a value for the moderator, including a kept (Missing) category, are left out of its test.
    total <- nrow(df)
    df <- metaUI_moderator_rows(df, moderator)
    # A moderator with one value has nothing to fit, test or draw.
    if (length(unique(stats::na.omit(df[[moderator]]))) < 2L)
      return(list(constant = TRUE, moderation_text = HTML(paste0(\'<p class="metaui-moderation-finding">The selected effects do not vary on <b>\', htmltools::htmlEscape(name), \'</b>, so its relationship with the effect sizes cannot be tested. Widen the selection to test it.</p>\'))))
    numeric <- is.numeric(df[[moderator]])
    studies <- length(unique(df$metaUI__study_id))
    # A line through two studies fits them exactly: nothing is left to estimate its uncertainty.
    if (numeric && length(unique(df$metaUI__study_id[!is.na(df[[moderator]])])) < 3L)
      return(list(constant = TRUE, moderation_text = HTML(paste0(\'<p class="metaui-moderation-finding">Only \', studies, if (studies == 1L) " study has" else " studies have",
        \' a value for <b>\', htmltools::htmlEscape(name), \'</b> in this selection; a linear relationship needs at least three. Widen the selection to test it.</p>\'))))
    fitted <- metaUI_moderator_fit(df, moderator, moderator_primary, correlation_dependent, start)
    model_sig <- fitted$model
    # Denominator degrees of freedom from the small-sample correction are not whole numbers.
    df_text <- function(x) if (abs(x - round(x)) < 1e-8) format(round(x)) else formatC(x, format = "f", digits = 1)
    moderation_text <- if (fitted$omnibus) paste0(\'<p class="metaui-moderation-finding"><b>\', htmltools::htmlEscape(name), "</b> is <b>", if (model_sig[["QMp"]] < .05) "a" else "not a",
      " significant", if (numeric) " linear" else "", " moderator</b> at the 5% level: <span class=\'metaui-nowrap\'><i>F</i>(", df_text(model_sig[["QMdf"]][1]), ", ", df_text(model_sig[["QMdf"]][2]), ")\\u00a0=\\u00a0",
      formatC(model_sig[["QM"]], format = "f", digits = 2), ", <i>p</i>\\u00a0", sub(" ", "\\u00a0", fmt_p(model_sig[["QMp"]])), "</span>.</p>") else
      paste0(\'<p class="metaui-moderation-finding">No overall test could be computed for <b>\', htmltools::htmlEscape(name), "</b> in this selection",
        if (!is.null(fitted$reason)) paste0(": ", fitted$reason) else if (numeric) "" else ", usually because some categories hold too few studies",
        if (numeric) "." else ". Compare the levels\\u2019 estimates below.", "</p>")
    # Which model the test extends, and how its inference allows (or need not allow) for dependent effects.
    few_df <- fitted$omnibus && model_sig[["QMdf"]][2] < 4
    moderation_text <- paste0(moderation_text, \'<p class="metaui-note">\', "Tested in ",
      if (fitted$method == "knha") "the random-effects model (REML) with the Hartung-Knapp adjustment, as on the Summary: each study contributes one effect, so there is no dependence to allow for." else paste0(
        if (fitted$working == "primary") paste0("the primary model (", htmltools::htmlEscape(metaUI_primary_label(primary_model, primary_model, primary_note)), ")") else "the random-effects multilevel model",
        if (fitted$robust) " with cluster-robust standard errors by study (CR2)." else
          ". Cluster-robust standard errors could not be computed for this selection, so the test is model-based and can be too liberal when effects from the same study are dependent."),
      if (few_df) paste0(" Its small-sample degrees of freedom are below 4, which happens when ", if (numeric) "few studies enter the test" else "categories hold few studies", ", so the test has little power and its p-value is rough.") else "", "</p>")
    if (nrow(df) < total) moderation_text <- paste0(moderation_text, \'<p class="metaui-note">\', format(nrow(df), big.mark = ","), " of ", format(total, big.mark = ","),
      " selected effects have a value for ", htmltools::htmlEscape(name), " and enter this test; effects without one are left out.</p>")
    if (studies < 10) moderation_text <- paste0(moderation_text, \'<p class="metaui-note metaui-warning-text">Only \', studies, if (studies == 1) " study enters" else " studies enter",
      " this test, so it has little power and its intervals are rough. Treat the result as a description of these studies.</p>")
    model <- model_sig
    out <- if (numeric) list(constant = FALSE, moderation_text = HTML(moderation_text), b = as.numeric(model$b),
      ci.lb = as.numeric(model$ci.lb), ci.ub = as.numeric(model$ci.ub)) else {
      levels <- fitted$levels
      if (fitted$robust) {
        # A cluster-robust interval is unreliable below 4 small-sample degrees of freedom (the rule the Summary uses
        # for RVE): with one study its standard error is zero by construction, and with two or three it can come out
        # far too narrow or far too wide. Such levels show their estimate only.
        weak <- levels$studies < 2L | !is.finite(levels$df) | levels$df < 4
        single <- levels$studies < 2L
        if (any(weak)) {
          levels$ci.lb[weak] <- NA_real_; levels$ci.ub[weak] <- NA_real_
          moderation_text <- paste0(moderation_text, \'<p class="metaui-note">\', sum(weak), if (sum(weak) == 1L) " category holds" else " categories hold",
            " too few studies for a reliable cluster-robust interval (fewer than 4 small-sample degrees of freedom), so ", if (sum(weak) == 1L) "it shows" else "they show", " only ", if (sum(weak) == 1L) "its estimate." else "their estimates.",
            if (any(single) && fitted$omnibus) paste0(" ", if (sum(single) == 1L) "The category with a single study is" else paste("The", sum(single), "categories with a single study are"),
              " left out of the overall test, which compares the categories with at least two studies.") else "", "</p>")
        }
      }
      list(constant = FALSE, moderation_text = HTML(moderation_text), b = levels$b, levels = levels$level, ci.lb = levels$ci.lb, ci.ub = levels$ci.ub, studies = levels$studies)
    }
    if (numeric) {
      x <- df[[moderator]]
      fail <- function(e) NULL
      out$centre <- tryCatch(as.data.frame(stats::predict(model, newmods = mean(x, na.rm = TRUE))), error = fail)
      grid <- seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 40)
      out$grid <- tryCatch(cbind(as.data.frame(stats::predict(model, newmods = grid))[c("pred", "ci.lb", "ci.ub")], mod = grid), error = fail)
      if (is.null(out$centre) || is.null(out$grid) || !all(is.finite(c(out$centre$ci.lb, out$centre$ci.ub))))
        return(list(constant = TRUE, moderation_text = HTML(paste0(\'<p class="metaui-moderation-finding">The linear relationship with <b>\', htmltools::htmlEscape(name),
          \'</b> could not be estimated for this selection: too few studies, or too little spread in their values. Widen the selection to test it.</p>\'))))
    }
    out
  }
  # Saved summaries (default selection, every moderator) seed a small store for the session.
  moderator_key <- function(df, moderator) rlang::hash(list(df[c("metaUI__effect_id", "metaUI__study_id", "metaUI__effect_size", "metaUI__variance", moderator)], moderator))
  moderator_store <- list2env(if (is.null(metaUI_opening$moderators)) list() else metaUI_opening$moderators)
  moderator_fit <- reactive({
    df <- df_filtered()
    key <- moderator_key(df, input$moderator)
    # The tests saved at build always answer; with the session cache off, other fits are not kept.
    if (exists(key, envir = moderator_store, inherits = FALSE)) return(get(key, envir = moderator_store))
    prog <- shiny::Progress$new(session, min = 0, max = 1)
    on.exit(prog$close(), add = TRUE)
    prog$set(message = "Updating results", value = 0, detail = "Fitting moderation model")
    value <- moderator_summary(df, input$moderator, moderator_start(df))
    if (<<opts$fit_cache_entries>> > 0) assign(key, value, envir = moderator_store)
    go_now <- as.integer(if (is.null(isolate(input$go))) 0L else isolate(input$go))
    session$onFlushed(function() session$sendCustomMessage("metaui_fit_done", list(go = go_now)), once = TRUE)
    value
  })

  # Non-blocking overall reference line for categorical Moderation forest tables: reuses
  # already-cached or background-fitted primary/multilevel estimates and updates reactively
  # as soon as the background Summary worker completes model 1, without ever stalling Moderation.
  moderation_reference <- reactive({
    bg_part_tick()
    df <- df_filtered()
    if (!nrow(df)) return(NULL)
    cached_all <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (is.null(cached_all) && !is.null(bg_state$latest) && identical(bg_state$latest$df, df)) {
      cached_all <- bg_state$latest$result
    }
    if (!is.null(cached_all)) {
      summary <- cached_all$table
      reference <- intersect(c(primary_index(summary), which(models_to_run$code %in% c(metaUI_code_multilevel, metaUI_code_random))), which(summary$status == "ok"))
      if (length(reference)) return(list(es = summary$es[reference[1]], label = summary$Model[reference[1]]))
      return(NULL)
    }
    candidates <- unique(c(if (!is.null(primary_model)) which(models_to_run$name == primary_model),
      which(models_to_run$code %in% c(metaUI_code_multilevel, metaUI_code_random))))
    for (idx in candidates) {
      part <- bg_peek_part(df, idx)
      if (!is.null(part) && !is.null(part$row) && identical(part$row$status[1], "ok") && is.finite(part$row$es[1])) {
        return(list(es = part$row$es[1], label = part$row$Model[1]))
      }
      sub_hit <- attr(subset_fit_cache, "peek_model")(df, models_to_run[idx, , drop = FALSE], correlation_dependent, aggregation_method[1])
      if (!is.null(sub_hit) && !is.null(sub_hit$row) && identical(sub_hit$row$status[1], "ok") && is.finite(sub_hit$row$es[1])) {
        return(list(es = sub_hit$row$es[1], label = sub_hit$row$Model[1]))
      }
    }
    NULL
  })


  output$moderation_table <- shiny::renderText({
    model <- moderator_model()
    if (isTRUE(model$constant)) return("")
    df <- metaUI_moderator_rows(df_filtered(), input$moderator)
    x <- df[[input$moderator]]
    if (is.numeric(x)) {
      # Three significant digits: a per-unit slope such as -0.0027 must not read as -0.00
      coefficient <- function(value) metaUI_minus(trimws(formatC(signif(value, 3), format = "fg", digits = 3, flag = "#")))
      # Its interval shares the decimals of the slope, so that the three numbers line up.
      slope_text <- function(b, lb, ub) {
        places <- if (is.finite(b) && b != 0) min(8, max(0, 2 - floor(log10(abs(signif(b, 3)))))) else 3
        f <- function(v) metaUI_minus(formatC(v, format = "f", digits = places))
        paste0(coefficient(b), " [", f(lb), ", ", f(ub), "]")
      }
      # Mean and SD share their decimals, as in the Sample tab.
      places <- if (abs(mean(x, na.rm = TRUE)) >= 100) 1 else 2
      stat <- function(value) metaUI_minus(trimws(formatC(value, format = "f", digits = places)))
      # The range as the Sample tab gives it: no trailing zeros, and "to" so that minus signs stay clear.
      end <- function(value) { v <- stat(value); if (grepl("[.]", v)) sub("[.]?0+$", "", v) else v }
      range_text <- paste0(end(min(x, na.rm = TRUE)), " to ", end(max(x, na.rm = TRUE)))
      # These coefficients have no r equivalent.
      fisher <- metaUI_fit_suffix(df)
      row <- function(label, value) paste0("<tr><td>", label, \'</td><td class="num">\', value, "</td></tr>")
      at_mean <- metaUI_truncate(stats::setNames(metaUI_show(c(model$centre$pred, model$centre$ci.lb, model$centre$ci.ub), df), c("es", "LCL", "UCL")), value_bounds)
      return(paste0(\'<table class="table metaui-custom metaui-stats"><tbody>\',
        # The intercept would be the effect at a moderator value of 0, often far outside the data; the mean is inside it.
        { shown <- at_mean
          digits <- metaUI_digits(shown[2], shown[3]); value <- function(v) metaUI_minus(formatC(v, format = "f", digits = digits))
          row(paste0("Effect at the mean ", htmltools::htmlEscape(sub("^metaUI__filter_", "", input$moderator)), " (", stat(mean(x, na.rm = TRUE)), ") [95% CI]"),
            paste0(value(shown[1]), " [", value(shown[2]), ", ", value(shown[3]), "]")) }, row(paste0("Slope, per unit of ", htmltools::htmlEscape(sub("^metaUI__filter_", "", input$moderator)), fisher, " [95% CI]"), slope_text(model$b[2], model$ci.lb[2], model$ci.ub[2])), row("<i>k</i>", format(sum(!is.na(x)), big.mark = ",")),
        row("Moderator mean (SD)", paste0(stat(mean(x, na.rm = TRUE)), " (", stat(stats::sd(x, na.rm = TRUE)), ")")),
        row("Moderator range", range_text), "</tbody></table>", metaUI_truncation_note(at_mean)))
    }
    levels <- model$levels
    counts <- table(x)
    # The line is the primary (or multilevel/random-effects) estimate of the Summary,
    # fetched lazily without fitting every other Summary model first.
    ref_info <- moderation_reference()
    shown <- metaUI_show(df$metaUI__effect_size, df)
    ci <- metaUI_truncate(data.frame(LCL = metaUI_show(model$ci.lb, df), UCL = metaUI_show(model$ci.ub, df)), value_bounds)
    paste0(metaUI_moderator_html(levels, metaUI_show(as.numeric(model$b), df), ci$LCL, ci$UCL,
      as.integer(counts[levels]), x, shown,
      paste0(df$metaUI__study_id, ": ", round(shown, 2)), metaUI_eff_size_type_label,
      ref = if (!is.null(ref_info)) ref_info$es else NULL, ref_label = if (!is.null(ref_info)) metaUI_primary_label(ref_info$label, primary_model, primary_note) else "Random-Effects Multilevel Model", se = df$metaUI__se, show_effects = isTRUE(input$moderator_effects), keep_order = metaUI_author_order(x), ratio = ratio_scale),
      metaUI_truncation_note(ci))
  })

  output$moderation_text <- shiny::renderText({
    model <- moderator_model()
    model$moderation_text
  })

  </FILTER>

  # Heterogeneity -----------------------------------------------------------

  # Heterogeneity comes from the primary model when it has study and within-study components;
  # otherwise from the multilevel model, which is named.
  heterogeneity_source <- reactive({
    df <- df_filtered()
    cached <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(cached)) {
      results <- cached
      src_models <- models_to_run
    } else {
      idx <- unique(c(
        if (!is.null(primary_model)) which(models_to_run$name == primary_model),
        which(models_to_run$code %in% c(metaUI_code_multilevel, metaUI_code_random) & !models_to_run$aggregated)
      ))
      src_models <- models_to_run[idx, , drop = FALSE]
      bg_sub <- bg_peek_subset(df, idx)
      results <- if (!is.null(bg_sub)) bg_sub else if (nrow(src_models)) subset_fit_cache(df, src_models, correlation_dependent, aggregation_method[1], prediction_level)
        else list(table = data.frame(Model = character(), status = character(), stringsAsFactors = FALSE), components = list(), fits = list(), fit_data = df, precomputed = FALSE)
    }
    req(results)
    primary <- primary_index(results$table)
    # The default summary model: the multilevel model, or the random-effects model that replaces it.
    summary_row <- which(src_models$code %in% c(metaUI_code_multilevel, metaUI_code_random) & !src_models$aggregated)[1]
    code <- if (is.na(summary_row)) metaUI_code_multilevel else src_models$code[summary_row]
    name <- if (is.na(summary_row)) "Random-Effects Multilevel Model" else src_models$name[summary_row]
    if (length(primary) && identical(results$fit_data, df) && results$table$status[primary[1]] == "ok" && !is.null(results$components[[primary[1]]]))
      return(list(model = primary_model, primary = TRUE, fit = results$components[[primary[1]]]))
    list(model = name, primary = !is.na(summary_row) && identical(primary_model, name),
      fit = tryCatch(metaUI_reuse_fit(results, src_models, code, df, function() if (identical(code, metaUI_code_random))
        metaUI_univariate(df$metaUI__effect_size, df$metaUI__se, method = "REML") else metaUI_multilevel_fit(df, correlation_dependent)), error = function(e) e))
  })
  # A selection too small for the multilevel model (one effect, say) gets a message, not an error.
  heterogeneity_fit <- reactive({
    source <- heterogeneity_source()
    if (inherits(source$fit, "error")) shiny::validate(shiny::need(FALSE, if (nrow(df_filtered()) < 2L)
      "Heterogeneity needs at least two effects; widen the selection." else
      paste("Heterogeneity could not be estimated for this selection:", metaUI_visitor_reason(conditionMessage(source$fit), ""))))
    source
  })

  output$heterogeneity_reading <- renderUI({
    df <- df_filtered()
    source <- heterogeneity_fit()
    het <- metaUI_heterogeneity(source$fit, df)
    req(!is.na(het$Q_p))
    # A non-significant Q is not evidence of no variation: with few studies the test has little power.
    fit_scale <- metaUI_scale(df$metaUI__es_type[1])$fit
    single <- startsWith(het$components, "Between studies only")
    tau <- if (is.finite(het$total_variance)) paste0(" The typical spread of true effects is &tau; = ", formatC(sqrt(het$total_variance), format = "f", digits = 2),
      if (nzchar(fit_scale)) paste0(" on the ", fit_scale, " scale") else "", if (single) " (the square root of &tau;<sup>2</sup> below)." else " (the square root of the total &sigma;<sup>2</sup> below).") else ""
    # I^2 is a share, not an amount, so the sentence points back to tau and the prediction interval.
    i2 <- if (is.finite(het$I2)) paste0(" <i>I</i><sup>2</sup> = ", round(het$I2), "%: that share of the variation in the observed effects reflects real differences between ",
      if (single) "studies" else "effects", " rather than sampling error. <i>I</i><sup>2</sup> is a share, not an amount: it approaches 100% when studies are large, even if true effects differ little, so &tau; (and, where the Summary gives one, the prediction interval) shows better how much effects differ.") else ""
    reading <- if (het$Q_p < .05) paste0("Effects vary <b>more</b> than sampling error alone would predict (<i>Q</i> test, <i>p</i> ", fmt_p(het$Q_p), ").") else
      paste0("The <i>Q</i> test does not detect more variation than sampling error would produce (<i>p</i> ", fmt_p(het$Q_p), "); with few studies it has little power to do so.")
    tagList(p(class = "metaui-reading", HTML(paste0(reading, tau, i2))),
      p(class = "metaui-note", if (!is.null(primary_model) && !source$primary) paste0("From the ", source$model, "; the primary model, ", metaUI_primary_label(primary_model, primary_model, primary_note), ", does not report these variance components.")
        else paste0("From the ", source$model, ".")))
  })

  output$heterogeneity <- renderTable({
    df <- df_filtered()

    het <- metaUI_heterogeneity(heterogeneity_fit()$fit, df)
    pct <- function(x) if (is.finite(x)) paste0(round(x), "%") else "not identified"
    i2 <- if (is.finite(het$I2_study)) paste0(pct(het$I2), " (", pct(het$I2_study), " between studies, ", pct(het$I2_effect), " within studies)") else pct(het$I2)
    het <- het[c("study_variance", "effect_variance", "total_variance", "Q", "Q_p", "components")]
    # A component the data cannot separate (one study, say) is said to be so, not shown as NA.
    het[c("study_variance", "effect_variance", "total_variance")] <-
      lapply(het[c("study_variance", "effect_variance", "total_variance")], function(x) if (is.na(x)) "not identified" else round_(x, digits = 4))
    het$Q <- round(het$Q, 2)
    het$Q_p <- fmt_p(het$Q_p, include_equal = FALSE)

    # rma.mv variance components are sigma^2 , not tau^2
    het$Q <- formatC(het$Q, format = "f", digits = 2, big.mark = ",")
    scale <- metaUI_fit_suffix(df)
    names(het) <- c(paste0("&sigma;<sup>2</sup> between studies", scale), paste0("&sigma;<sup>2</sup> within studies", scale), paste0("Total &sigma;<sup>2</sup>", scale), "<i>Q</i>", "<i>p</i> (<i>Q</i>)", "Variance components")
    # The random-effects model (one effect per study) has a single variance, tau^2, and no within-study part.
    if (startsWith(het[[6]], "Between studies only")) { het <- het[-(2:3)]; names(het)[1] <- paste0("&tau;<sup>2</sup> between studies", scale) }
    het <- cbind(het[seq_len(ncol(het) - 3L)], stats::setNames(data.frame(i2), "<i>I</i><sup>2</sup>"), het[ncol(het) - 2:0])
    metaUI_statistics_rows(het)
  }, colnames = FALSE, sanitize.text.function = function(x) x, align = "lr")

  # FOREST PLOT FOR ALL INCLUDED STUDIES ------------------------------------
  output$forest_panel <- renderUI({
    df <- df_filtered()
    if (!nrow(df)) return(p(class = "metaui-reason", role = "status", "No effects selected."))
    div(class = "metaui-export-actions", downloadButton("forest_pdf", "Download PDF (all studies)"),
      downloadButton("forest_png", "Download PNG (this page)"),
      downloadButton("forest_csv", "Download plot data"))
  })
  forest_rows <- reactive({
    df <- df_filtered()
    validate(need(nrow(df) > 0, "No effects selected."))
    cached <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(cached)) return(metaUI_forest_rows(df, cached$table, models_to_run, primary_model))
    idx <- which((models_to_run$code %in% metaUI_summary_codes & !models_to_run$aggregated) |
      (!is.null(primary_model) & models_to_run$name %in% primary_model))
    if (!length(idx)) return(metaUI_forest_rows(df, data.frame(Model = character(), status = character(), stringsAsFactors = FALSE), models_to_run[0, , drop = FALSE], primary_model))
    sub_models <- models_to_run[idx, , drop = FALSE]
    bg_sub <- bg_peek_subset(df, idx)
    sub_fit <- if (!is.null(bg_sub)) bg_sub else subset_fit_cache(df, sub_models, correlation_dependent, aggregation_method[1], prediction_level)
    metaUI_forest_rows(df, sub_fit$table, sub_models, primary_model)
  })
  # What the forest plot shows; its download keeps the computed limits.
  forest_shown <- reactive(metaUI_truncate(forest_rows(), value_bounds, width = TRUE))
  # Every page of a download shares the axis of the whole selection.
  forest_plot_for <- function(rows, top_axis = FALSE, family = plot_colours$family, capacity = NULL) metaUI_forest_plot(rows, df_filtered()$metaUI__display_scale[1],
    colours = plot_colours, top_axis = top_axis, family = family, axis_title = metaUI_eff_size_type_label, capacity = capacity,
    limits = range(c(forest_shown()$LCL, forest_shown()$UCL, forest_shown()$es), na.rm = TRUE), primary_model = primary_model, primary_note = primary_note) +
    if (isTRUE(attr(forest_shown(), "truncated")) || isTRUE(attr(forest_studies(), "truncated"))) ggplot2::labs(caption = "Interval limits beyond -1 or 1 are shown truncated at -1 or 1.")
  forest_height <- function(rows) 90 + 20 * rows
  # Downloads follow the order on screen: the PNG is the page shown, the PDF every study, a few dozen effects to a page.
  forest_screen_order <- function() metaUI_forest_order(forest_rows(), forest_studies(), forest_view$sort)
  forest_view <- reactiveValues(page = 1L, sort = "name")
  observeEvent(input$forest_page, {
    page <- suppressWarnings(as.integer(input$forest_page))
    if (length(page) == 1L && !is.na(page)) forest_view$page <- page
  })
  observeEvent(input$forest_sort, {
    forest_view$sort <- if (isTRUE(input$forest_sort %in% c("estimate", "estimate_low"))) input$forest_sort else "name"
    forest_view$page <- 1L
  })
  observeEvent(df_filtered(), { forest_view$page <- 1L; forest_view$found <- NULL })
  # Study names are sent on demand from df_filtered(), without triggering Summary model fits.
  observeEvent(df_filtered(), {
    df <- df_filtered()
    choices <- if (nrow(df)) sort(unique(as.character(df$metaUI__study_id))) else character()
    updateSelectizeInput(session, "forest_find", server = TRUE, selected = character(), choices = choices)
  })
  observeEvent(input$forest_find, {
    req(nzchar(input$forest_find))
    position <- match(input$forest_find, metaUI_forest_order(forest_rows(), forest_studies(), forest_view$sort))
    req(!is.na(position))
    forest_view$found <- input$forest_find
    forest_view$page <- ceiling(position / 50L)
  })
  output$forest_found <- renderUI({
    name <- forest_view$found
    req(name)
    order <- metaUI_forest_order(forest_rows(), forest_studies(), forest_view$sort)
    position <- match(name, order)
    req(!is.na(position))
    pages <- ceiling(length(order) / 50L)
    p(class = "metaui-note metaui-forest-found", paste0(name, if (pages > 1L) paste0(" is on page ", ceiling(position / 50L), " of ", pages, ", marked") else " is marked", " in the table below."))
  })
  forest_studies <- reactive(metaUI_truncate(metaUI_forest_studies(df_agg()), value_bounds, width = TRUE))
  forest_details <- reactive(metaUI_effect_details(df_filtered()))
  output$foreststudies <- renderText({
    paste0(metaUI_forest_html(forest_shown(), metaUI_eff_size_type_label, studies = forest_studies(), details = forest_details(), page = forest_view$page, sort = forest_view$sort, found = forest_view$found, ratio = ratio_scale, primary_model = primary_model, primary_note = primary_note),
      metaUI_truncation_note(forest_shown(), forest_studies()))
  })
  output$forest_aggregation_note <- renderUI({
    req(aggregation_method[1] == "gls")
    note <- metaUI_gls_note(attr(df_agg(), "metaUI_aggregation_diagnostics"))
    if (nzchar(note)) p(class = "metaui-note metaui-warning-text", note)
  })
  output$forest_pdf <- downloadHandler(filename = function() download_name("forest-plot.pdf"), content = function(file) {
    pages <- metaUI_forest_chunks(forest_shown(), forest_screen_order(), <<opts$max_forest_plot_rows>>)
    capacity <- max(vapply(pages, nrow, integer(1)))
    # Cairo embeds the letters of any study name; the plain PDF device lacks some (\\u0131, say).
    # A Mac without XQuartz reports cairo but cannot load it (a warning, and no device opens);
    # the plain device then stands in, and the log says that some letters may be missing.
    before <- grDevices::dev.cur()
    cairo <- isTRUE(capabilities("cairo")) && isTRUE(tryCatch({
      grDevices::cairo_pdf(file, width = 10, height = forest_height(capacity) / 96, onefile = TRUE)
      grDevices::dev.cur() != before
    }, warning = function(w) FALSE, error = function(e) FALSE))
    if (!cairo) {
      if (grDevices::dev.cur() != before) grDevices::dev.off()
      message("Forest plot PDF: cairo could not be loaded, so the plain PDF device is used; some letters in study names may be missing.")
      grDevices::pdf(file, width = 10, height = forest_height(capacity) / 96)
    }
    on.exit(grDevices::dev.off())
    for (rows in pages) print(forest_plot_for(rows, family = "", capacity = capacity))
  })
  output$forest_png <- downloadHandler(filename = function() download_name("forest-plot.png"), content = function(file) {
    order <- forest_screen_order()
    page <- max(1L, min(forest_view$page, ceiling(length(order) / 50L)))
    rows <- metaUI_forest_subset(forest_shown(), order[seq((page - 1L) * 50L + 1L, min(page * 50L, length(order)))])
    ggplot2::ggsave(file, forest_plot_for(rows, top_axis = forest_height(nrow(rows)) > 700), device = "png", width = 10,
      height = forest_height(nrow(rows)) / 96, dpi = 120, limitsize = FALSE)
  })
  output$forest_csv <- downloadHandler(filename = function() download_name("forest-plot-data.csv"), content = function(file) {
    rows <- metaUI_forest_csv_rows(forest_rows(), metaUI_forest_studies(df_agg()))
    utils::write.csv(metaUI_truncation_label(rows, value_bounds), file, row.names = FALSE)
  })

  # FUNNEL PLOT -------------------------------------------------------------

  # Study-level effects for the bias analyses: Fisher z where correlations are fitted on r, converted before averaging.
  bias_agg <- reactive({
    df <- df_filtered()
    if (!nrow(df)) return(df)
    cached <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(cached)) return(cached$bias_agg)
    if (!identical(as.character(df$metaUI__es_type[1]), "COR")) return(df_agg())
    bias_df <- metaUI_bias_data(df)
    if (nrow(bias_df)) metaUI_aggregate(bias_df, correlation_dependent, aggregation_method[1]) else bias_df
  })
  meta_agg <- reactive({
    df_agg <- bias_agg()

    fit <- tryCatch(metaUI_univariate(df_agg$metaUI__effect_size, df_agg$metaUI__se), error = function(e) e)
    # Build the message only on failure: need() evaluates its message eagerly
    if (inherits(fit, "error")) {
      shiny::validate(shiny::need(FALSE, paste(
        "The random-effects model for the funnel plot and Egger test could not be estimated for this selection:", conditionMessage(fit)
      )))
    }
    fit
  })

  output$funnel_key <- renderUI({
    p(class = "metaui-note metaui-key", HTML(paste0("Shaded regions: <i>p</i> &lt; .05 against ", if (ratio_scale) "a ratio of 1" else "zero", ". Vertical dashed line: the random-effects estimate from the study-level effects shown here (",
      metaUI_minus(round_(metaUI_show(as.numeric(meta_agg()$b), bias_agg()), metaUI_digits(meta_agg()$ci.lb, meta_agg()$ci.ub))), ")",
      if (!is.null(primary_model)) paste0(", which can differ from the primary estimate on the Summary, from the ", htmltools::htmlEscape(metaUI_primary_label(primary_model, primary_model, primary_note))) else "", ". Sloping dashed lines: where 95% of studies with that standard error would fall if they all estimated this effect; they widen as studies get smaller.",
      if (bias_agg()$metaUI__es_type[1] == "ZCOR") " Positions follow the Fisher <i>z</i> scale, on which standard errors do not depend on the effect, so the <i>r</i> ticks are unevenly spaced." else
      if (ratio_scale) " Positions follow the log scale, on which the standard errors are measured, so the ratio ticks are unevenly spaced." else "")))
  })

  output$funnel <- renderPlot({
    plot_colours <- plot_palette() # light or dark, as the browser asks; downloads stay light
    meta_agg <- meta_agg()

    metaUI_funnel(meta_agg, xlab = metaUI_eff_size_type_label, colours = plot_colours, width = session$clientData$output_funnel_width, back = bias_agg()$metaUI__es_type[1])
  }, height = 400, alt = "Funnel plot: each study\\u2019s effect against its standard error, with the pooled estimate and the lines within which 95% of studies would fall without small-study effects. The text below gives Egger\\u2019s test.") # fixed: after an error the collapsed container would otherwise set the next plot height

  output$bias_power_note <- renderUI({
    studies <- length(unique(df_filtered()$metaUI__study_id))
    if (studies < 10L) p(class = "metaui-note metaui-warning-text", paste0("Only ", studies, if (studies == 1L) " study" else " studies",
      " in this selection: these tests have very little power, and Egger\\u2019s test is usually not recommended below 10 studies."))
  })

  eggers_fit <- reactive({
    fit <- meta_agg()
    tryCatch(metaUI_egger(as.numeric(fit$yi), sqrt(fit$vi)), error = function(e) e)
  })

  output$eggers_reading <- renderUI({
    eggers <- eggers_fit()
    req(!inherits(eggers, "error"), !is.null(eggers$estimate), is.finite(eggers$p.value))
    p(class = "metaui-reading", HTML(paste0("Funnel plot asymmetry is <b>", if (eggers$p.value < .05) "" else "not ",
      "significant</b> at the 5% level: <i>t</i>\\u00a0=\\u00a0", metaUI_minus(round_(eggers$statistic, 3)), ", <i>p</i>\\u00a0", sub(" ", "\\u00a0", fmt_p(eggers$p.value)), ".")))
  })

  output$eggers <- renderTable({
    eggers <- eggers_fit()
    shiny::validate(shiny::need(!inherits(eggers, "error"),
      if (inherits(eggers, "error")) paste("Egger\'s test could not be computed:", metaUI_visitor_message(conditionMessage(eggers))) else ""))
    shiny::validate(shiny::need(!is.null(eggers$estimate),
      "Not estimated: Egger\'s test needs at least three studies."))
    shiny::validate(shiny::need(is.finite(eggers$estimate[1]),
      "Egger\'s test could not be estimated for this selection."))
    # t and p are in the sentence above.
    metaUI_statistics_rows(data.frame(
      "Intercept" = metaUI_minus(round_(eggers$estimate[1], 3)),
      check.names = FALSE
    ))
  }, colnames = FALSE, sanitize.text.function = function(x) x, align = "lr")


  # PCURVE ------------------------------------------------------------------

  # Phone-width p-curves show their notes and test results as text below the plot.
  pcurve_notes <- reactiveVal(NULL)
  output$pcurve_reading <- renderUI({
    notes <- pcurve_notes()
    req(notes)
    p(class = "metaui-reading", HTML(if (identical(notes$present, "yes")) "The <i>p</i>-curve <b>indicates evidential value</b>: it is right-skewed, as expected when significant results reflect real effects rather than selective reporting alone."
      else if (identical(notes$absent, "yes")) "The <i>p</i>-curve <b>indicates that evidential value is absent or inadequate</b>: it is flatter than expected at 33% power."
      else "The <i>p</i>-curve is <b>inconclusive</b>: it neither shows clear right skew nor rejects 33% power."))
  })
  output$pcurve_notes <- renderUI({
    notes <- pcurve_notes()
    if (!length(notes)) return(NULL)
    stats <- notes$stats
    tagList(
      tags$table(class = "table metaui-custom metaui-pcurve-stats", tags$thead(tags$tr(tags$th("Curve"), tags$th("Test"), tags$th("Result"))),
        tags$tbody(lapply(seq_len(nrow(stats)), function(i) tags$tr(tags$td(HTML(stats$line[i])), tags$td(stats$test[i]), tags$td(HTML(stats$result[i])))))),
      p(class = "metaui-note", HTML(gsub("<br */?>", " ", paste(notes$text, collapse = " ")))),
      tags$details(class = "metaui-help", tags$summary("How to read these tests"), tags$p("Right-skew tests ask whether significant results cluster at very small p-values, as real effects produce. The full test uses every significant result; the half test only those below .025, which are harder to reach by selective reporting; the binomial test compares the share below .025 with the half expected without an effect. The 33% power tests ask whether the curve is flatter than studies with 33% power would produce, which would suggest evidential value is absent or inadequate.")))
  })
  output$pcurve <- renderPlot({
    plot_colours <- plot_palette() # light or dark, as the browser asks; downloads stay light
    pcurve_notes(NULL)
    df <- df_filtered()
    selected <- tryCatch(metaUI_pcurve_data(df), error = function(e) e)
    validate(need(!inherits(selected, "error"), if (inherits(selected, "error")) paste("Not estimated:", metaUI_visitor_message(conditionMessage(selected))) else ""))
    # pcurve() draws as it computes; its drawing goes nowhere, the plot below uses its values.
    grDevices::pdf(NULL)
    result <- tryCatch(pcurve(selected, effect.estimation = FALSE, compact = TRUE, accent = plot_colours$accent), error = function(e) e, finally = grDevices::dev.off())
    validate(need(!inherits(result, "error"), if (inherits(result, "error")) paste("Not estimated:", metaUI_visitor_message(conditionMessage(result))) else ""))
    pcurve_notes(list(stats = result$stats, text = c(result$notes, paste0(attr(selected, "direction_exclusions"), " further results were excluded because they ran against the expected direction.")),
      present = result$EvidencePresent, absent = result$EvidenceAbsent))
    metaUI_pcurve_plot(result$PlotData, plot_colours)
  }, width = function() max(420, session$clientData$output_pcurve_width),
    height = function() if (isTRUE(session$clientData$output_pcurve_width < 600)) 380 else 400,
    alt = "P-curve: the share of significant p-values in each range, beside the shares expected with no effect and with 33% power. The text above gives the reading.")


  # ZCURVE ------------------------------------------------------------------


  zcurve_fit <- reactive({
    df <- metaUI_bias_data(df_filtered())
    selected <- df[!duplicated(df$metaUI__study_id), , drop = FALSE]
    warnings <- new.env(parent = emptyenv())
    warnings$messages <- character()
    result <- tryCatch(withCallingHandlers(
      zcurve::zcurve(abs(selected$metaUI__effect_size / selected$metaUI__se), bootstrap = FALSE),
      warning = function(w) { warnings$messages <- c(warnings$messages, conditionMessage(w)); invokeRestart("muffleWarning") }),
      error = function(e) e)
    list(result = result, warnings = unique(warnings$messages))
  })

  output$zcurve_warnings <- renderText({
    value <- zcurve_fit()
    paste(if (inherits(value$result, "error")) paste("Not estimated:", metaUI_visitor_message(conditionMessage(value$result))) else "",
          if (length(value$warnings)) paste(if (length(value$warnings) == 1L) "Warning:" else "Warnings:", gsub("EDR", "the expected discovery rate", paste(vapply(value$warnings, function(w)
            # zcurve gives this warning below 300 significant results; say so.
            if (startsWith(w, "The z-curve method is meant for large samples")) paste0("Only ", value$result$N_sig, " of the tests are significant. Z-curve is meant for at least 300, so with fewer its expected discovery rate can be biased.") else w,
            character(1)), collapse = "; "), fixed = TRUE)) else "")
  })

  zcurve_summary <- reactive({
    value <- zcurve_fit()
    req(!inherits(value$result, "error"))
    plot <- metaUI_zcurve_plot(value$result, plot_colours)
    list(lines = attr(plot, "statistics"), top = max(ggplot2::layer_scales(plot)$x$get_limits()))
  })

  output$zcurve_reading <- renderUI({
    value <- zcurve_fit()
    lines <- zcurve_summary()$lines
    # The first number is the rate; a confidence interval may follow it.
    numbers <- function(i) as.numeric(regmatches(lines[i], gregexpr("[0-9]*[.][0-9]+", lines[i]))[[1]])
    percent <- function(x) paste0(round(100 * x), "%")
    observed <- numbers(4); expected <- numbers(6)[1]; replicable <- numbers(8)[1]
    verdict <- if (length(observed) < 3L) "" else if (expected < observed[2]) "This is below the observed rate\\u2019s 95% CI, which suggests selective reporting."
      else if (expected <= observed[3]) "This is within the observed rate\\u2019s 95% CI, so it gives no clear sign of selective reporting."
      else "This is above the observed rate\\u2019s 95% CI, so it gives no sign of selective reporting."
    # Below 300 significant results the expected rate can be biased, so the verdict is held back.
    if (nzchar(verdict) && length(value$warnings)) verdict <- paste0(sub("\\\\.$", "", verdict), ", but with only ", value$result$N_sig, " significant results this comparison is unreliable.")
    tagList(p(class = "metaui-reading", HTML(paste0("<b>", percent(observed[1]), "</b> of these tests are significant (observed discovery rate); without selective reporting, the fit expects <b>", percent(expected),
      "</b> (expected discovery rate). ", verdict, " Of the significant results, an estimated <b>", percent(replicable), "</b> would be significant again in exact replications (expected replicability rate)."))),
      p(class = "metaui-note", "The curve is fitted to the significant results only (z above 1.96); the bars below that are shown for comparison. The expected discovery rate is shown without an interval, so treat its comparison with the observed rate as a rough guide.",
        # P-curve, where it applies, reports a power estimate for the same significant results.
        if (!is.null(pcurve_notes())) " P-curve\\u2019s power estimate above also concerns the significant results. It assumes they all have the same power, which overstates it when power varies; z-curve allows for this, so the two can differ." else ""))
  })

  output$zcurve_statistics <- renderUI({
    value <- zcurve_fit()
    summary <- zcurve_summary()
    lines <- summary$lines
    # The package pairs each label with the value on the next line.
    labels <- c(sub(":$", "", lines[c(3, 5, 7)]))
    # Rates as percentages, as in the sentence above.
    values <- gsub("  ", ", ", lines[c(4, 6, 8)])
    values <- vapply(values, function(line) {
      found <- gregexpr("[0-9]*[.][0-9]+", line)
      regmatches(line, found) <- list(paste0(round(100 * as.numeric(regmatches(line, found)[[1]])), "%"))
      line
    }, character(1), USE.NAMES = FALSE)
    tags$table(class = "table metaui-custom metaui-stats metaui-zstats", tags$tbody(
      tags$tr(tags$td(HTML("Range of <i>z</i>-scores")), tags$td(class = "num", sub("^Range: ", "", lines[1]),
        if (max(value$result$data) > summary$top) paste0(" (plot ends at ", format(summary$top), ")") else "")),
      tags$tr(tags$td("Tests"), tags$td(class = "num", lines[2])),
      lapply(seq_along(labels), function(i) tags$tr(tags$td(labels[i]), tags$td(class = "num", values[i])))))
  })

  output$zcurve <- renderPlot({
    plot_colours <- plot_palette() # light or dark, as the browser asks; downloads stay light
    value <- zcurve_fit()
    # The reason is given under the heading.
    validate(need(!inherits(value$result, "error"), ""))
    metaUI_zcurve_plot(value$result, plot_colours, narrow = isTRUE(session$clientData$output_zcurve_width < 560))
  }, width = function() max(420, session$clientData$output_zcurve_width), height = 400,
    alt = "Z-curve: a histogram of the studies\\u2019 z-scores with the fitted curve. The text above gives its estimates.")

  # DISTRIBUTION OF EFFECTS -------------------------------------------------
  output$distribution_note <- renderUI({
    centre <- mean(metaUI__df$metaUI__effect_size)
    # The mean stays in the formula even when it rounds to zero, so that visitors see it is subtracted.
    # A mean near zero gets the decimals that keep it from rounding to 0.00.
    # Below 0.000001 it is given in scientific notation instead.
    digits <- if (centre == 0) 2L else max(2L, ceiling(-log10(abs(centre))) + 1L)
    numerator <- paste0("(effect ", if (centre < 0) "+" else metaUI_minus("-"), " ", if (digits > 6L) formatC(abs(centre), format = "e", digits = 1) else formatC(abs(centre), format = "f", digits = digits), ")")
    p(class = "metaui-note", HTML(paste0("The Exclude extreme effects filter uses <i>z</i> = (effect ", metaUI_minus("-"), " mean of all effects in the full dataset) / their SD = ", numerator, " / ",
      round_(sd(metaUI__df$metaUI__effect_size), 2), if (nzchar(metaUI_scale(metaUI__df$metaUI__es_type[1])$fit)) paste0(", on the ", metaUI_scale(metaUI__df$metaUI__es_type[1])$fit, " scale") else "", ".")))
  })

  # The dots on the plot, as a keyboard-accessible strip + expandable list with full details popovers.
  output$outlier_list <- renderUI({
    df <- df_filtered()
    effects <- df$metaUI__effect_size
    qs <- stats::quantile(effects, c(.25, .75))
    flagged <- df[effects < qs[[1]] - 1.5 * diff(qs) | effects > qs[[2]] + 1.5 * diff(qs), , drop = FALSE]
    if (!nrow(flagged)) return(p(class = "metaui-note", "No effects lie beyond 1.5 IQR."))
    flagged <- flagged[order(flagged$metaUI__effect_size), , drop = FALSE]
    details <- metaUI_outlier_details(flagged, df, metaUI_eff_size_type_label, value_bounds = value_bounds, study_info = metaUI_study_info)
    # The stored z, which the z-score filter uses, so that the list explains that filter.
    z <- flagged$metaUI__es_z
    shown <- metaUI_show(flagged$metaUI__effect_size, df)
    # Sample size and sampling interval tell a small, noisy study from a precise one far from the rest.
    lower <- metaUI_show(flagged$metaUI__effect_size - stats::qnorm(.975) * flagged$metaUI__se, df)
    upper <- metaUI_show(flagged$metaUI__effect_size + stats::qnorm(.975) * flagged$metaUI__se, df)
    if (!is.null(value_bounds)) {
      lower <- pmin(pmax(lower, value_bounds[1]), value_bounds[2])
      upper <- pmin(pmax(upper, value_bounds[1]), value_bounds[2])
    }
    n <- flagged$metaUI__N
    has_n <- any(is.finite(n))
    two <- function(x) metaUI_minus(formatC(x, format = "f", digits = 2))
    has_effect_lbl <- any(nzchar(details$effect_label))
    tagList(
      div(class = "metaui-outlier-kbd", role = "region", `aria-label` = "Inspect outlier points with keyboard",
        tags$span(class = "metaui-outlier-kbd-label", "Inspect outlier points:"),
        lapply(seq_len(nrow(flagged)), function(i) tags$button(type = "button", class = "metaui-outlier-kbd-btn",
          `data-outlier-idx` = i - 1L, `aria-controls` = "metaui-outlier-details", `aria-expanded` = "false",
          `aria-label` = details$summary[i], paste0(i, ". ", details$title[i])))),
      tags$details(class = "metaui-help", tags$summary(paste0("List the ", nrow(flagged), if (nrow(flagged) == 1L) " effect" else " effects", " beyond 1.5 IQR")),
        div(class = "metaui-scroll", tags$table(class = "table metaui-custom metaui-stats metaui-outliers",
          tags$thead(tags$tr(tags$th(if (has_effect_lbl) "Study & effect" else "Study"), if (has_n) tags$th(class = "num", HTML("<i>N</i>")), tags$th(class = "num", "Effect"), tags$th(class = "num", "95% CI"), tags$th(class = "num", HTML("<i>z</i>")), tags$th("Details"))),
          tags$tbody(lapply(seq_len(nrow(flagged)), function(i) tags$tr(tags$td(details$title[i]),
            if (has_n) tags$td(class = "num", if (is.finite(n[i])) format(round(n[i], 1), big.mark = ",") else ""),
            tags$td(class = "num", two(shown[i])), tags$td(class = "num", paste0("[", two(lower[i]), ", ", two(upper[i]), "]")),
            tags$td(class = "num", two(z[i])),
            tags$td(tags$button(type = "button", class = "metaui-outlier-detail-btn", `data-outlier-idx` = i - 1L,
              `aria-controls` = "metaui-outlier-details", `aria-expanded` = "false", `aria-label` = paste("Show full details for", details$title[i]), "Details"))))))),
        p(class = "metaui-note", "95% CI: the effect\\u2019s normal sampling interval, without shrinkage. A wide interval marks an imprecise estimate; a narrow one far from the rest is more likely to matter.")))
  })

  # LEAVE ONE STUDY OUT -----------------------------------------------------
  # From the primary model when it is a metafor model whose estimate the per-study pieces reproduce
  # (metaUI_loo_blocks); otherwise from the multilevel model, which is named. Drawn with this tab.
  # Visitors can leave out one study or, where sources (articles) are given, one source at a time.
  loo_source <- reactive({
    df <- df_filtered()
    if (length(unique(df$metaUI__study_id)) < 3L) return(list(error = "Leaving out one study at a time needs at least three studies."))
    cached <- attr(fit_cached, "peek")(df, models_to_run, correlation_dependent, aggregation_method[1])
    if (!is.null(cached)) {
      results <- cached
      src_models <- models_to_run
    } else {
      idx <- unique(c(
        if (!is.null(primary_model)) which(models_to_run$name == primary_model),
        which(models_to_run$code %in% c(metaUI_code_multilevel, metaUI_code_random) & !models_to_run$aggregated)
      ))
      src_models <- models_to_run[idx, , drop = FALSE]
      bg_sub <- bg_peek_subset(df, idx)
      results <- if (!is.null(bg_sub)) bg_sub else if (nrow(src_models)) subset_fit_cache(df, src_models, correlation_dependent, aggregation_method[1], prediction_level)
        else list(table = data.frame(Model = character(), status = character(), stringsAsFactors = FALSE), loo = list(), fits = list(), fit_data = df, precomputed = FALSE)
    }
    req(results)
    table <- results$table
    usable <- function(i) length(i) == 1L && table$status[i] == "ok" && !is.null(results$loo[[i]]) && is.null(results$loo[[i]]$reason)
    # Saved opening fits were timed when the app was built; in the browser (webR), fits run about 1.5 to 3 times slower
    # than in R with one BLAS thread (benchmarks of the multilevel and CHE models, 8 to 120 studies).
    slower <- if (isTRUE(results$precomputed) && grepl("emscripten", R.version$os)) loo_webr_factor else 1
    column <- function(name, i) if (is.null(table[[name]])) NA_real_ else table[[name]][i]
    from_row <- function(i) list(loo = results$loo[[i]], full = c(es = table$fit_es[i], LCL = table$fit_LCL[i], UCL = table$fit_UCL[i],
        se = column("fit_se", i), PI_LCL = column("fit_PI_LCL", i), PI_UCL = column("fit_PI_UCL", i), tau = column("tau", i)),
      spec = src_models[i, , drop = FALSE], seconds = table$fit_seconds[i] * slower, model = table$Model[i],
      interval = metaUI_loo_interval_label(if (is.null(table$interval_type)) NA_character_ else table$interval_type[i]))
    primary <- primary_index(table)
    # The model whose refits the visitor can ask for: the primary model, or without one the multilevel model
    # (the standard random-effects model when every study has one effect).
    multilevel <- which(src_models$code %in% c(metaUI_code_multilevel, metaUI_code_random) & !src_models$aggregated & table$status == "ok")
    target <- if (length(primary)) primary[1] else if (length(multilevel)) multilevel[1] else integer()
    refit <- if (length(target) && table$status[target] == "ok") from_row(target)
    if (length(primary) && usable(primary[1])) return(c(from_row(primary[1]), list(primary = TRUE, why = NULL, refit = refit)))
    why <- if (!length(primary)) NULL else if (table$status[primary[1]] != "ok") "it was not estimated for this selection" else
      if (is.null(results$loo[[primary[1]]])) "only metafor models can be updated this way" else results$loo[[primary[1]]]$reason
    multilevel <- multilevel[vapply(multilevel, usable, logical(1))]
    if (length(multilevel)) return(c(from_row(multilevel[1]), list(primary = FALSE, why = why, refit = refit)))
    fit <- tryCatch(metaUI_multilevel_fit(df, correlation_dependent), error = function(e) e)
    if (inherits(fit, "error")) return(list(error = paste("The multilevel model could not be fitted:", metaUI_visitor_reason(conditionMessage(fit), ""))))
    pred <- tryCatch(suppressWarnings(stats::predict(fit, level = prediction_level)), error = function(e) NULL)
    full <- c(es = as.numeric(fit$b), LCL = fit$ci.lb, UCL = fit$ci.ub, se = fit$se,
      PI_LCL = if (is.null(pred$pi.lb)) NA_real_ else pred$pi.lb, PI_UCL = if (is.null(pred$pi.ub)) NA_real_ else pred$pi.ub, tau = sqrt(sum(fit$sigma2)))
    list(loo = metaUI_loo_blocks(fit, df, full), full = full, model = "Random-Effects Multilevel Model", primary = FALSE, why = why, refit = refit)
  })
  # What is left out: "study", or "source" when the visitor asks and every study has one source.
  # Studies without a source label count as sources of their own.
  loo_units <- reactive({
    df <- df_filtered()
    if (!identical(input$loo_unit, "source") || !"metaUI__article_label" %in% names(df)) return(list(unit = "study", groups = NULL, problem = NULL))
    pairs <- unique(data.frame(study = as.character(df$metaUI__study_id), source = as.character(df$metaUI__article_label)))
    if (anyDuplicated(pairs$study)) return(list(unit = "study", groups = NULL, problem = "Some studies are reported in more than one source, so sources cannot be left out one at a time; studies are left out instead."))
    groups <- stats::setNames(pairs$source, pairs$study)
    if (length(unique(metaUI_loo_unit_of(pairs$study, groups))) < 3L) return(list(unit = "study", groups = NULL, problem = "This selection has fewer than three sources, so studies are left out instead."))
    list(unit = "source", groups = groups, problem = NULL)
  })
  loo_unit_count <- function(df, units) length(unique(metaUI_loo_unit_of(df$metaUI__study_id, units$groups)))
  # Refits run without asking when they finish within a few seconds; slower ones wait for the visitor,
  # with a time estimate, and the slowest are not offered. Estimates use refits timed where the app runs.
  loo_quick_seconds <- 3
  loo_longest_seconds <- 600
  loo_webr_factor <- 3
  loo_few_studies <- 30L
  loo_few_seconds <- 10
  loo_refits <- reactiveVal(NULL)
  loo_run_refits <- function(src, previous = NULL, budget = Inf, progress = NULL) {
    df <- df_filtered()
    units <- loo_units()
    done <- if (is.null(previous)) character() else previous$estimates$study
    todo <- setdiff(unique(metaUI_loo_unit_of(df$metaUI__study_id, units$groups)), done)
    more <- metaUI_loo_refit(df, src$refit$spec, correlation_dependent, aggregation_method[1], todo, budget, progress, groups = units$groups,
      prediction_level = prediction_level)
    estimates <- rbind(if (!is.null(previous)) previous$estimates, more)
    seconds <- (if (is.null(previous)) 0 else previous$seconds) + attr(more, "seconds")
    list(df = df, unit = units$unit, model = src$refit$model, full = src$refit$full, interval = src$refit$interval, estimates = estimates, seconds = seconds,
      complete = nrow(estimates) == loo_unit_count(df, units))
  }
  # Tried only when the fit time of the model leaves a chance of finishing within the budget.
  loo_auto <- reactive({
    src <- loo_source()
    df <- df_filtered()
    count <- loo_unit_count(df, loo_units())
    # Few studies are where refits matter, so they get a longer budget, still within a background tab.
    budget <- if (length(unique(df$metaUI__study_id)) < loo_few_studies) loo_few_seconds else loo_quick_seconds
    if (is.null(src$error) && !is.null(src$refit) && src$refit$seconds * count <= 10 * budget) loo_run_refits(src, budget = budget)
  })
  observeEvent(input$loo_refit, {
    src <- loo_source()
    req(!is.null(src$refit))
    previous <- isolate(loo_auto())
    result <- withProgress(message = "Refitting without each one", value = 0,
      loo_run_refits(src, previous, progress = function(i, n) setProgress(i / n, detail = paste(i, "of", n))))
    loo_refits(result)
  })
  # Bias models of correlations fitted on r report on Fisher z (metaUI_bias_data), so their refits are shown from z.
  loo_scale <- function(model, df) {
    spec <- models_to_run[models_to_run$name %in% model, , drop = FALSE]
    if (nrow(spec) && identical(as.character(df$metaUI__es_type[1]), "COR") && metaUI_model_role(spec[1, , drop = FALSE], NA_character_) %in% metaUI_bias_roles)
      data.frame(metaUI__es_type = "ZCOR") else df
  }
  loo_result <- reactive({
    src <- loo_source()
    validate(need(is.null(src$error), src$error))
    df <- df_filtered()
    units <- loo_units()
    bound <- tryCatch(chosen_bound(), error = function(e) NULL)
    stored <- loo_refits()
    if (is.null(stored) || !identical(stored$df, df) || !identical(stored$unit, units$unit)) stored <- loo_auto()
    if (!is.null(stored) && stored$complete) return(list(table = metaUI_leave_one_out(stored$estimates, stored$full, loo_scale(stored$model, df), bound), full = stored$full,
      scale = loo_scale(stored$model, df), model = stored$model, primary = identical(stored$model, primary_model), refit = TRUE, why = NULL, unit = units$unit, problem = units$problem,
      interval = if (is.null(stored$interval)) "95% CI" else stored$interval))
    validate(need(is.null(src$loo$reason), paste("Leaving out one study is not available for this selection:", src$loo$reason)))
    count <- loo_unit_count(df, units)
    # The time for the remaining refits, from those already timed, or else from the fit of the model itself.
    estimate <- if (is.null(src$refit)) Inf else if (!is.null(stored) && nrow(stored$estimates)) stored$seconds / nrow(stored$estimates) * (count - nrow(stored$estimates)) else src$refit$seconds * count
    list(table = metaUI_leave_one_out(metaUI_loo_estimates(src$loo, groups = units$groups), src$full, loo_scale(src$model, df), bound), full = src$full,
      scale = loo_scale(src$model, df), model = src$model,
      primary = src$primary, refit = FALSE, why = src$why, estimate = estimate, refit_model = src$refit$model, unit = units$unit, problem = units$problem,
      interval = "95% CI") # the fast route only takes metafor models with model-based confidence intervals
  })
  loo_show_all <- reactiveVal(FALSE)
  observeEvent(df_filtered(), loo_show_all(FALSE))
  observeEvent(input$loo_all, loo_show_all(!loo_show_all()))
  output$loo_panel <- renderUI({
    result <- loo_result()
    df <- df_filtered()
    table <- metaUI_truncate(result$table, value_bounds)
    unit <- result$unit
    ci <- result$interval
    units <- if (unit == "source") "sources" else "studies"
    full <- metaUI_truncate(metaUI_show(result$full[c("es", "LCL", "UCL")], result$scale), value_bounds)
    bound <- tryCatch(chosen_bound(), error = function(e) NULL)
    digits <- metaUI_digits(c(full[["LCL"]], table$LCL), c(full[["UCL"]], table$UCL))
    fmt <- function(x) metaUI_minus(formatC(x, format = "f", digits = digits))
    signed <- function(x, d = digits + 1L) paste0(if (round(x, d) > 0) "+" else "", metaUI_minus(formatC(x, format = "f", digits = d)))
    count <- nrow(table)
    studies <- length(unique(df$metaUI__study_id))
    estimated <- is.finite(table$es)
    failed <- which(!estimated)
    flagged <- which(table$significance_changes %in% TRUE | table$crosses_bound %in% TRUE)
    # The largest changes, the largest flagged ones wherever they rank, and every omission that could not be estimated.
    shown <- if (loo_show_all()) seq_len(count) else sort(union(union(seq_len(min(10L, count)), utils::head(flagged, 10L)), failed))
    ratio <- isTRUE(metaUI_scale(df$metaUI__es_type[1])$ratio)
    null <- if (ratio) 1 else 0 # odds and risk ratios: no effect is 1
    excludes <- is.finite(full[["LCL"]]) && (full[["LCL"]] > null || full[["UCL"]] < null)
    top <- table[1, ]
    all_label <- if (unit == "source") paste0("all ", format(count, big.mark = ","), " sources (", format(studies, big.mark = ","), " studies)") else paste("all", format(studies, big.mark = ","), "studies")
    reading <- if (!any(estimated)) paste("The model could not be estimated without any single", unit, "so this check is not available for this selection.") else paste0(
      if (length(failed)) paste0("Without ", if (length(failed) == 1L) paste("one", unit) else paste(length(failed), units), " the model could not be estimated (listed below); what follows covers the other ", format(sum(estimated), big.mark = ","), ". ") else "",
      "Leaving out one ", unit, " at a time, the estimate ranges from <b>", fmt(min(table$es[estimated])), "</b> to <b>", fmt(max(table$es[estimated])),
      "</b>; with ", all_label, " it is ", fmt(full[["es"]]), ". Leaving out ", htmltools::htmlEscape(top$study), " changes it most, by ", signed(top$change),
      if (is.finite(top$change_se)) paste0(" (", signed(top$change_se, 2L), " standard errors of the estimate with all ", units, ")") else "", ".")
    significance <- sum(table$significance_changes, na.rm = TRUE)
    reading <- paste(reading, if (!is.finite(full[["LCL"]]) || !any(estimated)) "" else if (!significance) paste0("No single ", unit, " changes whether the ", ci, " ", if (excludes) "excludes" else "includes", " ", null, ".") else
      paste0("Leaving out ", if (significance == 1L) paste("<b>one</b>", unit) else paste0("<b>", significance, "</b> ", units), " (each on its own) makes the ", ci, " ", if (excludes) "include" else "exclude", " ", null, ": marked below."),
      # Benchmarks: with variances held fixed, intervals ending near 0 are sometimes marked differently than after refits, in both directions.
      if (is.finite(full[["LCL"]]) && any(estimated) && !result$refit) paste0("Intervals that end close to ", null, " can be marked differently when the model is refitted.") else "")
    if (!is.null(bound) && any(estimated)) {
      crossing <- sum(table$crosses_bound, na.rm = TRUE)
      b <- metaUI_loo_bound(bound, ratio)
      reading <- paste(reading, if (!crossing) paste0("No single ", unit, " moves the estimate across ", b$label, ".") else
        paste0("Leaving out ", if (crossing == 1L) paste("one", unit) else paste(crossing, units), " moves the estimate ", if (b$outside(full[["es"]])) "within" else b$beyond, " ", b$label,
          if (crossing > 10L) " (the 10 that move it most are marked below; show all to see every one)." else "."))
    }
    # How the spread of true effects changes: only refits re-estimate it. The prediction interval where
    # the model gives one (display scale), otherwise tau (fitting scale).
    spread <- if (!result$refit || !any(estimated)) "" else {
      # Widths compare the computed intervals; the limits shown are truncated at -1 or 1 for correlations on r.
      pi_computed <- metaUI_show(result$full[c("PI_LCL", "PI_UCL")], result$scale)
      pi_full <- unname(metaUI_truncate(pi_computed, value_bounds)); pi_computed <- unname(pi_computed)
      if (all(is.finite(pi_full)) && !is.null(table$PI_LCL) && any(is.finite(table$PI_LCL))) {
        width <- result$table$PI_UCL - result$table$PI_LCL
        most <- which.max(abs(width - diff(pi_computed)))
        paste0("With all ", units, ", the ", prediction_level, "% prediction interval (where true effects are expected to lie) is [", fmt(pi_full[1]), ", ", fmt(pi_full[2]),
          "]. Leaving out one ", unit, " at a time, its width ranges from ", fmt(min(width, na.rm = TRUE)), " to ", fmt(max(width, na.rm = TRUE)), " (all ", units, ": ", fmt(diff(pi_computed)),
          "); leaving out ", htmltools::htmlEscape(table$study[most]), " changes it most, to [", fmt(table$PI_LCL[most]), ", ", fmt(table$PI_UCL[most]), "].")
      } else if (isTRUE(is.finite(result$full[["tau"]])) && !is.null(table$tau) && any(is.finite(table$tau)))
        paste0("The SD of true effects (&tau;, on the fitting scale) is ", fmt(result$full[["tau"]]), " with all ", units, " and ranges from ", fmt(min(table$tau, na.rm = TRUE)), " to ", fmt(max(table$tau, na.rm = TRUE)), " leaving out one ", unit, " at a time.")
      else "This model gives neither a prediction interval nor &tau;, so how the spread of true effects changes is not shown."
    }
    sources <- "metaUI__article_label" %in% names(df)
    model_note <- paste0(if (!is.null(result$problem)) paste0(result$problem, " ") else "",
      "From the ", htmltools::htmlEscape(result$model), if (result$primary) ", the primary model chosen by the authors" else "", ".",
      if (!is.null(result$why)) paste0(" The primary model, ", htmltools::htmlEscape(metaUI_primary_label(primary_model, primary_model, primary_note)), ", is not used here because ", htmltools::htmlEscape(result$why), ".") else "",
      if (result$refit) paste0(" Each row refits the model without that ", unit, ".") else paste0(" Each row recomputes the estimate without that ", unit, ", with the variation between and within studies held at its value for all studies (see below).",
        # Benchmarks on 8 to 120 studies: below about 30, holding the variances fixed often misranks studies.
        if (studies < loo_few_studies) " With so few studies, this can misstate how much one study matters; a refit gives exact values." else "",
        " Holding the variation fixed also means this does not show how the spread of true effects changes; a refit would."),
      if (unit == "source") " Leaving out a source removes every study it reports; studies from different sources can still be related." else
        paste0(" Leaving out one study at a time does not show whether several related studies together drive the result", if (sources) "; leave out one source to check studies reported together." else "."))
    minutes <- function(s) if (s < 90) paste(max(5, 5 * round(s / 5)), "seconds") else paste(round(s / 60), "minutes")
    refit_offer <- if (!result$refit && is.finite(result$estimate) && result$estimate <= loo_longest_seconds)
      div(class = "metaui-export-actions metaui-loo-actions", actionButton("loo_refit", paste0("Refit ", if (identical(result$refit_model, result$model)) "the model" else result$refit_model, " without each ", unit, " (about ", minutes(result$estimate), ")")))
      else if (!result$refit && is.finite(result$estimate) && result$estimate > loo_longest_seconds)
      p(class = "metaui-note", paste0("Refitting the model without each ", unit, " would take about ", minutes(result$estimate), ", so it is not offered here."))
    tagList(
      p(class = "metaui-reading", HTML(reading)),
      if (nzchar(spread)) p(class = "metaui-reading", HTML(spread)),
      p(class = "metaui-note", HTML(model_note)),
      div(class = "metaui-scroll", HTML(metaUI_loo_html(table[shown, , drop = FALSE], full, metaUI_eff_size_type_label, bound, show = length(shown), unit = unit, interval = ci, ratio = ratio))),
      HTML(metaUI_truncation_note(table, full)),
      div(class = "metaui-export-actions metaui-loo-actions",
        if (count > length(shown) || loo_show_all()) actionButton("loo_all", if (loo_show_all()) "Show the largest changes" else paste("Show all", format(count, big.mark = ","), units)),
        downloadButton("loo_csv", "Download table (.csv)")),
      refit_offer,
      tags$details(class = "metaui-help", tags$summary("How this is computed"),
        tags$p(paste0("Each row leaves out one ", unit, ", with all its effects, and estimates the average effect again from the rest. Rows are sorted by how far the estimate moves; the dashed line marks the estimate with all studies. ",
          "Below each change, SE gives it in standard errors of the estimate with all studies (on the fitting scale), which shows how large it is next to the uncertainty of that estimate."),
          if (!is.null(bound)) "The shaded band is your smallest effect size of interest." else ""),
        tags$p(HTML(paste0("Without a refit, the variances between and within studies are held at their estimates from all studies, and the average and its interval are recomputed exactly for the remaining studies (weighted least squares with those variances). ",
          "A full refit also re-estimates these variances, and with them the prediction interval. With many studies the two usually agree closely on the average; with few, a refit can move the estimate and its interval further, so quick refits run automatically."))),
        tags$p(paste0("Marks: the ", ci, " now includes (or excludes) ", null, ", when that interval for the full selection excludes (or includes) it; and, with a smallest effect size of interest, the estimate itself moves across that bound. These are descriptive checks of single ", units, ", not tests. Without a refit, a mark for an interval that ends close to ", null, " can differ from what a refit would show."))))
  })
  output$loo_csv <- downloadHandler(filename = function() download_name(if (identical(loo_result()$unit, "source")) "leave-one-source-out.csv" else "leave-one-study-out.csv"), content = function(file) {
    result <- loo_result()
    out <- metaUI_truncation_label(result$table, value_bounds)
    if (identical(result$unit, "source")) names(out)[names(out) == "study"] <- "source"
    out$left_out <- result$unit
    out$model <- result$model
    out$interval <- result$interval
    out$method <- if (result$refit) "full refit" else "variance components held at full-selection values"
    utils::write.csv(out, file, row.names = FALSE)
  })

  output$violin <- plotly::renderPlotly({
    plot_colours <- plot_palette() # light or dark, as the browser asks; downloads stay light
    df <- df_filtered()
    effects <- df$metaUI__effect_size

    # Outliers follow the boxplot rule: quartiles +/- 1.5 * IQR
    qs <- quantile(effects, c(.25, .5, .75))
    bounds <- c(qs[[1]] - 1.5 * diff(qs[c(1, 3)]), qs[[3]] + 1.5 * diff(qs[c(1, 3)]))
    outliers <- df[effects < bounds[1] | effects > bounds[2], , drop = FALSE]
    if (nrow(outliers)) outliers <- outliers[order(outliers$metaUI__effect_size), , drop = FALSE]
    outlier_details <- metaUI_outlier_details(outliers, df, metaUI_eff_size_type_label, value_bounds = value_bounds, study_info = metaUI_study_info)
    outlier_payload <- lapply(seq_len(nrow(outliers)), function(i) list(title = outlier_details$title[i], tooltip = outlier_details$tooltip_html[i], html = outlier_details$html[i]))
    # Which effects stand out is settled on the fitting scale; the plot shows them as visitors read them.
    z <- outliers$metaUI__es_z # the z the filter uses
    # Ratios are binned and drawn on the log scale, with the axis and values given as ratios.
    if (!ratio_scale) {
      effects <- metaUI_show(effects, df); qs[] <- metaUI_show(qs, df)
      outliers$metaUI__effect_size <- metaUI_show(outliers$metaUI__effect_size, df)
    }
    as_read <- function(x) if (ratio_scale) exp(x) else x

    breaks <- pretty(effects, n = 24)
    counts <- graphics::hist(effects, breaks = breaks, plot = FALSE)$counts
    span <- range(breaks) + c(-1, 1) * diff(range(breaks)) * .02
    # Ticks carry the decimals their spacing needs, so small ranges keep distinct labels.
    ticks <- if (ratio_scale) log(metaUI_ratio_ticks(span, 6)) else pretty(span, 6); ticks <- ticks[ticks >= span[1] & ticks <= span[2]]
    tick_digits <- max(0L, ceiling(-log10(diff(ticks)[1] * (1 + 1e-9))))
    tick_text <- if (ratio_scale) metaUI_tick_labels(exp(ticks)) else metaUI_minus(formatC(ticks, format = "f", digits = tick_digits))
    # The axis ends on a labelled tick above the tallest bar.
    top <- max(pretty(c(0, max(counts)), 5))
    ink <- plot_colours$ink
    axis_font <- list(size = 13, color = plot_colours$slate)
    strip <- top * 1.13
    # Stack coincident or near-coincident outlier markers vertically so every point is individually hoverable and tappable.
    outlier_y <- rep(strip, nrow(outliers))
    if (nrow(outliers) > 1L) {
      x_tol <- diff(span) * 0.015
      y_step <- top * 0.055
      for (i in seq_len(nrow(outliers))) {
        lvl <- 0L
        while (any(seq_len(i - 1L) > 0L & abs(outliers$metaUI__effect_size[seq_len(i - 1L)] - outliers$metaUI__effect_size[i]) <= x_tol &
            abs(outlier_y[seq_len(i - 1L)] - (strip + lvl * y_step)) < y_step * 0.5)) {
          lvl <- lvl + 1L
        }
        outlier_y[i] <- strip + lvl * y_step
      }
    }
    y_upper <- max(top * 1.3, if (length(outlier_y)) max(outlier_y) + top * 0.12 else 0)

    p <- plotly::plot_ly(x = (breaks[-1] + breaks[-length(breaks)]) / 2, y = counts, width = diff(breaks), type = "bar",
        marker = list(color = plot_colours$bars, line = list(color = plot_colours$background, width = 1)),
        customdata = as_read((breaks[-1] + breaks[-length(breaks)]) / 2), hovertemplate = "%{y} effects around %{customdata:.2f}<extra></extra>", showlegend = FALSE) %>%
      plotly::add_trace(x = outliers$metaUI__effect_size, y = outlier_y, type = "scatter", mode = "markers", inherit = FALSE, showlegend = FALSE,
        marker = list(color = plot_colours$slate, size = 8, line = list(color = plot_colours$background, width = 1)),
        customdata = outlier_payload, text = rep("", nrow(outliers)), hoverinfo = "text") %>%
      plotly::config(displayModeBar = FALSE) %>%
      plotly::layout(bargap = 0, hovermode = "closest", font = list(family = metaui_plotly_font, color = ink),
        paper_bgcolor = plot_colours$background, plot_bgcolor = plot_colours$background,
        margin = list(l = 44, r = 12, t = 8, b = 48),
        shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = top * 1.05, line = list(color = plot_colours$slate, width = 1), layer = "above"),
          list(type = "line", x0 = qs[[1]], x1 = qs[[3]], y0 = strip, y1 = strip, line = list(color = plot_colours$slate, width = 5)),
          list(type = "line", x0 = qs[[2]], x1 = qs[[2]], y0 = strip - top * .03, y1 = strip + top * .03, line = list(color = ink, width = 2))),
        annotations = list(
          list(x = qs[[2]], y = strip, yshift = 9, text = paste0("middle 50%, median ", metaUI_minus(round_(as_read(qs[[2]]), 2))), showarrow = FALSE, xanchor = "center", yanchor = "bottom", font = list(size = 13, color = plot_colours$slate)),
          if (any(outliers$metaUI__effect_size < qs[[1]])) list(x = min(outliers$metaUI__effect_size), y = strip, yshift = -9, text = "beyond 1.5 IQR", showarrow = FALSE, xanchor = "left", yanchor = "top", font = list(size = 13, color = plot_colours$slate)),
          if (any(outliers$metaUI__effect_size > qs[[3]])) list(x = max(outliers$metaUI__effect_size), y = strip, yshift = -9, text = "beyond 1.5 IQR", showarrow = FALSE, xanchor = "right", yanchor = "top", font = list(size = 13, color = plot_colours$slate))),
        xaxis = list(title = list(text = metaUI_label_html(metaUI_eff_size_type_label), font = list(size = 13.5)), range = span, tickmode = "array", tickvals = ticks, ticktext = tick_text, tickfont = axis_font, zeroline = FALSE, showgrid = FALSE, fixedrange = TRUE, showline = TRUE, linecolor = plot_colours$slate, linewidth = 1, ticks = "outside", ticklen = 3, tickcolor = plot_colours$slate),
        yaxis = list(title = list(text = "Effects", font = list(size = 13.5)), tickfont = axis_font, gridcolor = plot_colours$grid, zeroline = FALSE, fixedrange = TRUE, range = c(0, y_upper), rangemode = "normal", tick0 = 0, tickvals = { ticks <- unique(floor(pretty(c(0, top), 5))); ticks[ticks <= top] }))
    p
  })

  # DOWNLOAD ----------------------------------------------------------------

  data_list <- reactive({
    req(is.null(state_values$pending_upload_filters))
    upload_info <- attr(df_filtered(), "metaUI_upload_info")
    filter_selections <- attr(df_filtered(), "metaUI_applied_filters")

    list(
      instructions = metaUI_workbook_instructions(metaUI__df),
      dataset = metaUI_workbook_dataset(attr(df_filtered(), "metaUI_source_data"), metaUI__df),
      summary = if (nrow(df_filtered())) metaUI_truncation_label(as.data.frame(estimates_table_sync()), value_bounds) else data.frame(status = "unsupported", reason = "No eligible rows selected"),
      filters = filter_selections,
      computations = if (length(metaUI_computation_specs(metaUI__df)) && nrow(df_filtered())) metaUI_truncation_label(computations_comparison(), value_bounds) else data.frame(computation = "As supplied"),
      bayesian_sensitivity = if (!is.null(bayesian_options) && nrow(df_filtered())) bayesian_sensitivity() else data.frame(status = "not enabled"),
      equivalence = if (nrow(df_filtered())) interval_assessment() else data.frame(assessment = "Not assessed", reason = "No eligible rows selected",
        bound = if (is.null(bound <- tryCatch(chosen_bound(), error = function(e) NULL))) NA_real_ else bound),
      provenance = data.frame(field = c("uploaded", "file", "z_rule", "primary_model", "aggregation_method", "correlation_dependent"),
        value = c(as.character(!is.null(upload_info)),
          if (is.null(upload_info)) "built dataset" else upload_info$file,
          if (is.null(upload_info)) "prepare_data descriptive standardisation" else upload_info$z_rule,
          if (is.null(primary_model)) "none chosen" else primary_model,
          aggregation_method[1],
          as.character(correlation_dependent)))
    )
  })


  workbook_name <- function() paste0(Sys.Date(), "-", gsub("^_+|_+$", "", gsub("[^A-Za-z0-9-]+", "_", dataset_name)), "-metaUI-data.xlsx")

  selected_export <- reactive({
    req(is.null(state_values$pending_upload_filters))
    df <- df_filtered()
    metaUI_selected_data(df, attr(df, "metaUI_source_data"), metaUI__df)
  })

  output$executeSelectedXlsx <- downloadHandler(
    filename = function() download_name("selected-data.xlsx"),
    content = function(file) writexl::write_xlsx(list(selected_data = selected_export()), file)
  )
  output$executeSelectedCsv <- downloadHandler(
    filename = function() download_name("selected-data.csv"),
    content = function(file) utils::write.csv(selected_export(), file, row.names = FALSE)
  )
  outputOptions(output, "executeSelectedXlsx", suspendWhenHidden = FALSE)
  outputOptions(output, "executeSelectedCsv", suspendWhenHidden = FALSE)

  trigger_selected_download <- function(target_id) {
    if (!is.null(state_values$pending_upload_filters)) {
      showModal(modalDialog(title = "Restoring filters", "Wait until the uploaded selection has been analyzed."))
      return()
    }
    if (state_values$ever_analyzed == TRUE) {
      shinyjs::runjs(paste0("$(\'#", target_id, "\')[0].click();"))
    } else {
      showModal(modalDialog(title = "Not analyzed yet", HTML("Click <i>Update results</i> first to apply your selection.")))
    }
  }
  observeEvent(input$downloadSelectedXlsx, trigger_selected_download("executeSelectedXlsx"))
  observeEvent(input$downloadSelectedCsv, trigger_selected_download("executeSelectedCsv"))

  output$executeDownload <- downloadHandler(
    filename = function() {
      workbook_name()
    },
    content = function(file) {
      writexl::write_xlsx(data_list(), file)
    }
  )

  # The visible action triggers this hidden link through JavaScript.
  outputOptions(output, "executeDownload", suspendWhenHidden = FALSE)

  observeEvent(input$downloadData, {
    if (!is.null(state_values$pending_upload_filters)) {
      showModal(modalDialog(title = "Restoring filters", "Wait until the uploaded selection has been analyzed."))
      return()
    }
    if (state_values$ever_analyzed == TRUE) {
      shinyjs::runjs("$(\'#executeDownload\')[0].click();")
    } else {
      showModal(modalDialog(title = "Not analyzed yet", HTML("The download includes model results; click <i>Update results</i> first.")))
    }

}
)

  # REPRODUCTION CODE -------------------------------------------------------
  # Script for the applied selection; it reads the workbook of the same analysis.
  reproduction_code <- function(format) {
    req(is.null(state_values$pending_upload_filters))
    df <- df_filtered()
    metaUI_reproduction_code(format, applied = attr(df, "metaUI_applied_filters"), filters = filters,
      source = metaUI_workbook_dataset(attr(df, "metaUI_source_data"), metaUI__df), built = metaUI__df, models = models_to_run,
      estimates = if (nrow(df)) estimates_table_sync() else NULL,
      settings = list(dataset_name = dataset_name, workbook = workbook_name(), primary_model = primary_model, primary_note = primary_note,
        correlation = correlation_dependent, aggregation = aggregation_method[1], prediction_level = prediction_level,
        bound = tryCatch(chosen_bound(), error = function(e) NULL), known_models = known_interval_models,
        upload = attr(df, "metaUI_upload_info"), selected_rows = nrow(df),
        exported = format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
      app_dir = metaUI_app_dir, env = environment(metaUI_fit_models))
  }
  code_name <- function(extension) sub("metaUI-data[.]xlsx$", paste0("metaUI-selection.", extension), workbook_name())
  # Other downloads share the date and data name of the workbook, so that files from two apps or days stay apart.
  download_name <- function(what) sub("metaUI-data[.]xlsx$", paste0("metaUI-", what), workbook_name())
  output$executeCodeDownload <- downloadHandler(filename = function() code_name("R"),
    content = function(file) writeLines(reproduction_code("R"), file, useBytes = TRUE))
  output$executeQuartoDownload <- downloadHandler(filename = function() code_name("qmd"),
    content = function(file) writeLines(reproduction_code("qmd"), file, useBytes = TRUE))
  outputOptions(output, "executeCodeDownload", suspendWhenHidden = FALSE)
  outputOptions(output, "executeQuartoDownload", suspendWhenHidden = FALSE)
  # Same gate as the workbook, which the code needs.
  request_code <- function(target) {
    if (!is.null(state_values$pending_upload_filters)) {
      showModal(modalDialog(title = "Restoring filters", "Wait until the uploaded selection has been analyzed."))
    } else if (isTRUE(state_values$ever_analyzed)) {
      shinyjs::runjs(paste0("$(\'#", target, "\')[0].click();"))
    } else {
      showModal(modalDialog(title = "Not analyzed yet", HTML("The code reproduces model results; click <i>Update results</i> first.")))
    }
  }
  observeEvent(input$downloadCode, request_code("executeCodeDownload"))
  observeEvent(input$downloadQuarto, request_code("executeQuartoDownload"))

  # UPLOAD ----------------------------------------------------------------

  observeEvent(input$executeUpload, {
    if (is.null(input$uploadData)) {
      showModal(modalDialog(title = "No file selected", "Choose a workbook first."))
      return()
    }
    upload <- tryCatch({
      # The visitor sees the file problem, not a server path inside a package error.
      sheets <- tryCatch(readxl::excel_sheets(input$uploadData$datapath),
        error = function(e) stop("This file is not an Excel workbook (.xlsx). Upload a workbook downloaded from this app.", call. = FALSE))
      if (!all(c("dataset", "filters") %in% sheets)) stop("The workbook needs the dataset and filters sheets of a workbook downloaded from this app.", call. = FALSE)
      df <- readxl::read_xlsx(input$uploadData$datapath, "dataset", trim_ws = FALSE)
      df <- metaUI_validate_upload(df, metaUI__df)
      # An app built for one effect per study fits a model that treats effects as independent.
      if (any(models_to_run$code %in% metaUI_code_random & (models_to_run$aggregated %in% FALSE)) && anyDuplicated(df$metaUI__study_id)) {
        study <- df$metaUI__study_id[anyDuplicated(df$metaUI__study_id)]
        stop("This app was built for one effect per study, and its random-effects model treats effects as independent, but study \\"", study,
          "\\" has several. Keep one effect per study (one selected or combined effect), or rebuild the app with generate_shiny() to use models for dependent effects. Change study IDs only where they were entered in error: effects from the same study are not independent.", call. = FALSE)
      }
      new_levels <- list()
      <FILTER>
      for (i in filters) {
        label <- sub("^metaUI__filter_", "", i$col)
        if (i$type == "numeric") {
          value <- suppressWarnings(as.numeric(df[[i$col]]))
          text <- !is.na(df[[i$col]]) & trimws(as.character(df[[i$col]])) != "" & is.na(value)
          if (any(text)) stop("The filter column \\"", label, "\\" must hold numbers or be empty (not in ", metaUI_upload_rows(text), ").", call. = FALSE)
          df[[i$col]] <- value
        }
        if (i$type == "selection") {
          value <- as.character(df[[i$col]])
          value[is.na(value) | trimws(value) == ""] <- "(Missing)"
          # New categories (added studies, say) join the filter after the authors\' categories.
          built_levels <- levels(metaUI__df[[i$col]])
          added <- setdiff(unique(value), built_levels)
          added <- c(sort(setdiff(added, "(Missing)"), method = "radix"), intersect(added, "(Missing)"))
          if (length(added)) new_levels[[i$id]] <- added
          df[[i$col]] <- factor(value, levels = c(built_levels, added), ordered = is.ordered(metaUI__df[[i$col]]))
        }
      }
      </FILTER>
      attr(df, "metaUI_runtime_rows") <- nrow(df)
      selections <- readxl::read_xlsx(input$uploadData$datapath, "filters", trim_ws = FALSE)
      if (!all(c("id", "selection") %in% names(selections))) stop("Invalid filter sheet.")
      filter_values <- split(selections, selections$id)
      numeric_ids <- "outliers_z_scores"
      <FILTER>
      for (i in filters) {
        if (!i$id %in% names(filter_values) && i$type == "numeric") stop("Missing saved filter: ", i$id)
        if (!i$id %in% names(filter_values)) filter_values[[i$id]] <- data.frame(selection = character())
        if (i$type == "numeric") numeric_ids <- c(numeric_ids, i$id)
        else {
        # New categories are selected, so that added studies enter the analysis.
        filter_values[[i$id]] <- data.frame(selection = c(filter_values[[i$id]]$selection[!is.na(filter_values[[i$id]]$selection)], new_levels[[i$id]]))
        if (any(!filter_values[[i$id]]$selection %in% levels(df[[i$col]]))) stop("The filters sheet names a category that is not in the data.", call. = FALSE)
      }
      }
      </FILTER>
      # A range left at its full extent means "everything": it widens to take in added values.
      full <- metaUI_full_selection(metaUI__df, filters)
      columns <- c(outliers_z_scores = "metaUI__es_z", stats::setNames(vapply(filters, function(i) i$col, character(1)), vapply(filters, function(i) i$id, character(1))))
      for (id in numeric_ids) {
        values <- suppressWarnings(as.numeric(filter_values[[id]]$selection))
        if (length(values) != 2L || any(!is.finite(values)) || values[1] > values[2]) stop("The filters sheet has an invalid range for ", id, ".", call. = FALSE)
        observed <- df[[columns[[id]]]][is.finite(df[[columns[[id]]]])]
        if (length(full[[id]]) == 2L && all(abs(values - full[[id]]) <= 1e-8 * pmax(1, abs(full[[id]]))) && length(observed))
          filter_values[[id]] <- data.frame(selection = as.character(metaUI_widen_range(values, observed, if (id == "outliers_z_scores") FALSE)))
      }
      if (length(metaUI_computation_specs(metaUI__df))) {
        value <- filter_values$computation$selection
        if (is.null(value)) value <- "primary"
        if (length(value) != 1L || is.na(value) || !value %in% metaUI_computations(metaUI__df)) stop("Unknown saved computation.")
        filter_values$computation <- data.frame(selection = value)
      }
      list(data = df, filters = filter_values, new_levels = new_levels, bound = metaUI_saved_bound(input$uploadData$datapath, sheets))
    }, error = function(e) e)
    if (inherits(upload, "error")) {
      showModal(modalDialog(title = "Invalid upload", conditionMessage(upload)))
      return()
    }
    bg_cancel(clear_parts = TRUE)
    bg_state$latest <- NULL
    attr(fit_cached, "clear")()
    attr(subset_fit_cache, "clear")()
    # Moderation exists only in apps with filters.
    if (exists("moderator_store")) rm(list = ls(moderator_store, all.names = TRUE), envir = moderator_store)
    state_values$uploaded_data <- upload$data
    shinyjs::removeClass(selector = ".metaui-no-missing", class = "metaui-no-missing")
    derivation <- attr(upload$data, "metaUI_upload_derivations")
    # The upload number distinguishes files with identical metadata.
    state_values$upload_count <- if (is.null(state_values$upload_count)) 1L else state_values$upload_count + 1L
    upload_number <- state_values$upload_count
    labels <- sub("^metaUI__filter_", "", vapply(filters, function(i) i$col, character(1)))[match(names(upload$new_levels), vapply(filters, function(i) i$id, character(1)))]
    state_values$upload_info <- list(file = basename(input$uploadData$name), rows = nrow(upload$data), upload_number = upload_number,
      z_rule = derivation$rule, z_disagreements = derivation$supplied_z_disagreements,
      checkbox_note = "Missing-value choices restored (older files: missing values included).",
      changes = paste0(if (derivation$recomputed_rows > 0) paste0("Derived columns recomputed from the edited ones in ", derivation$recomputed_rows, if (derivation$recomputed_rows == 1) " row. " else " rows. ") else "",
        if (derivation$added_ids > 0) paste0(derivation$added_ids, if (derivation$added_ids == 1) " effect ID added. " else " effect IDs added. ") else "",
        if (length(upload$new_levels)) paste0("New categories, selected: ", paste(paste0(labels, ": ", vapply(upload$new_levels, paste, character(1), collapse = ", ")), collapse = "; "), ". ") else ""))
    # The bound does not refit, so it can be set before the restored analysis.
    updateNumericInput(session, "sesoi", value = upload$bound)
    restore_filters(upload$filters, upload$data, "upload")
  })

  changed_choices <- new.env()
  restore_filters <- function(filter_values, restored_data, source) {
    state_values$restore_source <- source
    <FILTER>
    for (i in filters) {
      if (i$type == "numeric") {
        flag <- filter_values[[paste0(i$id, "_include_NA")]]$selection
        include <- if (is.null(flag)) TRUE else identical(toupper(as.character(flag[1])), "TRUE")
        updateCheckboxInput(inputId = paste0(i$id, "_include_NA"), value = include)
        selection <- as.numeric(filter_values[[i$id]]$selection[1:2])
        limits <- range(c(restored_data[[i$col]], selection), na.rm = TRUE)
        whole <- all(restored_data[[i$col]] == round(restored_data[[i$col]]), na.rm = TRUE) && all(selection == round(selection))
        step <- if (whole) 1 else if (diff(selection) > 0) diff(selection) / 1000 else 1e-8
        updateSliderInput(inputId = i$id,
          min = selection[1] - step * ceiling((selection[1] - min(limits)) / step),
          max = selection[2] + step * ceiling((max(limits) - selection[2]) / step),
          step = step, value = selection)
      } else {
        # Uploaded data can add categories; the choices follow the data, and return to the authors\' afterwards.
        levels_now <- levels(restored_data[[i$col]])
        new_choices <- !identical(levels_now, levels(metaUI__df[[i$col]])) || isTRUE(changed_choices[[i$id]])
        changed_choices[[i$id]] <- !identical(levels_now, levels(metaUI__df[[i$col]]))
        if (length(levels(metaUI__df[[i$col]])) >= <<opts$selection_list_threshold>>) {
          if (new_choices) shinyWidgets::updatePickerInput(session, inputId = i$id, choices = levels_now, selected = filter_values[[i$id]]$selection)
          else shinyWidgets::updatePickerInput(session, inputId = i$id, selected = filter_values[[i$id]]$selection)
        } else {
          if (new_choices) updateCheckboxGroupInput(inputId = i$id, choices = levels_now, selected = filter_values[[i$id]]$selection)
          else updateCheckboxGroupInput(inputId = i$id, selected = filter_values[[i$id]]$selection)
        }
      }
    }
    </FILTER>
    z_selection <- as.numeric(filter_values[["outliers_z_scores"]]$selection[1:2])
    z_limits <- range(c(restored_data$metaUI__es_z, z_selection))
    z_step <- if (diff(z_selection) > 0) diff(z_selection) / 1000 else 1e-8
    updateSliderInput(inputId = "outliers_z_scores",
      min = z_selection[1] - z_step * ceiling((z_selection[1] - min(z_limits)) / z_step),
      max = z_selection[2] + z_step * ceiling((max(z_limits) - z_selection[2]) / z_step),
      step = z_step, value = z_selection)
    if (length(metaUI_computation_specs(metaUI__df))) updateSelectInput(session, "computation",
      selected = filter_values$computation$selection)
    state_values$restore_started <- as.numeric(Sys.time())
    state_values$pending_upload_filters <- filter_values
  }


  # Wait for browser input bindings to acknowledge every restored selection.
  observe({
    saved <- state_values$pending_upload_filters
    req(!is.null(saved))
    invalidateLater(250, session)
    if (as.numeric(Sys.time()) - state_values$restore_started > 5) {
      state_values$pending_upload_filters <- NULL
      state_values$link_notice <- if (state_values$restore_source == "upload") "Uploaded data not analyzed: check the filters and click Update results. Downloads still contain the previous analysis." else "Linked selection not restored: check the filters and click Update results."
      return()
    }
    same_numbers <- function(x, y) {
      x <- as.numeric(x); y <- as.numeric(y)
      length(x) == length(y) && all(is.finite(x)) && all(abs(x - y) <= 1e-8 * pmax(1, abs(y)))
    }
    matches <- same_numbers(input$outliers_z_scores, saved[["outliers_z_scores"]]$selection[1:2])
    <FILTER>
    for (i in filters) {
      if (i$type == "numeric") {
        matches <- matches && same_numbers(input[[i$id]], saved[[i$id]]$selection[1:2])
        flag <- saved[[paste0(i$id, "_include_NA")]]$selection
        include <- if (is.null(flag)) TRUE else identical(toupper(as.character(flag[1])), "TRUE")
        matches <- matches && identical(input[[paste0(i$id, "_include_NA")]], include)
      } else {
        matches <- matches && setequal(input[[i$id]], as.character(saved[[i$id]]$selection))
      }
    }
    </FILTER>
    if (length(metaUI_computation_specs(metaUI__df))) matches <- matches && identical(input$computation,
      as.character(saved$computation$selection))
    req(matches)
    state_values$pending_upload_filters <- NULL
    shinyjs::runjs("$(\'#go\')[0].click();")
  })


  output$link_notice <- renderText(if (isTRUE(state_values$link_failed) || isTRUE(state_values$link_stale)) NULL else state_values$link_notice)
  output$link_banner <- renderUI(if (isTRUE(state_values$link_failed) || isTRUE(state_values$link_stale)) div(class = "metaui-link-banner", role = "alert", state_values$link_notice))
  session$onFlushed(function() {
    isolate({
    query <- session$clientData$url_search
    if (is.null(query) || !nzchar(query)) return()
    # URL changes after Analyze are publication of state, not a new restore.
    if (state_values$ever_analyzed || !is.null(state_values$uploaded_data)) return()
    restored <- tryCatch(metaUI_parse_selection(query, metaUI_dataset_key, metaUI__df, filters), error = function(e) e)
    if (inherits(restored, "error")) {
      state_values$link_notice <- "This link is incomplete or damaged, so its selection could not be restored. The results show every effect; set the filters yourself or ask for a new link."
      state_values$link_failed <- TRUE
      return()
    }
    if (is.null(restored)) return()
    updateNumericInput(session, "sesoi", value = if (is.null(restored$sesoi)) NA_real_ else restored$sesoi)
    restore_filters(restored$filters, metaUI__df, "link")
    state_values$link_notice <- if (isTRUE(restored$stale)) paste0("The data have been updated since this link was made. Its selection was applied as far as it still fits",
      if (length(restored$adjusted)) paste0(" (", paste(restored$adjusted, collapse = "; "), ")") else "", ", so results can differ from those first shared.")
      else "Selection restored from link."
    state_values$link_stale <- isTRUE(restored$stale)
    })
  }, once = TRUE)
  selection_query <- reactive({
    req(isTruthy(input$go))
    if (!is.null(attr(df_filtered(), "metaUI_upload_info"))) return(NULL)
    bound <- tryCatch(chosen_bound(), error = function(e) NULL)
    metaUI_selection_query(attr(df_filtered(), "metaUI_applied_filters"), metaUI_dataset_key, bound, metaUI__df, filters)
  })
  observeEvent(list(input$go, input$sesoi), {
    req(isTruthy(input$go))
    # The opening analysis is the default selection, so the address stays as the visitor typed it.
    if (opening_run() && identical(as.integer(input$go), 1L) && !isTruthy(input$sesoi)) return()
    query <- tryCatch(selection_query(), error = function(e) NULL)
    updateQueryString(if (is.null(query)) "?" else query, mode = "replace", session = session)
  }, ignoreInit = TRUE)
  output$share_selection <- renderUI({
    req(isTruthy(input$go))
    if (!is.null(attr(df_filtered(), "metaUI_upload_info"))) return(p(class = "metaui-note",
      "Links cannot include uploaded data; share the workbook instead."))
    query <- tryCatch(selection_query(), error = function(e) e)
    if (inherits(query, "error")) return(div(class = "metaui-share", p(class = "metaui-note", conditionMessage(query))))
    div(class = "metaui-share", tags$button(type = "button", class = "btn btn-default metaui-copy-link", `data-href` = query,
      title = "Copies a link that reopens the app with this selection", icon("link"), "Copy link"),
      tags$span(class = "metaui-copy-status", role = "status"))
  })

}

')

if (!any_filters) {
  glue_string <- glue_string %>%
    stringr::str_remove_all(regex("\\<FILTER\\>.*?\\</FILTER\\>", dotall = TRUE))
} else {
  glue_string <- glue_string %>%
    stringr::str_remove_all("\\<FILTER\\>") %>%
    stringr::str_remove_all("\\</FILTER\\>")
}

glue::glue(.open = "<<", .close = ">>",
           glue_string)

}
