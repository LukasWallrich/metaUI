declared_imports <- function() {
  imports <- utils::packageDescription("metaUI")$Imports
  if (is.null(imports) || !nzchar(imports)) stop("Cannot read metaUI's declared Imports; install metaUI before generating apps.")
  imports <- trimws(strsplit(gsub("\\([^)]*\\)", "", imports), ",")[[1]])
  imports[nzchar(imports)]
}

# Inspect trusted author code, including helpers in an author model file.
models_use_package <- function(code, pkg) {
  code <- code[!is.na(code) & nzchar(code)]
  if (!length(code)) return(FALSE)
  parsed <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  if (is.null(parsed)) {
    stripped <- sub("#.*$", "", code)
    return(any(grepl(paste0("(?<![A-Za-z0-9_.])`?", pkg, "`?\\s*::|(?:library|require|requireNamespace)\\s*\\(\\s*['\"]?", pkg, "(?:['\"]|\\s*[,\\)])"), stripped, perl = TRUE)))
  }
  metaUI_expr_uses_package(parsed, pkg)
}

# Used only inside generated apps and the model fits they run; listed in Suggests.
# meta, puniform and robumeta are added only when author model code uses them directly; weightr also with
# the authors' own models (metaUI fits the default selection model itself).
metaUI_app_suggests <- c("clubSandwich", "DT", "ggplot2", "readxl",
  "shinycssloaders", "shinyjs", "writexl", "zcurve")

# Custom models.R files may use these packages. Their apps list all six and attach
# dplyr. Apps with only the built-in models omit them, including the build dependencies.
metaUI_tidyverse <- c("dplyr", "glue", "purrr", "stringr", "tibble", "tidyr")

# slim = TRUE: an app whose models are all metaUI's own (see metaUI_slim_runtime()).
app_dependencies <- function(meta = FALSE, puniform = FALSE, robumeta = FALSE, slim = FALSE, weightr = FALSE, bit64 = FALSE, forestmap = FALSE) {
  runtime <- if (isTRUE(slim)) setdiff(declared_imports(), metaUI_tidyverse) else union(declared_imports(), metaUI_tidyverse)
  sort(unique(c(runtime, metaUI_app_suggests, if (meta) "meta", if (puniform) "puniform", if (robumeta) "robumeta",
    if (isTRUE(weightr) || !isTRUE(slim)) "weightr", if (bit64) "bit64", if (forestmap) "forestmap")))
}

# Whether an app runs without the tidyverse and analyses only the mapped columns: true when every model
# is an unchanged row of metaUI's default models and models.R is the file metaUI writes for them. An
# author's own models.R (even one listing the default models) keeps dplyr attached, the tidyverse
# packages listed and every column analysed, as its code may need them.
metaUI_slim_runtime <- function(models_to_run, models_file = NULL) {
  if (!metaUI_package_rows(models_to_run)) return(FALSE)
  if (is.null(models_file)) return(TRUE)
  identical(readLines(models_file, warn = FALSE), strsplit(metaUI_models_code(models_to_run), "\n", fixed = TRUE)[[1]])
}

# Oldest versions that generated apps work with, as DESCRIPTION declares them.
metaUI_app_minimums <- c(ggplot2 = "3.5.0", meta = "7.0.0", forestmap = "0.2.0")

missing_app_packages <- function(meta = FALSE, puniform = FALSE, robumeta = FALSE, slim = FALSE, weightr = FALSE, bit64 = FALSE, forestmap = FALSE) {
  pkgs <- app_dependencies(meta, puniform = puniform, robumeta = robumeta, slim = slim, weightr = weightr, bit64 = bit64, forestmap = forestmap)
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  old <- intersect(setdiff(pkgs, missing), names(metaUI_app_minimums))
  old <- old[vapply(old, function(p) utils::packageVersion(p) < metaUI_app_minimums[[p]], logical(1))]
  c(missing, old)
}

metaUI_app_ready <- function() !length(missing_app_packages())

check_app_packages <- function(meta = FALSE, puniform = FALSE, robumeta = FALSE, slim = FALSE, weightr = FALSE, bit64 = FALSE, forestmap = FALSE) {
  missing <- missing_app_packages(meta, puniform = puniform, robumeta = robumeta, slim = slim, weightr = weightr, bit64 = bit64, forestmap = forestmap)
  minimums <- metaUI_app_minimums[intersect(missing, names(metaUI_app_minimums))]
  if (length(missing)) stop("Generated apps need packages that are not installed",
    if (length(minimums)) paste0(" or older than they need (", paste0(names(minimums), " >= ", minimums, collapse = ", "), ")"), ": ",
    paste(missing, collapse = ", "), ". Install them with install.packages(c(",
    paste0('"', missing, '"', collapse = ", "), ")",
    if ("forestmap" %in% missing) ", repos = c(\"https://shaheedazaad.r-universe.dev\", getOption(\"repos\"))" else "", ").", call. = FALSE)
  invisible(TRUE)
}

# NULL, or the forestmap settings the app keeps: the filter labels it shows, in order.
metaUI_forestmap_options <- function(forestmap, labels) {
  if (is.null(forestmap)) return(NULL)
  choices <- list(orientation = c("horizontal", "vertical"), layout = c("standard", "compact"),
    continuous_style = c("bar", "tint", "stripe"), continuous_range = c("none", "label", "end", "legend"))
  if (!is.list(forestmap) || is.null(names(forestmap)) || length(setdiff(names(forestmap), c("enabled", "moderators", "max_levels", names(choices)))))
    stop("forestmap must be NULL or a list with enabled = TRUE and optionally moderators, max_levels, ", paste(names(choices), collapse = ", "), ".", call. = FALSE)
  # [[ ]], not $: lists match names partially, so $enabled would read a misspelt "enable".
  enabled <- forestmap[["enabled"]]
  if (!isTRUE(enabled) && !isFALSE(enabled)) stop("forestmap$enabled must be TRUE or FALSE.", call. = FALSE)
  # Disabled settings are checked like enabled ones, as the JSON schema does, but filters need not match.
  if (isFALSE(enabled)) labels <- union(labels, unlist(forestmap[["moderators"]]))
  # JSON configurations give a list, which must hold only strings (unlist() would drop a null silently).
  moderators <- forestmap[["moderators"]]
  if (is.list(moderators) && !all(vapply(moderators, function(m) is.character(m) && length(m) == 1L, logical(1))))
    stop("forestmap$moderators must name filter labels, each once.", call. = FALSE)
  moderators <- if (is.null(moderators)) labels else unlist(moderators)
  if (!is.character(moderators) || anyNA(moderators) || anyDuplicated(moderators))
    stop("forestmap$moderators must name filter labels, each once.", call. = FALSE)
  unknown <- setdiff(moderators, labels)
  if (length(unknown)) stop("forestmap$moderators names no matching filter label(s): ", paste(unknown, collapse = ", "),
    if (length(labels)) paste0(". Available filter labels: ", paste(labels, collapse = ", "), ".") else " (the data have no filters).", call. = FALSE)
  if (!length(moderators) && isTRUE(enabled)) stop("A forestmap needs at least one filter as its moderator; prepare_data(filters = ...) sets them.", call. = FALSE)
  # Each setting defaults to the first of its choices, as in forestmap::plot_forestmap().
  out <- c(list(moderators = moderators), lapply(stats::setNames(names(choices), names(choices)), function(name) {
    value <- if (is.null(forestmap[[name]])) choices[[name]][1] else forestmap[[name]]
    if (!is.character(value) || length(value) != 1L || !value %in% choices[[name]])
      stop("forestmap$", name, " must be one of ", paste0("\"", choices[[name]], "\"", collapse = ", "), ".", call. = FALSE)
    value
  }))
  max_levels <- forestmap$max_levels
  if (!is.null(max_levels) && (!is.numeric(max_levels) || length(max_levels) != 1L || !is.finite(max_levels) ||
      max_levels < 2 || max_levels %% 1 != 0))
    stop("forestmap$max_levels must be NULL or a whole number of at least 2.", call. = FALSE)
  out$max_levels <- max_levels
  if (out$layout == "compact" && out$orientation == "vertical")
    stop("forestmap$layout = \"compact\" works only with orientation = \"horizontal\".", call. = FALSE)
  if (isFALSE(enabled)) NULL else out
}

# The effects left out when the app was built, in plain words for About.
metaUI_exclusions_html <- function(report) {
  dropped <- report$exclusions
  if (is.null(dropped) || !NROW(dropped)) return("")
  plain <- c("missing study ID" = "no study ID", "nonfinite effect" = "no effect size", "invalid variance" = "no valid variance",
    "invalid SE" = "no valid standard error", "COR outside [-1, 1]" = "a correlation outside \u22121 to 1",
    "COR of -1 or 1 (infinite Fisher z)" = "a correlation of \u22121 or 1, which has no Fisher z",
    "missing filter, p-value or N" = "a missing filter value, p-value or N",
    "no events (or only events) in both groups (double_zero = \"exclude\")" = "no events, or only events, in both groups")
  # One reason per effect, the first and most basic (missing counts rather than the effect computed from them).
  reasons <- sub("; .*$", "", as.character(dropped$reason))
  shown <- ifelse(reasons %in% names(plain), plain[reasons], reasons)
  counts <- table(factor(shown, levels = unique(shown)))
  number <- function(x) format(x, big.mark = ",")
  paste0("<p class='metaui-note metaui-exclusions'>Uses ", number(report$retained_rows), " of ", number(report$input_rows),
    " supplied effects; ", number(NROW(dropped)), if (NROW(dropped) == 1L) " was" else " were", " excluded at build (",
    htmltools::htmlEscape(paste0(counts, " with ", names(counts), collapse = "; ")), ").</p>")
}

#' Create the about text for the app
#'
#' This function is generally only called internally by [generate_shiny()].
#'
#' @param dataset_name Name of the dataset
#' @param date Date of the last update. Defaults to the current date.
#' @param citation Citation requested by the author. Defaults to an empty string. Inserted into About as HTML, so it
#'   can contain markup such as `<i>`; write `&amp;` and `&lt;` for a literal `&` or `<`.
#' @param osf_link Link to the OSF (or similar) project where data and materials are available. Defaults to an empty string.
#'   Inserted into About as a link (HTML).
#' @param contact Contact information, typically email. Defaults to an empty string. Inserted into About as HTML.
#' @param list_packages Should all packages used by the app be listed on the About page? If TRUE, it lists the packages
#' used in the default configuration. To display different packages (e.g., because you added/removed models), pass
#' a character vector with all packages to display.
#' @param meta Does author model code use meta? If so, the default list includes it.
#' @param puniform Does author model code use puniform directly? If so, the default list includes it.
#' @param robumeta Does author model code use robumeta directly? If so, the default list includes it.
#' @param slim Does the app run without the tidyverse (only metaUI's models)? If so, the default list leaves those packages out.
#' @param weightr Does author model code use weightr directly? If so, the default list includes it (as it does for any
#'   app that is not slim).
#' @param bit64 Does the dataset contain `bit64::integer64` columns? If so, the default list includes bit64.
#' @param forestmap Does the app show a forestmap? If so, the default list includes forestmap.
#'
#' @returns HTML code for the `About` panel of the Shiny app
#'
#' @keywords internal


create_about <- function(dataset_name, date = format(Sys.Date(), "%d %b %Y"), citation = "", osf_link = "", contact = "", list_packages = TRUE,
                         meta = FALSE, puniform = FALSE, robumeta = FALSE, slim = FALSE, weightr = FALSE, bit64 = FALSE, forestmap = FALSE) {
  to_text <- function(x, default = "") {
    if (is.null(x) || !length(x) || is.na(x[1])) default else as.character(x[1])
  }
  date <- to_text(date, format(Sys.Date(), "%d %b %Y"))
  citation <- to_text(citation)
  osf_link <- to_text(osf_link)
  contact <- to_text(contact)
  out <- glue::glue("<h3>About this analysis</h3>
          <p><b>Last update:</b> {date}</p>
          {if (citation != '') glue::glue('<p><b>Citation:</b> {citation}</p>') else ''}
          {if (osf_link != '') glue::glue('<p><b>Data and materials:</b> <a href=\"{osf_link}\">{osf_link}</a></p>') else ''}
          {if (contact != '') glue::glue('<p><b>Contact:</b> {contact}</p>') else ''}
          <p>Created with <a href='https://github.com/LukasWallrich/metaUI'>metaUI</a> v{utils::packageVersion('metaUI')}</p>
          ")

  show_packages <- FALSE
  if (isTRUE(list_packages)) {
    req_packages <- app_dependencies(meta, puniform = puniform, robumeta = robumeta, slim = slim, weightr = weightr, bit64 = bit64, forestmap = forestmap)
    show_packages <- length(req_packages) > 0L
  } else if (is.character(list_packages)) {
    req_packages <- list_packages[!is.na(list_packages) & nzchar(list_packages)]
    show_packages <- length(req_packages) > 0L
  } else if (!isFALSE(list_packages)) {
    stop("list_packages must be TRUE, FALSE, or a character vector of package names.", call. = FALSE)
  }

  if (show_packages) {
    # generate_shiny() checks installation later and names any missing package.
    package_versions <- vapply(req_packages, \(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not installed"), character(1))
    n_cols <- min(3L, length(req_packages))
    per_col <- ceiling(length(req_packages) / n_cols)
    chunks <- split(seq_along(req_packages), ceiling(seq_along(req_packages) / per_col))

    HTML(paste0(
      out, "<details class='metaui-help'><summary>Software versions</summary><div class='metaui-packages'>",
      paste(vapply(chunks, \(idx) paste0(
          "<table><tr><th>Package</th><th>Version</th></tr>\n",
          paste0("<tr><td>", req_packages[idx], "</td><td>", package_versions[idx], "</td></tr>", collapse = "\n"),
          "</table>"), character(1)), collapse = "\n"), "</div></details>"
    ))
  } else {
    out
  }
}

#' Build an editable Shiny app
#'
#' Supply a dataset from [prepare_data()] and a title. With `save_to_folder`,
#' the function writes a standalone app and returns its path by default.
#' Use [preview_app()] for the author checklist or [shiny::runApp()] for the
#' visitor view. Without a folder, printing the returned app launches it.
#'
#' @param dataset A data frame returned by [prepare_data()].
#' @param eff_size_type_label The label to be used to describe the effect size. If NA, uses `"Standardized mean difference"` for SMDs, `"Correlation r"` for correlations, and `"Odds ratio"` or `"Risk ratio"` for ratios.
#' @param models The models to compare in the app: [metaui_model()] rows combined with [rbind()] or [dplyr::bind_rows()]
#' (for example with [metaui_default_models()]), a function returning them, or the path to an R file that assigns them to
#' `models_to_run`, such as the `models.R` of an earlier build. A file is copied into the app as it is, so it keeps
#' helper functions defined above `models_to_run`; it runs in the app without metaUI, so call `metaui_model()`
#' without the `metaUI::` prefix. See `vignette("customise_models")`. An app whose models are all unchanged
#' rows of [metaui_default_models()] (not given as an author's file) runs without dplyr and the other tidyverse
#' packages and fits only the mapped (`metaUI__`) columns; downloads still hold every column. Apps with the
#' authors' own models, or their own `models.R`, attach dplyr, as earlier versions did, and fit every column.
#' @param primary_model Optional name of the one model (a `name` in `models`) that the authors treat as their
#' primary analysis. Generated apps show it first and label the other rows as explorations. If it cannot be
#' estimated for a visitor's selection, the app reports why and does not substitute another model. The default,
#' `NULL`, declares no primary model, and the app then says that it does not choose between estimators.
#' To attach a short label to a default model without duplicating it (for example `"as in paper"`), pass
#' `options = list(primary_note = "as in paper")` alongside `primary_model`.
#' @param filter_popups Named list of expandable filter-help content. Plain text is escaped; wrap trusted HTML in [htmltools::HTML()], for example `list(Year = htmltools::HTML("<i>Note:</i> Data collection year."))`.
#' @param save_to_folder Folder for the generated code and data. Defaults to NA, which uses a temporary folder. Running `generate_shiny()` again with the same folder rebuilds the app there, as long as none of the generated files has been edited since; otherwise a nonempty destination is refused unless overwrite = TRUE.
#' @param static_folder Optional destination folder for a static shinylive site. Requires
#'   the suggested shinylive package. The app is generated in save_to_folder first
#'   (a temporary folder when NA), then exported with precomputed results. Must
#'   be outside save_to_folder. Static generation never launches the app.
#' @param design Optional appearance settings: either a single main colour
#'   string — one of the curated presets (`"forest"`, `"teal"`, `"blue"`,
#'   `"navy"`, `"plum"`, `"burgundy"`, `"terracotta"`, `"slate"`), a hex colour
#'   (`"#69429A"` or `"#257"`), or an R colour name (`"steelblue4"`) — or a
#'   full settings list from [app_design()]. Keeping the default light canvas
#'   automatically adapts the chosen colour for system dark mode. Use
#'   [design_app()] to preview and export designs interactively.
#' @param bayesian NULL (default), or list(enabled = TRUE, tau_scale = .5). Adds a deterministic study-level normal-normal model with a flat prior on the mean and a half-normal heterogeneity prior, computed by grid quadrature over the heterogeneity (no extra package needed). Correlation default tau_scale is .25, on Fisher z or r. An optional `max_studies` (integer, at least 2) caps the number of studies; by default there is no cap. Sensitivity analyses use half and double the scale. Cannot be combined with a `models` file path; supply [metaui_model()] rows or [metaui_default_models] instead.
#' @param forestmap NULL (default), or list(enabled = TRUE, moderators = c("Design", "Country"), orientation = "horizontal",
#'   layout = "standard", continuous_style = "bar", continuous_range = "none", max_levels = NULL). Adds a
#'   Forestmap tab: the studies' effects with 95% intervals, sorted by size, above a heatmap of their
#'   moderators, drawn by `forestmap::plot_forestmap()` for the visitor's selection. `moderators` names filter
#'   labels, in the order shown; by default all filters. Each study appears once, combined as in the forest plot
#'   (`options$aggregation_method`); a categorical moderator that differs between a study's effects shows as
#'   "Mixed", and a numeric one as the study mean; "(Missing)" counts only when a study has no value. A moderator
#'   without values in the visitor's selection is left out, with a note. `orientation` is `"horizontal"` (default) or `"vertical"`, with
#'   one row per study, which suits long lists of studies. `layout = "compact"` (horizontal only) tightens the
#'   heatmap; the default is `"standard"`. Numeric moderators are drawn as `continuous_style` `"bar"` (default),
#'   `"tint"` or `"stripe"`, with their range shown by `continuous_range` `"none"` (default), `"label"`, `"end"` or
#'   `"legend"`. `max_levels` (a whole number of at least 2; by default no limit) keeps the `max_levels - 1` levels
#'   of each categorical moderator with the most studies and merges the rest into "Other"; levels tied at the cut are
#'   all kept, so a moderator can show more rows than `max_levels`. These are passed to `forestmap::plot_forestmap()`, which describes them. Needs the suggested forestmap package, which is on
#'   r-universe rather than CRAN: `install.packages("forestmap", repos = c("https://shaheedazaad.r-universe.dev",
#'   getOption("repos")))`.
#' @param study_info Optional study information shown to visitors: a data frame (or CSV path) with one row per
#' study and a `study` column matching the study IDs, as returned by [fetch_study_metadata()] or written by the
#' authors. Recognised columns: `doi`, `url`, `title`, `authors` (separated by "; "), `year`, `journal`, `volume`,
#' `issue`, `pages`, `reference` (the full reference as text), `bibtex` (a BibTeX entry), `abstract` (paragraphs separated by blank lines), `abstract_licence` (licence URL),
#' `abstract_note`, `metadata_source`, `retrieved`, plus `status` and `abstract_policy` from the lookup. Studies in
#' the effect-size list then open a details row, and visitors can download the references for their selection. It is stored in the app; the app never fetches metadata. Include
#' only abstracts you may republish.
#' @param overwrite Explicit opt-in to replace generated files in a nonempty destination, including files edited since the last build. Unrelated files are retained.
#' @param launch_app Should the app be launched? Defaults to TRUE if save_to_folder is NA and static_folder is NULL, FALSE otherwise. Interactive auto-printing of the returned app launches it and blocks the R console until the app stops. Use launch_app = FALSE to build without launching, then run shiny::runApp() separately when ready.
#' @param options Named list of settings for the generated app.
#'   - `max_forest_plot_rows` Maximum effects per A4 PDF page (default 60).
#'     Long studies continue on subsequent pages. The screen shows up to 50 studies
#'     per page. The PNG captures the current page.
#'   - `shiny_theme` Character. One of the shinythemes that style the app. Defaults to "yeti", see `?shinythemes::shinythemes` for all options.
#'   - `intro` Optional HTML shown under the title: one or two sentences stating the question and, for visitors new to the scale, what positive values mean.
#'   - `fit_cache_entries` Number of recent Summary selections to cache per
#'     session (0 to 3). Defaults to 3 for built-in models and 0 for custom code.
#'     The moderator cache holds at most `fit_cache_entries` times the number
#'     of filters, up to 16 MiB in total. Sessions in the same process
#'     can share built-in fits of published data. Uploads stay in the visitor's
#'     session. Zero disables fit caching.
#'   - `opening_results` Save the initial results at build time (default `TRUE`),
#'     independently of the fit caches. This includes custom models and, where
#'     supported, comparisons of alternative computations. The build saves up
#'     to 16 MiB of moderator results and the app fits the rest on demand.
#'     Set to `FALSE` for a fresh fit at launch, for example when models use
#'     random draws or external data. This also disables the saved Summary
#'     for `static_folder`.
#'   - `prediction_level` Numeric. The level, in percent, of the prediction intervals that intercept-only metafor models give (where true effects in a comparable new study are expected to lie), shown in the Summary, the leave-one-out diagnostics and the downloads. Defaults to 95, as in metafor; 80 is common in some fields.
#'   - `primary_note` Character. Optional short label shown next to `primary_model` in the Summary, tables, forest plot and Methods (for example `"as in paper"`), without renaming or duplicating a default model. Requires `primary_model` to be set. The model keeps its canonical name for Methods help, known-interval checks and code export.
#'   - `selection_list_threshold` Numeric. From how many filter levels should a selection box be shown instead of check boxes? Defaults to 6.
#'   - `correlation_dependent` Numeric, at least 0 and below 1. The assumed correlation between the sampling errors of effects from the same study, used to compute the sampling variance of study-level averages, in the multilevel (CHE) model and for the RVE weights. Defaults to .6.
#'   - `aggregation_method` Character. How multiple effects from the same study are combined for study-level models (bias analyses, the opt-in Bayesian model) and combined forest-plot rows: `"unweighted"` (default; unweighted study-level mean with correlated sampling variance, Borenstein et al., 2009, matching `metafor::aggregate.escalc(..., weighted = FALSE)`), `"gls"` (inverse-covariance GLS average, matching `metafor::aggregate.escalc(..., weighted = TRUE)`; assumes zero within-study heterogeneity and warns when negative weights arise), or `"first"` (first selected effect per study).
#' @inheritParams create_about
#' @inheritDotParams create_about -dataset_name -meta -puniform -robumeta -slim -weightr -bit64
#'
#' @details
#' Before sharing, check `validation.json` and review all columns. Visitors can
#' download the full workbook, including columns you did not map. With the
#' optional `zip` package installed at build time and on the host, visitors can
#' download the workbook, R script and Quarto file together.
#'
#' Edit `models.R` for model definitions, `labels_and_options.R` for text and
#' settings, `ui.R` for layout, and `server.R` for outputs and interactions.
#' Restart the app to apply edits. To export an edited app, use [export_static()].
#' With `overwrite = TRUE`, a static export replaces the entire destination,
#' including unrelated files. Keep it separate from the editable app folder.
#'
#' @returns With static_folder supplied, invisibly returns the static site path.
#'   Otherwise, with launch_app = FALSE, invisibly returns the generated app folder path. With launch_app = TRUE, returns a Shiny app object; printing it launches the app and blocks the console until it stops.
#' @examplesIf metaUI:::metaUI_app_ready()
#' raw <- data.frame(study = letters[1:6], d = c(.1, .3, -.1, .4, .2, .5),
#'                   vi = c(.02, .03, .02, .04, .01, .05))
#' app_data <- prepare_data(raw, "study", "d", variance = "vi", direction = "positive")
#' folder <- tempfile("metaui-example-")
#' generate_shiny(app_data, dataset_name = "Example",
#'                primary_model = "Random-Effects Model",
#'                options = list(primary_note = "as in paper"),
#'                save_to_folder = folder, launch_app = FALSE)
#' unlink(folder, recursive = TRUE)
#' @export

generate_shiny <- function(dataset, dataset_name, eff_size_type_label = NA,
        models = metaui_default_models, primary_model = NULL, filter_popups = list(),
        save_to_folder = NA, launch_app = is.na(save_to_folder) && is.null(static_folder), ...,
        options = list(), overwrite = FALSE, bayesian = NULL, design = NULL, study_info = NULL,
        static_folder = NULL, forestmap = NULL) {

  if (is.null(save_to_folder)) save_to_folder <- NA_character_
  if (length(save_to_folder) != 1L || (!is.na(save_to_folder) && (!is.character(save_to_folder) || !nzchar(trimws(save_to_folder)))))
    stop("save_to_folder must be NA or a nonempty folder path.", call. = FALSE)
  if (!is.character(dataset_name) || length(dataset_name) != 1L || is.na(dataset_name) || !nzchar(trimws(dataset_name)))
    stop("dataset_name must be a nonempty scalar string.", call. = FALSE)
  if (is.null(eff_size_type_label)) eff_size_type_label <- NA_character_
  if (length(eff_size_type_label) != 1L || (!is.na(eff_size_type_label) && (!is.character(eff_size_type_label) || !nzchar(trimws(eff_size_type_label)))))
    stop("eff_size_type_label must be NA or a nonempty scalar string.", call. = FALSE)
  if (is.null(filter_popups)) filter_popups <- list()
  if (!is.list(filter_popups) || (length(filter_popups) && (is.null(names(filter_popups)) || anyNA(names(filter_popups)) ||
      any(!nzchar(names(filter_popups))) || anyDuplicated(names(filter_popups)))))
    stop("filter_popups must be a uniquely named list keyed by filter display labels.", call. = FALSE)

  if (!is.null(static_folder)) {
    validate_static_folder(static_folder, save_to_folder, overwrite)
    launch_app <- FALSE
  }

  defaults <- list(max_forest_plot_rows = 60, shiny_theme = "yeti", selection_list_threshold = 6,
    aggregation_method = "unweighted", opening_results = TRUE, prediction_level = 95)
  allowed_options <- c("max_forest_plot_rows", "shiny_theme", "selection_list_threshold",
    "correlation_dependent", "aggregation_method", "fit_cache_entries", "opening_results", "prediction_level", "intro", "primary_note")
  if (!is.list(options) || (length(options) && (is.null(names(options)) || anyNA(names(options)) ||
      any(!nzchar(names(options))) || anyDuplicated(names(options)))))
    stop("options must be a uniquely named list.", call. = FALSE)
  unknown_options <- setdiff(names(options), allowed_options)
  if (length(unknown_options))
    stop("Unknown option(s): ", paste(unknown_options, collapse = ", "),
      ". Allowed: ", paste(allowed_options, collapse = ", "), ".", call. = FALSE)
  opts <- utils::modifyList(defaults, options)
  opts$design <- if (is.null(design)) NULL else validate_design(design)
  if (!is.character(opts$aggregation_method) || length(opts$aggregation_method) != 1L ||
      is.na(opts$aggregation_method) || !opts$aggregation_method %in% c("unweighted", "gls", "first"))
    stop("options$aggregation_method must be one of \"unweighted\", \"gls\", or \"first\".", call. = FALSE)
  limit <- opts$max_forest_plot_rows
  if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) ||
      !is.finite(limit) || limit < 1 || limit != floor(limit))
    stop("max_forest_plot_rows must be a positive finite whole number.")
  threshold <- opts$selection_list_threshold
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) ||
      !is.finite(threshold) || threshold < 1 || threshold != floor(threshold))
    stop("selection_list_threshold must be a positive finite whole number.")
  if (!is.character(opts$shiny_theme) || length(opts$shiny_theme) != 1L || is.na(opts$shiny_theme))
    stop("shiny_theme must be a single theme name, such as \"yeti\".")
  tryCatch(shinythemes::shinytheme(opts$shiny_theme), error = function(e)
    stop("Invalid options$shiny_theme: ", conditionMessage(e), call. = FALSE))
  if (!is.null(opts$intro) && (!is.character(opts$intro) || length(opts$intro) != 1L || is.na(opts$intro)))
    stop("options$intro must be a single string of HTML.")
  if (!isTRUE(opts$opening_results) && !isFALSE(opts$opening_results))
    stop("options$opening_results must be TRUE or FALSE.", call. = FALSE)
  pi_level <- opts$prediction_level
  if (!is.numeric(pi_level) || length(pi_level) != 1L || !is.finite(pi_level) || pi_level <= 1 || pi_level >= 100)
    stop("options$prediction_level must be a percentage between 1 and 100, such as 80 or 95.", call. = FALSE)
  if (!is.null(opts$primary_note)) {
    if (!is.character(opts$primary_note) || length(opts$primary_note) != 1L || is.na(opts$primary_note) || !nzchar(trimws(opts$primary_note)))
      stop("options$primary_note must be a nonempty scalar string, such as \"as in paper\".", call. = FALSE)
    opts$primary_note <- trimws(opts$primary_note)
    if (is.null(primary_model))
      stop("options$primary_note requires primary_model to be set.", call. = FALSE)
  }

   # Evaluate so that it is TRUE when save_to_folder is NA initially
   launch_app <- launch_app
   about_args <- list(...)
   about_args[c("meta", "puniform", "robumeta", "slim", "weightr", "bit64", "forestmap")] <- NULL

  if (is.na(save_to_folder)) {
    save_to_folder <- tempfile()
  }

  if (!is.data.frame(dataset)) stop("Dataset must be a data.frame or tibble")
  uses_bit64 <- any(vapply(dataset, inherits, logical(1), "integer64"))
  if (uses_bit64) {
    if (!requireNamespace("bit64", quietly = TRUE))
      stop("Dataset contains bit64::integer64 columns; install the 'bit64' package first.", call. = FALSE)
    suppressPackageStartupMessages(loadNamespace("bit64"))
  }
  check_removed_example(dataset)
  metaUI_validate_prepared(dataset)
  filter_cols <- grep("^metaUI__filter_", names(dataset), value = TRUE)
  metaUI_check_filter_columns(filter_cols, dataset[filter_cols])
  if (length(filter_popups)) {
    filter_labels <- sub("^metaUI__filter_", "", filter_cols)
    unmatched_popups <- setdiff(names(filter_popups), filter_labels)
    if (length(unmatched_popups))
      warning("filter_popups names no matching filter label(s): ", paste(unmatched_popups, collapse = ", "),
        if (length(filter_labels)) paste0(". Available filter labels: ", paste(filter_labels, collapse = ", "), ".") else ".",
        call. = FALSE)
  }
  if (!is.null(study_info)) study_info <- validate_study_info(study_info, dataset)
  opts$forestmap <- metaUI_forestmap_options(forestmap, sub("^metaUI__filter_", "", filter_cols))
  uses_forestmap <- !is.null(opts$forestmap)

  label_default <- is.na(eff_size_type_label)
  if (is.na(eff_size_type_label)) {
    eff_size_type_label <- switch(dataset$metaUI__es_type[1], SMD = "Standardized mean difference", ZCOR = "Correlation r", COR = "Correlation r", OR = "Odds ratio", RR = "Risk ratio", dataset$metaUI__es_type[1])
  }

  models_from_function <- models

  omitted_directional <- character()
  if (is.character(models)) {
    metaUI_check_models_file(models)
    # Mirror the generated app: caller's attached packages are visible, global.R attaches dplyr,
    # and analysis.R defines metaui_model().
    model_environment <- new.env(parent = globalenv())
    model_environment$`%>%` <- dplyr::`%>%`
    model_environment$metaui_model <- metaui_model
    sys.source(models, envir = model_environment)
    if (!exists("models_to_run", envir = model_environment, inherits = FALSE)) stop("R script passed to models argument does not create a `models_to_run` variable.")
    models_to_run <- model_environment$models_to_run
  } else if (is.function(models)) {
    models_to_run <- models()
    # With one effect per study, one random-effects model replaces the multilevel model and RVE.
    if (identical(models, metaui_default_models) && nrow(dataset) && !anyDuplicated(dataset$metaUI__study_id)) {
      models_to_run <- metaui_default_models(one_effect_per_study = TRUE)
      message("Every study has one effect, so the default models use one random-effects model (metafor::rma.uni, REML, ",
        "Hartung-Knapp interval) instead of the multilevel model and robust variance estimation. ",
        "To keep those, pass models = metaui_default_models().")
    }
    # Without an expected direction, directional bias models cannot run, so omit them from default builds.
    if (identical(models, metaui_default_models) && identical(as.character(dataset$metaUI__direction[1]), "unspecified")) {
      directional <- c("P-uniform star", "Hedges-Vevea Selection Model")
      omitted_directional <- intersect(directional, models_to_run$name)
      models_to_run <- models_to_run[!models_to_run$name %in% directional, , drop = FALSE]
    }
  } else if (is.data.frame(models)) {
    models_to_run <- models
  } else {
    stop("models must be metaui_model() rows, a function returning them, or the path to an R file that creates them.", call. = FALSE)
  }
  if (identical(as.character(dataset$metaUI__direction[1]), "unspecified")) {
    if (isTRUE(primary_model %in% omitted_directional))
      stop("primary_model \"", primary_model, "\" requires an expected direction; set direction = \"positive\" or \"negative\" in prepare_data().", call. = FALSE)
    omitted_list <- c(omitted_directional, "P-curve")
    omitted_text <- if (length(omitted_list) == 1L) omitted_list else if (length(omitted_list) == 2L) paste(omitted_list, collapse = " and ") else paste0(paste(omitted_list[-length(omitted_list)], collapse = ", "), ", and ", omitted_list[length(omitted_list)])
    message("direction = \"unspecified\" in prepare_data(), so ",
      omitted_text, if (length(omitted_list) == 1L) " is" else " are",
      " omitted and PET-PEESE uses a two-sided intercept test. If your hypothesis predicts a direction, ",
      "set direction = \"positive\" or \"negative\".")
  }
  metaUI_check_models(models_to_run, if (is.character(models)) models)

  model_code_all <- c(models_to_run$code, models_to_run$es, models_to_run$LCL, models_to_run$UCL,
    models_to_run$k, models_to_run$LCL90, models_to_run$UCL90, if (is.character(models)) readLines(models, warn = FALSE))
  uses_meta <- models_use_package(model_code_all, "meta")
  uses_puniform <- models_use_package(model_code_all, "puniform")
  uses_robumeta <- models_use_package(model_code_all, "robumeta")
  uses_weightr <- models_use_package(model_code_all, "weightr")
  slim <- metaUI_slim_runtime(models_to_run, if (is.character(models)) models) && !uses_bit64
  about <- do.call(create_about, c(list(dataset_name = dataset_name,
    meta = uses_meta, puniform = uses_puniform, robumeta = uses_robumeta, slim = slim, weightr = uses_weightr, bit64 = uses_bit64, forestmap = uses_forestmap), about_args))
  bayesian <- metaUI_bayesian_options(bayesian, dataset$metaUI__es_type[1])
  # The plain random-effects model treats effects as independent; it cannot take nested data.
  if (any(models_to_run$code %in% metaUI_code_random & (models_to_run$aggregated %in% FALSE)) && anyDuplicated(dataset$metaUI__study_id))
    stop("The Random-Effects Model treats effects as independent, but study \"", dataset$metaUI__study_id[anyDuplicated(dataset$metaUI__study_id)],
      "\" has several effects. Use metaui_default_models() for its models for dependent effects.", call. = FALSE)
  # Rows copied unchanged from the package's tables count as package models, whether all or some.
  package_models <- metaUI_package_rows(models_to_run)
  random_default <- package_models && any(models_to_run$code == metaUI_code_random) && !any(models_to_run$code == metaUI_code_multilevel)
  if (!is.null(bayesian)) {
    if (is.character(models)) stop("For Bayesian authoring, supply model specifications instead of a model file.")
    models_to_run <- metaUI_bind_rows(list(models_to_run, metaUI_bayesian_spec(bayesian)))
  }
  opts$bayesian <- bayesian
  check_app_packages(uses_meta, puniform = uses_puniform, robumeta = uses_robumeta, slim = slim, weightr = uses_weightr, bit64 = uses_bit64, forestmap = uses_forestmap)
  if (!is.null(primary_model) && (!is.character(primary_model) || length(primary_model) != 1L ||
      is.na(primary_model) || sum(models_to_run$name == primary_model) != 1L))
    stop("primary_model must name exactly one model in models_to_run: ", paste(models_to_run$name, collapse = "; "))

  # Custom code can depend on external state or randomness: each visitor's session caches its fits only by
  # opt-in. The opening results are fitted once at build for every app (options$opening_results).
  if (is.null(options$fit_cache_entries)) opts$fit_cache_entries <- if (package_models) 3L else 0L
  metaUI_fit_cache(opts$fit_cache_entries) # validate before writing
  report <- attr(dataset, "metaUI_validation")
  if (is.null(report)) stop("Dataset needs prepare_data() validation metadata. Re-prepare legacy datasets.")
  if (report$retained_rows != nrow(dataset) || (!is.null(report$fingerprint) &&
      !identical(report$fingerprint, metaUI_data_fingerprint(dataset)) &&
      !identical(report$fingerprint, metaUI_data_fingerprint(dataset, method = "shell"))))
    stop("Validation report is stale: rows or values changed after prepare_data(). Re-run prepare_data() on the intended input.")
  correlation <- if (is.null(options$correlation_dependent)) .6 else options$correlation_dependent
  aggregation <- opts$aggregation_method
  aggregated <- metaUI_aggregate(dataset, correlation, aggregation) # check the aggregation contract before writing
  agg_diag <- attr(aggregated, "metaUI_aggregation_diagnostics")
  if (aggregation == "gls" && isTRUE(agg_diag$n_negative_weights > 0L)) {
    min_w <- if (abs(agg_diag$min_weight) < 0.01) format(signif(agg_diag$min_weight, 2), scientific = FALSE, trim = TRUE)
      else formatC(agg_diag$min_weight, format = "f", digits = 2)
    warning("GLS study-level aggregation assigns negative weights to less-precise effects in ",
      agg_diag$n_negative_weights, " of ", agg_diag$multi_effect_studies, " multi-effect ",
      if (agg_diag$multi_effect_studies == 1L) "study" else "studies",
      if (isTRUE(agg_diag$n_out_of_range > 0L)) paste0(" (", agg_diag$n_out_of_range,
        if (agg_diag$n_out_of_range == 1L) " composite lies outside its study's observed effect range)"
        else " composites lie outside their studies' observed effect ranges)") else "",
      "; minimum weight = ", min_w,
      ". Consider options = list(aggregation_method = \"unweighted\") unless effects within each study share a common true effect.",
      call. = FALSE)
  }
  agg_label <- c(unweighted = "Unweighted study-level average (Borenstein et al., 2009)",
    gls = "Inverse-covariance GLS study-level average",
    first = "First selected effect per study")[[aggregation]]
  agg_description <- c(
    unweighted = "Study-level models use unweighted study means with correlated sampling variance (Borenstein et al., 2009; metafor::aggregate.escalc with weighted = FALSE).",
    gls = "Study-level models use inverse-covariance GLS study averages (metafor::aggregate.escalc with weighted = TRUE), which assumes zero within-study heterogeneity.",
    first = "Study-level models use the first selected effect per study."
  )[[aggregation]]
  report$aggregation <- list(method = aggregation, label = agg_label, correlation = correlation,
    assumptions = paste(agg_description,
      "Distinct studies are independent; the multilevel model (CHE) sets the sampling covariance of effects within a study from their variances and the same within-study correlation (metafor::vcalc). Multilevel t tests use containment df. RVE uses correlated-effects weights with the same within-study correlation and the Tipton small-sample correction (small=TRUE). Neither N nor p is inferred by aggregation."))
  if (!is.null(agg_diag) && isTRUE(agg_diag$multi_effect_studies > 0L)) {
    report$aggregation$diagnostics <- list(
      multi_effect_studies = agg_diag$multi_effect_studies,
      n_negative_weights = agg_diag$n_negative_weights,
      negative_weight_studies = I(agg_diag$negative_weight_studies),
      n_out_of_range = agg_diag$n_out_of_range,
      out_of_range_studies = I(agg_diag$out_of_range_studies),
      min_weight = agg_diag$min_weight
    )
  }
  if (!is.null(bayesian)) report$bayesian <- c(bayesian, list(
    model = "Two-level normal-normal on aggregated studies", mean_prior = "Improper uniform on fitting scale",
    computation = "Grid quadrature over tau (2,000 points, uniform in log(tau + tau0)); mu as the exact normal mixture over the grid. Within 1e-7 posterior SDs of adaptive numerical integration for mu and 2e-4 for tau quantiles (validation/bayesian-grid.md in the metaUI source repository, https://github.com/LukasWallrich/metaUI).",
    latency = paste0("No default study cap", if (!is.null(bayesian$max_studies)) paste0(" (author cap: ", bayesian$max_studies, " studies)"), ". About 0.1 s per fit natively and 0.3 s in webR at 646 studies."),
    tau_prior = "Half-normal on fitting scale", interval = "95% central credible interval; posterior median",
    sensitivity = "Half and double tau_scale", aggregation = if (aggregation == "first") agg_label else paste0(agg_label, ", within-study correlation ", correlation),
    rationale = "Default scale is unit-information SD / 4: 0.5 for SMD and for log odds and risk ratios, 0.25 for correlations (Fisher z or r). An author choice, examined with sensitivity analysis.",
    reference = "https://doi.org/10.1002/jrsm.1475"))
  report$performance <- list(fit_cache_entries = opts$fit_cache_entries,
    opening_results = opts$opening_results, slim_runtime = slim,
    note = paste("Session-local exact data/model/config keys; cached warnings/failures and original fit times retained. Custom models default to no session cache; the default selection still opens on results fitted at build unless opening_results is FALSE. Hidden outputs remain suspended by Shiny.",
      if (slim && opts$fit_cache_entries > 0) "Fits of the published data with metaUI's models are also shared across the sessions of one app process (keyed by the ordered rows, data, computation and settings; bounded by entries and memory); uploaded data are never shared." else ""))
  report$prediction_interval <- list(level = opts$prediction_level,
    models = "Intercept-only metafor models (random-effects and multilevel), from metafor::predict(level = level)")
  report$primary_model <- if (is.null(primary_model)) NA_character_ else primary_model
  if (!is.null(opts$primary_note)) report$primary_note <- opts$primary_note
  report$model_source <- if (is.character(models)) list(type = "trusted_author_R_file",
    file = basename(models), md5 = unname(tools::md5sum(models))) else list(type = "model_specifications")
  report$models <- lapply(seq_len(nrow(models_to_run)), function(i) {
    spec <- models_to_run[i, , drop = FALSE]
    x <- if (spec$aggregated) aggregated else dataset
    reason <- metaUI_model_reason(spec, x)
    list(name = spec$name, aggregated = spec$aggregated, code = spec$code,
         status = if (is.null(reason)) "eligible_not_fitted" else "unsupported", reason = reason)
  })
  report$pcurve <- tryCatch({
    selected <- metaUI_pcurve_data(dataset)
    list(status = "eligible_not_fitted", selection = "first per study before direction screening",
         direction_exclusions = attr(selected, "direction_exclusions"),
         note = "Normal Wald p-values; N not required for evidential-value plot. Author must justify selection against hypotheses/designs.")
  }, error = function(e) list(status = "unsupported", reason = conditionMessage(e)))
  report$study_info <- study_info_report(study_info, dataset)
  report$zcurve <- "First effect per study; normal Wald |effect/SE|, not supplied source p-values. Independence across study IDs is an author assumption."
  about <- paste0(about, metaUI_exclusions_html(report),
                  "<details class='metaui-help'><summary>Technical record: data mapping and analysis settings</summary><pre tabindex='0' role='region' aria-label='Technical record'>",
                  htmltools::htmlEscape(jsonlite::toJSON(report, auto_unbox = TRUE, pretty = TRUE, na = "null"), attribute = TRUE), "</pre></details>")
  defaults_models <- rbind(metaui_default_models(), metaui_default_models(one_effect_per_study = TRUE)[1, ])
  opts$known_interval_models <- models_to_run$name[vapply(seq_len(nrow(models_to_run)), function(i) {
    idx <- match(models_to_run$name[i], defaults_models$name)
    !is.na(idx) && all(names(defaults_models) %in% names(models_to_run)) &&
      identical(as.list(models_to_run[i, names(defaults_models), drop = FALSE]),
      as.list(defaults_models[idx, , drop = FALSE]))
  }, logical(1))]
  # Author-set choices, for the checklist and preview_app(); not part of About's technical record.
  given <- function(x) !is.null(x) && length(x) && !is.na(x[1]) && nzchar(trimws(as.character(x[1])))
  report$authoring <- list(label_default = label_default, label = eff_size_type_label, citation = given(about_args$citation),
    contact = given(about_args$contact), osf_link = given(about_args$osf_link), custom_models = !package_models,
    undescribed_models = I(if (package_models) character() else setdiff(models_to_run$name[if ("description" %in% names(models_to_run))
      is.na(models_to_run$description) | !nzchar(models_to_run$description) else TRUE],
      c(opts$known_interval_models, if (!is.null(bayesian)) metaUI_bayesian_spec(bayesian)$name))),
    uncovered_intervals = I(if (package_models) character() else metaUI_uncovered_intervals(models_to_run, if (!is.null(bayesian)) metaUI_bayesian_spec(bayesian)$code)),
    omitted_directional = I(omitted_directional),
    correlation_default = is.null(options$correlation_dependent), study_info = !is.null(study_info))
  if (length(report$authoring$undescribed_models)) {
    undesc <- as.character(report$authoring$undescribed_models)
    message("Custom model", if (length(undesc) == 1L) " " else "s ",
      paste0("\"", undesc, "\"", collapse = ", "),
      " lack", if (length(undesc) == 1L) "s" else "",
      " a description; Methods will show only the R code until you add `description` to metaui_model().")
  }
  opts$has_custom_models <- !package_models
  ui <- generate_ui(dataset, dataset_name, about, filter_popups, opts = opts)

  # An unedited earlier build in the same folder is replaced without overwrite = TRUE.
  # A models.R edited in place and passed back as `models` is the author's input, not an edit to protect.
  own_models <- if (is.character(models) && file.exists(file.path(save_to_folder, "models.R")) &&
    identical(normalizePath(models), normalizePath(file.path(save_to_folder, "models.R")))) "models.R"
  replace <- metaUI_check_destination(save_to_folder, overwrite, ignore = own_models)
  if (!dir.exists(save_to_folder)) dir.create(save_to_folder, recursive = TRUE)
  if (!dir.exists(file.path(save_to_folder, "www"))) {
    dir.create(file.path(save_to_folder, "www"))
  }

  template <- system.file("template_code", package = "metaUI", mustWork = TRUE)
  copy_template <- function(files, destination) {
    copied <- file.copy(file.path(template, files), destination, overwrite = TRUE)
    if (!all(copied))
      stop("Could not copy app files: ", paste(files[!copied], collapse = ", "), call. = FALSE)
  }
  copy_template(metaUI_app_modules, save_to_folder)
  copy_template(metaUI_app_assets, file.path(save_to_folder, "www"))
  fonts <- file.path(save_to_folder, "www", "fonts")
  dir.create(fonts, showWarnings = FALSE)
  copy_template(file.path("fonts", list.files(file.path(template, "fonts"))), fonts)
  if (!is.null(opts$design)) writeLines(design_css(opts$design), file.path(save_to_folder, "www", "app-design.css"))
  # Rebuilding without design settings must not retain a previous theme.
  if (is.null(opts$design) && file.exists(file.path(save_to_folder, "www", "app-design.css")))
    unlink(file.path(save_to_folder, "www", "app-design.css"))
  if (!is.null(opts$design)) jsonlite::write_json(opts$design, file.path(save_to_folder, "design.json"), auto_unbox = TRUE, pretty = TRUE)
  if (is.null(opts$design) && file.exists(file.path(save_to_folder, "design.json")))
    unlink(file.path(save_to_folder, "design.json"))
  if (!is.null(study_info)) saveRDS(study_info, file.path(save_to_folder, "study_info.rds"))
  if (is.null(study_info) && file.exists(file.path(save_to_folder, "study_info.rds")))
    unlink(file.path(save_to_folder, "study_info.rds"))
  metaUI_study_details_write(save_to_folder, study_info) # after helpers.R and study_info.rds, whose checksums it records
  if (is.character(models)) {
    if (is.null(own_models) && !file.copy(models, file.path(save_to_folder, "models.R"), overwrite = replace))
      stop("Could not copy the model file into the app folder.", call. = FALSE)
  } else {
    writeLines(metaUI_models_code(models_to_run), file.path(save_to_folder, "models.R"))
    if (is.function(models_from_function) && !identical(models_from_function, metaui_default_models)) {
      message("Only the model table returned by your function was saved. ",
        "Add any helper functions it needs to models.R.")
    }
  }
  jsonlite::write_json(report, file.path(save_to_folder, "validation.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
  dependencies <- app_dependencies(uses_meta, puniform = uses_puniform, robumeta = uses_robumeta, slim = slim, weightr = uses_weightr, bit64 = uses_bit64, forestmap = uses_forestmap)
  if (metaUI_has_zip()) dependencies <- sort(c(dependencies, "zip"))
  versions <- data.frame(package = dependencies,
    version = vapply(dependencies, function(x) as.character(utils::packageVersion(x)), character(1)))
  utils::write.csv(versions, file.path(save_to_folder, "dependencies.csv"), row.names = FALSE)
  metaUI_write_deploy_packages(save_to_folder)
  file.copy(system.file("COPYRIGHTS", package = "metaUI"), file.path(save_to_folder, "COPYRIGHTS"), overwrite = TRUE)
  gpl3_src <- file.path(R.home("share"), "licenses", "GPL-3")
  if (file.exists(gpl3_src)) file.copy(gpl3_src, file.path(save_to_folder, "LICENSE"), overwrite = TRUE)

  custom_specs <- models_to_run[!models_to_run$name %in% c(opts$known_interval_models, if (is.null(bayesian)) character() else "Bayesian normal-normal model"), , drop = FALSE]
  labels <- labels_and_options(dataset_name, correlation, primary_model,
    primary_note = opts$primary_note, bayesian = !is.null(bayesian),
    scale = dataset$metaUI__es_type[1], custom_models = !package_models, random_default = random_default,
    aggregation = aggregation, prediction_level = opts$prediction_level, defaults = opts$known_interval_models,
    model_descriptions = stats::setNames(if ("description" %in% names(custom_specs)) as.character(custom_specs$description) else rep(NA_character_, nrow(custom_specs)), custom_specs$name),
    model_codes = stats::setNames(as.character(custom_specs$code), custom_specs$name),
    multi_effect = anyDuplicated(dataset$metaUI__study_id) > 0L,
    builtin_weightfunct = any(grepl("metaUI_weightfunct_fit\\(", models_to_run$code)),
    effects = nrow(dataset), studies = length(unique(dataset$metaUI__study_id)),
    strip = metaUI_effects_strip(metaUI_show(dataset$metaUI__effect_size, dataset), eff_size_type_label, metaUI_scale(dataset$metaUI__es_type[1])$ratio),
    citation = if (is.null(about_args$citation)) "" else as.character(about_args$citation),
    intro = if (is.null(opts$intro)) "" else as.character(opts$intro))
  writeLines(c(labels, "", server_settings(opts)), file.path(save_to_folder, "labels_and_options.R"))
  writeLines(ui, file.path(save_to_folder, "ui.R"))
  models_digest <- if (slim) metaUI_models_digest(file.path(save_to_folder, "models.R")) else NULL
  writeLines(generate_global.R(eff_size_type_label, uses_meta, uses_puniform, uses_robumeta, slim = slim, uses_weightr = uses_weightr,
    fit_cache_entries = opts$fit_cache_entries, models_digest = models_digest, uses_bit64 = uses_bit64, uses_forestmap = uses_forestmap), file.path(save_to_folder, "global.R"))
  saveRDS(dataset, file.path(save_to_folder, "dataset.rds"))
  opening_precompute(save_to_folder, enabled = opts$opening_results)
  metaUI_write_manifest(save_to_folder)
  metaUI_print_checklist(metaUI_author_checks(save_to_folder), save_to_folder, nrow(dataset), length(unique(dataset$metaUI__study_id)))

  if (!is.null(static_folder))
    return(invisible(export_static(save_to_folder, static_folder, overwrite = overwrite, precompute = opts$opening_results)))
  if (!launch_app) return(invisible(normalizePath(save_to_folder)))
  shinyAppDir(save_to_folder)
}

# Is every row of a models table an unchanged row of metaui_default_models() or its one-effect-per-study variant?
# Whole rows are compared, so that a renamed row or edited code counts as custom.
metaUI_package_rows <- function(models) {
  if (!is.data.frame(models) || !nrow(models)) return(FALSE)
  tables <- list(metaui_default_models(), metaui_default_models(one_effect_per_study = TRUE))
  rows <- unlist(lapply(tables, function(x) lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))), recursive = FALSE)
  if (!setequal(names(models), names(tables[[1]])) || anyDuplicated(names(models))) return(FALSE)
  models <- models[names(tables[[1]])]
  all(vapply(seq_len(nrow(models)), function(i) {
    row <- as.list(models[i, , drop = FALSE])
    any(vapply(rows, identical, logical(1), row))
  }, logical(1)))
}

# Plots load ragg and systemfonts by name only (metaUI_plot_family()), so that static exports do not
# bundle them. This file names them for the tools that find a server app's packages by scanning its
# code (rsconnect for shinyapps.io and Posit Connect, renv); without it, servers draw plots in a
# fallback font with another device. It is never sourced, and export_static() leaves it out.
metaUI_deploy_packages <- c("ragg", "systemfonts")
metaUI_write_deploy_packages <- function(folder) {
  path <- file.path(folder, "deploy_packages.R")
  installed <- metaUI_deploy_packages[vapply(metaUI_deploy_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (!length(installed)) return(invisible(unlink(path)))
  writeLines(c("# Packages that the app loads by name when it draws plots. Deployment tools that scan",
    "# the code (rsconnect, renv) install them from here; the app never runs this file, and",
    "# metaUI::export_static() leaves it out of static exports.",
    "if (FALSE) {", paste0("  library(", installed, ")"), "}"), path)
  invisible(path)
}

# The files generate_shiny() writes or removes, relative to the app folder. Their checksums are recorded
# after each build, so that a later build can tell whether an author has edited them since.
metaUI_app_modules <- c("helpers.R", "analysis.R", "bayesian.R", "code_export.R", "computations.R",
  "dmetar_contributions.R", "selection_links.R", "server.R")
metaUI_app_assets <- c("favicon.svg", "metaui.css", "metaui.js")
metaUI_manifest_file <- ".metaui-generated.json"
metaUI_generated_paths <- function() {
  c(metaUI_app_modules, "models.R", "labels_and_options.R", "ui.R", "global.R", "deploy_packages.R",
    "validation.json", "dependencies.csv", "COPYRIGHTS", "LICENSE", "dataset.rds", "opening_results.rds",
    "design.json", "study_info.rds", "study_details.rds", file.path("www", c(metaUI_app_assets, "app-design.css")),
    file.path("www", "fonts", list.files(system.file("template_code", "fonts", package = "metaUI"))))
}

metaUI_write_manifest <- function(folder) {
  paths <- metaUI_generated_paths()
  paths <- paths[file.exists(file.path(folder, paths))]
  jsonlite::write_json(as.list(stats::setNames(unname(tools::md5sum(file.path(folder, paths))), paths)),
    file.path(folder, metaUI_manifest_file), auto_unbox = TRUE, pretty = TRUE)
}

# Generated files that differ from the last build, or NULL when the folder has no record of one.
metaUI_edited_files <- function(folder, ignore = NULL) {
  manifest <- file.path(folder, metaUI_manifest_file)
  if (!file.exists(manifest)) return(NULL)
  recorded <- tryCatch(unlist(jsonlite::read_json(manifest)), error = function(e) NULL)
  if (is.null(recorded)) return(NULL)
  paths <- setdiff(metaUI_generated_paths(), ignore)
  present <- paths[file.exists(file.path(folder, paths))]
  current <- unname(tools::md5sum(file.path(folder, present)))
  present[is.na(recorded[present]) | current != recorded[present]]
}

# Returns TRUE when generated files in the folder may be replaced; stops when that would lose edits.
metaUI_check_destination <- function(folder, overwrite = FALSE, flag = "overwrite = TRUE", ignore = NULL) {
  if (overwrite || !dir.exists(folder) || !length(list.files(folder, all.files = TRUE, no.. = TRUE))) return(overwrite)
  edited <- metaUI_edited_files(folder, ignore)
  if (is.null(edited))
    stop("Destination is not empty and holds no app built by this version of metaUI. Use a fresh folder, or set ",
      flag, " to replace the files metaUI generates (other files are kept).", call. = FALSE)
  if (length(edited))
    stop("Destination has files changed since metaUI built the app there: ", paste(edited, collapse = ", "),
      ". Rebuilding would replace those edits. Use a fresh folder, or set ", flag, " to replace them.", call. = FALSE)
  TRUE
}

# ZIP downloads are optional. Apps built without zip still have all individual files.
metaUI_has_zip <- function() {
  nzchar(system.file(package = "zip")) && utils::packageVersion("zip") >= "2.1.0"
}

# Startup code for the standalone app, run once per R process.
generate_global.R <- function(metaUI_eff_size_type_label, uses_meta = FALSE, uses_puniform = FALSE, uses_robumeta = FALSE,
                              slim = FALSE, fit_cache_entries = 0L, models_digest = NULL, uses_weightr = FALSE, uses_bit64 = FALSE, uses_forestmap = FALSE) {
  req_packages <- app_dependencies(uses_meta, puniform = uses_puniform, robumeta = uses_robumeta, slim = slim, weightr = uses_weightr, bit64 = uses_bit64, forestmap = uses_forestmap)
  pkg_list_code <- paste(sprintf('"%s"', req_packages), collapse = ", ")
  req_hints <- paste(sprintf('    requireNamespace("%s", quietly = TRUE)', req_packages), collapse = "\n")

  minimums <- metaUI_app_minimums[c("ggplot2", if (uses_meta) "meta", if (uses_forestmap) "forestmap")]
  meta_check <- paste0("if (utils::packageVersion('", names(minimums), "') < '", minimums, "') stop('", names(minimums), " >= ", minimums,
    " is required; install dependencies before launch.')", collapse = "\n")
  label_code <- paste(deparse(as.character(metaUI_eff_size_type_label)), collapse = "\n")
  shared_code <- if (!slim || fit_cache_entries == 0) {
    "metaUI_shared_fits <- metaUI_shared_cache(0L, max_bytes = 64 * 1024^2)\n  metaUI_shared_moderators <- metaUI_shared_cache(0L, max_bytes = 16 * 1024^2)"
  } else {
    paste0(
      "metaUI_shared_entries <- if (metaUI_slim_runtime) ", as.integer(fit_cache_entries), "L else 0L\n",
      "  metaUI_shared_fits <- metaUI_shared_cache(metaUI_shared_entries, max_bytes = 64 * 1024^2)\n",
      "  metaUI_shared_moderators <- metaUI_shared_cache(metaUI_shared_entries * sum(startsWith(names(metaUI__df), 'metaUI__filter_')), max_bytes = 16 * 1024^2)\n",
      "  rm(metaUI_shared_entries)"
    )
  }
  attach_code <- if (slim) "# The app's own models need no tidyverse package; dplyr is attached below only if models.R is edited." else
    paste0("# Attached for the authors' models.R, which may use dplyr verbs and %>% without a prefix.\n  suppressPackageStartupMessages(library(dplyr))",
      if (isTRUE(uses_bit64)) "\n  suppressPackageStartupMessages(library(bit64))" else "")
  slim_startup <- if (!slim) {
    "metaUI_slim_runtime <- FALSE"
  } else {
    paste0(
      "# Decide slim mode at startup so editing models.R in place keeps dplyr (if installed) and every data column.\n",
      "  metaUI_slim_runtime <- file.exists(file.path(f, 'models.R')) &&\n",
      "    identical(metaUI_models_digest(file.path(f, 'models.R')), ", deparse(as.character(models_digest)), ")\n",
      "  if (!metaUI_slim_runtime) {\n",
      "    dplyr_pkg <- \"dplyr\"\n",
      "    if (requireNamespace(dplyr_pkg, quietly = TRUE))\n",
      "      suppressPackageStartupMessages(library(dplyr_pkg, character.only = TRUE))\n",
      "    rm(dplyr_pkg)\n",
      "  }"
    )
  }
  # Include a literal zip::zipr call only in builds that can bundle the package.
  zip_code <- if (metaUI_has_zip()) {
    'metaUI_zip <- if (nzchar(system.file(package = "zip")) && utils::packageVersion("zip") >= "2.1.0")
    function(file, paths) zip::zipr(file, paths, compression_level = 1)'
  } else "metaUI_zip <- NULL"
  out <- glue::glue("

  # To launch the app manually, use shiny::shinyAppDir(YOURPATH) or the Run App button in RStudio

  {attach_code}

  # Combined download, where the optional zip package is installed.
  {zip_code}

  # Model fits use small matrices, which a multithreaded BLAS (such as OpenBLAS) slows down badly
  # when other processes share the cores. One BLAS thread where RhpcBLASctl is installed; not in
  # the browser. The package is named through a variable so that static exports do not bundle it.
  # A controller that fails leaves BLAS as it is; the app still starts.
  blas_control <- \"RhpcBLASctl\"
  if (!grepl(\"emscripten\", R.version$os) && requireNamespace(blas_control, quietly = TRUE))
    try(getExportedValue(blas_control, \"blas_set_num_threads\")(1), silent = TRUE)

  # Ensure required packages are installed without eagerly loading every namespace at startup.
  metaUI_missing_pkgs <- c({pkg_list_code})
  metaUI_missing_pkgs <- metaUI_missing_pkgs[!nzchar(vapply(metaUI_missing_pkgs, function(p) system.file(package = p), character(1)))]
  if (length(metaUI_missing_pkgs))
    stop(\"Missing dependency: \", metaUI_missing_pkgs[1L], \". Install dependencies before launching; see dependencies.csv.\", call. = FALSE)
  rm(metaUI_missing_pkgs)
  if (FALSE) {{
    # Static dependency hints for shinylive and rsconnect discovery without eager loading.
{req_hints}
  }}
  {meta_check}

  # Ensure component files can be found
   f <- '.'

  if(!(file.exists('server.R'))) {{
    message('server.R not found in current working directory. Trying to automatically ',
            'identify location of this script - in case of errors, please set the ',
            'working directory.')


    # The script's folder from Rscript's --file= argument (after https://stackoverflow.com/a/55322344/10581449).
    getCurrentFileLocation <-  function()
    {{
      args <- commandArgs()
      this_file <- sub('^--file=', '', args[startsWith(args, '--file=')])
      if (length(this_file)==0)
      {{
        stop('Cannot locate app folder. Set the working directory or launch with shiny::runApp(app_folder).')
      }}
      return(dirname(this_file))
    }}

    f <- getCurrentFileLocation()
  }}

  # Source and set elements of app (drop srcrefs on template code to avoid retaining parse
  # metadata; keep default keep.source for models.R so author comments in metaui_model() remain).
  library(shiny)
  source(file.path(f, 'helpers.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'analysis.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'computations.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'selection_links.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'code_export.R'), local = TRUE, keep.source = FALSE)
  metaUI_app_dir <- normalizePath(f) # code export copies models.R and analysis code from here
  # The default analysis, fitted when the app was built; ignored once the app's files change.
  metaUI_opening <- metaUI_opening_load(f)
  source(file.path(f, 'bayesian.R'), local = TRUE, keep.source = FALSE)
  {slim_startup}
  source(file.path(f, 'models.R'), local = TRUE, keep.source = TRUE)
  source(file.path(f, 'labels_and_options.R'), local = TRUE, keep.source = FALSE)
  # Optional study details written at build time (see metaUI::fetch_study_metadata()); never fetched here.
  metaUI_study_info <- if (file.exists(file.path(f, 'study_info.rds'))) readRDS(file.path(f, 'study_info.rds')) else NULL
  metaUI_study_text <- metaUI_study_details_load(f, metaUI_study_info) # formatted at build while still current
  metaUI_study_details_html <- metaUI_study_text$details
  metaUI_study_reference_text <- metaUI_study_text$reference
  source(file.path(f, 'dmetar_contributions.R'), local = TRUE, keep.source = FALSE)
  server <- source(file.path(f, 'server.R'), local = TRUE, keep.source = FALSE)$value
  ui <- source(file.path(f, 'ui.R'), local = TRUE, keep.source = FALSE)$value
  if (!grepl(\"emscripten\", R.version$os)) {{
    for (metaUI_fn in c(\"metaUI_rve_ce\", \"metaUI_che_vcov_sparse\", \"metaUI_cr2_contrast_df\",
        \"metaUI_aggregate\", \"metaUI_loo_blocks\", \"metaUI_loo_estimates\", \"metaUI_bayesian_grid\",
        \"metaUI_puni_star_ll\", \"metaUI_puni_star_fit\")) {{
      if (exists(metaUI_fn, inherits = FALSE) && is.function(get(metaUI_fn, inherits = FALSE)))
        assign(metaUI_fn, compiler::cmpfun(get(metaUI_fn, inherits = FALSE)))
    }}
    rm(metaUI_fn)
  }}
  # Disable R's runtime JIT once a native Shiny server starts: otherwise the second visitor triggers
  # a synchronous JIT compile of the large server() closure (~3-5 s stall and ~25-45 MiB retained).
  # Installed packages and the hot kernels above are already byte-compiled; restore on app stop.
  metaUI_manage_jit <- local({{
    managed <- FALSE
    function() {{
      if (managed || !isTRUE(shiny::isRunning()) || grepl(\"emscripten\", R.version$os)) return(invisible(NULL))
      managed <<- TRUE
      prev <- compiler::enableJIT(0)
      shiny::onStop(function() {{
        compiler::enableJIT(prev)
        managed <<- FALSE
      }}, session = NULL)
      invisible(NULL)
    }}
  }})
  metaUI_eff_size_type_label <- {label_code}
  # metaUI__df_full holds every column of the authors' data (downloads, uploads, code export); metaUI__df
  # is what the app filters and fits. With only metaUI's models it keeps the mapped (metaUI__) columns.
  metaUI__df <- metaUI_app_data(readRDS(file.path(f, 'dataset.rds')), slim = metaUI_slim_runtime)
  metaUI__df_full <- metaUI__df$full
  metaUI__df <- metaUI__df$data
  metaUI_dataset_key <- unname(tools::md5sum(file.path(f, 'dataset.rds')))
  # Fits of the published data with metaUI's own models, shared by this process's visitor sessions
  # (fit_cache_entries per store; 0 shares none). Uploads and the authors' own models never enter.
  {shared_code}
")
  stopifnot(length(out) == 1L)
  out
}


# Model tables come from metaui_model(): one row per model with unique names. Tables of code
# strings written by hand are not a supported input.
metaUI_check_models <- function(models, file = NULL) {
  from <- if (is.null(file)) "" else paste0(" (models_to_run in ", basename(file), ")")
  if (!inherits(models, "metaui_models"))
    stop("models", from, " must be built with metaui_model() and combined with rbind() or dplyr::bind_rows(); tables of code ",
      "strings are no longer accepted. See vignette(\"customise_models\").", call. = FALSE)
  columns <- c("name", "aggregated", "code", "es", "LCL", "UCL", "k", "LCL90", "UCL90", "interval_type", "description")
  if (!all(columns %in% names(models)))
    stop("models", from, " lacks ", paste(setdiff(columns, names(models)), collapse = ", "), "; build it with metaui_model().", call. = FALSE)
  if (!nrow(models)) stop("models", from, " has no models.", call. = FALSE)
  if (anyNA(models$name) || anyDuplicated(models$name))
    stop("Model names must be unique; repeated: ", paste(unique(models$name[duplicated(models$name)]), collapse = "; "), call. = FALSE)
  invisible(models)
}

# A models file is copied into the app, which runs without metaUI: it may call metaui_model()
# (defined in the app's analysis.R) but no other metaUI function.
metaUI_check_models_file <- function(file) {
  if (!file.exists(file)) stop("Model file not found: ", file, call. = FALSE)
  tokens <- utils::getParseData(parse(file, keep.source = TRUE))
  calls <- tokens$text[tokens$token == "SYMBOL_FUNCTION_CALL"]
  outside <- unique(c(if (any(tokens$token == "SYMBOL_PACKAGE" & tokens$text == "metaUI")) "metaUI::",
    intersect(calls, setdiff(getNamespaceExports("metaUI"), c("metaui_model", "%>%")))))
  if (length(outside))
    stop(basename(file), " uses ", paste(outside, collapse = ", "), ", which the generated app does not have: the app runs ",
      "without metaUI. Call metaui_model() without a prefix and write out any default models you keep ",
      "(the models.R of a default build lists them).", call. = FALSE)
  invisible(file)
}

# Validate before writing any generated files, including destinations not yet created.
validate_static_folder <- function(static_folder, save_to_folder, overwrite = FALSE) {
  if (!is.character(static_folder) || length(static_folder) != 1L ||
      is.na(static_folder) || !nzchar(static_folder))
    stop("static_folder must be a nonempty scalar string.")
  if (!requireNamespace("shinylive", quietly = TRUE))
    stop('Static generation requires the shinylive package: install.packages("shinylive").')
  if (!is.na(save_to_folder) && metaUI_paths_overlap(save_to_folder, static_folder))
    stop("static_folder must be separate from save_to_folder (not equal to, inside or containing it).")
  validate_static_destination(static_folder, overwrite)
}

# Absolute path with symlinks resolved, also for paths that do not exist yet.
metaUI_canonical_path <- function(path) {
  path <- path.expand(path)
  if (file.exists(path)) return(normalizePath(path, winslash = "/", mustWork = TRUE))
  parent <- dirname(path)
  if (identical(parent, path)) return(path)
  parent <- metaUI_canonical_path(parent)
  leaf <- basename(path)
  if (leaf == "..") return(dirname(parent))
  if (leaf == ".") return(parent)
  file.path(parent, leaf)
}

# TRUE if two folders are the same or one contains the other.
metaUI_paths_overlap <- function(a, b) {
  a <- sub("/+$", "", metaUI_canonical_path(a)); b <- sub("/+$", "", metaUI_canonical_path(b))
  identical(a, b) || startsWith(a, paste0(b, "/")) || startsWith(b, paste0(a, "/"))
}

#' @name export_static
#' @rdname export_static
#' @details
#' Use `generate_shiny(static_folder = ...)` for one-step generation and static
#' export. After editing the generated app files, call `export_static()` to
#' re-export the edited app; regenerating would overwrite those edits.
NULL
