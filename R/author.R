# Author aids: a checklist printed after each build, and notes shown in the app by preview_app().
# Both come from metaUI_author_checks(), which reads only the app folder, so they also reflect
# later edits to labels_and_options.R or models.R.

#' Preview an app with notes for its authors
#'
#' Runs a generated app as [shiny::runApp()] does, with notes for its authors: a panel above
#' the results lists what to check before publishing (the same list that [generate_shiny()]
#' prints), notes beside the parts concerned say how to change them, and a switch shows
#' where each author-set text is edited. The notes exist only while `preview_app()` runs: they
#' are not written into the app folder, so published apps never show them.
#'
#' @param app_dir The app folder written by [generate_shiny()] or [build_app()].
#' @param ... Passed to [shiny::runApp()], such as `port` or `launch.browser`.
#' @return Invisibly, what [shiny::runApp()] returns once the app stops.
#' @export
#' @examplesIf metaUI:::metaUI_app_ready()
#' raw <- data.frame(study = letters[1:6], d = c(.1, .3, -.1, .4, .2, .5),
#'                   vi = c(.02, .03, .02, .04, .01, .05))
#' app_data <- prepare_data(raw, "study", "d", variance = "vi", direction = "positive")
#' folder <- tempfile("metaui-example-")
#' generate_shiny(app_data, dataset_name = "Example", save_to_folder = folder,
#'                launch_app = FALSE)
#' if (interactive()) preview_app(folder)
#' unlink(folder, recursive = TRUE)
preview_app <- function(app_dir, ...) {
  if (!file.exists(file.path(app_dir, "global.R")) || !file.exists(file.path(app_dir, "validation.json")))
    stop("app_dir must be a folder created by generate_shiny() or build_app().", call. = FALSE)
  old <- options(metaUI.author = metaUI_author_checks(app_dir))
  on.exit(options(old), add = TRUE)
  invisible(shiny::runApp(app_dir, ...))
}

# The author-set values that labels_and_options.R holds, read without running the rest of it.
metaUI_author_labels <- function(app_dir) {
  out <- list(welcome_text = "", primary_model = NULL)
  exprs <- tryCatch(parse(file.path(app_dir, "labels_and_options.R")), error = function(e) expression())
  env <- new.env(parent = baseenv())
  env$HTML <- htmltools::HTML
  for (e in exprs) if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% names(out))
    tryCatch(assign(as.character(e[[2]]), eval(e[[3]], env), envir = env), error = function(err) NULL)
  for (name in names(out)) if (exists(name, envir = env, inherits = FALSE)) out[name] <- list(get(name, envir = env))
  out$welcome_text <- trimws(as.character(out$welcome_text))
  out
}

# Things to fix or confirm before publishing, most consequential first. Each has the text shown
# in the console and in the app, and the places in the app where it also appears as a note.
metaUI_author_checks <- function(app_dir) {
  report <- jsonlite::read_json(file.path(app_dir, "validation.json"))
  df <- readRDS(file.path(app_dir, "dataset.rds"))
  authoring <- report$authoring
  labels <- metaUI_author_labels(app_dir)
  opening <- tryCatch(metaUI_opening_load(app_dir), error = function(e) NULL)
  items <- list()
  # level "check": fix or confirm before publishing; "consider": optional improvements.
  add <- function(text, where = character(), level = "check") items[[length(items) + 1L]] <<- list(text = text, where = where, level = level)
  quote_list <- function(x, n = 4L) paste0(paste0("\"", utils::head(x, n), "\"", collapse = ", "), if (length(x) > n) ", ..." else "")
  and_list <- function(x) if (length(x) < 2L) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  plural <- function(n, one, many = paste0(one, "s")) paste(format(n, big.mark = ","), if (n == 1L) one else many)
  effects <- nrow(df)
  study_ids <- unique(as.character(df$metaUI__study_id))
  model_names <- vapply(report$models, function(m) as.character(m$name), character(1))

  # Analyses that cannot run.
  direction_reason <- "Requires explicit positive or negative effect direction"
  if (identical(df$metaUI__direction[1], "unspecified")) {
    omitted <- if (!is.null(authoring$omitted_directional)) as.character(unlist(authoring$omitted_directional)) else character()
    off <- unique(c(omitted,
      model_names[vapply(report$models, function(m) identical(m$reason, direction_reason), logical(1))],
      if (isTRUE(grepl("direction", report$pcurve$reason))) "p-curve"))
    if (length(off)) add(paste0("Direction is set to \"unspecified\", so ", and_list(off), if (length(off) == 1L) " is" else " are",
      " omitted, and PET-PEESE tests two-sided. If your hypothesis predicts the direction of the effects, set ",
      "`direction = \"positive\"` or `\"negative\"` in `prepare_data()`."), "pcurve")
  }
  table <- opening$fit$value$table
  if (!is.null(table)) for (i in seq_len(nrow(table))) {
    if (table$status[i] != "ok" && !identical(table$reason[i], direction_reason))
      add(paste0(table$Model[i], " is not estimated on the full data: ", metaUI_visitor_reason(table$reason[i], table$warnings[i]),
        if (!identical(metaUI_visitor_reason(table$reason[i], table$warnings[i]), table$reason[i])) paste0(" Original message: \u201c", table$reason[i], "\u201d."),
        " Check your data, or the model's code in `models.R`."), "summary")
    else if (table$status[i] == "ok" && nzchar(table$warnings[i]))
      add(paste0(table$Model[i], " gives a warning on the full data: ", metaUI_visitor_message(table$warnings[i])), "summary")
  }
  # A custom primary model that reproduces another effect-level row (often the default multilevel model) is fitted twice
  # on every update. Study-level rows are left out: trim-and-fill that fills nothing matches a study-level random-effects model.
  primary <- labels$primary_model
  if (!is.null(table) && length(primary) == 1L && sum(table$Model == primary) == 1L) {
    specs <- report$models[match(table$Model, model_names)]
    level <- vapply(specs, function(m) isTRUE(m$aggregated), logical(1))
    p <- which(table$Model == primary)
    result <- function(i) c(table$es[i], table$LCL[i], table$UCL[i])
    same <- vapply(seq_len(nrow(table)), function(i) i != p && !level[i] && !level[p] &&
      table$status[i] == "ok" && table$status[p] == "ok" && identical(table$k[i], table$k[p]) &&
      !anyNA(c(result(i), result(p))) && isTRUE(all.equal(result(i), result(p), tolerance = 1e-6)), logical(1))
    if (any(same))
      add(paste0("The primary model \"", primary, "\" gives the same estimate and interval as ", quote_list(table$Model[same]),
        " on the full data, so every update may fit the same model twice; on large data each fit can take seconds. If they are the same model, remove one of them from the models table."), "summary")
  }
  if (is.null(labels$primary_model) && length(model_names))
    add(paste0("No primary model is set, so the Summary leads with no headline estimate. To lead with your main analysis, add ",
      "`primary_model = \"", model_names[1], "\"` (or another model name from `models.R`) to `generate_shiny()`."), "primary")

  # What visitors read.
  if (length(study_ids) && mean(grepl("^\\s*[A-Za-z]{0,3}[-_ #]?[0-9]+\\s*$", study_ids)) > .5)
    add(paste0("Study labels look like ID numbers (such as ", quote_list(utils::head(study_ids, 3L), 3L), "), and visitors see them in the ",
      "forest plot, the effect list and the outlier diagnostics. Map a readable label, such as \"Author (Year)\", to `study_label` in `prepare_data()`."), "labels")
  if (!nzchar(labels$welcome_text))
    add("There is no introduction under the title. Say in one or two sentences what question the app answers and what positive values mean, with `options = list(intro = \"...\")` in `generate_shiny()`.", "intro")
  if (!is.null(authoring)) {
    missing_about <- c("citation", "contact")[!c(isTRUE(authoring$citation), isTRUE(authoring$contact))]
    if (length(missing_about))
      add(paste0("About gives no ", paste(missing_about, collapse = " or "), ". Add ", and_list(paste0("`", missing_about, " = \"...\"`")),
        " to `generate_shiny()`", if (!isTRUE(authoring$osf_link)) "; `osf_link` adds a link to your data and materials" else "", "."), "about")
    if (isTRUE(authoring$label_default))
      add(paste0("The effect-size label is the default, \"", authoring$label, "\". If your effects are a specific index, such as Hedges' g, ",
        "set `eff_size_type_label` in `generate_shiny()`."), level = "consider")
  }
  # validation.json stores the exclusions as one record per row.
  dropped <- report$exclusions
  dropped_reasons <- if (is.null(names(dropped))) vapply(dropped, function(x) as.character(x$reason), character(1)) else unlist(dropped$reason)
  n_dropped <- length(dropped_reasons)
  if (n_dropped) {
    reasons <- table(sub("; .*$", "", dropped_reasons))
    add(paste0(format(n_dropped, big.mark = ","), " of the ", format(report$input_rows, big.mark = ","), " effects supplied ", if (n_dropped == 1L) "was" else "were", " left out by `prepare_data()` (",
      paste0(reasons, " with ", names(reasons), collapse = "; "), "). The About tab tells visitors; ",
      "`attr(data, \"metaUI_validation\")$exclusions` lists the rows."), "about")
  }

  # Filters and moderators.
  mapped <- unlist(report$mapping$filters)
  for (col in grep("^metaUI__filter_", names(df), value = TRUE)) {
    label <- sub("^metaUI__filter_", "", col)
    x <- df[[col]]
    where <- paste0(c("filter:", "moderation:"), label)
    missing <- if (is.factor(x)) is.na(x) | x == "(Missing)" else is.na(x)
    values <- unique(as.character(x[!missing]))
    if (label %in% mapped && grepl("[_.]|^[a-z0-9]+$", label))
      add(paste0("The filter \"", label, "\" shows its column name. Give it a readable name with `filters = c(\"Readable name\" = \"", label,
        "\")` in `prepare_data()`."), where)
    if (length(values) <= 1L) {
      add(paste0("The filter \"", label, "\" has ", if (length(values)) "only one value" else "no values", ", so it cannot narrow the selection or be tested as a moderator. ",
        "Remove it from `filters` in `prepare_data()`."), where)
      next
    }
    if (mean(missing) >= .2)
      add(paste0(round(100 * mean(missing)), "% of effects (", format(sum(missing), big.mark = ","), " of ", format(effects, big.mark = ","), ") have no value for \"", label,
        "\". They show as (Missing) and are left out of its moderation test. If that is expected, say why in `filter_popups` in `generate_shiny()`."), where)
    if (is.factor(x)) {
      per_level <- tapply(as.character(df$metaUI__study_id[!missing]), droplevels(x[!missing]), function(s) length(unique(s)))
      single <- names(per_level)[per_level == 1L]
      if (length(single))
        add(paste0("\"", label, "\" has ", plural(length(single), "category", "categories"), " with only one study (", quote_list(single, 3L),
          "): Moderation shows no interval for ", if (length(single) == 1L) "it" else "them", " and leaves ", if (length(single) == 1L) "it" else "them",
          " out of the overall test. Consider combining rare categories before `prepare_data()`."), where)
    }
  }

  # Models and settings.
  if (!is.null(authoring) && isTRUE(authoring$custom_models)) {
    if (!is.null(opening))
      add("Visitors see the default selection's results as fitted when you built the app. If your models draw random numbers or read data that can change, either say in their `description` that visitors see the results from the build, or set `options = list(opening_results = FALSE)` in `generate_shiny()` to fit them afresh for each visitor.")
    undescribed <- unlist(authoring$undescribed_models)
    if (length(undescribed))
      add(paste0("Methods shows only the R code for ", quote_list(undescribed), ". Add `description` to the metaui_model() call of each for a plain-language summary."), "summary")
    uncovered <- unlist(authoring$uncovered_intervals)
    if (length(uncovered))
      add(paste0("The interval ", if (length(uncovered) == 1L) "label" else "labels", " of ", quote_list(uncovered), " ", if (length(uncovered) == 1L) "states" else "state",
        " no coverage. The app shows custom labels as written and cannot infer what an interval covers, so set `interval_type` in the metaui_model() call of each to a label that states it, such as \"95% confidence interval\"."), "summary")
  }
  if (!is.null(authoring) && isTRUE(authoring$correlation_default) && anyDuplicated(df$metaUI__study_id))
    add("Effects from the same study are assumed to correlate at .6, in the multilevel model, robust variance estimation and the study averages. If your analysis assumed another value, set `options = list(correlation_dependent = ...)` in `generate_shiny()`.", level = "consider")

  # Data that leaves the app.
  unmapped <- setdiff(names(df), grep("^metaUI", names(df), value = TRUE))
  if (length(unmapped))
    add(paste0("The app keeps ", plural(length(unmapped), "column"), " that you did not map (", quote_list(unmapped, 6L),
      "), and visitors can download them with the data. Remove any you do not want to share before `prepare_data()`."), "download")

  # Optional extras.
  if (all(is.na(df$metaUI__N)))
    add("No sample sizes are mapped, so the effect lists show no N. Map `sample_size` in `prepare_data()` if you have them.", level = "consider")
  if (!is.null(authoring) && !isTRUE(authoring$study_info))
    add(paste0("Studies have no references for visitors to open. ", if (!"metaUI__url" %in% names(df)) "Map DOIs with `url` in `prepare_data()`, then add " else "Add ",
      "`study_info = fetch_study_metadata(data)` to `generate_shiny()`."), level = "consider")
  list(items = items, app_dir = normalizePath(app_dir))
}

# Models whose interval label states no coverage, such as "Confidence interval". The app shows a
# custom model's `interval_type` as written and cannot know what its LCL and UCL cover. The app
# shows its 95% label for a missing type or the package's default type, which is right only for
# default estimators; skip_code leaves out models labelled elsewhere (the Bayesian model).
metaUI_uncovered_intervals <- function(models, skip_code = NULL) {
  declared <- if ("interval_type" %in% names(models)) as.character(models$interval_type) else rep(NA_character_, nrow(models))
  known <- vapply(seq_len(nrow(models)), function(i) !is.na(metaUI_model_role(models[i, , drop = FALSE], NA_character_)), logical(1))
  default_type <- is.na(declared) | startsWith(ifelse(is.na(declared), "", declared), "Confidence interval (coverage model-dependent)")
  uncovered <- ifelse(default_type, !known, !grepl("[0-9][[:space:]-]*(%|per ?cent)", declared, ignore.case = TRUE))
  models$name[uncovered & !models$code %in% skip_code]
}

# The checklist that generate_shiny() prints after a build.
metaUI_print_checklist <- function(checks, app_dir, effects, studies) {
  folder <- basename(normalizePath(app_dir))
  head <- paste0("Built the app in ", app_dir, " (", format(effects, big.mark = ","), " effects from ", format(studies, big.mark = ","), " studies).")
  if (!length(checks$items)) return(message(head, "\nNothing to check. Preview it with metaUI::preview_app(\"", app_dir, "\")."))
  wrap <- function(text) paste(strwrap(gsub("`", "", text), width = 88, initial = "- ", prefix = "  "), collapse = "\n")
  section <- function(level, title) {
    items <- Filter(function(i) i$level == level, checks$items)
    if (length(items)) paste0("\n\n", title, "\n", paste(vapply(items, function(i) wrap(i$text), character(1)), collapse = "\n")) else ""
  }
  message(head, section("check", "Before publishing, check:"), section("consider", "Worth considering:"),
    "\n\nSee these notes in the app with metaUI::preview_app(\"", app_dir, "\").")
  invisible(folder)
}
