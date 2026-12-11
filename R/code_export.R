# This file is copied verbatim into generated apps. Keep it independent of metaUI.
# Writes an R script or Quarto file that reproduces one applied selection from the
# app's workbook. It copies the app's models.R and the fitting functions it needs,
# so the exported code runs the same code path as the app, without metaUI.

metaUI_code_number <- function(x) {
  x <- as.numeric(x)
  if (!length(x)) return("numeric()")
  # Shortest text that reads back as the same double.
  values <- vapply(x, function(v) if (is.na(v)) "NA" else {
    for (digits in 15:17) if (as.numeric(text <- sprintf(paste0("%.", digits, "g"), v)) == v) break
    text
  }, character(1))
  if (length(x) == 1L) values else paste0("c(", paste(values, collapse = ", "), ")")
}

metaUI_code_string <- function(x) {
  if (!length(x)) return("character()")
  paste(deparse(as.character(x), width.cutoff = 500L), collapse = "")
}

# Text of models.R for a model table: one metaui_model() call per row with every extraction
# field written out, so authors can read and edit them; parsing the text gives the same table.
metaUI_models_code <- function(models) {
  fields <- c("es", "LCL", "UCL", "k", "LCL90", "UCL90")
  continue <- function(x, by) gsub("\n", paste0("\n", by), x)
  # Fields in the order of metaui_model(), packed into lines of at most 76 characters.
  pack <- function(parts) {
    lines <- character()
    for (part in parts) {
      last <- length(lines)
      if (last && !grepl("\n", part) && !grepl("\n", lines[last]) && nchar(lines[last]) + nchar(part) + 6L <= 76L)
        lines[last] <- paste0(lines[last], ", ", part) else lines <- c(lines, part)
    }
    continue(lines, "    ")
  }
  calls <- vapply(seq_len(nrow(models)), function(i) {
    m <- as.list(models[i, , drop = FALSE])
    shown <- fields[!(fields %in% c("LCL90", "UCL90") & is.na(unlist(m[fields])))]
    values <- vapply(shown, function(f) if (is.na(m[[f]])) "NA" else m[[f]], character(1))
    paste0("  metaui_model(", metaUI_code_string(m$name), if (isTRUE(m$aggregated)) ", aggregated = TRUE", ",\n",
      paste0("    ", c(paste0("fit = ", continue(m$code, "    ")), pack(paste0(shown, " = ", values)),
        if (!is.na(m$interval_type)) paste0("interval_type = ", metaUI_code_string(m$interval_type)),
        if (!is.na(m$description)) paste0("description = ", metaUI_code_string(m$description))), collapse = ",\n"), ")")
  }, character(1))
  paste(c(
    "# The models the app compares, one metaui_model() call each. The app fits each model to `df`,",
    "# the visitor's selection (mapped columns carry the metaUI__ prefix; aggregated = TRUE gives one",
    "# row per study), and reads the estimate, 95% interval (LCL, UCL), count (k) and 90% interval",
    "# (LCL90, UCL90, for the equivalence assessment) from the fitted object `mod`. A model without",
    "# LCL90 and UCL90 is not assessed for equivalence. Shared settings such as correlation_dependent",
    "# are in labels_and_options.R. Define helper functions above models_to_run; metaui_model() is",
    "# defined in analysis.R.",
    "",
    "models_to_run <- rbind(",
    paste(calls, collapse = ",\n\n"),
    ")"), collapse = "\n")
}

# Top-level assignments of an R file, with their source text (comments kept).
metaUI_code_definitions <- function(files) {
  defs <- list()
  for (file in files[file.exists(files)]) {
    exprs <- parse(file, keep.source = TRUE)
    refs <- attr(exprs, "srcref")
    for (i in seq_along(exprs)) {
      e <- exprs[[i]]
      if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]))
        defs[[as.character(e[[2]])]] <- list(text = paste(as.character(refs[[i]]), collapse = "\n"),
          expr = e[[3]], file = basename(file))
    }
  }
  defs
}

# Names an expression uses, except inside quote(). Used only on metaUI's own code,
# where quoted code is data (the default estimators' code in metaUI_default_code);
# names in author code are collected in full.
metaUI_code_names <- function(e) {
  if (is.name(e)) return(as.character(e))
  if (!is.call(e) && !is.pairlist(e)) return(character())
  if (is.call(e) && identical(e[[1]], as.name("quote"))) return(character())
  out <- character()
  for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) out <- c(out, metaUI_code_names(e[[i]]))
  unique(out)
}

# Classes that an expression gives objects: the strings in class(x) <- "..." and structure(..., class = "...").
metaUI_code_classes <- function(e) {
  if (!is.call(e) && !is.pairlist(e)) return(character())
  if (is.call(e) && identical(e[[1]], as.name("quote"))) return(character())
  out <- character()
  if (is.call(e) && is.name(e[[1]])) {
    fun <- as.character(e[[1]])
    value <- if (fun %in% c("<-", "=") && is.call(e[[2]]) && identical(e[[2]][[1]], as.name("class"))) e[[3]] else
      if (fun %in% c("structure", "class<-") && "class" %in% names(e)) e[["class"]] else
      if (fun == "class<-" && length(e) >= 3L) e[[3]]
    if (!is.null(value)) out <- unlist(Filter(is.character, as.list(if (is.call(value)) value[-1] else value)))
  }
  for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) out <- c(out, metaUI_code_classes(e[[i]]))
  unique(out)
}

# Definitions reachable from `roots`, in file order, with the S3 methods (generic.class) for the
# classes those definitions create, so that predict(), coef() and similar work on their objects.
metaUI_code_closure <- function(roots, defs, exclude = character()) {
  included <- character()
  queue <- intersect(roots, names(defs))
  while (length(queue)) {
    name <- queue[1]; queue <- queue[-1]
    if (name %in% c(included, exclude)) next
    included <- c(included, name)
    classes <- metaUI_code_classes(defs[[name]]$expr)
    methods <- names(defs)[vapply(names(defs), function(d) any(endsWith(d, paste0(".", classes)) & nchar(d) > nchar(classes) + 1L), logical(1))]
    queue <- c(queue, setdiff(c(intersect(metaUI_code_names(defs[[name]]$expr), names(defs)), methods), included))
  }
  defs[names(defs) %in% included]
}

# Packages named in code (pkg::f, pkg:::f, library(pkg), require(pkg), requireNamespace("pkg"));
# comments and string literals are ignored. With skip_quoted, so is code inside quote(): metaUI's
# own code quotes the default estimators as data. Author code may evaluate quoted code, so it keeps them.
metaUI_code_packages <- function(code, skip_quoted = FALSE) {
  code <- code[!is.na(code) & nzchar(code)]
  if (!length(code)) return(character())
  collect <- function(expr) {
    if (is.call(expr) && skip_quoted) {
      fun <- expr[[1L]]
      is_base_quote <- identical(fun, as.name("quote")) ||
        (is.call(fun) && is.symbol(fun[[1L]]) && as.character(fun[[1L]]) %in% c("::", ":::") &&
         length(fun) >= 3L && is.symbol(fun[[2L]]) && identical(as.character(fun[[2L]]), "base") &&
         is.symbol(fun[[3L]]) && identical(as.character(fun[[3L]]), "quote"))
      if (is_base_quote) return(character())
    }
    found <- character()
    if (is.call(expr)) {
      fun <- expr[[1L]]
      if (is.symbol(fun) && as.character(fun) %in% c("::", ":::") && length(expr) >= 2L) {
        ns <- expr[[2L]]
        if ((is.symbol(ns) || is.character(ns)) && length(as.character(ns)) == 1L)
          found <- c(found, as.character(ns))
      }
      call_name <- if (is.symbol(fun)) as.character(fun)
        else if (is.call(fun) && is.symbol(fun[[1L]]) && as.character(fun[[1L]]) %in% c("::", ":::") &&
                 length(fun) >= 3L && is.symbol(fun[[3L]])) as.character(fun[[3L]]) else ""
      if (call_name %in% c("library", "require", "requireNamespace")) {
        matched <- tryCatch(match.call(get(call_name, envir = baseenv()), expr), error = function(e) NULL)
        if (!is.null(matched)) {
          args <- as.list(matched)[-1L]
          if ("package" %in% names(args) && !identical(args[["package"]], quote(expr = ))) {
            arg_pkg <- args[["package"]]
            char_only <- "character.only" %in% names(args) &&
              !identical(args[["character.only"]], quote(expr = )) && isTRUE(args[["character.only"]])
            if (call_name == "requireNamespace") {
              if (is.character(arg_pkg) && length(arg_pkg) == 1L) found <- c(found, arg_pkg)
            } else if (char_only) {
              if (is.character(arg_pkg) && length(arg_pkg) == 1L) found <- c(found, arg_pkg)
            } else if ((is.symbol(arg_pkg) || is.character(arg_pkg)) && length(as.character(arg_pkg)) == 1L) {
              found <- c(found, as.character(arg_pkg))
            }
          }
        }
      }
      if (call_name %in% c("metaUI_pkg", "getExportedValue", "asNamespace")) {
        arg_pkg <- if (call_name == "metaUI_pkg") {
          if ("pkg" %in% names(expr)) expr[["pkg"]] else if (length(expr) >= 2L) expr[[2L]] else NULL
        } else {
          matched <- tryCatch(match.call(get(call_name, envir = baseenv()), expr), error = function(e) NULL)
          if (!is.null(matched) && "ns" %in% names(matched)) matched[["ns"]] else NULL
        }
        if (is.character(arg_pkg) && length(arg_pkg) == 1L) found <- c(found, arg_pkg)
      }
    }
    if (!is.call(expr) && !is.expression(expr) && !is.pairlist(expr)) return(found)
    for (i in seq_along(expr)) {
      if (!identical(expr[[i]], quote(expr = ))) found <- c(found, collect(expr[[i]]))
    }
    found
  }
  used <- unlist(lapply(code, function(x) {
    parsed <- parse(text = x, keep.source = FALSE)
    collect(parsed)
  }))
  base <- c("base", "stats", "utils", "methods", "graphics", "grDevices", "tools", "parallel", "grid")
  sort(setdiff(unique(used[nzchar(used)]), base))
}

# format: "R" (plain script) or "qmd" (Quarto). `applied` is the filter record saved
# with the results; `estimates` is the app's result table (NULL: no eligible rows).
metaUI_reproduction_code <- function(format = c("R", "qmd"), applied, filters, source, built,
                                     models, estimates, settings, app_dir = ".", env = parent.frame()) {
  format <- match.arg(format)
  applied <- as.data.frame(applied)
  saved <- split(applied$selection, applied$id)
  specs <- metaUI_computation_specs(built)
  scale <- built$metaUI__display_scale[1]
  section <- function(title, text = character(), code = character(), label = NULL)
    list(title = title, text = text, code = code, label = label)

  # Model specifications: the app's models.R, if it still yields the loaded table.
  models_file <- file.path(app_dir, "models.R")
  models_text <- if (file.exists(models_file)) paste(readLines(models_file, warn = FALSE), collapse = "\n") else ""
  unchanged <- nzchar(models_text) && isTRUE(tryCatch({
    check <- new.env(parent = env)
    eval(parse(text = models_text, keep.source = TRUE), check)
    identical(check$models_to_run, models)
  }, error = function(e) FALSE))
  models_note <- if (unchanged) "Copied unchanged from the app's models.R." else
    "The app's models.R could not be read or no longer matches the models the app loaded, so these are the loaded specifications; helper code from models.R is not included."
  if (!unchanged) models_text <- metaUI_models_code(models)

  # Fitting functions reachable from the engine, the model code and models.R.
  files <- file.path(app_dir, c("helpers.R", "analysis.R", "computations.R", "bayesian.R", "dmetar_contributions.R"))
  defs <- metaUI_code_definitions(files)
  model_code <- unlist(models[intersect(c("code", "es", "LCL", "UCL", "LCL90", "UCL90", "k"), names(models))], use.names = FALSE)
  model_code <- c(model_code[!is.na(model_code) & model_code != "NA"], models_text)
  roots <- c("metaUI_fit_models", "metaUI_interval_assessment",
    unlist(lapply(model_code, function(x) tryCatch(all.names(parse(text = x)), error = function(e) character()))))
  model_defs <- tryCatch(local({
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    writeLines(models_text, tmp)
    names(metaUI_code_definitions(tmp))
  }), error = function(e) character())
  helpers <- metaUI_code_closure(roots, defs, exclude = model_defs)
  helper_files <- unique(vapply(helpers, function(x) x$file, character(1)))
  pcurve_note <- if ("pcurve" %in% names(helpers))
    " pcurve() is adapted from dmetar (Mathias Harrer, 2020, MIT licence; see COPYRIGHTS in the app folder)." else ""
  # Estimators that metaUI computes itself, and the package version each was checked against.
  reference_notes <- c(
    metaUI_weightfunct_fit = paste0(" metaUI_weightfunct_fit() fits the Hedges-Vevea selection model as weightr::weightfunct() does",
      " (adapted from weightr 2.0.2 by Kathleen M. Coburn and Jack L. Vevea, GPL-2 | GPL-3; modified for metaUI on 10 December 2026 and distributed under GPL-3 — see https://www.gnu.org/licenses/gpl-3.0.txt), so weightr is not needed;",
      " unlike weightr, it stops when an optimisation fails, a Hessian is not positive definite or a selection weight reaches its bound."),
    metaUI_egger = " metaUI_egger() computes Egger's regression test as metafor::regtest(model = \"lm\") does (checked against metafor 5.2.1).",
    metaUI_rma_uni_fast = " metaUI_rma_uni_fast() fits ML and REML random-effects models as metafor::rma.uni() does (checked against metafor 5.2.1).",
    metaUI_che_reml = paste0(" metaUI_che_reml() fits the correlated and hierarchical effects model by REML as metafor::rma.mv()",
      " with a vcalc() covariance and random = ~ 1 | study/effect does for estimates, standard errors and intervals (checked against metafor 5.2.1);",
      " far from unit scale or near a boundary its likelihood can exceed metafor's, and it stops rather than report a fit whose optimum it cannot certify."),
    metaUI_che_cr2 = paste0(" metaUI_che_cr2() computes CR2 cluster-robust standard errors with Satterthwaite degrees of freedom and",
      " the HTZ Wald test as clubSandwich (via metafor::robust(clubSandwich = TRUE)) does (checked against clubSandwich 0.7.0)."))
  pcurve_note <- paste0(pcurve_note, paste(reference_notes[intersect(names(reference_notes), names(helpers))], collapse = ""))

  upload <- settings$upload
  custom <- setdiff(models$name, c(settings$known_models, models$name[grepl("^metaUI_bayesian_fit\\(", models$code)]))
  data_kind <- if (is.null(upload)) "the authors' built dataset" else
    paste0("uploaded data (", upload$file, ", ", upload$rows, " rows), not the authors' built dataset")
  intro <- c(
    paste0("This file reproduces one selection from the metaUI app \"", gsub("[\r\n]+", " ", settings$dataset_name),
      "\": its filters, missing-value choices, effect-size computation and equivalence bound, and the model rows on the Summary tab. ",
      "It was exported on ", settings$exported, " from the selection behind the results then shown (the last analysis)."),
    paste0("It reads the workbook downloaded from the same analysis (", settings$workbook, "), which holds every row of ", data_kind, ". ",
      "Put the workbook next to this file or set `workbook` below. The code does not need metaUI: the model specifications are the app's models.R, ",
      "and the fitting functions are copied from the app's ", paste(helper_files, collapse = ", "), "."),
    if (!is.null(upload)) paste0("For uploaded data the app recomputes descriptive z-scores against the built data (", upload$z_rule,
      "); the workbook contains these values."),
    paste0("Not reproduced: the plots and diagnostic tabs (forest plot, funnel plot and Egger's test, p-curve, z-curve, outlier diagnostics, ",
      "heterogeneity, moderation and sample breakdown), the effect-computation comparison and the Bayesian prior sensitivity. ",
      "The workbook records some of these results."),
    paste0(if (length(custom)) paste0("Rows defined by the authors rather than metaUI's defaults (", paste(custom, collapse = "; "),
      ") run the authors' code; if it uses random numbers or external state, its results can differ from the app's. ") else "",
      "The app may reuse an identical earlier fit from the same session; cached values come from the same inputs. ",
      "Other package versions can also change results. The last section compares every row with the values the app reported."))

  versions_placeholder <- "<<versions>>"
  # Apps with the authors' own models attach dplyr, which their models.R may use; apps with
  # metaUI's models need no tidyverse package.
  attach_dplyr <- !isFALSE(settings$attach_dplyr)
  packages <- section("Packages",
    paste0("The versions are those the app used when it produced these results (", R.version.string, ").",
      if (attach_dplyr) " The app attaches dplyr, which models.R may use."),
    c(versions_placeholder,
      "missing <- names(app_versions)[!vapply(names(app_versions), requireNamespace, logical(1), quietly = TRUE)]",
      "if (length(missing)) stop(\"Install the missing packages first: install.packages(c(\", paste0('\"', missing, '\"', collapse = \", \"), \"))\")",
      "installed <- vapply(names(app_versions), function(p) as.character(utils::packageVersion(p)), character(1))",
      "if (any(installed != app_versions)) {",
      "  message(\"Installed package versions differ from the app's:\")",
      "  print(data.frame(app = app_versions, installed = installed)[installed != app_versions, ])",
      "}",
      if (attach_dplyr) "suppressPackageStartupMessages(library(dplyr))",
      if (format == "qmd") "options(width = 160)  # keep result tables on one line in the rendered page"), "packages")

  helper_section <- section("Fitting functions",
    paste0("Copied from the app's ", paste(helper_files, collapse = ", "), ". `metaUI_fit_models()` is the function the app calls. ",
      "For each model it checks the inputs the estimator needs, fits it, flips the effects for right-sided selection models when the direction ",
      "the authors expected is negative, extracts the estimate, interval and k, and back-transforms correlations to r.", pcurve_note),
    vapply(helpers, function(x) x$text, character(1)), "functions")

  clean_line <- function(x) gsub("[\r\n]+", " ", as.character(x))
  md_escape <- function(x) if (format == "qmd") gsub("([\\\\`*_{}\\[\\]()#+\\-.!|~<>^$&])", "\\\\\\1", clean_line(x), perl = TRUE) else clean_line(x)
  primary_text <- if (is.null(settings$primary_model)) "The authors chose no primary model; the rows are alternative estimators." else
    paste0("The authors chose \"", md_escape(settings$primary_model), "\"",
      if (!is.null(settings$primary_note) && nzchar(settings$primary_note)) paste0(" (", md_escape(settings$primary_note), ")"),
      " as their primary analysis. Other rows are explorations.")
  models_section <- section("Model specifications",
    c(paste(models_note, "Each metaui_model() call names a model, says whether it uses study-level (aggregated) data, gives the code that fits it to `df`,",
      "and says how the estimate, interval limits and k are read from the fitted object `mod`."), primary_text),
    c(models_text, paste0("primary_model <- ", if (is.null(settings$primary_model)) "NULL" else metaUI_code_string(settings$primary_model))),
    "models")

  columns <- names(source)
  types <- vapply(source, function(x) if (is.numeric(x)) "numeric" else if (is.logical(x)) "logical" else "text", character(1))
  factors <- Filter(is.factor, source)
  numeric_filters <- vapply(Filter(function(x) x$type == "numeric", filters), function(x) x$col, character(1))
  data_code <- c(
    paste0("workbook <- ", metaUI_code_string(settings$workbook)),
    if (format == "R") c("arguments <- commandArgs(trailingOnly = TRUE)", "if (length(arguments)) workbook <- arguments[1]"),
    "if (!file.exists(workbook)) {",
    "  candidates <- list.files(pattern = \"metaUI-?data\\\\.xlsx$\")",
    "  if (length(candidates) != 1L) stop(\"Workbook not found. Put \", workbook, \" next to this file or set `workbook` to its path.\")",
    "  message(\"Using workbook \", candidates)",
    "  workbook <- candidates",
    "}",
    paste0("columns <- ", metaUI_code_string(columns)),
    paste0("column_types <- ", metaUI_code_string(unname(types))),
    "if (!identical(names(readxl::read_xlsx(workbook, sheet = \"dataset\", n_max = 0)), columns))",
    "  stop(\"The workbook's dataset sheet does not have the app's columns.\")",
    "data <- as.data.frame(readxl::read_xlsx(workbook, sheet = \"dataset\", col_types = column_types, trim_ws = FALSE))",
    if (length(factors)) c("# Factor columns keep the app's level order, which model formulas can depend on.",
      unlist(lapply(names(factors), function(col) paste0("data[[", metaUI_code_string(col), "]] <- factor(data[[", metaUI_code_string(col),
        "]], levels = ", metaUI_code_string(levels(factors[[col]])), if (is.ordered(factors[[col]])) ", ordered = TRUE", ")")))),
    paste0("if (nrow(data) != ", nrow(source), ") warning(\"The workbook has \", nrow(data), \" rows; the app's data had ", nrow(source), ".\")"),
    "# The filters sheet records the selection behind the workbook's results.",
    "saved_filters <- as.data.frame(readxl::read_xlsx(workbook, sheet = \"filters\", col_types = \"text\", trim_ws = FALSE))",
    paste0("applied_filters <- data.frame(id = ", metaUI_code_string(applied$id), ",\n  selection = ",
      metaUI_code_string(applied$selection), ")"),
    "if (!identical(saved_filters$id, applied_filters$id) || !identical(saved_filters$selection, applied_filters$selection))",
    "  warning(\"The workbook's saved filters differ from this file's selection; it may come from another analysis.\")")
  data_section <- section("Data",
    paste("The column types and factor levels are those of the app's data, so identifiers and categories keep their exact text.",
      "The app's z-scores are descriptive, standardised against the built data."), data_code, "data")

  # Applied selection, in the app's order: filters, z-score range, computation.
  label <- function(col) sub("^metaUI__filter_", "", col)
  filter_code <- unlist(lapply(filters, function(f) {
    value <- saved[[f$id]]
    if (f$type == "numeric") {
      include <- !identical(toupper(saved[[paste0(f$id, "_include_NA")]][1]), "FALSE")
      c(paste0("# ", label(f$col), ": ", value[1], " to ", value[2], "; missing values ", if (include) "included" else "excluded"),
        paste0("selected <- selected[keep_range(selected[[", metaUI_code_string(f$col), "]], ", metaUI_code_number(as.numeric(value[1:2])),
          ", include_missing = ", include, "), , drop = FALSE]"))
    } else {
      value <- value[!is.na(value)]
      c(paste0("# ", label(f$col), ": ", if (length(value)) paste(length(value), "categories") else "no categories selected"),
        paste0("selected <- selected[selected[[", metaUI_code_string(f$col), "]] %in% ", metaUI_code_string(value), ", , drop = FALSE]"))
    }
  }))
  z <- as.numeric(saved$outliers_z_scores[1:2])
  computation <- if (length(specs) && !is.null(saved$computation)) saved$computation[1] else "primary"
  choices <- metaUI_computations(built)
  computation_name <- names(choices)[match(computation, choices)]
  computation_code <- if (!length(specs)) character() else if (computation == "primary") {
    input_scale <- attr(built, "metaUI_input_scale")
    if (is.null(input_scale)) input_scale <- attr(built, "metaUI_validation")$input_scale
    c(paste0("# ", computation_name, " (the original computation)"),
      "y <- selected$metaUI__input_effect; v <- selected$metaUI__input_variance",
      if (identical(input_scale, "COR") && built$metaUI__es_type[1] == "ZCOR") "v <- v / (1 - y^2)^2; y <- atanh(y)  # r to Fisher z, delta-method variance",
      "selected$metaUI__effect_size <- y; selected$metaUI__variance <- v; selected$metaUI__se <- sqrt(v)")
  } else {
    spec <- Filter(function(x) x$id == computation, specs)[[1]]
    c(paste0("# ", spec$name, ": ", gsub("[\r\n]+", " ", spec$justification)),
      paste0("selected$metaUI__effect_size <- selected[[", metaUI_code_string(spec$fit_effect), "]]"),
      paste0("selected$metaUI__variance <- selected[[", metaUI_code_string(spec$fit_variance), "]]"),
      "selected$metaUI__se <- sqrt(selected$metaUI__variance)")
  }
  selection_section <- section("Applied selection",
    c(paste("The filters run in the app's order, followed by the z-score range",
      if (length(specs)) "and the effect-size computation." else "(the app defines no alternative effect-size computations).",
      "Edit the values to explore another selection; the comparison at the end then reports differences from the app.")),
    c("keep_range <- function(value, range, include_missing)",
      "  (!is.na(value) & value >= range[1] & value <= range[2]) | (is.na(value) & include_missing)",
      if (length(numeric_filters)) paste0("for (column in ", metaUI_code_string(numeric_filters), ") data[[column]] <- as.numeric(data[[column]])"),
      "selected <- data", filter_code,
      "metaUI_validate_prepared(selected)",
      paste0("# Descriptive z-score range: ", z[1], " to ", z[2]),
      paste0("selected <- selected[selected$metaUI__es_z >= ", metaUI_code_number(z[1]), " & selected$metaUI__es_z <= ", metaUI_code_number(z[2]), ", ]"),
      computation_code,
      paste0("message(\"Selected \", nrow(selected), \" of \", nrow(data), \" effects; the app selected ", settings$selected_rows, " of ", nrow(source), ".\")"),
      paste0("if (nrow(selected) != ", settings$selected_rows, ") warning(\"The selection differs from the app's.\")")),
    "selection")

  aggregation_text <- if (settings$aggregation == "first") "Study-level models use the first selected effect from each study." else
    if (settings$aggregation == "gls") paste0("Study-level models combine the effects within each study by an inverse-covariance GLS average that assumes a correlation of ", settings$correlation, " between them.") else
    paste0("Study-level models combine the effects within each study as an unweighted average (Borenstein et al., 2009) whose sampling variance assumes a correlation of ", settings$correlation, " between them.")
  fit_section <- section("Fit the models",
    c(paste(aggregation_text, "Effect-level models use every selected effect.",
      if (scale == "r" && built$metaUI__es_type[1] == "COR") "Correlations are fitted on the r scale, as supplied. The bias analyses are fitted on Fisher z, so their `fit_*` columns are z and their `es`, `LCL` and `UCL` are back-transformed to r. Intervals computed on r (for example, Wald intervals, symmetric around the estimate) can pass -1 or 1; they are printed as computed, while the app shows such limits truncated at -1 or 1." else
      if (scale == "r") "Correlations are fitted as Fisher z; `es`, `LCL` and `UCL` are back-transformed to r, and `fit_*` columns keep the fitting scale." else
      if (scale %in% c("OR", "RR")) paste0("Models are fitted to log ", if (scale == "OR") "odds" else "risk", " ratios; `es`, `LCL`, `UCL` and the prediction and 90% intervals are exponentiated to ratios, and `fit_*` columns keep the log scale.") else
        "Estimates are on the fitting scale (SMD)."),
      primary_text),
    c(paste0("correlation_dependent <- ", metaUI_code_number(settings$correlation)),
      paste0("aggregation_method <- ", metaUI_code_string(settings$aggregation)),
      paste0("prediction_level <- ", metaUI_code_number(if (is.null(settings$prediction_level)) 95 else settings$prediction_level),
        " # level (%) of the prediction intervals (PI_LCL, PI_UCL)"),
      "if (nrow(selected)) {",
      "  estimates <- metaUI_fit_models(selected, models_to_run, correlation_dependent, aggregation_method, prediction_level)$table",
      "  estimates$role <- if (is.null(primary_model)) \"estimator\" else ifelse(estimates$Model == primary_model, \"primary\", \"exploration\")",
      "  estimates <- estimates[order(estimates$role != \"primary\"), , drop = FALSE]",
      "  print(estimates[intersect(c(\"Model\", \"role\", \"es\", \"LCL\", \"UCL\", \"PI_LCL\", \"PI_UCL\", \"k\", \"k_unit\", \"status\"), names(estimates))], digits = 6, row.names = FALSE)",
      "  if (!is.null(primary_model) && estimates$role[1] == \"primary\") with(estimates[1, ], cat(\"Primary analysis (\", Model, \"): \",",
      "    if (status == \"ok\") sprintf(\"%.4f [%.4f, %.4f], k = %g\", es, LCL, UCL, k) else paste0(status, \": \", reason), \"\\n\", sep = \"\"))",
      "  notes <- estimates[nzchar(estimates$reason) | nzchar(estimates$warnings), , drop = FALSE]",
      "  if (nrow(notes)) print(notes[c(\"Model\", \"reason\", \"warnings\")], row.names = FALSE)",
      "} else {",
      "  message(\"No eligible rows remain after filtering; as in the app, no models are fitted.\")",
      "  estimates <- NULL",
      "}"), "fit")

  bound <- settings$bound
  equivalence_section <- section("Practical equivalence",
    if (is.null(bound)) "No smallest effect size of interest was chosen in the app; set `bound` to assess one." else
      paste0(if (scale %in% c("OR", "RR")) paste0("The reader chose bounds of 1/", format(bound, digits = 15), " and ", format(bound, digits = 15), " on the displayed (", scale, ") scale, symmetric around 1 on the log scale.")
        else paste0("The reader chose a symmetric bound of ", format(bound, digits = 15), " on the displayed (", scale, ") scale."),
        " The assessment checks whether each model's 90% interval lies strictly within the bounds (two one-sided tests at .05); it does not refit models."),
    c(paste0("bound <- ", if (is.null(bound)) "NULL" else metaUI_code_number(bound)),
      paste0("known_interval_models <- ", metaUI_code_string(settings$known_models)),
      "if (!is.null(estimates))",
      paste0("  print(metaUI_interval_assessment(estimates, bound, ", metaUI_code_string(scale), ", known_interval_models)[c(\"Model\", \"assessment\", \"threshold\", \"interval\")], digits = 6, row.names = FALSE)")),
    "equivalence")

  app <- if (is.null(estimates)) data.frame(Model = character(), status = character(), es = numeric(), LCL = numeric(), UCL = numeric(), k = numeric()) else
    as.data.frame(estimates)[c("Model", "status", "es", "LCL", "UCL", "k")]
  # Prediction intervals, where a model has them, so that the agreement also checks prediction_level.
  app[c("PI_LCL", "PI_UCL")] <- lapply(c("PI_LCL", "PI_UCL"), function(v) if (is.null(estimates[[v]])) rep(NA_real_, nrow(app)) else as.numeric(estimates[[v]]))
  compare_section <- section("Compare with the app",
    "The app's values, recorded at export. A row agrees when its status matches and, for a row the app estimated, every estimate and interval bound (including prediction intervals) differs by at most `tolerance` (relative to the value, for values above 1 such as large ratios) and k is the same.",
    c(paste0("app_estimates <- data.frame(\n  Model = ", metaUI_code_string(app$Model), ",\n  status = ", metaUI_code_string(app$status),
        ",\n  es = ", metaUI_code_number(app$es), ",\n  LCL = ", metaUI_code_number(app$LCL),
        ",\n  UCL = ", metaUI_code_number(app$UCL), ",\n  PI_LCL = ", metaUI_code_number(app$PI_LCL),
        ",\n  PI_UCL = ", metaUI_code_number(app$PI_UCL), ",\n  k = ", metaUI_code_number(app$k), ")"),
      "tolerance <- 1e-4",
      "same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) <= tolerance * pmax(1, abs(b)))",
      "if (is.null(estimates) || !nrow(app_estimates)) {",
      "  agreement <- data.frame(Model = \"(no models fitted)\", agrees = is.null(estimates) && !nrow(app_estimates))",
      "} else {",
      "  x <- estimates[match(app_estimates$Model, estimates$Model), , drop = FALSE]",
      "  for (v in c(\"PI_LCL\", \"PI_UCL\")) if (is.null(x[[v]])) x[[v]] <- NA_real_",
      "  agreement <- data.frame(Model = app_estimates$Model, app_status = app_estimates$status, status = x$status,",
      "    max_difference = pmax(abs(x$es - app_estimates$es), abs(x$LCL - app_estimates$LCL), abs(x$UCL - app_estimates$UCL),",
      "      abs(x$PI_LCL - app_estimates$PI_LCL), abs(x$PI_UCL - app_estimates$PI_UCL), abs(x$k - app_estimates$k), na.rm = TRUE),",
      "    agrees = !is.na(x$status) & x$status == app_estimates$status & (app_estimates$status != \"ok\" | (same(x$es, app_estimates$es) &",
      "      same(x$LCL, app_estimates$LCL) & same(x$UCL, app_estimates$UCL) & same(x$PI_LCL, app_estimates$PI_LCL) & same(x$PI_UCL, app_estimates$PI_UCL) & (is.na(x$k) & is.na(app_estimates$k) | !is.na(x$k) & !is.na(app_estimates$k) & abs(x$k - app_estimates$k) <= tolerance))))",
      "}",
      "print(agreement[intersect(c(\"Model\", \"status\", \"max_difference\", \"agrees\"), names(agreement))], digits = 3, row.names = FALSE)",
      "if (all(agreement$agrees)) message(\"Agrees with the app: \", nrow(agreement), \" row(s) within tolerance \", tolerance, \".\") else",
      "  warning(\"Some results differ from the app; see the agreement table.\")"),
    "compare")

  sections <- list(packages, helper_section, models_section, data_section, selection_section, fit_section, equivalence_section, compare_section)
  code <- unlist(lapply(Filter(function(s) !identical(s$label, "functions"), sections), function(s) s$code))
  code <- paste(code[code != versions_placeholder], collapse = "\n")
  used <- sort(union(metaUI_code_packages(c(code, model_code)), metaUI_code_packages(helper_section$code, skip_quoted = TRUE)))
  versions <- vapply(used, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), character(1))
  version_code <- paste0("app_versions <- c(", paste0("\n  ", used, " = ", vapply(versions, metaUI_code_string, character(1)), collapse = ","), ")")
  # groundhog loads the CRAN versions current on a date; the latest publication
  # date among the installed versions approximates the app's library.
  published <- vapply(used, function(p) {
    date <- tryCatch(utils::packageDescription(p)[["Date/Publication"]], error = function(e) NULL)
    if (is.null(date)) NA_character_ else substr(date, 1, 10)
  }, character(1))
  snapshot <- if (any(!is.na(published))) max(published, na.rm = TRUE)
  groundhog_code <- if (!is.null(snapshot)) c("",
    strwrap(paste0("Optional: install and load the CRAN versions current on ", snapshot,
      ", the latest release date among the versions above, with groundhog (install.packages(\"groundhog\")). ",
      "This approximates the app's versions; the check below reports any that differ.",
      if (anyNA(published)) paste0(" Not on CRAN, so not covered: ", paste(used[is.na(published)], collapse = ", "), ".") else ""),
      width = 78, prefix = "# "),
    paste0("# groundhog::groundhog.library(", metaUI_code_string(used[!is.na(published)]), ", \"", snapshot, "\")"), "")
  sections[[1]]$code <- unlist(lapply(sections[[1]]$code, function(x) if (identical(x, versions_placeholder)) c(version_code, groundhog_code) else x))
  title <- paste0("Reproduce a metaUI selection: ", gsub("[\r\n]+", " ", settings$dataset_name))

  if (format == "R") {
    comment <- function(text) unlist(lapply(text, function(x) c(strwrap(x, width = 78, prefix = "# "), "#")))
    out <- c(paste("#", title), "#", comment(intro), "# Licence: the fitting functions are metaUI code (GPL-3; see https://www.gnu.org/licenses/gpl-3.0.txt and COPYRIGHTS in the app folder); models.R is the authors' code.", "")
    for (s in sections) out <- c(out, paste0("# ", s$title, " ", strrep("-", max(4L, 74L - nchar(s$title)))),
      if (length(s$text)) utils::head(comment(s$text), -1L), s$code, "")
  } else {
    out <- c("---", paste0("title: ", jsonlite::toJSON(title, auto_unbox = TRUE)),
      paste0("date: ", jsonlite::toJSON(settings$exported, auto_unbox = TRUE)),
      "format:", "  html:", "    embed-resources: true", "    toc: true", "execute:", "  echo: true", "---", "",
      paste0(intro, "\n"), "Licence: the fitting functions are metaUI code (GPL-3; see https://www.gnu.org/licenses/gpl-3.0.txt and COPYRIGHTS in the app folder); models.R is the authors' code.", "")
    for (s in sections) out <- c(out, paste("##", s$title), "", paste0(s$text, "\n"),
      paste0("```{r ", s$label, "}"), if (identical(s$label, "functions")) c("#| code-fold: true", "#| code-summary: \"Show the fitting functions\""),
      s$code, "```", "")
  }
  paste(out, collapse = "\n")
}
